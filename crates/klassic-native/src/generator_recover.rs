//! Failures a program recovers from.
//!
//! `__attempt(f)` runs `f` and answers the message of the run-time error that
//! stopped it, or the empty string. It keeps a record in its frame of how to
//! come back, and the thread points to the innermost one. A failing operation
//! jumps to that record, which drops the frames and the roots above it.
//!
//! A `cleanup` clause keeps such a record as well, runs, and goes on to the
//! next one. If no `__attempt` is among the records, the failure is reported
//! first and the program ends behind the last clause.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::{Emitter, ValueType, unsupported};
use crate::gc_codegen::production::thread_offsets;
use crate::machine::{BranchKind, Cond, Label, Machine, OsCall, Reg};
use crate::portable_asm::{self, PortableAsm};

// The record: the stack pointer inside `emit_enter_routine`, the two words of
// its frame record, the record around this one, where the roots stood, and
// whether this record or one around it is that of an `__attempt`.
const SP: u32 = 0;
const FRAME: u32 = 8;
const RETURN: u32 = 16;
const OUTER: u32 = 24;
const ROOTS: u32 = 32;
const RECEIVED: u32 = 40;
const RECORD_BYTES: u32 = 48;

/// The routines `__attempt` shares, emitted when used.
#[derive(Clone, Copy)]
pub(super) struct RecoverRoutines {
    pub(super) enter: Label,
    pub(super) raise: Label,
}

impl<M: Machine> Emitter<M> {
    fn recover_routines(&mut self) -> RecoverRoutines {
        match self.recover {
            Some(routines) => routines,
            None => {
                let routines = RecoverRoutines {
                    enter: self.asm.new_label(),
                    raise: self.asm.new_label(),
                };
                self.recover = Some(routines);
                routines
            }
        }
    }

    /// `dst` = the address of this thread's pointer to its innermost record.
    pub(super) fn emit_innermost_address(&mut self, dst: Reg) {
        if self.gc_gen.is_some() {
            self.asm
                .mutator_field_address(dst, thread_offsets().recover as u32);
            return;
        }
        let cell = self.shared_cell(crate::machine::SharedCell::Recovery);
        debug_assert_eq!(dst, Reg::X1);
        self.asm.shared().mov_data_addr(portable_asm::Reg::V1, cell);
    }

    /// `X1` = the address of the word that says how many roots there are.
    pub(super) fn emit_roots_top_address(&mut self) {
        match &self.legacy_gc {
            Some(gc) => {
                let top = gc.shadow_stack_top();
                self.asm.shared().mov_data_addr(portable_asm::Reg::V1, top);
            }
            None => self
                .asm
                .mutator_field_address(Reg::X1, thread_offsets().top as u32),
        }
    }

    /// A new thread has no record to come back to.
    pub(super) fn emit_reset_recovery(&mut self) {
        if self.keeps_records {
            self.emit_innermost_address(Reg::X1);
            self.asm.mov_imm64(Reg::X0, 0);
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
        }
    }

    /// Make the record in slot `record` the innermost. Falls through to run
    /// what may fail, and comes back to `failed` with x1 = the message, which is
    /// null if it is reported already.
    fn emit_open_record(&mut self, record: u32, receives: bool, failed: Label) {
        self.emit_roots_top_address();
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, record + ROOTS);
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, record + OUTER);
        if receives {
            self.asm.mov_imm64(Reg::X0, 1);
        } else {
            let outermost = self.asm.new_label();
            self.asm.branch(outermost, BranchKind::CompareZero(Reg::X0));
            self.asm.ldr_imm(Reg::X0, Reg::X0, RECEIVED);
            self.asm.bind(outermost);
        }
        self.store_slot(Reg::X0, record + RECEIVED);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, record);
        let enter = self.recover_routines().enter;
        // From anywhere inside, a failure comes back to here.
        self.keep_roots_in_cells();
        self.asm.branch(enter, BranchKind::Link);
        self.asm.branch(failed, BranchKind::CompareNonZero(Reg::X0));
        self.emit_innermost_address(Reg::X1);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, record);
        self.asm.str_imm(Reg::X0, Reg::X1, 0);
    }

    /// What was inside the record is done. Clobbers x1 and x2.
    pub(super) fn emit_close_record(&mut self, record: u32) {
        self.emit_innermost_address(Reg::X1);
        self.load_slot(Reg::X2, record + OUTER);
        self.asm.str_imm(Reg::X2, Reg::X1, 0);
    }

    /// Drop the roots taken since the innermost record was opened. Keeps x0, a
    /// string that nothing roots yet.
    ///
    /// This comes before the stack pointer moves: the roots are cells in the
    /// frames that are given up, and dropping them uses the stack.
    fn emit_unwind_roots(&mut self) {
        self.emit_drop_roots_until(|emitter| {
            emitter.emit_innermost_address(Reg::X1);
            emitter.asm.ldr_imm(Reg::X2, Reg::X1, 0);
            emitter.asm.ldr_imm(Reg::X2, Reg::X2, ROOTS);
        });
    }

    /// Drop roots until their top is where `load_top` says, in x2. Keeps x0.
    pub(super) fn emit_drop_roots_until(&mut self, load_top: impl Fn(&mut Self)) {
        let done = self.asm.new_label();
        load_top(self);
        self.emit_roots_top_address();
        if self.gc_gen.is_none() {
            self.asm.str_imm(Reg::X2, Reg::X1, 0);
            return;
        }
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(done, BranchKind::Conditional(Cond::Ls));
        self.asm.push(Reg::X0);
        self.asm.sub_reg(Reg::X0, Reg::X3, Reg::X2);
        self.asm.lsr_imm(
            Reg::X0,
            Reg::X0,
            thread_offsets().cell_bytes.trailing_zeros(),
        );
        self.emit_root_cell_call(self.gen_labels().root_pop_n);
        self.asm.pop(Reg::X0);
        self.asm.bind(done);
    }

    /// `__attempt(() => ...)`.
    pub(super) fn emit_attempt(&mut self, body: &Expr, span: Span) -> Result<(), Diagnostic> {
        let Some((params, body)) = self.lambda_argument(body) else {
            return Err(unsupported(body.span(), "attempting this argument"));
        };
        if !params.is_empty() {
            return Err(unsupported(span, "attempting a block that takes arguments"));
        }
        let failed = self.asm.new_label();
        let done = self.asm.new_label();
        let record = self.reserve_locals(RECORD_BYTES);
        self.emit_open_record(record, true, failed);
        self.guards += 1;
        let index = self.intern_lambda(params, body);
        let value = self.emit_inline_lambda_call(index, &[], span);
        self.guards -= 1;
        value?;
        self.emit_close_record(record);
        self.emit_interned_string("");
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(failed);
        self.asm.mov_reg(Reg::X0, Reg::X1);
        self.asm.bind(done);
        Ok(())
    }

    /// `body cleanup { ... }`: the cleanup also runs when `body` fails.
    /// Answers with the value and the record.
    pub(super) fn emit_with_cleanup<T>(
        &mut self,
        cleanup: &Expr,
        body: impl FnOnce(&mut Self) -> Result<T, Diagnostic>,
    ) -> Result<(T, u32), Diagnostic> {
        let failed = self.asm.new_label();
        let end = self.asm.new_label();
        let record = self.reserve_locals(RECORD_BYTES);
        self.emit_open_record(record, false, failed);
        self.guards += 1;
        let value = body(self);
        self.guards -= 1;
        let value = value?;
        self.emit_close_record(record);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(failed);
        self.push_rooted(Reg::X1);
        self.statement(cleanup)?;
        self.pop_rooted(Reg::X0);
        let raise = self.recover_routines().raise;
        self.asm.branch(raise, BranchKind::Unconditional);
        self.asm.bind(end);
        Ok((value, record))
    }

    /// Go to `uncaught` if no `__attempt` is going to receive a failure.
    fn emit_unless_received(&mut self, uncaught: Label) {
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.asm.branch(uncaught, BranchKind::CompareZero(Reg::X0));
        self.asm.ldr_imm(Reg::X0, Reg::X0, RECEIVED);
        self.asm.branch(uncaught, BranchKind::CompareZero(Reg::X0));
    }

    /// A failure is reported and ends the program: first run the `cleanup`
    /// clauses around it.
    pub(super) fn emit_end_after_failure(&mut self) {
        if let Some(RecoverRoutines { raise, .. }) = self.recover {
            self.asm.mov_imm64(Reg::X0, 0);
            self.asm.branch(raise, BranchKind::Unconditional);
        } else {
            self.asm.emit_exit(1);
        }
    }

    /// Go to the innermost record with this message, if something receives it.
    pub(super) fn emit_raise_text(&mut self, message: &str) {
        if !self.uses_attempt {
            return;
        }
        let uncaught = self.asm.new_label();
        self.emit_unless_received(uncaught);
        self.emit_interned_string(message);
        let raise = self.recover_routines().raise;
        self.asm.branch(raise, BranchKind::Unconditional);
        self.asm.bind(uncaught);
    }

    /// `__fail(message)`, the message in x0.
    pub(super) fn emit_fail(&mut self, span: Span) {
        if self.emit_retreat() {
            return;
        }
        // A builtin expansion is parsed in a separate coordinate space.
        // Its failure belongs to the invoking expression in the user file.
        let span = self.expansion.as_ref().map_or(span, |site| site.span);
        if self.error_site.inlined_at.is_empty() {
            let prefix = self.source.error_prefix(span);
            // Most programs hold many places that fail, so that they only say
            // where they are.
            let label = *self.fail_label.get_or_insert_with(|| self.asm.new_label());
            let prefix = self.asm.intern_string_object(&prefix);
            self.object_prefixes.push((prefix, span));
            self.asm.load_rodata_address(Reg::X9, prefix);
            self.asm.branch(label, BranchKind::Link);
            self.note_call_site();
            self.note_failure();
            return;
        }
        // The location of every inlined call belongs to the final link.
        // Branch with the message still in X0, as for the shared routine.
        let label = self.report_label(super::ReportMessage::InRegister(span));
        self.asm.branch(label, BranchKind::Unconditional);
    }

    pub(super) fn emit_inline_failure(&mut self, span: Span) {
        let prefix = self.source.error_prefix(span);
        self.push_rooted(Reg::X0);
        if self.uses_attempt {
            let uncaught = self.asm.new_label();
            self.emit_unless_received(uncaught);
            // The root goes with the others.
            self.keep_pushed_roots(1);
            self.asm.add_reg_sp_imm(Reg::X0, 0);
            self.load_rooted_field(Reg::X0, Reg::X0, 0);
            let raise = self.recover_routines().raise;
            self.asm.branch(raise, BranchKind::Unconditional);
            self.asm.bind(uncaught);
        }
        self.emit_native_output(super::STDERR_FD, prefix.as_bytes());
        self.pop_rooted(Reg::X0);
        self.emit_print_str_to(super::STDERR_FD);
        self.emit_native_output(super::STDERR_FD, b"\n");
        self.emit_trace_and_exit();
    }

    /// `emit_fail` with the message in x0 and the string in x9 that says where
    /// it is. The place that called this is the first one of the trace.
    pub(super) fn emit_fail_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        if self.uses_attempt {
            let uncaught = self.asm.new_label();
            self.asm.push(Reg::X0);
            self.asm.push(Reg::X9);
            self.emit_unless_received(uncaught);
            self.asm.pop(Reg::X9);
            self.asm.pop(Reg::X0);
            let raise = self.recover_routines().raise;
            self.asm.branch(raise, BranchKind::Unconditional);
            self.asm.bind(uncaught);
            self.asm.pop(Reg::X9);
            self.asm.pop(Reg::X0);
        }
        self.push_rooted(Reg::X0);
        self.asm.ldr_imm(Reg::X2, Reg::X9, 0);
        self.asm.add_reg_imm(Reg::X1, Reg::X9, 8);
        self.asm.mov_imm64(Reg::X0, super::STDERR_FD);
        self.emit_os_call(OsCall::Write);
        self.pop_rooted(Reg::X0);
        self.emit_print_str_to(super::STDERR_FD);
        self.emit_native_output(super::STDERR_FD, b"\n");
        self.asm.pop_frame_record();
        let entry = self.trace_entry();
        self.asm.branch(entry, BranchKind::Unconditional);
    }

    pub(super) fn emit_recover_routines(&mut self) {
        let Some(RecoverRoutines { enter, raise }) = self.recover else {
            return;
        };
        if self.uses_attempt {
            // The frames that used up the stack are given up here.
            let receiver = self.asm.new_label();
            let report = self.asm.set_overflow_receiver(receiver);
            self.asm.bind(receiver);
            self.emit_raise_text("stack overflow");
            self.asm.branch(report, BranchKind::Unconditional);
        }
        // enter: x0 = the record. Returns 0, and once more, with 1 and the
        // message in x1, when something inside fails.
        self.asm.bind(enter);
        self.asm.push_frame_record();
        self.asm.add_reg_sp_imm(Reg::X1, 0);
        self.asm.str_imm(Reg::X1, Reg::X0, SP);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.str_imm(Reg::X2, Reg::X0, FRAME);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 8);
        self.asm.str_imm(Reg::X2, Reg::X0, RETURN);
        self.asm.pop_frame_record();
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ret();

        // raise: x0 = the message, or null behind a report. Without a record
        // that was the last clause.
        let last = self.asm.new_label();
        self.asm.bind(raise);
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
        self.asm.branch(last, BranchKind::CompareZero(Reg::X1));
        self.emit_unwind_roots();
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X2, OUTER);
        self.asm.str_imm(Reg::X3, Reg::X1, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X2, SP);
        self.asm.ldr_imm(Reg::X4, Reg::X2, FRAME);
        self.asm.ldr_imm(Reg::X5, Reg::X2, RETURN);
        self.asm.mov_sp_reg(Reg::X3);
        self.asm.str_imm(Reg::X4, Reg::X3, 0);
        self.asm.str_imm(Reg::X5, Reg::X3, 8);
        self.asm.pop_frame_record();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.ret();
        self.asm.bind(last);
        self.asm.emit_exit(1);
    }

    /// The message of a failed `assertResult`, then the failure itself.
    pub(super) fn emit_assert_failure(
        &mut self,
        values: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let text = |text: &str| Expr::String {
            value: text.to_owned(),
            span,
        };
        let add = |lhs, rhs| Expr::Binary {
            lhs: Box::new(lhs),
            op: klassic_syntax::BinaryOp::Add,
            rhs: Box::new(rhs),
            span,
        };
        let shown = |value: &Expr| crate::en_call("toString", vec![value.clone()], span);
        let message = add(
            add(
                add(text("assertResult failed: expected "), shown(&values[0])),
                text(" but got "),
            ),
            shown(&values[1]),
        );
        self.expression(&message)?;
        self.emit_fail(span);
        Ok(ValueType::Never)
    }
}
