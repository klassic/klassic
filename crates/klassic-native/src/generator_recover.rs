//! Failures a program recovers from.
//!
//! `__attempt(f)` runs `f` and answers the message of the run-time error that
//! stopped it, or the empty string. It keeps a record in its frame of how to
//! come back, and the thread points to the innermost one. A failing operation
//! jumps to that record, which drops the frames and the roots above it. With
//! no record the failure ends the program, as it does in a program that never
//! uses `__attempt`.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::{Emitter, ValueType, unsupported};
use crate::gc_codegen::production::thread_offsets;
use crate::machine::{BranchKind, Cond, Label, Machine, Reg};
use crate::portable_asm::{self, PortableAsm};

// The record: the stack pointer inside `emit_enter_routine`, the two words of
// its frame record, the record around this one, and where the roots stood.
const SP: u32 = 0;
const FRAME: u32 = 8;
const RETURN: u32 = 16;
const OUTER: u32 = 24;
const ROOTS: u32 = 32;
const RECORD_BYTES: u32 = 40;

/// The routines `__attempt` shares, emitted when used.
#[derive(Clone, Copy)]
pub(super) struct RecoverRoutines {
    enter: Label,
    raise: Label,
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
        let cell = match self.recover_cell {
            Some(cell) => cell,
            None => *self.recover_cell.insert(self.asm.reserve_cells(1)),
        };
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
        if self.uses_attempt {
            self.emit_innermost_address(Reg::X1);
            self.asm.mov_imm64(Reg::X0, 0);
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
        }
    }

    /// Make the record in slot `record` the innermost. Falls through to run
    /// what may fail, and comes back to `failed` with x0 = the message.
    fn emit_open_record(&mut self, record: u32, failed: Label) {
        self.emit_roots_top_address();
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, record + ROOTS);
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, record + OUTER);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, record);
        let enter = self.recover_routines().enter;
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
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(next);
        load_top(self);
        self.emit_roots_top_address();
        if self.gc_gen.is_none() {
            self.asm.str_imm(Reg::X2, Reg::X1, 0);
            return;
        }
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(done, BranchKind::Conditional(Cond::Ls));
        let pop = self.gen_labels().root_pop;
        self.emit_root_cell_call(pop);
        self.asm.branch(next, BranchKind::Unconditional);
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
        self.emit_open_record(record, failed);
        let index = self.intern_lambda(params, body);
        self.emit_inline_lambda_call(index, &[], span)?;
        self.emit_close_record(record);
        self.emit_interned_string("");
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(failed);
        self.asm.bind(done);
        Ok(())
    }

    /// `body cleanup { ... }` where something may recover from a failure of
    /// `body`: the cleanup runs on the way there as well. A failure that ends
    /// the program does not run it. Answers with the value and the record.
    pub(super) fn emit_with_cleanup<T>(
        &mut self,
        cleanup: &Expr,
        body: impl FnOnce(&mut Self) -> Result<T, Diagnostic>,
    ) -> Result<(T, Option<u32>), Diagnostic> {
        if !self.uses_attempt {
            return Ok((body(self)?, None));
        }
        let failed = self.asm.new_label();
        let start = self.asm.new_label();
        let end = self.asm.new_label();
        let record = self.reserve_locals(RECORD_BYTES);
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, record + OUTER);
        self.asm.branch(start, BranchKind::CompareZero(Reg::X0));
        self.emit_open_record(record, failed);
        self.asm.bind(start);
        let value = body(self)?;
        self.emit_close_record(record);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(failed);
        self.push_rooted(Reg::X0);
        self.statement(cleanup)?;
        self.pop_rooted(Reg::X0);
        let raise = self.recover_routines().raise;
        self.asm.branch(raise, BranchKind::Unconditional);
        self.asm.bind(end);
        Ok((value, Some(record)))
    }

    /// Go to the innermost record, if there is one, with this message.
    pub(super) fn emit_raise_text(&mut self, message: &str) {
        if !self.uses_attempt {
            return;
        }
        let uncaught = self.asm.new_label();
        self.emit_innermost_address(Reg::X1);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.asm.branch(uncaught, BranchKind::CompareZero(Reg::X0));
        self.emit_interned_string(message);
        let raise = self.recover_routines().raise;
        self.asm.branch(raise, BranchKind::Unconditional);
        self.asm.bind(uncaught);
    }

    /// `__fail(message)`, the message in x0.
    pub(super) fn emit_fail(&mut self, span: Span) {
        self.push_rooted(Reg::X0);
        if self.uses_attempt {
            let uncaught = self.asm.new_label();
            self.emit_innermost_address(Reg::X1);
            self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
            self.asm.branch(uncaught, BranchKind::CompareZero(Reg::X0));
            // The root goes with the others.
            self.asm.add_reg_sp_imm(Reg::X0, 0);
            self.load_rooted_field(Reg::X0, Reg::X0, 0);
            let raise = self.recover_routines().raise;
            self.asm.branch(raise, BranchKind::Unconditional);
            self.asm.bind(uncaught);
        }
        let prefix = self.source.error_prefix(span);
        self.emit_native_output(super::STDERR_FD, prefix.as_bytes());
        self.pop_rooted(Reg::X0);
        self.emit_print_str_to(super::STDERR_FD);
        self.emit_native_output(super::STDERR_FD, b"\n");
        self.emit_trace_and_exit();
    }

    pub(super) fn emit_recover_routines(&mut self) {
        let Some(RecoverRoutines { enter, raise }) = self.recover else {
            return;
        };
        // enter: x0 = the record. Returns 0, and once more, with the message,
        // when something inside fails.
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

        // raise: x0 = the message; there is a record.
        self.asm.bind(raise);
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
        self.asm.ret();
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
