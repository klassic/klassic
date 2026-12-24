//! `break`, `continue` and `return`.
//!
//! The parser puts an `Expr::ExitTarget` around whatever an exit in it leaves.
//! On the way in, the target notes the stack pointer and the top of the roots
//! in its frame; an exit goes back to both and jumps to the target's end. A
//! `cleanup` clause in between is a target of its own, which runs the clause
//! and leaves again.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{ExitKind, Expr};

use super::{Emitter, ValueType, collect_assignments, is_heap_pointer, unsupported};
use crate::machine::{BranchKind, Label, Machine, Reg};

/// The name that `collect_assignments` collects returned values under. As a
/// keyword it is nobody's variable.
pub(super) const RETURNED: &str = "return";

// What a target notes.
const SP: u32 = 0;
const ROOTS: u32 = 8;
const NOTE_BYTES: u32 = 16;

pub(super) struct ExitFrame {
    /// None if an exit only has to jump.
    note: Option<u32>,
    pub(super) to: Destination,
}

pub(super) enum Destination {
    /// The end of a target whose value has this type.
    Target(ExitKind, ValueType, Label),
    /// A `cleanup` clause, with where the exits that pass it land.
    Cleanup(Vec<(ExitKind, Label)>),
}

/// Whether an exit in `expr` leaves it.
fn leaves(expr: &Expr) -> bool {
    fn any(expr: &Expr, inside: &mut Vec<ExitKind>) -> bool {
        match expr {
            Expr::Exit { kind, value, .. } => !inside.contains(kind) || any(value, inside),
            Expr::ExitTarget { kind, body, .. } => {
                inside.push(*kind);
                let found = any(body, inside);
                inside.pop();
                found
            }
            Expr::Lambda { .. } | Expr::DefDecl { .. } => false,
            other => crate::expr_walk::children(other)
                .into_iter()
                .any(|child| any(child, inside)),
        }
    }
    any(expr, &mut Vec::new())
}

impl<M: Machine> Emitter<M> {
    fn emit_note(&mut self) -> u32 {
        let note = self.reserve_locals(NOTE_BYTES);
        self.asm.add_reg_sp_imm(Reg::X0, 0);
        self.store_slot(Reg::X0, note + SP);
        self.emit_roots_top_address();
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, note + ROOTS);
        note
    }

    /// The type of the value a function with this body answers with, through
    /// its end or a `return`.
    pub(super) fn returned_type(
        &mut self,
        body: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        let mut returned = Vec::new();
        collect_assignments(body, RETURNED, &mut returned);
        let mut result = self.static_type_under(body, locals, depth + 1);
        for value in &returned {
            // One of unknown type, such as a recursive call, does not veto
            // the others, as with the branches of an `if`.
            let Some(ty) = self.static_type_under(value, locals, depth + 1) else {
                continue;
            };
            result = Some(match result {
                Some(known) => self.merge_types(known, ty)?,
                None => ty,
            });
        }
        result
    }

    pub(super) fn emit_exit_target(
        &mut self,
        kind: ExitKind,
        body: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let ty = match kind {
            ExitKind::Return => self
                .returned_type(body, &mut Vec::new(), 0)
                .ok_or_else(|| unsupported(span, "a `return` whose type cannot be determined"))?,
            ExitKind::Break | ExitKind::Continue => ValueType::Unit,
        };
        let end = self.asm.new_label();
        // The exits from a loop that only computes are statements, so there is
        // nothing on the stack to give up.
        let note = if self.computing.is_some() {
            None
        } else {
            Some(self.emit_note())
        };
        self.exits.push(ExitFrame {
            note,
            to: Destination::Target(kind, ty, end),
        });
        if kind == ExitKind::Return {
            let actual = self.expression(body)?;
            self.emit_as_returned(actual, ty, body.span())?;
        } else {
            self.statement(body)?;
        }
        self.exits.pop();
        self.asm.bind(end);
        Ok(ty)
    }

    /// Make the value in x0 one of the type the target has.
    fn emit_as_returned(
        &mut self,
        actual: ValueType,
        ty: ValueType,
        span: Span,
    ) -> Result<(), Diagnostic> {
        if actual == ValueType::Never {
            return Ok(());
        }
        let actual = self.unbox_nullable_for(actual, ty);
        let actual = self.narrow_record(actual, ty);
        let fits = if matches!(ty, ValueType::Nullable(_)) {
            super::is_kept_alike(actual, ty) && self.merge_types(actual, ty) == Some(ty)
        } else {
            self.fits(actual, ty)
        };
        if fits {
            Ok(())
        } else {
            Err(unsupported(span, "returning values of these types"))
        }
    }

    pub(super) fn emit_exit(
        &mut self,
        kind: ExitKind,
        value: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let Some(ty) = self.exit_type(kind) else {
            return Err(unsupported(
                span,
                &format!("a `{}` in this place", kind.keyword()),
            ));
        };
        if kind == ExitKind::Return {
            let actual = self.expression(value)?;
            self.emit_as_returned(actual, ty, value.span())?;
            self.emit_leave_homes();
        }
        self.emit_leave(kind);
        Ok(ValueType::Never)
    }

    fn exit_type(&self, wanted: ExitKind) -> Option<ValueType> {
        self.exits.iter().rev().find_map(|frame| match frame.to {
            Destination::Target(kind, ty, _) if kind == wanted => Some(ty),
            _ => None,
        })
    }

    /// Go to the innermost target of `wanted` with the value in x0, or first
    /// to a cleanup clause before it.
    fn emit_leave(&mut self, wanted: ExitKind) {
        let clause = self.asm.new_label();
        let (note, label) = self
            .exits
            .iter_mut()
            .rev()
            .find_map(|frame| match &mut frame.to {
                Destination::Target(kind, _, end) => {
                    (*kind == wanted).then_some((frame.note, *end))
                }
                Destination::Cleanup(landings) => {
                    let known = landings.iter().find(|(kind, _)| *kind == wanted);
                    let label = known.map(|(_, label)| *label).unwrap_or_else(|| {
                        landings.push((wanted, clause));
                        clause
                    });
                    Some((frame.note, label))
                }
            })
            .expect("a target that `exit_type` found");
        let Some(note) = note else {
            self.asm.branch(label, BranchKind::Unconditional);
            return;
        };
        // The roots are cells in what the stack pointer gives up.
        self.emit_drop_roots_until(|emitter| emitter.load_slot(Reg::X2, note + ROOTS));
        self.load_slot(Reg::X2, note + SP);
        self.asm.mov_sp_reg(Reg::X2);
        self.asm.branch(label, BranchKind::Unconditional);
    }

    /// The value of `body`, whose `cleanup` clause also runs when an exit or a
    /// failure leaves it. Running it at the end of `body`
    /// is up to the caller.
    pub(super) fn emit_guarded(
        &mut self,
        body: &Expr,
        cleanup: &Expr,
    ) -> Result<ValueType, Diagnostic> {
        if !leaves(body) {
            let (ty, _) = self.emit_with_cleanup(cleanup, |emitter| emitter.expression(body))?;
            return Ok(ty);
        }
        let note = self.emit_note();
        self.exits.push(ExitFrame {
            note: Some(note),
            to: Destination::Cleanup(Vec::new()),
        });
        let depth = self.exits.len();
        let (ty, record) = self.emit_with_cleanup(cleanup, |emitter| {
            let ty = emitter.expression(body);
            debug_assert_eq!(emitter.exits.len(), depth);
            ty
        })?;
        let Some(ExitFrame {
            to: Destination::Cleanup(landings),
            ..
        }) = self.exits.pop()
        else {
            unreachable!("the frame pushed above");
        };
        let end = self.asm.new_label();
        self.asm.branch(end, BranchKind::Unconditional);
        for (kind, label) in landings {
            self.asm.bind(label);
            self.emit_close_record(record);
            let rooted = self.exit_type(kind).is_some_and(is_heap_pointer);
            self.push_value(rooted);
            self.statement(cleanup)?;
            self.pop_value(rooted, Reg::X0);
            self.emit_leave(kind);
        }
        self.asm.bind(end);
        Ok(ty)
    }
}
