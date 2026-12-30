//! Calls in tail position.
//!
//! A call whose value is the calling function's own value jumps instead of
//! calling: it drops the frame first, so a loop written as recursion runs in
//! one frame however long it is, also when several functions take turns.
//!
//! What has to be dropped is known only once the whole function is compiled
//! (the frame's size, and the roots `with_deferred_cells` finds late), so a
//! call loads its arguments and branches to an exit of its own, which
//! `emit_tail_exits` writes behind the function.

use klassic_span::collections::HashSet;

use klassic_syntax::{ExitKind, Expr};

use super::generator_calls::Passed;
use super::generator_trace::CallKind;
use super::{ARG_REGS, Emitter, ValueType, cells_among};
use crate::machine::{BranchKind, Label, Machine};

/// The tail calls of the function being compiled.
#[derive(Default)]
pub(super) struct TailCalls {
    /// The calls in tail position, by address: the function's body stays
    /// where it is until the function is compiled, and a copy the generator
    /// makes of an expression is no longer in tail position.
    calls: HashSet<*const Expr>,
    ret: Option<ValueType>,
    /// The arguments of the tail call being compiled.
    current: Option<*const Expr>,
    exits: Vec<TailExit>,
    /// `--gc=legacy`: the roots of the frames below.
    roots_below: usize,
    /// The runs of `with_deferred_cells` around the current place, as (id,
    /// roots found so far).
    open: Vec<(usize, usize)>,
    /// How many roots each run found, by id.
    found: Vec<usize>,
}

struct TailExit {
    from: Label,
    target: Label,
    /// Roots the frame held when the call was compiled.
    roots: usize,
    /// The deferred runs around it with the roots they had found by then.
    /// They root the rest on entry, so those are the frame's too.
    open: Vec<(usize, usize)>,
}

fn collect(expr: &Expr, calls: &mut HashSet<*const Expr>) {
    match expr {
        Expr::Call { .. } => {
            calls.insert(expr);
        }
        Expr::Block { expressions, .. } => {
            if let Some((last, before)) = expressions.split_last() {
                before
                    .iter()
                    .for_each(|expression| collect_returned(expression, calls));
                collect(last, calls);
            }
        }
        Expr::ExitTarget {
            kind: ExitKind::Return,
            body,
            ..
        } => collect(body, calls),
        Expr::Exit {
            kind: ExitKind::Return,
            value,
            ..
        } => collect(value, calls),
        Expr::If {
            else_branch: None, ..
        } => collect_returned(expr, calls),
        Expr::If {
            then_branch,
            else_branch: Some(else_branch),
            ..
        } => {
            collect(then_branch, calls);
            collect(else_branch, calls);
        }
        Expr::Match { arms, .. } => {
            for arm in arms {
                collect(&arm.body, calls);
            }
        }
        _ => {}
    }
}

/// The calls a statement returns. Only what runs with nothing on the stack
/// but the frame counts: neither a part of a larger expression nor the body of
/// a loop is looked into.
fn collect_returned(expr: &Expr, calls: &mut HashSet<*const Expr>) {
    match expr {
        Expr::Exit { .. } => collect(expr, calls),
        Expr::Block { expressions, .. } => expressions
            .iter()
            .for_each(|expression| collect_returned(expression, calls)),
        Expr::If {
            then_branch,
            else_branch,
            ..
        } => {
            collect_returned(then_branch, calls);
            if let Some(else_branch) = else_branch {
                collect_returned(else_branch, calls);
            }
        }
        Expr::Match { arms, .. } => {
            for arm in arms {
                collect_returned(&arm.body, calls);
            }
        }
        _ => {}
    }
}

use crate::machine::{ObjectPosition, ObjectSymbol};
pub(super) type RelativeExit = (usize, usize, ObjectSymbol);

impl TailCalls {
    pub(super) fn relative_exits(&self, at: ObjectPosition<'_>) -> Option<Vec<RelativeExit>> {
        self.exits
            .iter()
            .map(|exit| {
                let late: usize = exit
                    .open
                    .iter()
                    .map(|(id, found)| self.found[*id] - found)
                    .sum();
                Some((
                    exit.from.place().checked_sub(at.symbols)?,
                    exit.roots + late,
                    at.symbol(exit.target)?,
                ))
            })
            .collect()
    }

    pub(super) fn restore_exits(&mut self, exits: Vec<RelativeExit>, at: ObjectPosition<'_>) {
        self.exits
            .extend(exits.into_iter().map(|(offset, roots, target)| TailExit {
                from: Label((at.symbols + offset) as u32),
                target: at.resolve(target),
                roots,
                open: vec![],
            }));
    }

    pub(super) fn of_function(body: &Expr, ret: ValueType, roots_below: usize) -> Self {
        let mut calls = HashSet::default();
        collect(body, &mut calls);
        Self {
            calls,
            ret: Some(ret),
            roots_below,
            ..Self::default()
        }
    }

    pub(super) fn is_tail_call(&self, expr: &Expr) -> bool {
        self.calls.contains(&std::ptr::from_ref(expr))
    }

    /// `expr` is compiled next.
    pub(super) fn enter(&mut self, expr: &Expr) {
        self.current = match expr {
            Expr::Call { arguments, .. } if self.calls.contains(&std::ptr::from_ref(expr)) => {
                Some(arguments.as_ptr())
            }
            _ => None,
        };
    }

    /// Whether the call of a function with these arguments is in tail
    /// position. The arguments themselves are not.
    pub(super) fn take(&mut self, arguments: &[Expr]) -> bool {
        self.current.take() == Some(arguments.as_ptr())
    }

    /// Hand the answer of `take` on to another function that asks.
    pub(super) fn restore(&mut self, in_tail_position: bool, arguments: &[Expr]) {
        self.current = in_tail_position.then_some(arguments.as_ptr());
    }

    pub(super) fn open_deferral(&mut self) -> usize {
        let id = self.found.len();
        self.found.push(0);
        self.open.push((id, 0));
        id
    }

    /// The innermost run found one more root.
    pub(super) fn defer_root(&mut self) {
        if let Some((_, found)) = self.open.last_mut() {
            *found += 1;
        }
    }

    pub(super) fn close_deferral(&mut self, id: usize, found: usize) {
        self.found[id] = found;
        self.open.pop();
    }
}

impl<M: Machine> Emitter<M> {
    /// Leave the function by jumping to `label` with the arguments pushed so
    /// far. Answers false, having emitted nothing, when it has to be a call:
    /// arguments on the stack live in the frame that would go away, and a
    /// value of another type may need converting on its way out.
    pub(super) fn emit_tail_call(
        &mut self,
        label: Label,
        passed: &[Passed],
        ret: ValueType,
    ) -> bool {
        if passed.len() > ARG_REGS.len() || self.tail.ret != Some(ret) {
            return false;
        }
        self.emit_look(CallKind::Look);
        self.emit_take_arguments(passed);
        let from = self.asm.new_label();
        self.asm.branch(from, BranchKind::Unconditional);
        let roots = if self.gc_gen.is_some() {
            cells_among(&self.cell_slots) + cells_among(&self.temp_cells)
        } else {
            self.scope_root_counts.iter().sum::<usize>() - self.tail.roots_below
        };
        let open = self.tail.open.clone();
        self.tail.exits.push(TailExit {
            from,
            target: label,
            roots,
            open,
        });
        true
    }

    /// Write what the function's tail calls branch to: drop the roots and the
    /// frame, then enter the other function as its caller would.
    pub(super) fn emit_tail_exits(&mut self, tail: TailCalls, frame_size: u32) {
        for exit in tail.exits {
            self.asm.bind(exit.from);
            let late: usize = exit
                .open
                .iter()
                .map(|(id, found)| tail.found[*id] - found)
                .sum();
            // Both keep every register, the arguments included.
            self.emit_shadow_pop(exit.roots + late);
            if frame_size > 0 {
                self.asm.add_sp_imm(frame_size);
            }
            self.asm.pop_frame_record();
            self.asm.branch(exit.target, BranchKind::Unconditional);
        }
    }
}
