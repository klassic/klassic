//! Values that never leave the function that makes them.
//!
//! ```text
//! val (q, r) = divide(a, b)
//! area(if(wide) Rect(w, 2) else Circle(r))
//! ```
//!
//! The tuple, or the shape, is made only to be taken apart again. Such a value
//! needs no object: each field gets a slot of the frame, and an enum one more
//! for its tag. The collector has nothing to do with it, except for fields that
//! are references themselves, which are roots like any variable.
//!
//! Two things have to be known. Where the value comes from: `comes_in_parts`
//! follows branches, blocks and small functions (`generator_inline.rs`) to the
//! constructors at their ends. And where it goes: `stays_in_parts` finds that
//! all the variable is used for is reading a field or matching it.
//!
//! Both look at the source, before the types of everything are settled. If the
//! code then does something else after all, such as reading the variable as a
//! whole, the place is written down in `whole`, and the program is compiled
//! again with an object there. So a wrong guess costs time and nothing else.

use std::rc::Rc;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, MatchArm, Pattern};

use super::generator_inline::{inlined_call, is_plain};
use super::{Emitter, ValueType, is_boxed_scalar, is_heap_pointer};
use crate::expr_walk::children;
use crate::machine::{BranchKind, Cond, Label, Machine, Reg};

/// Fields that a value in parts may have, those of all cases together.
const MOST: usize = 12;
/// Functions in functions that are looked into.
const DEEPEST: usize = 4;
/// Statements behind a declaration that are searched for uses.
const FARTHEST: usize = 200;

/// A value whose fields are in slots of the frame.
#[derive(Clone, Debug)]
pub(super) struct ValueInParts {
    pub(super) ty: ValueType,
    /// Stands for the variable. Nothing is ever in there.
    pub(super) slot: u32,
    /// Where the number of the case is, if there are several.
    pub(super) tag: Option<u32>,
    /// The fields of each case. A record has one case.
    cases: Vec<Vec<(u32, ValueType)>>,
    /// What to write down if it has to be whole.
    place: Span,
}

/// Whether the arms look at the parts of the value only.
fn take_apart(arms: &[MatchArm]) -> bool {
    arms.iter().all(|arm| {
        matches!(
            arm.pattern,
            Pattern::Constructor { .. } | Pattern::Wildcard { .. }
        )
    })
}

fn is_named(expr: &Expr, wanted: &str) -> bool {
    matches!(expr, Expr::Identifier { name, .. } if name == wanted)
}

impl<M: Machine> Emitter<M> {
    /// Whether `value`, declared as `name`, is to be in parts, given the
    /// statements behind it.
    pub(super) fn is_declared_in_parts(&mut self, declaration: &Expr, behind: &[Expr]) -> bool {
        let Expr::VarDecl {
            mutable: false,
            name,
            annotation: None,
            value,
            ..
        } = declaration
        else {
            return false;
        };
        behind.len() <= FARTHEST
            && !self.whole.borrow().contains(&value.span())
            && !(self.at_top_level() && self.global_uses.is_global(name))
            && self.comes_in_parts(value, 0)
            && behind
                .iter()
                .all(|statement| self.stays_in_parts(name, statement, 0))
    }

    fn can_have_parts(&self) -> bool {
        self.writes_out && self.gc_gen.is_some() && self.computing.is_none() && self.guards == 0
    }

    /// Whether `expr` ends in constructors whichever way it goes.
    pub(super) fn comes_in_parts(&mut self, expr: &Expr, depth: usize) -> bool {
        if !self.can_have_parts() || depth > DEEPEST {
            return false;
        }
        match expr {
            Expr::RecordConstructor { .. } => true,
            Expr::RecordLiteral { fields, .. } => {
                !fields.is_empty()
                    && !fields
                        .iter()
                        .any(|(_, value)| matches!(value, Expr::Lambda { .. }))
            }
            Expr::Identifier { name, .. } => {
                self.lookup(name).is_none() && matches!(self.enum_variant(name), Some((_, _, 0)))
            }
            Expr::If {
                then_branch,
                else_branch: Some(else_branch),
                ..
            } => self.comes_in_parts(then_branch, depth) && self.comes_in_parts(else_branch, depth),
            Expr::Block { expressions, .. } => expressions
                .last()
                .is_some_and(|last| self.comes_in_parts(last, depth)),
            Expr::Match { arms, .. } => {
                !arms.is_empty() && arms.iter().all(|arm| self.comes_in_parts(&arm.body, depth))
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return false;
                };
                if self.enum_variant(name).is_some() {
                    return true;
                }
                match self.small_function(name, arguments.len(), expr.span()) {
                    Some((_, body)) => {
                        arguments.iter().all(is_plain) && self.comes_in_parts(&body, depth + 1)
                    }
                    None => false,
                }
            }
            _ => false,
        }
    }

    /// Whether `expr` does nothing with the variable `name` but look at its
    /// parts.
    fn stays_in_parts(&mut self, name: &str, expr: &Expr, depth: usize) -> bool {
        match expr {
            Expr::Identifier { name: used, .. } => used != name,
            Expr::FieldAccess { target, .. } if is_named(target, name) => true,
            Expr::Match {
                scrutinee, arms, ..
            } => {
                let is_matched = is_named(scrutinee, name);
                let names = std::iter::once(name.to_owned()).collect();
                (is_matched && take_apart(arms)
                    || !is_matched && self.stays_in_parts(name, scrutinee, depth))
                    && arms.iter().all(|arm| {
                        !super::pattern_binds_any(&arm.pattern, &names)
                            && arm
                                .guard
                                .iter()
                                .chain([&arm.body])
                                .all(|part| self.stays_in_parts(name, part, depth))
                    })
            }
            Expr::Lambda { .. } | Expr::DefDecl { .. } => {
                let names = std::iter::once(name.to_owned()).collect();
                !crate::expr_references_any_name(expr, &names)
            }
            Expr::VarDecl { name: other, .. } | Expr::Foreach { binding: other, .. }
                if other == name =>
            {
                false
            }
            Expr::Assign { name: other, .. } if other == name => false,
            Expr::Call {
                callee, arguments, ..
            } if arguments.iter().any(|argument| is_named(argument, name)) => {
                let Expr::Identifier { name: function, .. } = callee.as_ref() else {
                    return false;
                };
                if depth >= DEEPEST
                    || self.tail.is_tail_call(expr)
                    || !arguments.iter().all(is_plain)
                {
                    return false;
                }
                let Some((params, body)) =
                    self.small_function(function, arguments.len(), expr.span())
                else {
                    return false;
                };
                params.iter().zip(arguments).all(|(param, argument)| {
                    if is_named(argument, name) {
                        self.stays_in_parts(param, &body, depth + 1)
                    } else {
                        self.stays_in_parts(name, argument, depth)
                    }
                })
            }
            _ => children(expr)
                .into_iter()
                .all(|child| self.stays_in_parts(name, child, depth)),
        }
    }

    /// Slots for the parts of `value`, if its type is known and has some. With
    /// `scoped` they belong to the innermost block, otherwise to the expression
    /// being compiled.
    fn reserve_parts(&mut self, value: &Expr, scoped: bool) -> Option<Rc<ValueInParts>> {
        let ty = self.static_type_under(value, &mut Vec::new(), 0)?;
        let types: Vec<Vec<ValueType>> = match ty {
            ValueType::Enum(shape) => self.enum_shapes[shape as usize].1.clone(),
            ValueType::Record(record) => {
                let info = &self.records[record as usize];
                if !info.usable {
                    return None;
                }
                vec![info.fields.iter().map(|(_, ty)| *ty).collect()]
            }
            _ => return None,
        };
        let has_no_value =
            |ty: &ValueType| matches!(ty, ValueType::Unit | ValueType::Packed(_) | ValueType::Ptr);
        if types.iter().flatten().count() > MOST || types.iter().flatten().any(has_no_value) {
            return None;
        }
        let slot = self.reserve_locals(8);
        let tag = (types.len() > 1).then(|| self.reserve_locals(8));
        let mut cases = Vec::with_capacity(types.len());
        for types in types {
            let mut fields = Vec::with_capacity(types.len());
            for ty in types {
                let field = if !is_heap_pointer(ty) {
                    self.reserve_locals(8)
                } else {
                    self.asm.mov_imm64(Reg::X0, 0);
                    if scoped {
                        self.store_scoped_value(true)
                    } else {
                        let field = self.reserve_locals(8);
                        self.store_slot(Reg::X0, field);
                        self.emit_root_frame_slot(field);
                        field
                    }
                };
                fields.push((field, ty));
            }
            cases.push(fields);
        }
        let parts = Rc::new(ValueInParts {
            ty,
            slot,
            tag,
            cases,
            place: value.span(),
        });
        self.parts.insert(slot, Rc::clone(&parts));
        Some(parts)
    }

    /// Declare `name` with its parts. Answers false, having done nothing, if
    /// the type of `value` has none.
    pub(super) fn declare_in_parts(
        &mut self,
        name: &str,
        value: &Expr,
    ) -> Result<bool, Diagnostic> {
        let Some(parts) = self.reserve_parts(value, true) else {
            return Ok(false);
        };
        self.expression_into(value, Some(&parts))?;
        self.bind_slot(name, parts.ty, parts.slot);
        Ok(true)
    }

    /// The parts of what a `match` looks at, unless it is an object.
    pub(super) fn matched_parts(
        &mut self,
        scrutinee: &Expr,
        arms: &[MatchArm],
    ) -> Result<Option<Rc<ValueInParts>>, Diagnostic> {
        if !take_apart(arms) {
            return Ok(None);
        }
        if let Some(parts) = self.variable_in_parts(scrutinee) {
            return Ok(Some(parts));
        }
        if self.whole.borrow().contains(&scrutinee.span()) || !self.comes_in_parts(scrutinee, 0) {
            return Ok(None);
        }
        let Some(parts) = self.reserve_parts(scrutinee, false) else {
            return Ok(None);
        };
        self.expression_into(scrutinee, Some(&parts))?;
        Ok(Some(parts))
    }

    pub(super) fn variable_in_parts(&self, expr: &Expr) -> Option<Rc<ValueInParts>> {
        let Expr::Identifier { name, .. } = expr else {
            return None;
        };
        let (slot, _) = self.lookup(name)?;
        self.parts.get(&slot).cloned()
    }

    /// Read a field of a record in parts into x0.
    pub(super) fn field_in_parts(&mut self, target: &Expr, field: &str) -> Option<ValueType> {
        let parts = self.variable_in_parts(target)?;
        let ValueType::Record(record) = parts.ty else {
            return None;
        };
        let fields = &self.records[record as usize].fields;
        let position = fields.iter().position(|(name, _)| name == field)?;
        let (slot, ty) = parts.cases[0][position];
        self.load_slot(Reg::X0, slot);
        Some(ty)
    }

    /// The value cannot be in parts after all: compile the program again.
    pub(super) fn note_whole(&mut self, parts: &ValueInParts) {
        self.whole.borrow_mut().insert(parts.place);
    }

    /// Evaluate `expr` into `parts`, or into x0 as always if there are none.
    pub(super) fn expression_into(
        &mut self,
        expr: &Expr,
        into: Option<&Rc<ValueInParts>>,
    ) -> Result<ValueType, Diagnostic> {
        let Some(parts) = into else {
            return self.expression(expr);
        };
        self.asm.extend_branches();
        self.tail.enter(expr);
        if let Some((_, body, _)) = inlined_call(expr) {
            return self.emit_inlined(body, expr.span(), into);
        }
        match expr {
            Expr::If {
                condition,
                then_branch,
                else_branch: Some(else_branch),
                span,
            } => {
                return self.with_deferred_cells(|emitter| {
                    emitter.emit_if(condition, then_branch, else_branch, *span, into)
                });
            }
            Expr::Block { expressions, .. } => return self.emit_block(expressions, into),
            Expr::Match {
                scrutinee,
                arms,
                span,
            } => return self.emit_match(scrutinee, arms, *span, into),
            Expr::RecordConstructor {
                name, arguments, ..
            } => {
                if let ValueType::Record(record) = parts.ty
                    && self.records[record as usize].name == **name
                {
                    return self.store_parts(parts, 0, arguments.iter());
                }
            }
            Expr::RecordLiteral { fields, .. } => {
                if let ValueType::Record(record) = parts.ty
                    && let known = &self.records[record as usize]
                    && known.name.is_empty()
                    && known.fields.len() == fields.len()
                    && known.fields.iter().zip(fields).all(|(a, b)| a.0 == b.0)
                {
                    return self.store_parts(parts, 0, fields.iter().map(|(_, value)| value));
                }
            }
            Expr::Identifier { name, .. } => {
                if let Some(tag) = self.case_of(parts, name) {
                    return self.store_parts(parts, tag, [].iter());
                }
            }
            Expr::Call {
                callee,
                arguments,
                span,
            } => {
                if let Expr::Identifier { name, .. } = callee.as_ref() {
                    if let Some(tag) = self.case_of(parts, name) {
                        return self.store_parts(parts, tag, arguments.iter());
                    }
                    let written_out = self.call_written_out(name, arguments, *span, into)?;
                    if let Some(ty) = written_out {
                        return Ok(ty);
                    }
                }
            }
            _ => {}
        }
        let ty = self.expression(expr)?;
        if ty != ValueType::Never {
            self.note_whole(parts);
        }
        Ok(ty)
    }

    /// The number of the case `name`, if `parts` are those of its enum.
    fn case_of(&self, parts: &ValueInParts, name: &str) -> Option<usize> {
        let ValueType::Enum(shape) = parts.ty else {
            return None;
        };
        let (enum_index, tag, _) = self.enum_variant(name)?;
        (self.enum_shapes[shape as usize].0 == enum_index).then_some(tag)
    }

    fn store_parts<'e>(
        &mut self,
        parts: &Rc<ValueInParts>,
        case: usize,
        values: impl ExactSizeIterator<Item = &'e Expr>,
    ) -> Result<ValueType, Diagnostic> {
        let fields = &parts.cases[case];
        if values.len() != fields.len() {
            self.note_whole(parts);
            return Ok(parts.ty);
        }
        for (value, (slot, expected)) in values.zip(fields) {
            let ty = self.expression(value)?;
            if ty == ValueType::Never {
                return Ok(ty);
            }
            let ty = self.unbox_nullable_for(ty, *expected);
            let is_scalar = is_boxed_scalar(ty) || is_boxed_scalar(*expected);
            if ty != *expected && (is_scalar || !self.fits(ty, *expected)) {
                self.note_whole(parts);
            }
            self.store_slot(Reg::X0, *slot);
        }
        if let Some(tag) = parts.tag {
            self.asm.mov_imm64(Reg::X0, case as u64);
            self.store_slot(Reg::X0, tag);
        }
        Ok(parts.ty)
    }

    /// `emit_pattern` for a value in parts, whose fields are where they can
    /// stay.
    pub(super) fn emit_pattern_of_parts(
        &mut self,
        parts: &ValueInParts,
        pattern: &Pattern,
        next: Label,
        bound: &mut Vec<(String, u32, ValueType)>,
        span: Span,
    ) -> Result<bool, Diagnostic> {
        let Pattern::Constructor { name, args, .. } = pattern else {
            self.note_whole(parts);
            return Ok(false);
        };
        let case = match parts.ty {
            ValueType::Enum(_) => self.case_of(parts, name),
            _ => Some(0),
        };
        let Some(fields) = case
            .map(|case| parts.cases[case].clone())
            .filter(|fields| fields.len() == args.len())
        else {
            self.note_whole(parts);
            return Ok(false);
        };
        // No value of this case is ever made here.
        if fields.iter().any(|(_, ty)| *ty == ValueType::Never) {
            return Ok(false);
        }
        if let (Some(tag), Some(case)) = (parts.tag, case) {
            self.load_slot(Reg::X0, tag);
            self.asm.cmp_imm(Reg::X0, case as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
        }
        for (argument, (slot, ty)) in args.iter().zip(fields) {
            let field = super::Matched {
                slot,
                tag_slot: None,
                ty,
            };
            if !self.emit_pattern(field, argument, next, bound, span)? {
                return Ok(false);
            }
        }
        Ok(true)
    }
}
