//! Records in loops that only compute.
//!
//! Such a loop allocates nothing (`generator_loops.rs`), so it cannot make a
//! record. Yet a record that only the loop sees need not be one: its fields do
//! as variables of their own, which then have registers.
//!
//! ```text
//! while(...) { p = #Point(p.x * a - p.y * b, p.x * b + p.y * a) }
//! =>
//! { val part = p.x * a - p.y * b; `p.y` = `p.x` * b + `p.y` * a; `p.x` = part }
//! ```
//!
//! A variable from outside is taken apart before the loop. If the loop changes
//! it, it gets one new record behind the loop. This is sound because records do
//! not change and have no identity. What a record is used for besides reading
//! its fields, giving it to a variable and passing it to a function that was
//! written out leaves the loop as it was.

use klassic_span::Span;
use klassic_span::collections::{HashMap, HashSet};
use klassic_syntax::{BinaryOp, Expr, FloatLiteralKind, NarrowKind, UnaryOp};

use super::generator_exits::Destination;
use super::generator_inline::inlined_call;
use super::generator_loops::{counted_range, zero};
use super::{Emitter, ValueType, is_boxed_scalar};
use crate::expr_walk::{children, free_names, make_names_unique};
use crate::machine::{Machine, Reg};

/// Fields that a record in parts may have, those of records in it included.
const MOST: usize = 12;

/// A record of the code around a loop that is in parts during the loop.
pub(super) struct RecordInParts {
    pub(super) slot: u32,
    record: u32,
    /// What the names of its parts begin with.
    prefix: String,
    pub(super) changed: bool,
}

/// How a value gets its name.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Naming {
    Declare { mutable: bool },
    Assign,
}

struct Splitter<'a, M: Machine> {
    emitter: &'a mut Emitter<M>,
    /// The variables declared in the loop and all parts. No name stands for
    /// two of them.
    types: Vec<(String, ValueType)>,
    /// Records declared in the loop.
    inner: HashSet<String>,
    outer: Vec<RecordInParts>,
    returns: bool,
    parts: usize,
}

/// Whether anything in `expr` looks like a record.
fn has_records(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::FieldAccess { .. } | Expr::RecordConstructor { .. } | Expr::RecordLiteral { .. }
    ) || children(expr).any(has_records)
}

fn part_of(prefix: &str, field: &str) -> String {
    format!("{prefix}.{field}")
}

/// One statement that does what `statements` do.
fn as_one(mut statements: Vec<Expr>, span: Span) -> Expr {
    match statements.len() {
        1 if !matches!(statements[0], Expr::VarDecl { .. }) => statements.remove(0),
        _ => crate::en_block(statements, span),
    }
}

fn first_value(ty: ValueType, span: Span) -> Expr {
    match ty {
        ValueType::Double => Expr::Double {
            value: 0.0,
            kind: FloatLiteralKind::Double,
            span,
        },
        ValueType::Bool => Expr::Bool { value: false, span },
        _ => zero(span),
    }
}

impl<M: Machine> Emitter<M> {
    /// The loop `expr` with the fields of records as variables, and the
    /// records from outside that this is about, if there are records in it and
    /// all of them can be in parts.
    pub(super) fn with_records_in_parts(
        &mut self,
        expr: &Expr,
    ) -> Option<(Expr, Vec<RecordInParts>)> {
        if !has_records(expr) {
            return None;
        }
        let mut copy = expr.clone();
        make_names_unique(&mut copy, &HashMap::default(), &mut free_names(expr));
        let mut splitter = Splitter {
            emitter: self,
            types: Vec::new(),
            inner: HashSet::default(),
            outer: Vec::new(),
            returns: false,
            parts: 0,
        };
        let mut statements = Vec::new();
        splitter.statement(&copy, &mut statements)?;
        let Splitter { outer, returns, .. } = splitter;
        if returns
            && outer
                .iter()
                .any(|it| it.changed && self.outlives_function(it))
        {
            return None;
        }
        Some((as_one(statements, expr.span()), outer))
    }

    /// Whether something can read this variable after a `return` from here.
    fn outlives_function(&self, record: &RecordInParts) -> bool {
        let name = super::generator_calls::global_name(&record.prefix).unwrap_or(&record.prefix);
        self.global_uses.is_global(name)
            || self
                .exits
                .iter()
                .any(|frame| matches!(frame.to, Destination::Cleanup(_)))
    }

    /// The fields of a record with their types, those of records in it in
    /// place of these. None if some field is a reference of another kind.
    fn record_parts(&self, record: u32, prefix: &str) -> Option<Vec<(String, ValueType)>> {
        fn collect<M: Machine>(
            emitter: &Emitter<M>,
            record: u32,
            prefix: &str,
            parts: &mut Vec<(String, ValueType)>,
        ) -> Option<()> {
            let info = emitter.records.get(record as usize)?;
            if !info.usable || prefix.len() > 1000 {
                return None;
            }
            for (field, ty) in &info.fields {
                let name = part_of(prefix, field);
                match ty {
                    ValueType::Record(inner) => collect(emitter, *inner, &name, parts)?,
                    ValueType::Int | ValueType::Double | ValueType::Bool => {
                        parts.push((name, *ty));
                    }
                    _ => return None,
                }
                if parts.len() > MOST {
                    return None;
                }
            }
            Some(())
        }
        let mut parts = Vec::new();
        collect(self, record, prefix, &mut parts)?;
        (!parts.is_empty()).then_some(parts)
    }

    /// Declare variables for the parts of `records` in the innermost scope.
    pub(super) fn declare_parts(&mut self, records: &[RecordInParts]) {
        for record in records {
            let parts = self.record_parts(record.record, &record.prefix);
            for (name, ty) in parts.expect("it is in parts") {
                if record.changed {
                    self.declare_local(&name, ty);
                    continue;
                }
                // A debugger is better off with the record, which stays right.
                let slot = self.reserve_locals(8);
                let scope = self.scopes.last_mut().expect("emitter scope");
                scope.insert(name, (slot, ty));
            }
        }
    }

    /// Give the parts of `records` their values.
    pub(super) fn emit_take_apart(&mut self, records: &[RecordInParts]) {
        fn load<M: Machine>(emitter: &mut Emitter<M>, prefix: &str, record: u32, holder: u32) {
            let fields = emitter.records[record as usize].fields.clone();
            let raw = emitter.raw_record(record);
            for (position, (field, ty)) in fields.into_iter().enumerate() {
                let name = part_of(prefix, &field);
                emitter.load_slot(Reg::X0, holder);
                emitter.emit_product_field(raw, (position * 8) as u32, ty);
                if let ValueType::Record(inner) = ty {
                    // Nothing allocates before the last part is loaded.
                    let mark = emitter.next_local_offset;
                    let holder = emitter.reserve_locals(8);
                    emitter.store_slot(Reg::X0, holder);
                    load(emitter, &name, inner, holder);
                    emitter.release_locals_to(mark);
                } else {
                    let (slot, _) = emitter.lookup(&name).expect("declared before");
                    emitter.store_slot(Reg::X0, slot);
                }
            }
        }
        for record in records {
            load(self, &record.prefix, record.record, record.slot);
        }
    }

    /// Make records again of those the loop changed.
    pub(super) fn emit_put_together(&mut self, records: &[RecordInParts]) {
        fn build<M: Machine>(emitter: &mut Emitter<M>, prefix: &str, record: u32) {
            let fields = emitter.records[record as usize].fields.clone();
            let mut parts = Vec::with_capacity(fields.len());
            for (field, ty) in fields {
                let name = part_of(prefix, &field);
                if let ValueType::Record(inner) = ty {
                    build(emitter, &name, inner);
                } else {
                    let (slot, _) = emitter.lookup(&name).expect("declared before");
                    emitter.load_slot(Reg::X0, slot);
                }
                parts.push(emitter.push_part(ty));
            }
            emitter.emit_record_parts(record, &parts);
        }
        for record in records.iter().filter(|record| record.changed) {
            build(self, &record.prefix, record.record);
            self.store_slot(Reg::X0, record.slot);
        }
    }
}

impl<M: Machine> Splitter<'_, M> {
    fn type_of(&mut self, expr: &Expr) -> Option<ValueType> {
        self.emitter.static_type_under(expr, &mut self.types, 0)
    }

    fn record_of(&mut self, expr: &Expr) -> Option<u32> {
        match self.type_of(expr)? {
            ValueType::Record(record) => Some(record),
            _ => None,
        }
    }

    /// What the names of the parts of `expr` begin with, if it is a variable
    /// in parts or a record in one.
    fn prefix(&mut self, expr: &Expr) -> Option<String> {
        match expr {
            Expr::Identifier { name, .. } => {
                if self.inner.contains(name) {
                    return Some(name.clone());
                }
                if self.types.iter().any(|(known, _)| known == name) {
                    return None;
                }
                let (slot, ValueType::Record(record)) = self.emitter.lookup(name)? else {
                    return None;
                };
                // A function may know a variable of the program by two names.
                if let Some(known) = self.outer.iter().find(|known| known.slot == slot) {
                    return Some(known.prefix.clone());
                }
                if self.emitter.boxed_mutable_slots.contains(&slot) {
                    return None;
                }
                let parts = self.emitter.record_parts(record, name)?;
                self.types.extend(parts);
                self.outer.push(RecordInParts {
                    slot,
                    record,
                    prefix: name.clone(),
                    changed: false,
                });
                Some(name.clone())
            }
            Expr::FieldAccess { target, field, .. } => {
                let prefix = self.prefix(target)?;
                Some(part_of(&prefix, field))
            }
            _ => None,
        }
    }

    fn fresh(&mut self) -> String {
        self.parts += 1;
        format!("__part {}", self.parts)
    }

    fn name(&mut self, name: String, value: Expr, ty: ValueType, naming: Naming) -> Expr {
        let span = value.span();
        match naming {
            Naming::Assign => Expr::Assign {
                name,
                value: Box::new(value),
                span,
            },
            Naming::Declare { mutable } => {
                self.types.push((name.clone(), ty));
                Expr::VarDecl {
                    mutable,
                    name,
                    annotation: None,
                    value: Box::new(value),
                    span,
                }
            }
        }
    }

    /// The parts of the record at `to` get the values of those at `from`.
    fn copy(
        &mut self,
        to: &str,
        from: &str,
        record: u32,
        span: Span,
        naming: Naming,
        out: &mut Vec<Expr>,
    ) -> Option<()> {
        if to == from {
            return Some(());
        }
        let targets = self.emitter.record_parts(record, to)?;
        let sources = self.emitter.record_parts(record, from)?;
        for ((target, ty), (source, _)) in targets.into_iter().zip(sources) {
            let source = crate::en_ident(&source, span);
            let named = self.name(target, source, ty, naming);
            out.push(named);
        }
        Some(())
    }

    /// Whether `expr` reads or changes the variable whose parts begin with
    /// `variable`.
    fn mentions(&mut self, expr: &Expr, variable: &str) -> bool {
        free_names(expr).into_iter().any(|name| {
            name == variable
                || self
                    .prefix(&crate::en_ident(&name, expr.span()))
                    .is_some_and(|prefix| prefix == variable)
        })
    }

    /// `value`, a `record`, as the record whose parts begin with `prefix`.
    fn record(
        &mut self,
        prefix: &str,
        record: u32,
        value: &Expr,
        naming: Naming,
        out: &mut Vec<Expr>,
    ) -> Option<()> {
        let span = value.span();
        if let Some(from) = self.prefix(value) {
            return self.copy(prefix, &from, record, span, naming, out);
        }
        match value {
            Expr::RecordConstructor { arguments, .. } => {
                let fields = self.emitter.records.get(record as usize)?.fields.clone();
                if fields.len() != arguments.len() {
                    return None;
                }
                let given = fields.into_iter().zip(arguments);
                let given = given.map(|((field, ty), value)| (field, ty, value));
                self.fields(prefix, given.collect(), naming, out)
            }
            Expr::RecordLiteral { fields: given, .. } => {
                let fields = self.emitter.records.get(record as usize)?.fields.clone();
                if fields.len() != given.len() {
                    return None;
                }
                let given = given.iter().map(|(field, value)| {
                    let (_, ty) = fields.iter().find(|(known, _)| known == field)?;
                    Some((field.clone(), *ty, value))
                });
                self.fields(prefix, given.collect::<Option<_>>()?, naming, out)
            }
            Expr::Block { expressions, .. } => {
                let (last, before) = expressions.split_last()?;
                for expression in before {
                    self.statement(expression, out)?;
                }
                self.record_checked(prefix, record, last, naming, out)
            }
            Expr::If {
                condition,
                then_branch,
                else_branch: Some(else_branch),
                span,
            } => {
                if naming != Naming::Assign {
                    for (name, ty) in self.emitter.record_parts(record, prefix)? {
                        let first = first_value(ty, *span);
                        let named = self.name(name, first, ty, Naming::Declare { mutable: true });
                        out.push(named);
                    }
                }
                let condition = self.value(condition)?;
                let mut branches = [then_branch, else_branch].into_iter().map(|branch| {
                    let mut statements = Vec::new();
                    if self.type_of(branch) == Some(ValueType::Never) {
                        self.statement(branch, &mut statements)?;
                    } else {
                        let naming = Naming::Assign;
                        self.record_checked(prefix, record, branch, naming, &mut statements)?;
                    }
                    Some(crate::en_block(statements, branch.span()))
                });
                let (then_branch, else_branch) = (branches.next()??, branches.next()??);
                out.push(Expr::If {
                    condition: Box::new(condition),
                    then_branch: Box::new(then_branch),
                    else_branch: Some(Box::new(else_branch)),
                    span: *span,
                });
                Some(())
            }
            Expr::Call { .. } => {
                let (number, body, _) = self.inlined(value)?;
                let mut statements = Vec::new();
                self.record_checked(prefix, record, body, naming, &mut statements)?;
                for statement in statements {
                    let statement = self.as_part_of_call(number, statement, span);
                    out.push(statement);
                }
                Some(())
            }
            _ => None,
        }
    }

    fn record_checked(
        &mut self,
        prefix: &str,
        record: u32,
        value: &Expr,
        naming: Naming,
        out: &mut Vec<Expr>,
    ) -> Option<()> {
        (self.record_of(value)? == record).then_some(())?;
        self.record(prefix, record, value, naming, out)
    }

    /// The fields of the record at `prefix` in the order of their values.
    fn fields(
        &mut self,
        prefix: &str,
        given: Vec<(String, ValueType, &Expr)>,
        naming: Naming,
        out: &mut Vec<Expr>,
    ) -> Option<()> {
        let variable = prefix.split('.').next().unwrap_or(prefix);
        let mut waiting = Vec::new();
        for (at, (field, ty, value)) in given.iter().enumerate() {
            let target = part_of(prefix, field);
            // The values behind this one see the variable as it was.
            let waits = naming == Naming::Assign
                && given[at + 1..]
                    .iter()
                    .any(|(_, _, later)| self.mentions(later, variable));
            let (name, naming) = if waits {
                let part = self.fresh();
                waiting.push((target, part.clone(), *ty, value.span()));
                (part, Naming::Declare { mutable: false })
            } else {
                (target, naming)
            };
            if let ValueType::Record(record) = *ty {
                self.record_checked(&name, record, value, naming, out)?;
            } else {
                (self.type_of(value)? == *ty).then_some(())?;
                let value = self.value(value)?;
                let named = self.name(name, value, *ty, naming);
                out.push(named);
            }
        }
        for (target, part, ty, span) in waiting {
            if let ValueType::Record(record) = ty {
                self.copy(&target, &part, record, span, Naming::Assign, out)?;
            } else {
                let part = crate::en_ident(&part, span);
                let named = self.name(target, part, ty, Naming::Assign);
                out.push(named);
            }
        }
        Some(())
    }

    /// The body of a call that was written out, with a number for it under
    /// which nothing is left to check, and what the function answers.
    fn inlined<'e>(&mut self, call: &'e Expr) -> Option<(usize, &'e Expr, Option<ValueType>)> {
        let (number, body, arguments) = inlined_call(call)?;
        let types = &mut self.types;
        let fits = self.emitter.arguments_fit(number, arguments, types)
            && self.emitter.result_fits(number, body, types);
        fits.then_some(())?;
        let (number, result) = self.emitter.inlined_as_checked(number);
        Some((number, body, result))
    }

    /// `statement` from the body of a call, so that a run-time error in it
    /// belongs to the call. One that has none is better off without.
    fn as_part_of_call(&mut self, number: usize, statement: Expr, span: Span) -> Expr {
        if !self.can_fail(&statement) {
            return statement;
        }
        match statement {
            Expr::VarDecl {
                mutable,
                name,
                annotation,
                value,
                span: at,
            } => Expr::VarDecl {
                mutable,
                name,
                annotation,
                value: Box::new(Emitter::<M>::inlined_body(number, *value, span)),
                span: at,
            },
            other => Emitter::<M>::inlined_body(number, other, span),
        }
    }

    /// Whether a run-time error can happen in `expr`.
    fn can_fail(&mut self, expr: &Expr) -> bool {
        let fails = match expr {
            Expr::Int { .. }
            | Expr::Double { .. }
            | Expr::Bool { .. }
            | Expr::Unit { .. }
            | Expr::Identifier { .. }
            | Expr::VarDecl { .. }
            | Expr::Assign { .. }
            | Expr::Block { .. }
            | Expr::If { .. } => false,
            Expr::Binary {
                op:
                    BinaryOp::Less
                    | BinaryOp::LessEqual
                    | BinaryOp::Greater
                    | BinaryOp::GreaterEqual
                    | BinaryOp::Equal
                    | BinaryOp::NotEqual,
                ..
            }
            | Expr::Unary {
                op: UnaryOp::Not | UnaryOp::Narrow(NarrowKind::Float32),
                ..
            } => false,
            Expr::Binary { .. } | Expr::Unary { .. } => {
                self.type_of(expr) != Some(ValueType::Double)
            }
            _ => true,
        };
        fails || children(expr).any(|child| self.can_fail(child))
    }

    fn body(&mut self, expr: &Expr) -> Option<Box<Expr>> {
        let mut statements = Vec::new();
        self.statement(expr, &mut statements)?;
        Some(Box::new(as_one(statements, expr.span())))
    }

    fn statement(&mut self, expr: &Expr, out: &mut Vec<Expr>) -> Option<()> {
        let statement = match expr {
            Expr::Block { expressions, span } => {
                let mut statements = Vec::with_capacity(expressions.len());
                for expression in expressions {
                    self.statement(expression, &mut statements)?;
                }
                crate::en_block(statements, *span)
            }
            Expr::VarDecl {
                mutable,
                name,
                annotation,
                value,
                span,
            } => {
                let ty = self.type_of(value)?;
                if let ValueType::Record(record) = ty {
                    if *mutable {
                        // One that functions share is an object, and so is one
                        // that may be null.
                        let emitter = &mut *self.emitter;
                        if emitter.has_threads || emitter.must_box.contains(name) {
                            return None;
                        }
                        if let Some(annotation) = annotation
                            && emitter.declared_mutable_type(annotation, ty) != ty
                        {
                            return None;
                        }
                    }
                    self.emitter.record_parts(record, name)?;
                    let naming = Naming::Declare { mutable: *mutable };
                    self.record(name, record, value, naming, out)?;
                    self.inner.insert(name.clone());
                    self.types.push((name.clone(), ty));
                    return Some(());
                }
                let value = self.value(value)?;
                self.types.push((name.clone(), ty));
                Expr::VarDecl {
                    mutable: *mutable,
                    name: name.clone(),
                    annotation: annotation.clone(),
                    value: Box::new(value),
                    span: *span,
                }
            }
            Expr::Assign { name, value, span } => {
                let variable = crate::en_ident(name, *span);
                if let Some(ValueType::Record(record)) = self.type_of(&variable) {
                    let prefix = self.prefix(&variable)?;
                    let outer = self.outer.iter_mut().find(|it| it.prefix == prefix);
                    if let Some(outer) = outer {
                        outer.changed = true;
                    }
                    return self.record_checked(&prefix, record, value, Naming::Assign, out);
                }
                Expr::Assign {
                    name: name.clone(),
                    value: Box::new(self.value(value)?),
                    span: *span,
                }
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                span,
            } => Expr::If {
                condition: Box::new(self.value(condition)?),
                then_branch: self.body(then_branch)?,
                else_branch: match else_branch {
                    Some(branch) => Some(self.body(branch)?),
                    None => None,
                },
                span: *span,
            },
            Expr::While {
                condition,
                body,
                span,
            } => Expr::While {
                condition: Box::new(self.value(condition)?),
                body: self.body(body)?,
                span: *span,
            },
            Expr::Foreach {
                binding,
                iterable,
                body,
                span,
            } => {
                let ty = match counted_range(iterable) {
                    Some(_) => ValueType::Int,
                    None => {
                        let array = self.type_of(iterable)?;
                        self.emitter.array_element(array)?
                    }
                };
                is_boxed_scalar(ty).then_some(())?;
                let iterable = self.value(iterable)?;
                self.types.push((binding.clone(), ty));
                Expr::Foreach {
                    binding: binding.clone(),
                    iterable: Box::new(iterable),
                    body: self.body(body)?,
                    span: *span,
                }
            }
            Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
                kind: *kind,
                body: self.body(body)?,
                span: *span,
            },
            Expr::Exit { kind, value, span } => {
                self.returns |= *kind == klassic_syntax::ExitKind::Return;
                Expr::Exit {
                    kind: *kind,
                    value: Box::new(self.value(value)?),
                    span: *span,
                }
            }
            Expr::Call { span, .. } if inlined_call(expr).is_some() => {
                let (number, body, result) = self.inlined(expr)?;
                if let Some(ValueType::Record(_)) = result {
                    return None;
                }
                let body = self.body(body)?;
                Emitter::<M>::inlined_body(number, *body, *span)
            }
            other => self.value(other)?,
        };
        out.push(statement);
        Some(())
    }

    /// `expr`, which is no record, with parts in place of fields.
    fn value(&mut self, expr: &Expr) -> Option<Expr> {
        Some(match expr {
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } | Expr::Unit { .. } => {
                expr.clone()
            }
            Expr::Identifier { .. } => {
                if self.record_of(expr).is_some() {
                    return None;
                }
                expr.clone()
            }
            Expr::FieldAccess {
                target,
                field,
                span,
            } => {
                let record = self.record_of(target)?;
                is_boxed_scalar(self.type_of(expr)?).then_some(())?;
                if let Some(prefix) = self.prefix(target) {
                    return Some(crate::en_ident(&part_of(&prefix, field), *span));
                }
                let part = self.fresh();
                let mut statements = Vec::new();
                let naming = Naming::Declare { mutable: false };
                self.emitter.record_parts(record, &part)?;
                self.record(&part, record, target, naming, &mut statements)?;
                statements.push(crate::en_ident(&part_of(&part, field), *span));
                crate::en_block(statements, *span)
            }
            Expr::Unary { op, expr, span } => Expr::Unary {
                op: *op,
                expr: Box::new(self.value(expr)?),
                span: *span,
            },
            Expr::Binary { lhs, op, rhs, span } => Expr::Binary {
                lhs: Box::new(self.value(lhs)?),
                op: *op,
                rhs: Box::new(self.value(rhs)?),
                span: *span,
            },
            Expr::If {
                condition,
                then_branch,
                else_branch: Some(else_branch),
                span,
            } => Expr::If {
                condition: Box::new(self.value(condition)?),
                then_branch: Box::new(self.value(then_branch)?),
                else_branch: Some(Box::new(self.value(else_branch)?)),
                span: *span,
            },
            Expr::Block { expressions, span } => {
                let (last, before) = expressions.split_last()?;
                let mut statements = Vec::with_capacity(expressions.len());
                for expression in before {
                    self.statement(expression, &mut statements)?;
                }
                statements.push(self.value(last)?);
                crate::en_block(statements, *span)
            }
            Expr::Call { span, .. } if inlined_call(expr).is_some() => {
                let (number, body, _) = self.inlined(expr)?;
                let body = self.value(body)?;
                if !self.can_fail(&body) {
                    return Some(body);
                }
                Emitter::<M>::inlined_body(number, body, *span)
            }
            Expr::Call {
                type_args: _,
                callee,
                arguments,
                span,
            } => Expr::Call {
                type_args: Default::default(),
                callee: callee.clone(),
                arguments: arguments
                    .iter()
                    .map(|argument| self.value(argument))
                    .collect::<Option<_>>()?,
                span: *span,
            },
            _ => return None,
        })
    }
}
