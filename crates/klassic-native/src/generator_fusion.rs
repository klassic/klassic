//! Folds over lists, with the `map`s and `filter`s in front of them.
//!
//! ```text
//! xs.map(f).filter(p).foldLeft(0, (a, x) => a + x)
//! =>
//! foreach(x in xs) { val y = f(x); if(p(y)) sum = sum + y }
//! ```
//!
//! No list is made between the steps, and the loop has its variables in
//! registers. That is only done if the loop only computes
//! (`generator_loops.rs`): then nothing tells in which order the functions
//! were called, except which of several run-time errors comes first. So an
//! error in the loop is not reported. It leads to the fold compiled the
//! ordinary way, which begins again and finds the right one. For that the
//! functions must not change anything either.

use std::rc::Rc;

use klassic_span::collections::{HashMap, HashSet};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::generator_loops::counted_range;
use super::{Emitter, ValueType, elem_value_type, is_boxed_scalar};
use crate::expr_walk::{children, free_names, make_names_unique};
use crate::machine::{BranchKind, Cond, Label, Machine, Reg};

/// Where a loop goes instead of reporting an error.
#[derive(Clone, Copy)]
pub(super) struct Retreat {
    label: Label,
    /// The slot of the only variable that the loop may change: it starts
    /// again.
    pub(super) result: u32,
}

/// Definitions that one call may be replaced by, one after the other.
const DEEPEST: usize = 4;

/// The fold `foldLeft(list)(initial)((acc, element) => body)`.
#[derive(Clone, Copy)]
pub(super) struct Fold<'a> {
    pub(super) list: &'a Expr,
    pub(super) initial: &'a Expr,
    pub(super) acc: &'a str,
    pub(super) element: &'a str,
    pub(super) body: &'a Expr,
    pub(super) span: Span,
}

enum Step {
    Map(Expr),
    Filter(Expr),
}

/// `f(arguments)` for a lambda `f`, whose parameters become `val`s, or the
/// arguments themselves where these are variables or literals. For a name it
/// is the call.
pub(super) fn applied(
    function: &Expr,
    arguments: Vec<Expr>,
    span: Span,
    taken: &mut HashSet<String>,
) -> Option<Expr> {
    let Expr::Lambda { params, body, .. } = function else {
        return Some(Expr::Call {
            type_args: Default::default(),
            callee: Box::new(function.clone()),
            arguments,
            span,
        });
    };
    if params.len() != arguments.len() {
        return None;
    }
    let mut names = HashMap::default();
    let mut literals = HashMap::default();
    let mut statements = Vec::new();
    for (param, argument) in params.iter().zip(arguments) {
        if let Expr::Identifier { name, .. } = &argument {
            names.insert(param.clone(), name.clone());
            continue;
        }
        let unique = free_name(param, taken);
        names.insert(param.clone(), unique.clone());
        match argument {
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } => {
                literals.insert(unique, argument);
            }
            argument => statements.push(crate::en_vardecl(&unique, argument, span)),
        }
    }
    let mut body = body.as_ref().clone();
    make_names_unique(&mut body, &names, taken);
    replace(&mut body, &literals);
    if statements.is_empty() {
        return Some(body);
    }
    statements.push(body);
    Some(crate::en_block(statements, span))
}

fn free_name(name: &str, taken: &mut HashSet<String>) -> String {
    let mut unique = name.to_owned();
    let mut copy = 2;
    while !taken.insert(unique.clone()) {
        unique = klassic_syntax::another_name(name, copy);
        copy += 1;
    }
    unique
}

/// Put `values` in the place of the variables of these names.
fn replace(expr: &mut Expr, values: &HashMap<String, Expr>) {
    if let Expr::Identifier { name, .. } = expr
        && let Some(value) = values.get(name)
    {
        *expr = value.clone();
        return;
    }
    expr.for_each_child_mut(&mut |child| replace(child, values));
}

/// Apply the lambdas in `expr` that are called where they stand.
pub(super) fn apply_lambdas(expr: &mut Expr, taken: &mut HashSet<String>) -> Option<()> {
    let mut fine = Some(());
    expr.for_each_child_mut(&mut |child| {
        if apply_lambdas(child, taken).is_none() {
            fine = None;
        }
    });
    fine?;
    if let Expr::Call {
        type_args: _,
        callee,
        arguments,
        span,
    } = expr
        && matches!(callee.as_ref(), Expr::Lambda { .. })
    {
        *expr = applied(callee, std::mem::take(arguments), *span, taken)?;
    }
    Some(())
}

/// How often `name` is read, and whether by a lambda.
fn uses(expr: &Expr, name: &str, in_lambda: bool) -> (usize, bool) {
    if let Expr::Identifier { name: read, .. } = expr {
        return ((read == name) as usize, in_lambda && read == name);
    }
    let in_lambda = in_lambda || matches!(expr, Expr::Lambda { .. });
    children(expr)
        .map(|child| uses(child, name, in_lambda))
        .fold((0, false), |a, b| (a.0 + b.0, a.1 || b.1))
}

/// Put `new` in the place of `old`, which stands somewhere in `expr`.
fn put_for(expr: &mut Expr, old: &Expr, new: &Expr) -> bool {
    if expr == old {
        *expr = new.clone();
        return true;
    }
    let mut done = false;
    expr.for_each_child_mut(&mut |child| done = done || put_for(child, old, new));
    done
}

impl<M: Machine> Emitter<M> {
    /// Compile a fold as a loop that only computes. Answers None, having done
    /// nothing, if it is not one.
    pub(super) fn fold_in_loop(&mut self, fold: Fold) -> Result<Option<ValueType>, Diagnostic> {
        self.fold_with_retreat(fold, None)
    }

    /// The same for a call like `xs.map(f).sum()`, of a function that is
    /// nothing but a fold of the list it is given, if that list is made in
    /// steps: the function alone does as well for any other.
    pub(super) fn call_in_loop(&mut self, call: &Expr) -> Result<Option<ValueType>, Diagnostic> {
        if std::mem::take(&mut self.keeps_call) || self.computing.is_some() {
            return Ok(None);
        }
        let Some((list, initial, function)) = self.fold_behind(call) else {
            return Ok(None);
        };
        let Expr::Lambda { params, body, .. } = &function else {
            return Ok(None);
        };
        let [acc, element] = params.as_slice() else {
            return Ok(None);
        };
        let fold = Fold {
            list: &list,
            initial: &initial,
            acc,
            element,
            body,
            span: call.span(),
        };
        self.fold_with_retreat(fold, Some(call))
    }

    /// The list, the initial value and the function of the fold that `call`
    /// is once the functions it calls are replaced by their bodies.
    fn fold_behind(&mut self, call: &Expr) -> Option<(Expr, Expr, Expr)> {
        // Most calls are of something else, which is seen before anything is
        // copied.
        if let Expr::Call { callee, .. } = call
            && let Expr::Identifier { name, .. } = callee.as_ref()
            && !self.may_fold(name)
        {
            return None;
        }
        let mut method = None;
        if let Expr::Call {
            callee, arguments, ..
        } = call
            && let Expr::FieldAccess { target, field, .. } = callee.as_ref()
        {
            let found = self.method_here(target, field, arguments.len() + 1)?;
            if !self.may_fold(&found) {
                return None;
            }
            method = Some(found);
        }
        let mut taken = free_names(call);
        let mut expr = call.clone();
        for _ in 0..DEEPEST {
            let Expr::Call {
                type_args: _,
                callee,
                arguments,
                span,
            } = &expr
            else {
                return None;
            };
            expr = match callee.as_ref() {
                Expr::Identifier { name, .. } => self.unfolded(name, arguments, &mut taken)?,
                Expr::FieldAccess { target, field, .. } => {
                    let method = match method.take() {
                        Some(method) => method,
                        None => self.method_here(target, field, arguments.len() + 1)?,
                    };
                    let mut all = vec![target.as_ref().clone()];
                    all.extend(arguments.iter().cloned());
                    crate::en_call(&method, all, *span)
                }
                Expr::Call {
                    callee: inner,
                    arguments: initial,
                    ..
                } => {
                    let Expr::Call {
                        callee: name,
                        arguments: list,
                        ..
                    } = inner.as_ref()
                    else {
                        return None;
                    };
                    let is_fold = matches!(name.as_ref(), Expr::Identifier { name, .. } if name == "foldLeft");
                    let ([list], [initial], [function]) =
                        (list.as_slice(), initial.as_slice(), arguments.as_slice())
                    else {
                        return None;
                    };
                    let mut function = function.clone();
                    apply_lambdas(&mut function, &mut taken)?;
                    if !is_fold || self.last_step(list, &mut taken).is_none() {
                        return None;
                    }
                    return Some((list.clone(), initial.clone(), function));
                }
                _ => return None,
            };
        }
        None
    }

    /// `fold` in a loop. Behind an error in it, `call` is compiled if there is
    /// one, and otherwise the fold in steps.
    fn fold_with_retreat(
        &mut self,
        fold: Fold,
        call: Option<&Expr>,
    ) -> Result<Option<ValueType>, Diagnostic> {
        if self.computing.is_some() || self.guards > 0 || self.gc_gen.is_none() {
            return Ok(None);
        }
        let Some(plan) = self.plan_fold(fold) else {
            return Ok(None);
        };
        let span = fold.span;
        let mark = self.open_temp_roots();
        self.push_binding_scopes();
        let mut list = call.unwrap_or(fold.list).clone();
        if let Some(source) = &plan.source {
            let ty = self.present_expression(source)?;
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
            self.bind_slot(&plan.source_name, ty, slot);
            put_for(
                &mut list,
                source,
                &crate::en_ident(&plan.source_name, source.span()),
            );
        }
        let slots = self.reserve_locals(24);
        let (initial, result, stack) = (slots, slots + 8, slots + 16);
        self.expression(fold.initial)?;
        self.store_slot(Reg::X0, initial);
        self.store_slot(Reg::X0, result);
        self.asm.add_reg_sp_imm(Reg::X0, 0);
        self.store_slot(Reg::X0, stack);
        self.bind_slot(&plan.result_name, plan.ty, result);

        let retreat = self.asm.new_label();
        self.retreat = Some(Retreat {
            label: retreat,
            result,
        });
        let done = self.computing_loop(&plan.body);
        self.retreat = None;
        let in_loop = done?.is_some();
        let end = self.asm.new_label();
        if in_loop {
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(retreat);
            // Operands may have been waiting.
            self.load_slot(Reg::X2, stack);
            self.asm.mov_sp_reg(Reg::X2);
        }
        let initial_name = format!("{} from", plan.result_name);
        self.bind_slot(&initial_name, plan.ty, initial);
        let ty = if call.is_some() {
            self.keeps_call = true;
            self.expression(&list)?
        } else {
            self.emit_list_fold_in_steps(Fold {
                list: &list,
                initial: &crate::en_ident(&initial_name, fold.initial.span()),
                ..fold
            })?
        };
        if ty != plan.ty {
            return Err(super::unsupported(span, "a fold whose type changes"));
        }
        self.store_slot(Reg::X0, result);
        self.asm.bind(end);
        self.load_slot(Reg::X0, result);
        self.pop_binding_scopes();
        self.close_temp_roots(mark);
        Ok(Some(ty))
    }

    /// Go where an error leads instead of its report, if there is such a place.
    pub(super) fn emit_retreat(&mut self) -> bool {
        let Some(retreat) = self.retreat else {
            return false;
        };
        self.asm.branch(retreat.label, BranchKind::Unconditional);
        true
    }

    /// The same unless `cond` holds.
    pub(super) fn emit_retreat_unless(&mut self, cond: Cond) -> bool {
        let Some(retreat) = self.retreat else {
            return false;
        };
        let stay = self.asm.new_label();
        self.asm.branch(stay, BranchKind::Conditional(cond));
        self.asm.branch(retreat.label, BranchKind::Unconditional);
        self.asm.bind(stay);
        true
    }

    fn plan_fold(&mut self, fold: Fold) -> Option<Plan> {
        let span = fold.span;
        let mut taken = free_names(fold.list);
        taken.extend(free_names(fold.body));
        taken.extend(free_names(fold.initial));
        let mut steps = Vec::new();
        let mut source = fold.list.clone();
        while let Some((step, list)) = self.last_step(&source, &mut taken) {
            steps.push(step);
            source = list;
        }
        steps.reverse();
        let is_simple = matches!(
            fold.initial,
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } | Expr::Identifier { .. }
        );
        let is_range = counted_range(&source).is_some();
        // Its value comes after the list, and what the steps do before that.
        if !is_simple && (is_range || !steps.is_empty()) {
            return None;
        }
        let ty = self.static_type_under(fold.initial, &mut Vec::new(), 0)?;
        is_boxed_scalar(ty).then_some(())?;
        let element = if is_range {
            ValueType::Int
        } else {
            match self.static_type_under(&source, &mut Vec::new(), 0)? {
                ValueType::List(element) => elem_value_type(element),
                _ => return None,
            }
        };
        is_boxed_scalar(element).then_some(())?;

        let source_name = free_name("__list", &mut taken);
        let result_name = free_name("__folded", &mut taken);
        let binding = free_name("__element", &mut taken);
        let mut types = vec![(result_name.clone(), ty), (binding.clone(), element)];
        let mut current = binding.clone();
        // The statements of the loop, and those inside the conditions.
        let mut nested: Vec<(Vec<Expr>, Expr)> = Vec::new();
        let mut statements = Vec::new();
        for step in steps {
            let argument = vec![crate::en_ident(&current, span)];
            match step {
                Step::Map(function) => {
                    let value = applied(&function, argument, function.span(), &mut taken)?;
                    let made = self.static_type_under(&value, &mut types, 0)?;
                    is_boxed_scalar(made).then_some(())?;
                    current = free_name("__element", &mut taken);
                    types.push((current.clone(), made));
                    statements.push(crate::en_vardecl(&current, value, function.span()));
                }
                Step::Filter(function) => {
                    let condition = applied(&function, argument, function.span(), &mut taken)?;
                    let made = self.static_type_under(&condition, &mut types, 0)?;
                    (made == ValueType::Bool).then_some(())?;
                    nested.push((std::mem::take(&mut statements), condition));
                }
            }
        }
        let function = Expr::Lambda {
            params: vec![fold.acc.to_owned(), fold.element.to_owned()].into(),
            param_annotations: vec![None, None].into(),
            body: Box::new(fold.body.clone()),
            span,
        };
        let arguments = [&result_name, &current].map(|name| crate::en_ident(name, span));
        let value = applied(&function, arguments.into(), fold.body.span(), &mut taken)?;
        (self.static_type_under(&value, &mut types, 0)? == ty).then_some(())?;
        statements.push(Expr::Assign {
            name: result_name.clone(),
            value: Box::new(value),
            span: fold.body.span(),
        });
        for (mut before, condition) in nested.into_iter().rev() {
            before.push(Expr::If {
                span: condition.span(),
                condition: Box::new(condition),
                then_branch: Box::new(crate::en_block(statements, span)),
                else_branch: None,
            });
            statements = before;
        }
        let iterable = if is_range {
            source.clone()
        } else {
            crate::en_ident(&source_name, span)
        };
        Some(Plan {
            source: (!is_range).then_some(source),
            source_name,
            result_name,
            ty,
            body: Expr::Foreach {
                binding,
                iterable: Box::new(iterable),
                body: Box::new(crate::en_block(statements, span)),
                span,
            },
        })
    }

    /// The `map` or `filter` that makes the list `expr`, and the list it is
    /// made from.
    fn last_step(&mut self, expr: &Expr, taken: &mut HashSet<String>) -> Option<(Step, Expr)> {
        let mut expr = expr.clone();
        for _ in 0..DEEPEST {
            let Expr::Call {
                type_args: _,
                callee,
                arguments,
                span,
            } = &expr
            else {
                return None;
            };
            expr = match callee.as_ref() {
                Expr::Call {
                    callee: inner,
                    arguments: lists,
                    ..
                } => {
                    let (Expr::Identifier { name, .. }, [list], [function]) =
                        (inner.as_ref(), lists.as_slice(), arguments.as_slice())
                    else {
                        return None;
                    };
                    let step: fn(Expr) -> Step = match name.as_str() {
                        "__mapped" => Step::Map,
                        "__filtered" => Step::Filter,
                        _ => return None,
                    };
                    let mut function = function.clone();
                    apply_lambdas(&mut function, taken)?;
                    return Some((step(function), list.clone()));
                }
                Expr::FieldAccess { target, field, .. }
                    if matches!(field.as_str(), "map" | "filter") =>
                {
                    let ValueType::List(_) = self.static_type_under(target, &mut Vec::new(), 0)?
                    else {
                        return None;
                    };
                    let mut all = vec![target.as_ref().clone()];
                    all.extend(arguments.iter().cloned());
                    let method = format!("__ext_List_{field}");
                    if self.function_exists(&method, all.len()) {
                        crate::en_call(&method, all, *span)
                    } else {
                        crate::en_call(field, all, *span)
                    }
                }
                Expr::Identifier { name, .. } => {
                    if name == "map" && !self.function_exists(name, arguments.len()) {
                        let [list, function] = arguments.as_slice() else {
                            return None;
                        };
                        let function = self.function_here(function)?;
                        return Some((Step::Map(function), list.clone()));
                    }
                    self.unfolded(name, arguments, taken)?
                }
                _ => return None,
            };
        }
        None
    }

    /// The function that a call of the method `field` of `target` is one of,
    /// with `arity` arguments.
    fn method_here(&mut self, target: &Expr, field: &str, arity: usize) -> Option<String> {
        let ty = self.static_type_under(target, &mut Vec::new(), 0)?;
        let method = format!("__ext_{}_{field}", self.extension_type_key(ty)?);
        self.function_exists(&method, arity).then_some(method)
    }

    /// Whether a call of the function `name` can turn out to be a fold when the
    /// bodies of the functions it calls are put there.
    fn may_fold(&self, name: &str) -> bool {
        let mut name = name.to_owned();
        for _ in 0..DEEPEST {
            let Some((params, body)) = self.only_definition(&name) else {
                return false;
            };
            // What stands for a parameter is known at the call only.
            let is_param = |callee: &Expr| matches!(callee, Expr::Identifier { name, .. } if params.contains(name));
            let Expr::Call { callee, .. } = &*body else {
                return false;
            };
            let next = match callee.as_ref() {
                callee if is_param(callee) => return true,
                Expr::Identifier { name, .. } => name.clone(),
                Expr::FieldAccess { .. } => return true,
                Expr::Call { callee: inner, .. } => {
                    return is_param(inner)
                        || matches!(inner.as_ref(), Expr::Call { callee: name, .. }
                            if is_param(name)
                                || matches!(name.as_ref(), Expr::Identifier { name, .. } if name == "foldLeft"));
                }
                _ => return false,
            };
            name = next;
        }
        false
    }

    /// The body of the function `name` with `arguments` for its parameters, if
    /// it is a call that evaluates each of them once.
    fn unfolded(
        &mut self,
        name: &str,
        arguments: &[Expr],
        taken: &mut HashSet<String>,
    ) -> Option<Expr> {
        let is_hidden = self.lookup(name).is_some()
            || self.lookup_lambda(name).is_some()
            || self.lookup_alias(name).is_some();
        if is_hidden {
            return None;
        }
        let (params, body) = self.only_definition(name)?;
        if params.len() != arguments.len() || !matches!(*body, Expr::Call { .. }) {
            return None;
        }
        let mut values = HashMap::default();
        for (param, argument) in params.iter().zip(arguments) {
            let argument = match self.function_here(argument) {
                Some(function) => function,
                None => {
                    if uses(&body, param, false) != (1, false) {
                        return None;
                    }
                    argument.clone()
                }
            };
            values.insert(param.clone(), argument);
        }
        // What the body binds must not stand for something in the arguments.
        taken.extend(params);
        let mut body = Rc::unwrap_or_clone(body);
        make_names_unique(&mut body, &HashMap::default(), taken);
        replace(&mut body, &values);
        Some(body)
    }

    /// The parameters and the body of the function `name`, if there is just one.
    fn only_definition(&self, name: &str) -> Option<(Vec<String>, Rc<Expr>)> {
        let mut generic = self.generic_functions.with(name);
        let mut concrete = self.functions.with(name);
        match (generic.next(), concrete.next()) {
            (Some(function), None) if generic.next().is_none() => {
                Some((function.params.clone(), function.body.clone()))
            }
            (None, Some((_, function))) if concrete.next().is_none() => {
                let is_plain = function.lambda_params.is_empty()
                    && function.dict_params.is_empty()
                    && function.capture_params.is_empty();
                let params = function.params.iter().map(|(name, _)| name.clone());
                is_plain.then(|| (params.collect(), function.body.clone()))
            }
            _ => None,
        }
    }

    /// The function that `expr` stands for, if it means the same here as where
    /// it was written: a lambda, or the name of a definition.
    pub(super) fn function_here(&self, expr: &Expr) -> Option<Expr> {
        match expr {
            Expr::Lambda { .. } => Some(expr.clone()),
            Expr::Identifier { name, span } => {
                if let Some(index) = self.lookup_lambda(name) {
                    return self.lambda_here(index, *span);
                }
                let is_function = self.lookup(name).is_none()
                    && self.lookup_alias(name).is_none()
                    && (self.functions.has(name) || self.generic_functions.has(name));
                is_function.then(|| expr.clone())
            }
            _ => None,
        }
    }

    /// The lambda `index`, if all it captured goes by the same names here.
    fn lambda_here(&self, index: usize, span: Span) -> Option<Expr> {
        let (params, body) = &self.lambdas[index];
        let captured = &self.lambda_envs[index];
        if captured.frame != self.frame_id {
            return None;
        }
        let last = |name: &str| {
            let mut values = captured.values.iter().rev();
            values.find(|(known, _, _)| known == name)
        };
        for name in free_names(body) {
            if params.contains(&name) {
                continue;
            }
            let here = self.lookup(&name);
            let there = last(&name).map(|(_, slot, _)| *slot);
            let is_same = here.map(|(slot, _)| slot) == there
                && self.lookup_lambda(&name).is_none()
                && self.lookup_dict(&name).is_none()
                && self.lookup_alias(&name).is_none()
                && !captured.lambdas.iter().any(|(known, _)| *known == name)
                && !captured.dicts.iter().any(|(known, _)| *known == name);
            if !is_same {
                return None;
            }
        }
        Some(Expr::Lambda {
            params: params.clone().into(),
            param_annotations: vec![None; params.len()].into(),
            body: Box::new(body.as_ref().clone()),
            span,
        })
    }
}

/// A fold as a loop.
struct Plan {
    /// The list to walk over, if it is one and not a range.
    source: Option<Expr>,
    source_name: String,
    result_name: String,
    ty: ValueType,
    body: Expr,
}
