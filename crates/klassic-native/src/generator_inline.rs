//! Calls written out in the loops that only compute.
//!
//! `generator_loops.rs` keeps the variables of a loop in registers as long as
//! nothing in it calls anything. A call of a small function therefore becomes
//! a block with the function's body, if the function can be known here and does
//! not call itself:
//!
//! ```text
//! f(a, x + 1)  =>  { val y = x + 1; `__inlined 0`(body of f, a, y) }
//! ```
//!
//! The call around the body tells `survey_*` what the function declares about
//! its parameters and its result, and a run-time error in there which call it
//! belongs to, as if there were a frame.

use std::rc::Rc;

use klassic_span::collections::{HashMap, HashSet};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::generator_calls::global_key;
use super::generator_closures::is_dispatcher;
use super::generator_escape::ValueInParts;
use super::generator_fusion::{applied, apply_lambdas};
use super::{Emitter, ValueType, is_closure_function, unsupported};
use crate::expr_walk::{children, free_names, make_names_unique};
use crate::machine::Machine;

/// Expressions a function may consist of that is written out where it runs
/// often, or anywhere else, and those written out in one function.
const SMALL: usize = 40;
const TINY: usize = 6;
pub(super) const IN_FUNCTION: usize = 200;

/// Begins the name of the call around a body.
const INLINED: &str = "__inlined ";

/// Expressions a function may consist of.
pub(super) const LARGEST: usize = 120;
/// Expressions that may be written out in one loop.
const IN_ALL: usize = 1500;

/// What is declared about a function whose body was written out.
pub(super) struct Declared {
    parameters: Vec<Option<ValueType>>,
    result: Option<ValueType>,
}

struct Inliner {
    /// Names that stand for something in the loop.
    taken: HashSet<String>,
    /// Those that do not come from the loop itself.
    free: HashSet<String>,
    /// Functions whose bodies are being written out.
    around: Vec<String>,
    room: usize,
    found: bool,
}

struct Callee {
    params: Vec<String>,
    declared: Declared,
    body: Rc<Expr>,
}

pub(super) fn size(expr: &Expr) -> usize {
    1 + children(expr).map(size).sum::<usize>()
}

/// Whether `expr` loops. Its loop is better off with the registers to itself,
/// and next to it the call costs little.
fn has_loop(expr: &Expr) -> bool {
    matches!(expr, Expr::While { .. } | Expr::Foreach { .. }) || children(expr).any(has_loop)
}

fn assigned(expr: &Expr, names: &mut HashSet<String>) {
    if let Expr::Assign { name, .. } = expr {
        names.insert(name.clone());
    }
    for child in children(expr) {
        assigned(child, names);
    }
}

fn replace(expr: &mut Expr, values: &HashMap<String, Expr>) {
    if let Expr::Identifier { name, .. } = expr
        && let Some(value) = values.get(name)
    {
        *expr = value.clone();
        return;
    }
    expr.for_each_child_mut(&mut |child| replace(child, values));
}

/// The number, the body and the arguments of a call that was written out.
pub(super) fn inlined_call(expr: &Expr) -> Option<(usize, &Expr, &[Expr])> {
    let Expr::Call {
        callee, arguments, ..
    } = expr
    else {
        return None;
    };
    let Expr::Identifier { name, .. } = callee.as_ref() else {
        return None;
    };
    let number = name.strip_prefix(INLINED)?.parse().ok()?;
    let (body, arguments) = arguments.split_first()?;
    Some((number, body, arguments))
}

/// Whether `expr` can stand in another function as it is: no loop, nothing it
/// assigns, no function of its own and no way out of the middle.
pub(super) fn is_plain(expr: &Expr) -> bool {
    !matches!(
        expr,
        Expr::While { .. }
            | Expr::Foreach { .. }
            | Expr::Assign { .. }
            | Expr::VarDecl { mutable: true, .. }
            | Expr::DefDecl { .. }
            | Expr::Lambda { .. }
            | Expr::Exit { .. }
            | Expr::ExitTarget { .. }
            | Expr::Cleanup { .. }
    ) && children(expr).all(is_plain)
}

impl<M: Machine> Emitter<M> {
    /// The parameters and the body of the function that `name` means here, if
    /// `call_written_out` would write it out.
    pub(super) fn small_function(
        &mut self,
        name: &str,
        arguments: usize,
        span: Span,
    ) -> Option<(Vec<String>, Rc<Expr>)> {
        if self.written_out.iter().any(|known| known == name)
            || self.lookup(name).is_some()
            || self.lookup_lambda(name).is_some()
            || self.lookup_alias(name).is_some()
        {
            return None;
        }
        let callee = self.callee(name, arguments, span)?;
        let size = size(&callee.body);
        let is_small = size <= SMALL.min(self.room_to_write_out)
            && is_plain(&callee.body)
            && self.is_worth_writing_out(name, &callee.body);
        (is_small && callee.declared.result.is_some()).then_some((callee.params, callee.body))
    }

    /// Emit the body of a small function in place of its call, if it can stand
    /// there. A function that calls itself is written out in itself once, which
    /// halves the calls of a recursion.
    pub(super) fn call_written_out(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
        into: Option<&Rc<ValueInParts>>,
    ) -> Result<Option<ValueType>, Diagnostic> {
        if !self.writes_out
            || self.gc_gen.is_none()
            || self.profile.is_some()
            || self.guards > 0
            || self.computing.is_some()
            || self.written_out.iter().any(|known| known == name)
            || arguments.iter().any(|argument| !is_plain(argument))
        {
            return Ok(None);
        }
        let mut taken = HashSet::default();
        for argument in arguments {
            taken.extend(free_names(argument));
        }
        let mut inliner = Inliner {
            free: taken.clone(),
            taken,
            around: Vec::new(),
            room: 0,
            found: false,
        };
        if !self.is_function_here(name, &inliner) {
            return Ok(None);
        }
        let Some(callee) = self.callee(name, arguments.len(), span) else {
            return Ok(None);
        };
        let Callee {
            params,
            declared,
            body,
        } = callee;
        let Some(result) = declared.result else {
            return Ok(None);
        };
        let size = size(&body);
        let saves_an_object = into.is_some()
            || arguments
                .iter()
                .any(|argument| self.variable_in_parts(argument).is_some());
        let most = if saves_an_object || self.runs_often() {
            SMALL
        } else {
            TINY
        };
        if size > most.min(self.room_to_write_out)
            || !is_plain(&body)
            || !self.is_worth_writing_out(name, &body)
        {
            return Ok(None);
        }
        for (argument, declared) in arguments.iter().zip(&declared.parameters) {
            if declared.is_none()
                || self.static_type_under(argument, &mut Vec::new(), 0) != *declared
            {
                return Ok(None);
            }
        }
        let mut names = HashMap::default();
        for free in free_names(&body) {
            if params.contains(&free) {
                continue;
            }
            if self.global_uses.is_global(&free) {
                if self.lookup_global(&free).is_none() {
                    return Ok(None);
                }
                names.insert(free.clone(), global_key(&free));
            } else if self.lookup(&free).is_some()
                || self.lookup_lambda(&free).is_some()
                || self.lookup_alias(&free).is_some()
            {
                return Ok(None);
            }
            // What the body calls keeps its name.
            inliner.taken.insert(free);
        }
        let mut block = Vec::new();
        for (param, argument) in params.iter().zip(arguments) {
            // A variable that nothing assigns can stand in the body itself.
            if let Expr::Identifier { name, .. } = argument
                && !self.is_ever_assigned(name)
                && self.lookup(name).is_some()
            {
                names.insert(param.clone(), name.clone());
                continue;
            }
            // The arguments behind this one must not read it for theirs.
            let mut copy = self.inlined.len();
            let mut unique = klassic_syntax::another_name(param, copy);
            while !inliner.taken.insert(unique.clone()) {
                copy += 1;
                unique = klassic_syntax::another_name(param, copy);
            }
            block.push(crate::en_vardecl(&unique, argument.clone(), span));
            names.insert(param.clone(), unique);
        }
        let mut body = Rc::unwrap_or_clone(body);
        make_names_unique(&mut body, &names, &mut inliner.taken);
        self.room_to_write_out -= size;
        self.inlined.push(declared);
        block.push(Self::inlined_body(self.inlined.len() - 1, body, span));
        let body = crate::en_block(block, span);
        self.written_out.push(name.to_owned());
        let actual = self.expression_into(&body, into);
        self.written_out.pop();
        let actual = self.unbox_nullable_for(actual?, result);
        if !self.fits(actual, result) {
            return Err(unsupported(
                span,
                "a function body of a different type than its return annotation",
            ));
        }
        Ok(Some(result))
    }

    /// The loop `expr` with the bodies of small functions in place of their
    /// calls, if it has such calls.
    pub(super) fn with_calls_inlined(&mut self, expr: &Expr) -> Option<Expr> {
        let free = free_names(expr);
        let mut inliner = Inliner {
            taken: free.clone(),
            free,
            around: Vec::new(),
            room: IN_ALL,
            found: false,
        };
        let known = |name: &String| {
            self.functions.has(name)
                || self.generic_functions.has(name)
                || self.lookup_lambda(name).is_some()
        };
        if !inliner.free.iter().any(known) {
            return None;
        }
        let mut copy = expr.clone();
        make_names_unique(&mut copy, &HashMap::default(), &mut inliner.taken);
        self.inline_calls(&mut copy, &mut inliner);
        inliner.found.then_some(copy)
    }

    fn inline_calls(&mut self, expr: &mut Expr, inliner: &mut Inliner) {
        expr.for_each_child_mut(&mut |child| self.inline_calls(child, inliner));
        if let Some(body) = self.inline_call(expr, inliner) {
            *expr = body;
            inliner.found = true;
        }
    }

    fn inline_call(&mut self, call: &Expr, inliner: &mut Inliner) -> Option<Expr> {
        let Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } = call
        else {
            return None;
        };
        let Expr::Identifier { name, .. } = callee.as_ref() else {
            return None;
        };
        if inliner.around.contains(name) {
            return None;
        }
        if self.lookup_lambda(name).is_some() {
            return self.inline_lambda(callee, arguments, *span, inliner);
        }
        if !self.is_function_here(name, inliner) {
            return None;
        }
        let Callee {
            mut params,
            mut declared,
            body,
        } = self.callee(name, arguments.len(), *span)?;
        // A lambda among the arguments stands in the body where it is called.
        let mut arguments = arguments.clone();
        let mut functions = Vec::new();
        for at in (0..arguments.len()).rev() {
            if matches!(arguments[at], Expr::Lambda { .. }) {
                functions.push((params.remove(at), arguments.remove(at)));
                declared.parameters.remove(at);
            }
        }
        let size = size(&body);
        if size > LARGEST || size > inliner.room || has_loop(&body) {
            return None;
        }
        let mut names = HashMap::default();
        let mut assigns = HashSet::default();
        assigned(&body, &mut assigns);
        for name in free_names(&body) {
            if params.contains(&name) || functions.iter().any(|(known, _)| *known == name) {
                continue;
            }
            if self.global_uses.is_global(&name) {
                self.lookup_global(&name)?;
                if assigns.contains(&name) {
                    return None;
                }
                let key = global_key(&name);
                names.insert(name, key);
            } else if !self.is_function_here(&name, inliner) {
                return None;
            }
        }
        inliner.room -= size;
        let mut body = Rc::unwrap_or_clone(body);

        // An argument that is a variable or a literal can stand in the body
        // itself, unless another one changes the variable first.
        let mut changed = HashSet::default();
        for argument in &arguments {
            assigned(argument, &mut changed);
        }
        let mut literals = HashMap::default();
        let mut block = Vec::new();
        let mut values = Vec::new();
        for (param, argument) in params.iter().zip(&arguments) {
            let mut unique = param.clone();
            let mut copy = 2;
            while !inliner.taken.insert(unique.clone()) {
                unique = format!("{param}__{copy}");
                copy += 1;
            }
            match argument {
                Expr::Identifier { name, .. } if !changed.contains(name) => {
                    names.insert(param.clone(), name.clone());
                    values.push(argument.clone());
                    continue;
                }
                Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } => {
                    literals.insert(unique.clone(), argument.clone());
                    values.push(argument.clone());
                }
                _ => {
                    block.push(crate::en_vardecl(&unique, argument.clone(), *span));
                    values.push(crate::en_ident(&unique, *span));
                }
            }
            names.insert(param.clone(), unique);
        }
        for (param, function) in functions {
            let unique = klassic_syntax::another_name(&param, inliner.taken.len());
            literals.insert(unique.clone(), function);
            names.insert(param, unique);
        }
        make_names_unique(&mut body, &names, &mut inliner.taken);
        if !literals.is_empty() {
            replace(&mut body, &literals);
            apply_lambdas(&mut body, &mut inliner.taken)?;
            // A lambda may be called in many places.
            if self::size(&body) > IN_ALL {
                return None;
            }
        }
        inliner.around.push(name.clone());
        self.inline_calls(&mut body, inliner);
        inliner.around.pop();

        let number = self.inlined.len();
        self.inlined.push(declared);
        let mut inlined = vec![body];
        inlined.extend(values);
        let inlined = crate::en_call(&format!("{INLINED}{number}"), inlined, *span);
        if block.is_empty() {
            return Some(inlined);
        }
        block.push(inlined);
        Some(crate::en_block(block, *span))
    }

    /// The same for a call of `callee`, a variable that is always one lambda.
    fn inline_lambda(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        span: Span,
        inliner: &mut Inliner,
    ) -> Option<Expr> {
        let is_outer = |name: &String| inliner.free.contains(name) || !inliner.taken.contains(name);
        let Expr::Identifier { name, .. } = callee else {
            return None;
        };
        let function = self.function_here(callee)?;
        let free = free_names(&function);
        if !is_outer(name) || !free.iter().all(is_outer) {
            return None;
        }
        let size = size(&function);
        if size > LARGEST || size > inliner.room || has_loop(&function) {
            return None;
        }
        inliner.room -= size;
        inliner.taken.extend(free.iter().cloned());
        inliner.free.extend(free);
        let mut body = applied(&function, arguments.to_vec(), span, &mut inliner.taken)?;
        inliner.around.push(name.clone());
        self.inline_calls(&mut body, inliner);
        inliner.around.pop();
        Some(body)
    }

    /// Whether `name` means the same here as at the top of the program, where
    /// it is no variable.
    fn is_function_here(&self, name: &str, inliner: &Inliner) -> bool {
        (!inliner.taken.contains(name) || inliner.free.contains(name))
            && self.lookup(name).is_none()
            && self.lookup_lambda(name).is_none()
            && self.lookup_alias(name).is_none()
    }

    /// Whether the call of a function with this body is one to write out: a
    /// recursion is only in itself. At the call that begins it, one call less
    /// makes no difference.
    pub(super) fn is_worth_writing_out(&self, name: &str, body: &Expr) -> bool {
        self.emitting == Some(body.span()) || !free_names(body).contains(name)
    }

    /// Whether the current place is in a loop or in a function that calls
    /// itself. Elsewhere, what a call costs is not worth much code.
    fn runs_often(&self) -> bool {
        self.loops > 0 || self.is_recursive
    }

    /// The only function a call of `name` can mean.
    fn callee(&mut self, name: &str, arguments: usize, span: Span) -> Option<Callee> {
        if is_closure_function(name) {
            return None;
        }
        let mut concrete = self.functions.with(name);
        let mut generic = self.generic_functions.with(name);
        match (concrete.next(), generic.next()) {
            (Some((_, info)), None) => {
                let is_plain = concrete.next().is_none()
                    && !is_dispatcher(&info.params)
                    && info.params.len() == arguments
                    && info.lambda_params.is_empty()
                    && info.dict_params.is_empty()
                    && info.capture_params.is_empty();
                is_plain.then(|| Callee {
                    params: info.params.iter().map(|(name, _)| name.clone()).collect(),
                    declared: Declared {
                        parameters: info.params.iter().map(|(_, ty)| Some(*ty)).collect(),
                        result: Some(info.ret),
                    },
                    body: info.body.clone(),
                })
            }
            (None, Some(function)) => {
                if generic.next().is_some() || function.params.len() != arguments {
                    return None;
                }
                let function = function.clone();
                let parameters = function
                    .param_annotations
                    .iter()
                    .map(|annotation| self.annotation_type(annotation.as_ref()?, span).ok())
                    .chain(std::iter::repeat(None))
                    .take(arguments)
                    .collect();
                Some(Callee {
                    params: function.params,
                    declared: Declared {
                        parameters,
                        result: function.declared_return,
                    },
                    body: function.body,
                })
            }
            _ => None,
        }
    }

    /// Whether the arguments of a call that was written out have the types the
    /// function declares, given those of the variables in the loop.
    pub(super) fn arguments_fit(
        &mut self,
        number: usize,
        arguments: &[Expr],
        types: &mut Vec<(String, ValueType)>,
    ) -> bool {
        (0..arguments.len()).all(|position| {
            let actual = self.static_type_under(&arguments[position], types, 0);
            match (actual, self.inlined[number].parameters[position]) {
                (Some(actual), Some(declared)) => {
                    actual == declared
                        || self.array_element(actual).is_some()
                            && self.stored_element(actual) == self.stored_element(declared)
                }
                (actual, None) => actual.is_some(),
                (None, _) => false,
            }
        })
    }

    pub(super) fn result_fits(
        &mut self,
        number: usize,
        body: &Expr,
        types: &mut Vec<(String, ValueType)>,
    ) -> bool {
        match self.inlined[number].result {
            Some(declared) => self.static_type_under(body, types, 0) == Some(declared),
            None => true,
        }
    }

    /// A number for a call that was written out whose types are known to fit,
    /// and what the function declares to answer.
    pub(super) fn inlined_as_checked(&mut self, number: usize) -> (usize, Option<ValueType>) {
        let result = self.inlined[number].result;
        self.inlined.push(Declared {
            parameters: Vec::new(),
            result: None,
        });
        (self.inlined.len() - 1, result)
    }

    /// `body` in place of the call at `span`, which is written down under
    /// `number`.
    pub(super) fn inlined_body(number: usize, body: Expr, span: Span) -> Expr {
        crate::en_call(&format!("{INLINED}{number}"), vec![body], span)
    }

    /// The body of a function in place of its call at `span`.
    pub(super) fn emit_inlined(
        &mut self,
        body: &Expr,
        span: Span,
        into: Option<&Rc<ValueInParts>>,
    ) -> Result<ValueType, Diagnostic> {
        self.inlined_at.push(span);
        let value = self.expression_into(body, into);
        self.inlined_at.pop();
        value
    }
}
