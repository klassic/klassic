//! Named and left-out arguments of extension methods.
//!
//! Which method a call means depends on the type of its receiver, so the
//! arguments are put in the order of the parameters by what the type checker
//! finds. Afterwards no call names its arguments or leaves any out. Calls of
//! functions by name need no types; the native compiler has dealt with those.
//! Operators that stand for methods (`operators.rs`) become calls here as well.

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::arguments::{Signature, Source, declare, is_constant};
use klassic_syntax::{Expr, UnaryOp, default_name};

use super::numeric::key;
use super::{
    GenericVar, Type, TypeChecker, concrete_annotation, dispatch_key_for_type, free_vars, isolated,
    operators,
};

#[derive(Default)]
pub(super) struct MethodCalls {
    /// (receiver type constructor, method) -> the signature per receiver
    /// annotation, in the order of declaration.
    signatures: HashMap<(String, String), Vec<(String, Signature)>>,
    /// The method the last field access stands for.
    selected: Option<Signature>,
    /// The calls to change, by the address of the call.
    arranged: HashMap<usize, (Signature, Vec<Source>)>,
    /// The argument that a call of a method of strings leaves out.
    completed: HashMap<usize, Expr>,
    /// The operators that stand for a method, by the address of the expression.
    pub(super) operators: HashMap<usize, operators::Dispatch>,
    /// The functions and methods with nothing to arrange in them, by address.
    /// Empty for a look at everything.
    plain: HashSet<usize>,
    /// Whether the body of one was passed over.
    skimmed: bool,
    /// Whether a method has a type that is still open and not generalized. Any
    /// call of it can decide something then.
    pub(super) tangled: bool,
}

/// Put the arguments of method calls in the order of the parameters, with
/// calls of the functions for default values where one is left out.
///
/// With `skims`, functions that have nothing to arrange and whose signature
/// says all about them are not checked here. The answer is whether there was
/// one. What is arranged is the same, but the check that follows can then find
/// a mistake that this one would have reported in other words or in another
/// order: the caller has to begin again without `skims` if it finds any.
pub fn arrange_method_calls(mut expr: Expr, skims: bool) -> Result<(Expr, bool), Diagnostic> {
    let (skimmed, checked) = arrange_calls(&mut expr, skims);
    // The preliminary pass can encounter an impossible unification
    // before the regular checker diagnoses the misspelled type itself.
    if checked.is_err() {
        super::numeric::reject_unknown_types(&expr, std::iter::empty())?;
    }
    checked.map(|()| (expr, skimmed))
}

/// The same, but a program with a mistake has the calls in front of it
/// arranged.
pub fn arrange_calls_up_to_error(expr: &mut Expr) -> Result<(), Diagnostic> {
    arrange_calls(expr, false).1
}

fn arrange_calls(expr: &mut Expr, skims: bool) -> (bool, Result<(), Diagnostic>) {
    let mut calls = MethodCalls::default();
    calls.collect_signatures(expr);
    let with_defaults: HashSet<String> = calls
        .signatures
        .iter()
        .filter(|(_, declared)| declared.iter().any(|(_, known)| known.with_default > 0))
        .map(|((_, method), _)| klassic_syntax::written_name(method).to_owned())
        .collect();
    let operators: HashSet<&str> = operators::METHODS
        .iter()
        .copied()
        .filter(|name| {
            calls
                .signatures
                .keys()
                .any(|(_, method)| klassic_syntax::written_name(method) == *name)
        })
        .collect();
    let mut operators = operators;
    if let Expr::Block { expressions, .. } = &*expr {
        operators::active_classes(expressions, &mut operators);
    }
    let mut plain = HashSet::default();
    if !any_to_arrange(expr, &with_defaults, &operators, &mut plain) {
        return (false, Ok(()));
    }
    if skims {
        calls.plain = plain;
    }
    let scope = isolated::UserTypesGuard::enter();
    let mut checker = TypeChecker {
        method_calls: Some(calls),
        ..TypeChecker::default()
    };
    checker.push_scope();
    checker.install_builtins();
    let checked = checker.infer_program(expr);
    let calls = checker.method_calls.take().unwrap_or_default();
    if calls.skimmed && checked.is_err() {
        drop(scope);
        return arrange_calls(expr, false);
    }
    operators::replace(expr, &calls.operators);
    checker.private_methods.rename(expr, &checker);
    if let Expr::Block { expressions, .. } = expr {
        for item in expressions {
            let base = item.span().start;
            arrange(item, &calls, base);
        }
    } else {
        let base = expr.span().start;
        arrange(expr, &calls, base);
    }
    (calls.skimmed, checked.map(|_| ()))
}

/// The last argument of a built-in method of strings that can be left out:
/// `text.substring(1)` goes to the end, `text.padEnd(8)` fills up with spaces.
fn rest_of(method: &str, span: Span) -> Option<Expr> {
    match method {
        "substring" => Some(super::numeric::int(i64::from(i32::MAX), span)),
        "padStart" | "padEnd" => Some(Expr::String {
            value: " ".to_string(),
            span,
        }),
        _ => None,
    }
}

/// Whether there is something to arrange in `expr`. The functions without
/// anything are added to `plain`.
fn any_to_arrange(
    expr: &mut Expr,
    with_defaults: &HashSet<String>,
    operators: &HashSet<&str>,
    plain: &mut HashSet<usize>,
) -> bool {
    let found = match expr {
        Expr::NamedArgument { .. } | Expr::Foreach { .. } => true,
        Expr::Call {
            callee, arguments, ..
        } => {
            matches!(callee.as_ref(), Expr::Identifier{name,..} if operators.contains("Index") && matches!(name.as_str(),"Array#get"|"Array#set"))
                || matches!(callee.as_ref(), Expr::FieldAccess { field, span, .. }
                if with_defaults.contains(field) || operators.contains("dot")
                    || arguments.len() == 1 && rest_of(field, *span).is_some())
        }
        Expr::Binary { op, .. } => {
            operators::method_of(*op).is_some_and(|method| operators.contains(method))
                || operators::binary(*op).is_some_and(|(class, _)| operators.contains(class))
        }
        Expr::Unary {
            op: UnaryOp::Minus, ..
        } => operators.contains(operators::NEGATE) || operators.contains("Neg"),
        _ => false,
    };
    let mut found = found;
    expr.for_each_child_mut(&mut |child| {
        found |= any_to_arrange(child, with_defaults, operators, plain);
    });
    if !found && matches!(expr, Expr::DefDecl { .. }) {
        plain.insert(key(expr));
    }
    found
}

fn arrange(expr: &mut Expr, calls: &MethodCalls, base: usize) {
    let address = key(expr);
    expr.for_each_child_mut(&mut |child| arrange(child, calls, base));
    if let (Expr::Call { arguments, .. }, Some(last)) = (&mut *expr, calls.completed.get(&address))
    {
        arguments.push(last.clone());
        return;
    }
    let Some((signature, sources)) = calls.arranged.get(&address) else {
        return;
    };
    let Expr::Call {
        type_args: _,
        callee,
        arguments,
        span,
    } = expr
    else {
        return;
    };
    let span = *span;
    let Expr::FieldAccess {
        target,
        field,
        span: access,
    } = callee.as_mut()
    else {
        return;
    };
    let local_end = span.end.saturating_sub(base);
    let temporary = format!("__receiver_${local_end}");
    let receiver = Expr::Identifier {
        name: temporary.clone(),
        span: target.span(),
    };
    let (declarations, placed) =
        signature.place_at(std::mem::take(arguments), sources, local_end, |position| {
            Expr::Call {
                type_args: Default::default(),
                callee: Box::new(Expr::FieldAccess {
                    target: Box::new(receiver.clone()),
                    field: default_name(field, position),
                    span: *access,
                }),
                arguments: Vec::new(),
                span,
            }
        });
    *arguments = placed;
    if declarations.is_empty() && !sources.contains(&Source::Default) {
        return;
    }
    // The receiver is needed more than once, and comes before the arguments.
    let target = std::mem::replace(target.as_mut(), receiver);
    let mut expressions = vec![declare(&temporary, target)];
    expressions.extend(declarations);
    let call = std::mem::replace(expr, Expr::Unit { span });
    expressions.push(call);
    *expr = Expr::Block { expressions, span };
}

impl MethodCalls {
    fn collect_signatures(&mut self, expr: &mut Expr) {
        if let Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            ..
        } = expr
        {
            let constant: HashMap<&str, bool> = methods
                .iter()
                .filter_map(|method| match method {
                    Expr::DefDecl { name, body, .. } => Some((name.as_str(), is_constant(body))),
                    Expr::CompiledBinding { name, header, .. } => match &header.shape {
                        klassic_syntax::BindingShape::Function(_, constant) => {
                            Some((name.as_str(), *constant))
                        }
                        _ => None,
                    },
                    _ => None,
                })
                .collect();
            for method in methods.iter() {
                let Some((name, details)) = method.function_header() else {
                    continue;
                };
                let params = &details.params;
                let defaults: Vec<bool> = (0..params.len())
                    .rev()
                    .map_while(|at| constant.get(default_name(name, at).as_str()).copied())
                    .collect();
                let signature = Signature {
                    of_record: false,
                    names: params.clone(),
                    with_default: defaults.len(),
                    constant_defaults: defaults.into_iter().all(|constant| constant),
                };
                self.signatures
                    .entry((
                        super::normalise_receiver_annotation(receiver_type),
                        name.clone(),
                    ))
                    .or_default()
                    .push((receiver_type.text.trim().to_string(), signature));
            }
        }
        expr.for_each_child_mut(&mut |child| self.collect_signatures(child));
    }
}

impl TypeChecker {
    /// Whether the body of `definition` can be passed over while calls are
    /// arranged. Nothing in it is arranged, and it cannot decide a type that
    /// something else has: its signature is closed, and it uses no name whose
    /// type is open.
    pub(super) fn skims(&mut self, definition: &Expr, params: &[Type], result: &Type) -> bool {
        let Some(calls) = &self.method_calls else {
            return false;
        };
        if calls.tangled
            || !calls.plain.contains(&key(definition))
            || self.scopes.len() != self.top_level_scopes + 1
        {
            return false;
        }
        let closed = params
            .iter()
            .chain([result])
            .all(|ty| concrete_annotation(&self.resolve(ty)).is_some());
        if !closed || self.uses_open_name(definition) {
            return false;
        }
        if let Some(calls) = &mut self.method_calls {
            calls.skimmed = true;
        }
        true
    }

    fn uses_open_name(&self, expr: &Expr) -> bool {
        if let Expr::Identifier { name, .. } | Expr::Assign { name, .. } = expr
            && self.scopes.iter().any(|scope| scope.open.contains(name))
        {
            return true;
        }
        let mut found = false;
        expr.for_each_child(&mut |child| found = found || self.uses_open_name(child));
        found
    }

    /// Notice a method whose type is not known before something uses it.
    pub(super) fn note_open_method(&mut self, ty: &Type, generalized: &[GenericVar]) {
        let open = free_vars(ty).iter().any(|var| !generalized.contains(var));
        self.has_open_method |= open;
        if let Some(calls) = &mut self.method_calls {
            calls.tangled |= open;
        }
    }

    /// Remember which method a field access stands for, if any.
    pub(super) fn select_method(&mut self, method: Option<(&Type, &str)>) {
        if self.method_calls.is_none() {
            return;
        }
        let method = method.map(|(receiver, name)| (self.resolve(receiver), name));
        let Some(calls) = &mut self.method_calls else {
            return;
        };
        calls.selected = method.and_then(|(receiver, name)| {
            let declared = calls
                .signatures
                .get(&(dispatch_key_for_type(&receiver)?, name.to_string()))?;
            let receiver = concrete_annotation(&receiver);
            declared
                .iter()
                .rev()
                .find(|(known, _)| Some(known) == receiver.as_ref())
                .or_else(|| declared.last())
                .map(|(_, signature)| signature.clone())
        });
    }

    /// The type of a method call whose arguments are not in the order of the
    /// parameters or not all there; `None` for every other call.
    pub(super) fn infer_arranged_call(
        &mut self,
        call: &Expr,
        callee: &Expr,
        callee_type: &Type,
        arguments: &[Expr],
    ) -> Result<Option<Type>, Diagnostic> {
        let Some(calls) = &mut self.method_calls else {
            return Ok(None);
        };
        let Expr::FieldAccess { field, .. } = callee else {
            return Ok(None);
        };
        let Some(signature) = calls.selected.take() else {
            let (Some(rest), [first]) = (rest_of(field, call.span()), arguments) else {
                return Ok(None);
            };
            // An extension method of that name for another type has a signature.
            return match self.resolve(callee_type) {
                Type::Function(params, result) if params.len() == 2 => {
                    self.check_call_argument(params[0].clone(), first)?;
                    if let Some(calls) = &mut self.method_calls {
                        calls.completed.insert(key(call), rest);
                    }
                    Ok(Some(*result))
                }
                _ => Ok(None),
            };
        };
        let Some(sources) = signature.arrange(arguments, call.span())? else {
            return Ok(None);
        };
        let Type::Function(params, result) = self.resolve(callee_type) else {
            return Ok(None);
        };
        // Lambdas come last, as in every call.
        for lambdas in [false, true] {
            for (expected, source) in params.iter().zip(&sources) {
                let Source::Argument(position) = source else {
                    continue;
                };
                let value = match &arguments[*position] {
                    Expr::NamedArgument { value, .. } => value.as_ref(),
                    other => other,
                };
                if matches!(value, Expr::Lambda { .. }) == lambdas {
                    self.check_call_argument(expected.clone(), value)?;
                }
            }
        }
        if let Some(calls) = &mut self.method_calls {
            calls.arranged.insert(key(call), (signature, sources));
        }
        Ok(Some(self.resolve(&result)))
    }
}
