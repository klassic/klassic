//! Turn `def`s written inside other functions into top-level ones.
//!
//! The backends compile a function where it is declared at the top level of
//! the program. A local function reads variables of the function around it, so
//! moving it out means passing those variables: `def g(k) = g(k - 1) + n`
//! inside `f(n)` becomes `def g__in_f_0(k, n) = g__in_f_0(k - 1, n) + n`, and
//! every call of `g` passes `n` along. Used as a value, `g` becomes
//! `(k) => g__in_f_0(k, n)`.
//!
//! A `mutable` variable cannot be passed like that, since its argument would
//! be a copy. A local function that is not recursive is written out where it
//! is called instead. A recursive one is passed two functions, one that reads
//! the variable and one that assigns it.

use klassic_span::collections::{HashMap, HashSet};
use std::collections::{BTreeMap, BTreeSet};

use klassic_syntax::{DefDetails, Expr, TypeAnnotation, TypeClassConstraint};

use crate::expr_walk::{free_names, make_names_unique};

/// Move the local functions of `expr` out of the declarations around them.
/// `None` if there are none.
pub(crate) fn lift_local_functions(expr: &Expr) -> Option<Expr> {
    let Expr::Block { expressions, span } = expr else {
        return None;
    };
    let concerned = |expression: &Expr| match expression {
        Expr::InstanceDeclaration { methods, .. } | Expr::ExtensionDeclaration { methods, .. } => {
            methods.iter().any(has_local_functions)
        }
        other => has_local_functions(other),
    };
    if !expressions.iter().any(concerned) {
        return None;
    }
    let top_level: HashSet<String> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => Some(name.clone()),
            _ => None,
        })
        .collect();
    let mut lifted = Vec::with_capacity(expressions.len());
    let mut next_id = 0;
    let mut changed = false;
    for original in expressions {
        let mut expression = original.clone();
        let mut out = Vec::new();
        match &mut expression {
            Expr::InstanceDeclaration { methods, .. } => {
                for method in methods {
                    lift_within(method, None, &[], &top_level, &mut next_id, &mut out);
                }
            }
            Expr::ExtensionDeclaration {
                type_params,
                this_name,
                receiver_type,
                methods,
                ..
            } => {
                for method in methods {
                    let this = Some((this_name.as_str(), &**receiver_type));
                    lift_within(
                        method,
                        this,
                        type_params,
                        &top_level,
                        &mut next_id,
                        &mut out,
                    );
                }
            }
            Expr::TheoremDeclaration { .. } | Expr::AxiomDeclaration { .. } => {}
            other => lift_within(other, None, &[], &top_level, &mut next_id, &mut out),
        }
        changed |= expression != *original;
        lifted.append(&mut out);
        lifted.push(expression);
    }
    if !changed {
        return None;
    }
    Some(Expr::Block {
        expressions: lifted,
        span: *span,
    })
}

/// Whether a `def` is written somewhere inside `item`.
pub(crate) fn has_local_functions(item: &Expr) -> bool {
    let mut found = false;
    item.for_each_child(&mut |child| {
        found = found || matches!(child, Expr::DefDecl { .. }) || has_local_functions(child);
    });
    found
}

/// What the local functions of one top-level declaration can refer to. Every
/// local name is unique by then, so a name says which binding is meant.
#[derive(Default)]
struct Locals {
    /// Local variables, with their declared types.
    variables: HashMap<String, Option<TypeAnnotation>>,
    mutable: HashSet<String>,
    functions: BTreeMap<String, LocalFunction>,
}

struct LocalFunction {
    lifted_name: String,
    params: Vec<String>,
    /// Local functions it refers to, itself included.
    uses: HashSet<String>,
    captures: BTreeSet<String>,
}

fn lift_within(
    item: &mut Expr,
    this: Option<(&str, &TypeAnnotation)>,
    outer_type_params: &[String],
    top_level: &HashSet<String>,
    next_id: &mut usize,
    out: &mut Vec<Expr>,
) {
    if !has_local_functions(item) {
        return;
    }
    let mut taken = top_level.clone();
    make_names_unique(item, &HashMap::default(), &mut taken);

    let enclosing = match &*item {
        Expr::DefDecl { name, .. } => name.clone(),
        _ => "program".to_string(),
    };
    let mut locals = loop {
        let mut locals = Locals::default();
        if let Some((name, annotation)) = this {
            locals
                .variables
                .insert(name.to_string(), Some(annotation.clone()));
        }
        collect_locals(item, true, &enclosing, next_id, &mut locals);
        if !expand_one_writer(item, &locals) {
            break locals;
        }
    };
    settle_captures(&mut locals.functions, &locals.variables);
    if locals.functions.is_empty() {
        return;
    }
    let (mut type_params, mut constraints) = (outer_type_params.to_vec(), Vec::new());
    if let Expr::DefDecl { details, .. } = &*item {
        let DefDetails {
            type_params: own,
            constraints: required,
            ..
        } = &**details;
        type_params.extend(own.iter().cloned());
        constraints.extend(required.iter().cloned());
    }
    rewrite_uses(item, &locals, &BTreeSet::new());
    take_functions(item, &locals, &type_params, &constraints, out);
}

fn collect_locals(
    expr: &mut Expr,
    outermost: bool,
    enclosing: &str,
    next_id: &mut usize,
    locals: &mut Locals,
) {
    match expr {
        Expr::DefDecl { name, details, .. } => {
            let DefDetails {
                params,
                param_annotations,
                ..
            } = &**details;
            for (param, annotation) in params.iter().zip(param_annotations.iter()) {
                locals.variables.insert(param.clone(), annotation.clone());
            }
            if !outermost {
                let (name, params) = (name.clone(), params.clone());
                let function = LocalFunction {
                    lifted_name: format!("{name}__in_{enclosing}_{next_id}"),
                    params,
                    uses: free_names(expr),
                    captures: BTreeSet::new(),
                };
                *next_id += 1;
                locals.functions.insert(name, function);
            }
        }
        Expr::Lambda {
            params,
            param_annotations,
            ..
        } => {
            for (index, param) in params.iter().enumerate() {
                let annotation = param_annotations.get(index).cloned().flatten();
                locals.variables.insert(param.clone(), annotation);
            }
        }
        Expr::VarDecl {
            name,
            annotation,
            mutable,
            ..
        } if !outermost => {
            locals
                .variables
                .insert(name.clone(), annotation.as_deref().cloned());
            if *mutable {
                locals.mutable.insert(name.clone());
            }
        }
        Expr::Foreach { binding, .. } => {
            locals.variables.insert(binding.clone(), None);
        }
        Expr::Match { arms, .. } => {
            for arm in arms {
                let mut names = HashSet::default();
                crate::collect_pattern_bindings(&arm.pattern, &mut names);
                locals
                    .variables
                    .extend(names.into_iter().map(|name| (name, None)));
            }
        }
        _ => {}
    }
    expr.for_each_child_mut(&mut |child| collect_locals(child, false, enclosing, next_id, locals));
}

/// A local function that uses a `mutable` variable cannot take it as an
/// argument. When it is not recursive, write its body in place of each call
/// instead. Expands one function, and returns whether there was one.
fn expand_one_writer(item: &mut Expr, locals: &Locals) -> bool {
    for (name, function) in &locals.functions {
        if function.uses.is_disjoint(&locals.mutable) || reaches_itself(name, locals) {
            continue;
        }
        let mut found = None;
        find_function(item, name, &mut found);
        let Some(function) = found else {
            continue;
        };
        // Copies of what it declares would no longer have unique names.
        if !has_local_functions(&function) && replace_calls(item, name, &function) {
            if !mentions(item, name) {
                remove_function(item, name);
            }
            return true;
        }
    }
    false
}

fn reaches_itself(name: &str, locals: &Locals) -> bool {
    let mut seen = HashSet::default();
    let mut pending = vec![name];
    while let Some(current) = pending.pop() {
        let Some(function) = locals.functions.get(current) else {
            continue;
        };
        if function.uses.contains(name) {
            return true;
        }
        pending.extend(
            function
                .uses
                .iter()
                .map(String::as_str)
                .filter(|used| seen.insert(*used)),
        );
    }
    false
}

fn find_function(expr: &mut Expr, wanted: &str, found: &mut Option<Expr>) {
    if matches!(expr, Expr::DefDecl { name, .. } if name == wanted) {
        *found = Some(expr.clone());
    }
    expr.for_each_child_mut(&mut |child| find_function(child, wanted, found));
}

fn mentions(expr: &mut Expr, wanted: &str) -> bool {
    let mut found = matches!(expr, Expr::Identifier { name, .. } if name == wanted);
    expr.for_each_child_mut(&mut |child| found = found || mentions(child, wanted));
    found
}

fn remove_function(expr: &mut Expr, wanted: &str) {
    expr.for_each_child_mut(&mut |child| remove_function(child, wanted));
    if matches!(expr, Expr::DefDecl { name, .. } if name == wanted) {
        *expr = Expr::Unit { span: expr.span() };
    }
}

/// Replace every call of `function` by its body. Leaves its declaration for
/// uses that are not calls, and returns whether a call was replaced.
fn replace_calls(expr: &mut Expr, wanted: &str, function: &Expr) -> bool {
    let mut changed = false;
    expr.for_each_child_mut(&mut |child| changed |= replace_calls(child, wanted, function));
    let Expr::Call {
        type_args: _,
        callee,
        arguments,
        span,
    } = expr
    else {
        return changed;
    };
    let Expr::DefDecl { body, details, .. } = function else {
        return changed;
    };
    let DefDetails {
        type_params,
        params,
        param_annotations,
        return_annotation,
        ..
    } = &**details;
    if !matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == wanted)
        || arguments.len() != params.len()
        || !type_params.is_empty()
    {
        return changed;
    }
    let span = *span;
    let declare = |name: String, annotation, value| Expr::VarDecl {
        mutable: false,
        name,
        annotation,
        value: Box::new(value),
        span,
    };
    let mut expressions: Vec<Expr> = params
        .iter()
        .zip(param_annotations)
        .zip(arguments.drain(..))
        .map(|((param, annotation), argument)| {
            declare(param.clone(), annotation.clone().map(Box::new), argument)
        })
        .collect();
    match return_annotation {
        Some(annotation) if annotation.text.trim() != "Unit" => {
            let result = format!("{wanted}__result");
            expressions.push(declare(
                result.clone(),
                Some(annotation.clone().into()),
                body.as_ref().clone(),
            ));
            expressions.push(Expr::Identifier { name: result, span });
        }
        _ => expressions.push(body.as_ref().clone()),
    }
    *expr = Expr::Block { expressions, span };
    true
}

/// Work out what each local function has to be passed: what it reads itself,
/// and what the local functions it uses have to be passed.
fn settle_captures(
    functions: &mut BTreeMap<String, LocalFunction>,
    variables: &HashMap<String, Option<TypeAnnotation>>,
) {
    let names: HashSet<String> = functions.keys().cloned().collect();
    for function in functions.values_mut() {
        function.captures = function
            .uses
            .iter()
            .filter(|name| variables.contains_key(*name))
            .cloned()
            .collect();
        function.uses.retain(|name| names.contains(name));
    }
    loop {
        let mut changed = false;
        let captures: HashMap<String, BTreeSet<String>> = functions
            .iter()
            .map(|(name, function)| (name.clone(), function.captures.clone()))
            .collect();
        for function in functions.values_mut() {
            let before = function.captures.len();
            for used in &function.uses {
                function
                    .captures
                    .extend(captures.get(used).into_iter().flatten().cloned());
            }
            changed |= function.captures.len() != before;
        }
        if !changed {
            return;
        }
    }
}

/// The parameters that stand for the `mutable` variable `name` in a lifted
/// function: one reads it, the other assigns it.
fn accessor_names(name: &str) -> [String; 2] {
    [format!("{name}__get"), format!("{name}__set")]
}

/// Pass each use of a local function what it captures. `passed` is what the
/// lifted function around `expr` captures itself.
fn rewrite_uses(expr: &mut Expr, locals: &Locals, passed: &BTreeSet<String>) {
    let behind_accessors = |name: &str| locals.mutable.contains(name) && passed.contains(name);
    let read = |name: &String, span| Expr::Identifier {
        name: name.clone(),
        span,
    };
    let call = |callee: &str, arguments, span| Expr::Call {
        type_args: Default::default(),
        callee: Box::new(read(&callee.to_string(), span)),
        arguments,
        span,
    };
    let lambda = |params: Vec<String>, body, span| Expr::Lambda {
        param_annotations: vec![None; params.len()].into(),
        params: params.into(),
        body: Box::new(body),
        span,
    };
    let captured = |function: &LocalFunction, span| -> Vec<Expr> {
        let mut arguments = Vec::new();
        for name in &function.captures {
            if !locals.mutable.contains(name) {
                arguments.push(read(name, span));
            } else if passed.contains(name) {
                arguments.extend(accessor_names(name).iter().map(|name| read(name, span)));
            } else {
                let value = format!("{name}__value");
                let assign = Expr::Assign {
                    name: name.clone(),
                    value: Box::new(read(&value, span)),
                    span,
                };
                arguments.push(lambda(Vec::new(), read(name, span), span));
                arguments.push(lambda(vec![value], assign, span));
            }
        }
        arguments
    };
    match expr {
        Expr::DefDecl { name, .. } if locals.functions.contains_key(name) => {
            let passed = &locals.functions[name].captures;
            expr.for_each_child_mut(&mut |child| rewrite_uses(child, locals, passed));
        }
        Expr::Assign { name, value, span } if behind_accessors(name) => {
            rewrite_uses(value, locals, passed);
            let [_, set] = accessor_names(name);
            *expr = call(&set, vec![value.as_ref().clone()], *span);
        }
        Expr::Identifier { name, span } if behind_accessors(name) => {
            let [get, _] = accessor_names(name);
            *expr = call(&get, Vec::new(), *span);
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            for argument in arguments.iter_mut() {
                rewrite_uses(argument, locals, passed);
            }
            if let Expr::Identifier { name, span } = callee.as_mut()
                && let Some(function) = locals.functions.get(name)
            {
                name.clone_from(&function.lifted_name);
                let span = *span;
                arguments.extend(captured(function, span));
            } else {
                rewrite_uses(callee, locals, passed);
            }
        }
        Expr::Identifier { name, span } => {
            let Some(function) = locals.functions.get(name) else {
                return;
            };
            let span = *span;
            if function.captures.is_empty() {
                *expr = read(&function.lifted_name, span);
                return;
            }
            // Its own parameters: a captured name is never among them.
            let mut arguments: Vec<Expr> = function
                .params
                .iter()
                .map(|name| read(name, span))
                .collect();
            arguments.extend(captured(function, span));
            let body = call(&function.lifted_name, arguments, span);
            *expr = lambda(function.params.clone(), body, span);
        }
        other => other.for_each_child_mut(&mut |child| rewrite_uses(child, locals, passed)),
    }
}

/// Remove the lifted declarations from `expr`, innermost first, into `out`.
fn take_functions(
    expr: &mut Expr,
    locals: &Locals,
    type_params: &[String],
    constraints: &[TypeClassConstraint],
    out: &mut Vec<Expr>,
) {
    expr.for_each_child_mut(&mut |child| {
        take_functions(child, locals, type_params, constraints, out);
    });
    let Expr::Block { expressions, span } = expr else {
        return;
    };
    let ends_in_function = matches!(expressions.last(), Some(Expr::DefDecl { name, .. })
        if locals.functions.contains_key(name));
    for mut expression in std::mem::take(expressions) {
        let Expr::DefDecl { name, details, .. } = &mut expression else {
            expressions.push(expression);
            continue;
        };
        let DefDetails {
            type_params: own_type_params,
            constraints: own_constraints,
            params,
            param_annotations,
            return_annotation,
            ..
        } = &mut **details;
        let Some(function) = locals.functions.get(name) else {
            expressions.push(expression);
            continue;
        };
        name.clone_from(&function.lifted_name);
        for capture in &function.captures {
            let annotation = locals.variables.get(capture).cloned().flatten();
            if locals.mutable.contains(capture) {
                let accessor = |function: &dyn Fn(&str) -> String| {
                    annotation.as_ref().map(|annotation| TypeAnnotation {
                        text: function(&annotation.text),
                        span: annotation.span,
                    })
                };
                params.extend(accessor_names(capture));
                param_annotations.push(accessor(&|ty| format!("() => {ty}")));
                param_annotations.push(accessor(&|ty| format!("({ty}) => Unit")));
            } else {
                params.push(capture.clone());
                param_annotations.push(annotation);
            }
        }
        let mentioned: HashSet<&str> = param_annotations
            .iter()
            .flatten()
            .chain(return_annotation.as_ref())
            .flat_map(|annotation| type_names(&annotation.text))
            .collect();
        let inherited: Vec<String> = type_params
            .iter()
            .filter(|param| mentioned.contains(param.as_str()) && !own_type_params.contains(param))
            .cloned()
            .collect();
        own_type_params.extend(inherited);
        own_constraints.extend(
            constraints
                .iter()
                .filter(|constraint| {
                    constraint.arguments.iter().any(|argument| {
                        type_names(&argument.text).any(|name| mentioned.contains(name))
                    })
                })
                .cloned(),
        );
        out.push(expression);
    }
    if ends_in_function {
        expressions.push(Expr::Unit { span: *span });
    }
}

fn type_names(text: &str) -> impl Iterator<Item = &str> {
    text.split(|c: char| !c.is_alphanumeric() && c != '_')
        .filter(|word| !word.is_empty())
}
