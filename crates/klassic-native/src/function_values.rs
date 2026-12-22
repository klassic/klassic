//! Expand functions that make functions.
//!
//! `def compose(f, g) = (x) => f(g(x))` returns a function that calls its
//! arguments. A backend represents a function value by its code, which it has
//! to know where the value is called, so `compose(a, b)` is replaced by the
//! lambda it returns with `a` and `b` written into it:
//! `(x) => { val y = x; ... }`. What is left captures plain values only.

use std::collections::{HashMap, HashSet};

use klassic_span::Span;
use klassic_syntax::{Expr, TypeAnnotation};

use crate::expr_walk::{free_names, make_names_unique};

/// Expressions an expansion may write before the program is left as it was.
const BUDGET: usize = 20_000;

/// Expand the calls of non-recursive top-level functions that return a
/// lambda. `expr` comes back unchanged when the result would not type-check.
pub(crate) fn expand_function_makers(expr: Expr) -> Expr {
    let Expr::Block { expressions, span } = &expr else {
        return expr;
    };
    let makers = function_makers(expressions);
    let mut taken: HashSet<String> = HashSet::new();
    let mut mutable: HashSet<String> = HashSet::new();
    for expression in expressions {
        if let Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } = expression {
            taken.insert(name.clone());
        }
        if let Expr::VarDecl {
            name,
            mutable: true,
            ..
        } = expression
        {
            mutable.insert(name.clone());
        }
    }
    let mut expander = Expander {
        makers,
        taken,
        mutable,
        written: 0,
    };
    let mut out = Vec::with_capacity(expressions.len());
    for original in expressions {
        let mut item = original.clone();
        if expander.concerns(&mut item) {
            make_names_unique(&mut item, &HashMap::new(), &mut expander.taken);
            collect_mutable(&mut item, &mut expander.mutable);
            expander.expand(&mut item);
        }
        out.extend(unwrap_function_value(item));
    }
    if out == *expressions || expander.written > BUDGET {
        return expr;
    }
    let rewritten = Expr::Block {
        expressions: out,
        span: *span,
    };
    if klassic_types::typecheck_program_isolated(&rewritten).is_err() {
        return expr;
    }
    rewritten
}

/// A theorem or axiom that the program calls is a function that evaluates its
/// proposition. The others produce no code.
pub(crate) fn declare_proofs_used_as_values(mut expr: Expr) -> Expr {
    let Expr::Block { expressions, .. } = &mut expr else {
        return expr;
    };
    let mut proofs: HashMap<String, usize> = HashMap::new();
    let mut pending: Vec<String> = Vec::new();
    for (index, expression) in expressions.iter().enumerate() {
        match expression {
            Expr::TheoremDeclaration { name, .. } | Expr::AxiomDeclaration { name, .. } => {
                proofs.insert(name.clone(), index);
            }
            _ => {}
        }
    }
    if proofs.is_empty() {
        return expr;
    }
    for expression in expressions.iter() {
        if !matches!(
            expression,
            Expr::TheoremDeclaration { .. } | Expr::AxiomDeclaration { .. }
        ) {
            pending.extend(free_names(expression));
        }
    }
    while let Some(name) = pending.pop() {
        let Some(index) = proofs.remove(&name) else {
            continue;
        };
        let (Expr::TheoremDeclaration {
            params,
            param_annotations,
            proposition,
            span,
            ..
        }
        | Expr::AxiomDeclaration {
            params,
            param_annotations,
            proposition,
            span,
            ..
        }) = &expressions[index]
        else {
            unreachable!("recorded above");
        };
        let function = Expr::DefDecl {
            name,
            type_params: Vec::new(),
            constraints: Vec::new(),
            params: params.clone(),
            param_annotations: param_annotations.clone(),
            return_annotation: None,
            body: proposition.clone(),
            deprecated: None,
            test: false,
            span: *span,
        };
        pending.extend(free_names(&function));
        expressions[index] = function;
    }
    expr
}

struct Maker {
    params: Vec<String>,
    param_annotations: Vec<Option<TypeAnnotation>>,
    body: Expr,
}

/// The top-level functions whose result is a lambda, leaving out the ones
/// that can call themselves.
fn function_makers(expressions: &[Expr]) -> HashMap<String, Maker> {
    let mut calls: HashMap<&str, HashSet<String>> = HashMap::new();
    for expression in expressions {
        if let Expr::DefDecl { name, .. } = expression {
            calls.insert(name, free_names(expression));
        }
    }
    let recursive = |name: &str| {
        let mut seen: HashSet<&str> = HashSet::new();
        let mut pending = vec![name];
        while let Some(current) = pending.pop() {
            for used in calls.get(current).into_iter().flatten() {
                if used == name {
                    return true;
                }
                if seen.insert(used) {
                    pending.push(used);
                }
            }
        }
        false
    };
    expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl {
                name,
                params,
                param_annotations,
                body,
                ..
            } if returns_lambda(body) && !recursive(name) => Some((
                name.clone(),
                Maker {
                    params: params.clone(),
                    param_annotations: param_annotations.clone(),
                    body: body.as_ref().clone(),
                },
            )),
            _ => None,
        })
        .collect()
}

fn returns_lambda(body: &Expr) -> bool {
    match body {
        Expr::Lambda { .. } => true,
        Expr::Block { expressions, .. } => {
            let Some((last, before)) = expressions.split_last() else {
                return false;
            };
            returns_lambda(last)
                && before
                    .iter()
                    .all(|expression| matches!(expression, Expr::VarDecl { mutable: false, .. }))
        }
        _ => false,
    }
}

/// `val f = { val n = 1; (x) => x + n }` as two declarations. Only correct
/// once `n` is not the name of anything else.
fn unwrap_function_value(declaration: Expr) -> Vec<Expr> {
    let Expr::VarDecl {
        mutable: false,
        value,
        ..
    } = &declaration
    else {
        return vec![declaration];
    };
    if !matches!(value.as_ref(), Expr::Block { .. }) || !returns_lambda(value) {
        return vec![declaration];
    }
    let Expr::VarDecl {
        mutable,
        name,
        annotation,
        value,
        span,
    } = declaration
    else {
        unreachable!("matched above");
    };
    let Expr::Block {
        mut expressions, ..
    } = *value
    else {
        unreachable!("matched above");
    };
    let lambda = expressions.pop().expect("a block that returns a lambda");
    let mut out: Vec<Expr> = expressions
        .into_iter()
        .flat_map(unwrap_function_value)
        .collect();
    out.extend(unwrap_function_value(Expr::VarDecl {
        mutable,
        name,
        annotation,
        value: Box::new(lambda),
        span,
    }));
    out
}

fn collect_mutable(expr: &mut Expr, out: &mut HashSet<String>) {
    if let Expr::VarDecl {
        name,
        mutable: true,
        ..
    } = expr
    {
        out.insert(name.clone());
    }
    expr.for_each_child_mut(&mut |child| collect_mutable(child, out));
}

struct Expander {
    makers: HashMap<String, Maker>,
    taken: HashSet<String>,
    mutable: HashSet<String>,
    /// How many expressions the expansions have written.
    written: usize,
}

impl Expander {
    /// Whether `item` has something to expand.
    fn concerns(&self, item: &mut Expr) -> bool {
        let mut found = match &*item {
            Expr::Identifier { name, .. } => self.makers.contains_key(name),
            Expr::VarDecl { value, .. } => {
                matches!(value.as_ref(), Expr::Block { .. }) && returns_lambda(value)
            }
            _ => false,
        };
        item.for_each_child_mut(&mut |child| found = found || self.concerns(child));
        found
    }

    fn expand(&mut self, expr: &mut Expr) {
        expr.for_each_child_mut(&mut |child| self.expand(child));
        if let Expr::Block { expressions, .. } = expr {
            *expressions = std::mem::take(expressions)
                .into_iter()
                .flat_map(unwrap_function_value)
                .collect();
            return;
        }
        let Expr::Call {
            callee, arguments, ..
        } = expr
        else {
            return;
        };
        if self.written > BUDGET {
            return;
        }
        let (params, annotations, body) = match callee.as_ref() {
            Expr::Identifier { name, .. } => match self.makers.get(name) {
                Some(maker) => (
                    maker.params.clone(),
                    maker.param_annotations.clone(),
                    maker.body.clone(),
                ),
                None => return,
            },
            Expr::Lambda {
                params,
                param_annotations,
                body,
                ..
            } => (
                params.clone(),
                param_annotations.clone(),
                body.as_ref().clone(),
            ),
            _ => return,
        };
        if params.len() != arguments.len() {
            return;
        }
        let span = expr.span();
        let Expr::Call { arguments, .. } = std::mem::replace(expr, Expr::Unit { span }) else {
            unreachable!("matched above");
        };
        *expr = self.apply(&params, &annotations, body, arguments, span);
    }

    /// `body` with `params` standing for `arguments`.
    fn apply(
        &mut self,
        params: &[String],
        annotations: &[Option<TypeAnnotation>],
        body: Expr,
        arguments: Vec<Expr>,
        span: Span,
    ) -> Expr {
        // The parameters get fresh names along with everything else.
        let mut function = Expr::Lambda {
            params: params.to_vec(),
            param_annotations: vec![None; params.len()],
            body: Box::new(body),
            span,
        };
        make_names_unique(&mut function, &HashMap::new(), &mut self.taken);
        let Expr::Lambda {
            params, mut body, ..
        } = function
        else {
            unreachable!("built above");
        };
        let mut expressions = Vec::new();
        let mut written_in = HashMap::new();
        for (index, (param, argument)) in params.into_iter().zip(arguments).enumerate() {
            let annotation = annotations.get(index).cloned().flatten();
            // A function made in the argument: its variables come first.
            let argument = if returns_lambda(&argument) {
                let mut declarations = unwrap_function_value(Expr::VarDecl {
                    mutable: false,
                    name: param.clone(),
                    annotation: None,
                    value: Box::new(argument),
                    span,
                });
                let Some(Expr::VarDecl { value, .. }) = declarations.pop() else {
                    unreachable!("the declaration itself comes last");
                };
                expressions.append(&mut declarations);
                *value
            } else {
                argument
            };
            let stands_for_itself = match &argument {
                Expr::Lambda { .. } => true,
                Expr::Identifier { name, .. } => !self.mutable.contains(name),
                Expr::String { .. } | Expr::Bool { .. } => true,
                // Elsewhere the literal takes its type from the annotation.
                Expr::Int { .. } => annotation
                    .as_ref()
                    .is_none_or(|annotation| annotation.text.trim() == "Int"),
                _ => false,
            };
            if stands_for_itself {
                written_in.insert(param, argument);
            } else {
                expressions.push(Expr::VarDecl {
                    mutable: false,
                    name: param,
                    annotation,
                    value: Box::new(argument),
                    span,
                });
            }
        }
        self.write_in(&mut body, &written_in);
        self.expand(&mut body);
        if expressions.is_empty() {
            return *body;
        }
        match *body {
            Expr::Block {
                expressions: rest, ..
            } => expressions.extend(rest),
            other => expressions.push(other),
        }
        Expr::Block { expressions, span }
    }

    fn write_in(&mut self, expr: &mut Expr, arguments: &HashMap<String, Expr>) {
        self.written += 1;
        if let Expr::Identifier { name, .. } = expr {
            if let Some(argument) = arguments.get(name) {
                *expr = argument.clone();
                make_names_unique(expr, &HashMap::new(), &mut self.taken);
            }
            return;
        }
        expr.for_each_child_mut(&mut |child| self.write_in(child, arguments));
    }
}
