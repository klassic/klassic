//! Default arguments.
//!
//! The parser declares a function without parameters for each default value
//! (`default_name`). A call by name that leaves out the last arguments gets
//! calls of those functions in their place, so nothing after this pass knows
//! about defaults. It runs once modules are inlined, when a function and its
//! defaults have their final names.

use std::collections::HashMap;

use klassic_syntax::{Expr, Pattern, default_name};

/// How many parameters a function has, and how many of the last ones have a
/// default.
#[derive(Clone, Copy)]
struct Defaults {
    params: usize,
    with_default: usize,
}

/// The functions with defaults that can be called by name here. A name that
/// means something else in an inner scope is taken out there.
type Scope = HashMap<String, Defaults>;

pub(crate) fn fill_in_default_arguments(mut expr: Expr) -> Expr {
    fill_in(&mut expr, &Scope::new());
    expr
}

fn hide_pattern(pattern: &Pattern, scope: &mut Scope) {
    match pattern {
        Pattern::Variable { name, .. } => {
            scope.remove(name);
        }
        Pattern::Constructor { args, .. } => {
            args.iter().for_each(|arg| hide_pattern(arg, scope));
        }
        _ => {}
    }
}

/// `scope` with the functions of a block, all of which can be called above
/// their declarations.
fn with_functions(expressions: &[Expr], scope: &Scope) -> Scope {
    let mut inner = scope.clone();
    let declared: HashMap<&str, usize> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, params, .. } => Some((name.as_str(), params.len())),
            _ => None,
        })
        .collect();
    for (name, params) in &declared {
        let with_default = (0..*params)
            .rev()
            .take_while(|position| declared.contains_key(default_name(name, *position).as_str()))
            .count();
        if with_default == 0 {
            inner.remove(*name);
        } else {
            inner.insert(
                name.to_string(),
                Defaults {
                    params: *params,
                    with_default,
                },
            );
        }
    }
    inner
}

fn fill_in(expr: &mut Expr, scope: &Scope) {
    match expr {
        Expr::Call {
            callee,
            arguments,
            span,
        } => {
            fill_in(callee, scope);
            arguments
                .iter_mut()
                .for_each(|argument| fill_in(argument, scope));
            let Expr::Identifier { name, .. } = callee.as_ref() else {
                return;
            };
            let Some(defaults) = scope.get(name) else {
                return;
            };
            // Too few arguments are reported by the type checker.
            if arguments.len() + defaults.with_default < defaults.params {
                return;
            }
            for position in arguments.len()..defaults.params {
                arguments.push(Expr::Call {
                    callee: Box::new(Expr::Identifier {
                        name: default_name(name, position),
                        span: *span,
                    }),
                    arguments: Vec::new(),
                    span: *span,
                });
            }
        }
        Expr::Block { expressions, .. } => {
            let mut scope = with_functions(expressions, scope);
            for expression in expressions {
                fill_in(expression, &scope);
                if let Expr::VarDecl { name, .. } = expression {
                    scope.remove(name);
                }
            }
        }
        Expr::DefDecl { params, body, .. } | Expr::Lambda { params, body, .. } => {
            let mut scope = scope.clone();
            for param in params {
                scope.remove(param);
            }
            fill_in(body, &scope);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            fill_in(iterable, scope);
            let mut scope = scope.clone();
            scope.remove(binding);
            fill_in(body, &scope);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            fill_in(scrutinee, scope);
            for arm in arms {
                let mut scope = scope.clone();
                hide_pattern(&arm.pattern, &mut scope);
                if let Some(guard) = &mut arm.guard {
                    fill_in(guard, &scope);
                }
                fill_in(&mut arm.body, &scope);
            }
        }
        other => other.for_each_child_mut(&mut |child| fill_in(child, scope)),
    }
}
