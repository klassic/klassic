//! Named arguments and default arguments, in calls of functions by name and
//! of constructors.
//!
//! The parser declares a function without parameters for each default value
//! (`default_name`). A call by name gets its arguments put in the order of the
//! parameters, and calls of those functions for the ones left out, so nothing
//! after this pass knows about either. It runs once modules are inlined, when
//! a function and its defaults have their final names. Methods depend on the
//! type of the receiver: see `klassic_types::arrange_method_calls`.

use std::collections::HashMap;

use klassic_span::Diagnostic;
use klassic_syntax::arguments::{Signature, is_constant};
use klassic_syntax::{Expr, Pattern, default_name};

/// What can be called by name here: functions and constructors. A name that
/// means something else in an inner scope is taken out there.
#[derive(Clone, Default)]
struct Scope {
    functions: HashMap<String, Signature>,
    records: HashMap<String, Signature>,
}

impl Scope {
    fn remove(&mut self, name: &str) {
        self.functions.remove(name);
    }
}

pub(crate) fn arrange_arguments(mut expr: Expr) -> Result<Expr, Diagnostic> {
    arrange(&mut expr, &Scope::default())?;
    Ok(expr)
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

/// `scope` with what a block declares, all of which can be called above the
/// declarations.
fn with_declarations(expressions: &[Expr], scope: &Scope) -> Scope {
    let mut inner = scope.clone();
    let declared: HashMap<&str, (&[String], &Expr)> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl {
                name, params, body, ..
            } => Some((name.as_str(), (params.as_slice(), body.as_ref()))),
            _ => None,
        })
        .collect();
    for expression in expressions {
        match expression {
            Expr::EnumDeclaration { variants, .. } => {
                for variant in variants {
                    let names = variant.params.iter().map(|(name, _)| name.clone());
                    inner.functions.insert(
                        variant.name.clone(),
                        Signature::without_defaults(names.collect()),
                    );
                }
            }
            Expr::RecordDeclaration { name, fields, .. } => {
                let names = fields.iter().map(|field| field.name.clone());
                inner
                    .records
                    .insert(name.clone(), Signature::without_defaults(names.collect()));
            }
            _ => {}
        }
    }
    for (name, (params, _)) in &declared {
        let defaults: Vec<bool> = (0..params.len())
            .rev()
            .map_while(|position| declared.get(default_name(name, position).as_str()))
            .map(|(_, value)| is_constant(value))
            .collect();
        inner.functions.insert(
            name.to_string(),
            Signature {
                names: params.to_vec(),
                with_default: defaults.len(),
                constant_defaults: defaults.into_iter().all(|constant| constant),
            },
        );
    }
    inner
}

/// Put the arguments of the call `expr` in the order of the parameters.
fn arrange_call(expr: &mut Expr, scope: &Scope) -> Result<(), Diagnostic> {
    let (signature, arguments, function, span) = match expr {
        Expr::Call {
            callee,
            arguments,
            span,
        } => {
            let Expr::Identifier { name, .. } = callee.as_ref() else {
                return Ok(());
            };
            (scope.functions.get(name), arguments, name.clone(), *span)
        }
        Expr::RecordConstructor {
            name,
            arguments,
            span,
        } => (scope.records.get(name), arguments, name.clone(), *span),
        _ => return Ok(()),
    };
    let Some(signature) = signature else {
        return Ok(());
    };
    let Some(sources) = signature.arrange(arguments, span)? else {
        return Ok(());
    };
    let (mut expressions, placed) =
        signature.place(std::mem::take(arguments), &sources, span, |position| {
            Expr::Call {
                callee: Box::new(Expr::Identifier {
                    name: default_name(&function, position),
                    span,
                }),
                arguments: Vec::new(),
                span,
            }
        });
    *arguments = placed;
    if !expressions.is_empty() {
        expressions.push(std::mem::replace(expr, Expr::Unit { span }));
        *expr = Expr::Block { expressions, span };
    }
    Ok(())
}

fn arrange(expr: &mut Expr, scope: &Scope) -> Result<(), Diagnostic> {
    match expr {
        Expr::Block { expressions, .. } => {
            let mut scope = with_declarations(expressions, scope);
            for expression in expressions {
                arrange(expression, &scope)?;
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
            arrange(body, &scope)?;
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            arrange(iterable, scope)?;
            let mut scope = scope.clone();
            scope.remove(binding);
            arrange(body, &scope)?;
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            arrange(scrutinee, scope)?;
            for arm in arms {
                let mut scope = scope.clone();
                hide_pattern(&arm.pattern, &mut scope);
                if let Some(guard) = &mut arm.guard {
                    arrange(guard, &scope)?;
                }
                arrange(&mut arm.body, &scope)?;
            }
        }
        other => {
            let mut result = Ok(());
            other.for_each_child_mut(&mut |child| {
                if result.is_ok() {
                    result = arrange(child, scope);
                }
            });
            result?;
            arrange_call(other, scope)?;
        }
    }
    Ok(())
}
