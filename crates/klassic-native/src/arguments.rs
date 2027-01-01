//! Named arguments and default arguments, in calls of functions by name and
//! of constructors.
//!
//! The parser declares a function without parameters for each default value
//! (`default_name`). A call by name gets its arguments put in the order of the
//! parameters, and calls of those functions for the ones left out, so nothing
//! after this pass knows about either. It runs once modules are inlined, when
//! a function and its defaults have their final names. Methods depend on the
//! type of the receiver: see `klassic_types::arrange_method_calls`.

use klassic_span::collections::HashMap;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::arguments::{Signature, is_constant};
use klassic_syntax::{Expr, Pattern, RECORD_PATTERN, default_name, is_default_name, written_name};

/// What can be called by name here: functions and constructors. A scope holds
/// only what differs from the one around it, since a program has as many scopes
/// as functions and each of them sees all the functions.
#[derive(Default)]
struct Scope<'a> {
    /// Origin of the top-level declaration. Nested blocks inherit it.
    base: usize,
    outer: Option<&'a Scope<'a>>,
    /// `None` for a name that means something else in here.
    functions: HashMap<String, Option<Signature>>,
    /// With the functions that answer with the default values.
    records: HashMap<String, (Signature, Vec<String>)>,
}

impl<'a> Scope<'a> {
    fn inside(outer: &'a Scope<'a>) -> Self {
        Self {
            outer: Some(outer),
            base: outer.base,
            ..Self::default()
        }
    }

    fn remove(&mut self, name: &str) {
        self.functions.insert(name.to_string(), None);
    }

    fn chain(&self) -> impl Iterator<Item = &Scope<'a>> {
        std::iter::successors(Some(self), |scope| scope.outer)
    }

    fn function(&self, name: &str) -> Option<&Signature> {
        self.chain()
            .find_map(|scope| scope.functions.get(name))?
            .as_ref()
    }

    fn record(&self, name: &str) -> Option<&(Signature, Vec<String>)> {
        self.chain().find_map(|scope| scope.records.get(name))
    }
}

pub(crate) fn arrange_arguments(mut expr: Expr) -> Result<Expr, Diagnostic> {
    arrange(&mut expr, &Scope::default())?;
    Ok(expr)
}

fn hide_pattern(pattern: &Pattern, scope: &mut Scope<'_>) {
    match pattern {
        Pattern::Variable { name, .. } => {
            scope.remove(name);
        }
        Pattern::Constructor { args, .. } => {
            args.iter().for_each(|arg| hide_pattern(arg, scope));
        }
        Pattern::Field { value, .. } => hide_pattern(value, scope),
        _ => {}
    }
}

/// Put the fields in the patterns of records in their order, with `_` for those
/// that are not mentioned. The check says which records do not exist.
fn arrange_pattern(pattern: &mut Pattern, scope: &Scope<'_>) -> Result<(), Diagnostic> {
    let Pattern::Constructor { name, args, span } = pattern else {
        return Ok(());
    };
    let named = args.iter().any(|arg| matches!(arg, Pattern::Field { .. }));
    let record = name
        .strip_prefix(RECORD_PATTERN)
        .filter(|_| named || args.is_empty());
    if let Some(record) = record
        && let Some((signature, _)) = scope.record(record)
    {
        let mut placed = vec![None; signature.names.len()];
        for arg in std::mem::take(args) {
            let Pattern::Field { name, value, span } = arg else {
                continue;
            };
            let Some(position) = signature.names.iter().position(|known| *known == name) else {
                return Err(Diagnostic::compile(
                    span,
                    format!(
                        "record `{}` has no field `{name}`; it has `{}`",
                        written_name(record),
                        signature.names.join("`, `")
                    ),
                ));
            };
            if placed[position].replace(*value).is_some() {
                return Err(Diagnostic::compile(
                    span,
                    format!("the field `{name}` is here twice"),
                ));
            }
        }
        let any = Pattern::Wildcard { span: *span };
        *args = placed
            .into_iter()
            .map(|value| value.unwrap_or_else(|| any.clone()))
            .collect();
    } else if named {
        for arg in args.iter_mut() {
            if let Pattern::Field { value, .. } = arg {
                *arg = std::mem::replace(value, Pattern::Wildcard { span: *span });
            }
        }
    }
    args.iter_mut()
        .try_for_each(|arg| arrange_pattern(arg, scope))
}

/// `scope` with what a block declares, all of which can be called above the
/// declarations.
fn with_declarations<'a>(expressions: &[Expr], scope: &'a Scope<'a>) -> Scope<'a> {
    let mut inner = Scope::inside(scope);
    let mut declared: HashMap<&str, (&[String], bool)> = HashMap::default();
    let mut values: HashMap<Span, (&str, bool)> = HashMap::default();
    for expression in expressions {
        let (name, details, constant) = match expression {
            Expr::DefDecl {
                name,
                details,
                body,
                ..
            } => (name, details, is_constant(body)),
            Expr::CompiledBinding { name, header, .. } => {
                let klassic_syntax::BindingShape::Function(details, constant) = &header.shape
                else {
                    continue;
                };
                (name, details, *constant)
            }
            _ => continue,
        };
        declared.insert(name, (&details.params, constant));
        if is_default_name(name) {
            values.insert(expression.span(), (name, constant));
        }
    }
    for expression in expressions {
        match expression {
            Expr::EnumDeclaration { variants, .. } => {
                for variant in variants {
                    let names = variant.params.iter().map(|(name, _)| name.clone());
                    inner.functions.insert(
                        variant.name.clone(),
                        Some(Signature::without_defaults(names.collect())),
                    );
                }
            }
            Expr::RecordDeclaration { name, fields, .. } => {
                let defaults: Vec<(&str, bool)> = fields
                    .iter()
                    .filter_map(|field| values.get(&field.default?).copied())
                    .collect();
                let signature = Signature {
                    of_record: true,
                    names: fields.iter().map(|field| field.name.clone()).collect(),
                    with_default: defaults.len(),
                    constant_defaults: defaults.iter().all(|(_, constant)| *constant),
                };
                let functions = defaults.iter().map(|(name, _)| name.to_string()).collect();
                inner.records.insert(name.clone(), (signature, functions));
            }
            _ => {}
        }
    }
    for (name, (params, _)) in &declared {
        let defaults: Vec<bool> = (0..params.len())
            .rev()
            .map_while(|position| declared.get(default_name(name, position).as_str()))
            .map(|(_, constant)| *constant)
            .collect();
        inner.functions.insert(
            name.to_string(),
            Some(Signature {
                of_record: false,
                names: params.to_vec(),
                with_default: defaults.len(),
                constant_defaults: defaults.into_iter().all(|constant| constant),
            }),
        );
    }
    inner
}

/// Put the arguments of the call `expr` in the order of the parameters.
fn arrange_call(expr: &mut Expr, scope: &Scope<'_>) -> Result<(), Diagnostic> {
    let (signature, arguments, defaults, span) = match expr {
        Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } => {
            let Expr::Identifier { name, .. } = callee.as_ref() else {
                return Ok(());
            };
            let signature = scope.function(name);
            let defaults: Vec<String> = signature.map_or_else(Vec::new, |signature| {
                let count = signature.names.len();
                (count - signature.with_default..count)
                    .map(|position| default_name(name, position))
                    .collect()
            });
            (signature, arguments, defaults, *span)
        }
        Expr::RecordConstructor {
            name,
            arguments,
            span,
        } => {
            let record = scope.record(name);
            let defaults = record.map_or_else(Vec::new, |(_, defaults)| defaults.clone());
            (
                record.map(|(signature, _)| signature),
                arguments,
                defaults,
                *span,
            )
        }
        _ => return Ok(()),
    };
    let Some(signature) = signature else {
        return Ok(());
    };
    let Some(sources) = signature.arrange(arguments, span)? else {
        return Ok(());
    };
    let first_default = signature.names.len() - defaults.len();
    let (mut expressions, placed) = signature.place_at(
        std::mem::take(arguments),
        &sources,
        span.end.saturating_sub(scope.base),
        |position| Expr::Call {
            type_args: Default::default(),
            callee: Box::new(Expr::Identifier {
                name: defaults[position - first_default].clone(),
                span,
            }),
            arguments: Vec::new(),
            span,
        },
    );
    *arguments = placed;
    if !expressions.is_empty() {
        expressions.push(std::mem::replace(expr, Expr::Unit { span }));
        *expr = Expr::Block { expressions, span };
    }
    Ok(())
}

fn arrange(expr: &mut Expr, scope: &Scope<'_>) -> Result<(), Diagnostic> {
    match expr {
        Expr::Block { expressions, .. } => {
            let top = scope.outer.is_none();
            let mut scope = with_declarations(expressions, scope);
            for expression in expressions {
                if top {
                    scope.base = expression.span().start;
                }
                arrange(expression, &scope)?;
                if let Expr::VarDecl { name, .. } = expression {
                    scope.remove(name);
                }
            }
        }
        Expr::DefDecl { .. } | Expr::Lambda { .. } => {
            let mut scope = Scope::inside(scope);
            for param in expr.parameters() {
                scope.remove(param);
            }
            if let Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } = expr {
                arrange(body, &scope)?;
            }
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            arrange(iterable, scope)?;
            let mut scope = Scope::inside(scope);
            scope.remove(binding);
            arrange(body, &scope)?;
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            arrange(scrutinee, scope)?;
            for arm in arms {
                arrange_pattern(&mut arm.pattern, scope)?;
                let mut scope = Scope::inside(scope);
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
