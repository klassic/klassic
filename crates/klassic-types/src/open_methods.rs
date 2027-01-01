//! Calls of methods on receivers whose type is not known yet.
//!
//! In `def describe(xs) = xs.size()` nothing says what `xs` is. When a single
//! type has the method, the receiver is of that type. Otherwise the call
//! becomes a constraint of the function, like the one `+` makes: whoever
//! calls `describe` says the type, and the method is looked up then.
//!
//! Such a constraint is a `Constraint` whose class name is the method's name
//! behind a `.`, and whose arguments are the receiver and the method's type.

use klassic_span::{Diagnostic, Span};

use super::operators::OPERATOR;
use super::{
    Constraint, FOREACH, INDEX, Origin, StoredType, Type, TypeChecker, USER_EXTENSION_METHODS,
    free_vars, type_error,
};

/// The parameters of a method and what it answers.
type Signature = (Vec<Type>, Type);

impl Constraint {
    fn method(&self) -> Option<&str> {
        self.class_name.strip_prefix('.')
    }

    pub(super) fn is_method(&self) -> bool {
        self.method().is_some()
    }

    /// Whether it asks for an operator instead of a method.
    pub(super) fn is_operator(&self) -> bool {
        self.method().is_some_and(|name| name.starts_with(OPERATOR))
    }
}

impl TypeChecker {
    /// The type of the method `name` called with `arguments` arguments on a
    /// receiver of unknown type; `None` when the ordinary way of looking
    /// members up decides.
    pub(super) fn open_method_type(
        &mut self,
        receiver: &Type,
        name: &str,
        arguments: usize,
        span: Span,
    ) -> Result<Option<Type>, Diagnostic> {
        if !self.method_is_open(receiver, name, span) {
            return Ok(None);
        }
        self.solve_open_methods()?;
        // Every value has `toString`.
        if !self.method_is_open(receiver, name, span) || name == "toString" {
            return Ok(None);
        }
        let resolved = self.resolve(receiver);
        let mut candidates = self.methods_named(name, span);
        if let Some(key) = super::dispatch_key_for_type(&resolved) {
            candidates.retain(|(receiver, _)| {
                super::dispatch_key_for_type(receiver).as_ref() == Some(&key)
            });
        }
        if candidates.is_empty() {
            return Ok(None);
        }
        let is_field = self
            .record_schemas
            .values()
            .any(|schema| schema.fields.iter().any(|(field, _)| field == name));
        if let ([(only, _)], false) = (candidates.as_slice(), is_field) {
            self.unify(resolved, only.clone(), span)?;
            return Ok(None);
        }
        // What all the methods agree on is known already.
        let signatures: Vec<Signature> = candidates
            .into_iter()
            .filter_map(|(_, method)| match self.resolve(&method) {
                Type::Function(params, result) => Some((params, *result)),
                _ => None,
            })
            .collect();
        let agreed = |part: &dyn Fn(&Signature) -> Option<Type>| {
            let mut parts = signatures.iter().map(part);
            let first = parts.next()??;
            (!is_field
                && free_vars(&first).is_empty()
                && parts.all(|other| other.as_ref() == Some(&first)))
            .then_some(first)
        };
        let result =
            agreed(&|(params, result)| (params.len() == arguments).then(|| result.clone()));
        let params: Vec<Option<Type>> = (0..arguments)
            .map(|at| {
                agreed(&|(params, _)| (params.len() == arguments).then(|| params[at].clone()))
            })
            .collect();
        let params = params
            .into_iter()
            .map(|param| param.unwrap_or_else(|| self.fresh_var()))
            .collect();
        let result = result.unwrap_or_else(|| self.fresh_var());
        let method = Type::Function(params, Box::new(result));
        self.require_member(resolved, name, method.clone(), span);
        Ok(Some(method))
    }

    /// Require a type that is open to have the member `name` of the type
    /// `used`, used at `span`.
    pub(super) fn require_member(&mut self, receiver: Type, name: &str, used: Type, span: Span) {
        self.inferred_constraints.push(Constraint {
            equalities: Vec::new(),
            class_name: format!(".{name}"),
            arguments: vec![receiver, used],
            origin: Some(Origin {
                span,
                instantiated: false,
            }),
        });
    }

    /// Whether the type of a receiver does not say yet which method `name`
    /// means: nothing is known about it, or the methods for a `List<Int>` and
    /// a `List<Double>` are different ones and what the list holds is open.
    fn method_is_open(&self, receiver: &Type, name: &str, span: Span) -> bool {
        let resolved = self.resolve(receiver);
        if matches!(resolved, Type::Var(_)) {
            return true;
        }
        let Some(key) = super::dispatch_key_for_type(&resolved) else {
            return false;
        };
        let name = self.private_methods.visible_name(name, &key, span);
        !free_vars(&resolved).is_empty()
            && USER_EXTENSION_METHODS.with(|registry| {
                registry
                    .borrow()
                    .get(&(key, name.to_string()))
                    .is_some_and(|declared| declared.len() > 1)
            })
    }

    /// Take the last method declared for each receiver that nothing in the
    /// program decides further, like that of `[].sum()`.
    pub(super) fn settle_open_methods(&mut self) -> Result<(), Diagnostic> {
        while let Some(at) = self.inferred_constraints.iter().position(|constraint| {
            constraint.is_method()
                && !matches!(self.resolve(&constraint.arguments[0]), Type::Var(_))
        }) {
            let constraint = self.inferred_constraints.remove(at);
            self.solve_open_method(&constraint)?;
        }
        Ok(())
    }

    /// The receiver type and the type of each method of that name.
    fn methods_named(&mut self, name: &str, span: Span) -> Vec<(Type, Type)> {
        let samples = [
            Type::String,
            Type::List(Box::new(self.fresh_var())),
            Type::Map(Box::new(self.fresh_var()), Box::new(self.fresh_var())),
            Type::Set(Box::new(self.fresh_var())),
        ];
        let mut found = Vec::new();
        for receiver in samples {
            if let Some(method) = self.builtin_value_method_type(&receiver, name) {
                found.push((receiver, method));
            }
        }
        let announced = &self.announced;
        let mut declared: Vec<(String, StoredType)> = USER_EXTENSION_METHODS.with(|registry| {
            registry
                .borrow()
                .iter()
                .filter(|((receiver, method), _)| {
                    method == self.private_methods.visible_name(name, receiver, span)
                })
                .flat_map(|((receiver, method), declared)| {
                    declared
                        .iter()
                        .filter(|(receiver, _)| {
                            announced.is_empty()
                                || !announced.contains(&(receiver.clone(), method.clone()))
                        })
                        .map(|(_, stored)| (receiver.clone(), stored.clone()))
                })
                .collect()
        });
        declared.sort_by(|(left, _), (right, _)| left.cmp(right));
        for (_, stored) in declared {
            let adopted = self.adopt_stored_type(&stored);
            if let Type::Function(mut params, result) = self.instantiate_stored_type(&adopted)
                && !params.is_empty()
            {
                let receiver = params.remove(0);
                // The compiler prefers a built-in method of the same type.
                let known = found.iter().any(|(other, _)| {
                    super::dispatch_key_for_type(other) == super::dispatch_key_for_type(&receiver)
                        && !super::free_vars(other).is_empty()
                        || *other == receiver
                });
                if !known || free_vars(&receiver).is_empty() {
                    found.push((receiver, Type::Function(params, result)));
                }
            }
        }
        found
    }

    /// Record the methods a function needs, now that it is used at `span`.
    pub(super) fn require_methods(&mut self, constraints: &[Constraint], span: Span) {
        for constraint in constraints {
            if constraint.is_method() {
                let mut constraint = self.resolve_constraint(constraint);
                constraint.origin = Some(Origin {
                    span,
                    instantiated: true,
                });
                self.inferred_constraints.push(constraint);
            }
        }
    }

    /// Look up the methods whose receivers have become known.
    pub(super) fn solve_open_methods(&mut self) -> Result<(), Diagnostic> {
        loop {
            let ready = self.inferred_constraints.iter().position(|constraint| {
                constraint.method().is_some_and(|name| {
                    !self.method_is_open(
                        &constraint.arguments[0],
                        name,
                        constraint
                            .origin
                            .as_ref()
                            .map_or(Span::new(0, 0), |o| o.span),
                    )
                })
            });
            let Some(ready) = ready else {
                return Ok(());
            };
            // The place stays taken: others count from the start of the list.
            let constraint =
                std::mem::replace(&mut self.inferred_constraints[ready], Constraint::settled());
            self.solve_open_method(&constraint)?;
        }
    }

    fn solve_open_method(&mut self, constraint: &Constraint) -> Result<(), Diagnostic> {
        let (Some(name), [receiver, used], Some(origin)) = (
            constraint.method(),
            constraint.arguments.as_slice(),
            &constraint.origin,
        ) else {
            return Ok(());
        };
        let span = origin.span;
        if let Some(method) = name.strip_prefix(OPERATOR) {
            return self.solve_open_operator(receiver, method, span);
        }
        let method = if name == INDEX {
            self.index_type(receiver, span)?
        } else if name == FOREACH {
            let element = self.element_type(receiver, span)?;
            Type::Function(Vec::new(), Box::new(element))
        } else {
            self.member_type(receiver, name, span, !origin.instantiated)?
        };
        self.select_method(None);
        let method = self.resolve(&method);
        let (Type::Function(params, result), Type::Function(given, expected)) =
            (&method, self.resolve(used))
        else {
            self.unify(method, used.clone(), span)?;
            return Ok(());
        };
        // More arguments go to the function that the method answers.
        let curried = matches!(
            self.resolve(result),
            Type::Function(_, _) | Type::Var(_) | Type::Dynamic
        );
        if params.len() > given.len() || (params.len() < given.len() && !curried) {
            return Err(type_error(
                span,
                format!(
                    "method `{name}` expects {} {} but got {}",
                    params.len(),
                    if params.len() == 1 {
                        "argument"
                    } else {
                        "arguments"
                    },
                    given.len()
                ),
            ));
        }
        let mut given = given.into_iter();
        for (param, argument) in params.iter().zip(given.by_ref()) {
            self.enforce_assignable(param.clone(), argument, span)?;
        }
        let rest: Vec<Type> = given.collect();
        let expected = if rest.is_empty() {
            *expected
        } else {
            Type::Function(rest, expected)
        };
        self.unify(result.as_ref().clone(), expected, span)?;
        Ok(())
    }
}
