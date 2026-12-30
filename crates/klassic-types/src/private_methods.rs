//! A private extension is a method only in its declaring module. Resolve
//! it after finding the receiver type, so that a field or a method on an
//! unrelated type keeps its ordinary name.

use super::{Expr, HashMap, Span, USER_EXTENSION_METHODS, normalise_receiver_annotation};
use klassic_syntax::written_name;

struct Method {
    receiver: String,
    module: String,
    scope: Span,
    name: String,
}

#[derive(Default)]
pub(super) struct PrivateMethods {
    by_name: HashMap<String, Vec<Method>>,
    resolved: HashMap<Span, Vec<(String, String)>>,
}

impl PrivateMethods {
    pub(super) fn of(expr: &Expr) -> Self {
        let mut result = Self::default();
        let items = match expr {
            Expr::Block { expressions, .. } => expressions.as_slice(),
            single => std::slice::from_ref(single),
        };
        for item in items {
            let Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                private_to: Some(owner),
                ..
            } = item
            else {
                continue;
            };
            let receiver = normalise_receiver_annotation(receiver_type);
            for method in methods {
                if let Expr::DefDecl { name, .. } | Expr::CompiledBinding { name, .. } = method {
                    result
                        .by_name
                        .entry(klassic_syntax::written_method(name))
                        .or_default()
                        .push(Method {
                            receiver: receiver.clone(),
                            module: owner.0.clone(),
                            scope: owner.1,
                            name: name.clone(),
                        });
                }
            }
        }
        result
    }

    /// A local method, or the module to name if no public member fits.
    pub(super) fn lookup(
        &self,
        field: &str,
        receiver: Option<&str>,
        span: Span,
    ) -> Option<Result<String, String>> {
        let candidates = self.by_name.get(field)?;
        let mut hidden = None;
        for method in candidates {
            if receiver != Some(&method.receiver) {
                continue;
            }
            if method.scope.start <= span.start && span.end <= method.scope.end {
                return Some(Ok(method.name.clone()));
            }
            hidden = Some(Err(method.module.clone()));
        }
        hidden
    }

    /// Resolve the spelling at the use, including implicit calls made
    /// by operators and generic constraints before fields are rewritten.
    pub(super) fn visible_name<'a>(
        &'a self,
        field: &'a str,
        receiver: &str,
        span: Span,
    ) -> &'a str {
        self.by_name
            .get(field)
            .into_iter()
            .flatten()
            .find(|m| {
                m.receiver == receiver && m.scope.start <= span.start && span.end <= m.scope.end
            })
            .map_or(field, |m| m.name.as_str())
    }

    pub(super) fn select(&mut self, span: Span, receiver: String, method: String) {
        self.resolved
            .entry(span)
            .or_default()
            .push((receiver, method));
    }

    /// Give the backend the exact method chosen by inference. The tree must
    /// keep its shape and addresses, which are keys for the inferred types.
    pub(super) fn rename(&self, expr: &mut Expr, checker: &super::TypeChecker) {
        if self.resolved.is_empty() {
            return;
        }
        // All specializations of a generic call have the original
        // source location. Only the concrete receiver identifies which
        // selection belongs to this node.
        if let Expr::FieldAccess {
            target,
            field,
            span,
        } = expr
            && let Some(methods) = self.resolved.get(span)
            && let Some(receiver) = checker.node_type(target)
            && let Some(key) = super::dispatch_key_for_type(&receiver)
            && let Some((_, method)) = methods
                .iter()
                .find(|(owner, method)| *owner == key && field == written_name(method))
        {
            field.clone_from(method);
        }
        expr.for_each_child_mut(&mut |child| self.rename(child, checker));
    }
}

/// A standalone checker can check several files in sequence without
/// inlining them. Undo just the private entries, including any public
/// method they temporarily shadowed.
pub(super) fn in_file<T>(expr: &Expr, check: impl FnOnce() -> T) -> T {
    let Expr::Block { expressions, .. } = expr else {
        return check();
    };
    let mut previous = Vec::new();
    for declaration in expressions {
        let Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            private_to: Some(_),
            ..
        } = declaration
        else {
            continue;
        };
        let receiver = receiver_type.text.trim();
        for method in methods {
            let Expr::DefDecl { name, .. } = method else {
                continue;
            };
            let key = (normalise_receiver_annotation(receiver_type), name.clone());
            let old = USER_EXTENSION_METHODS.with(|registry| {
                registry
                    .borrow()
                    .get(&key)?
                    .iter()
                    .find(|(known, _)| known == receiver)
                    .cloned()
            });
            previous.push((key, receiver, old));
        }
    }
    let result = check();
    USER_EXTENSION_METHODS.with(|registry| {
        let mut registry = registry.borrow_mut();
        for (key, receiver, old) in previous {
            if let Some(registered) = registry.get_mut(&key) {
                registered.retain(|(known, _)| known != receiver);
                if let Some(old) = old {
                    registered.push(old);
                }
                if registered.is_empty() {
                    registry.remove(&key);
                }
            }
        }
    });
    result
}
