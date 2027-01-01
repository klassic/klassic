//! Operators on the types of a program.
//!
//! `a + b` for a record or an enum is `a.plus(b)`, if there is an extension
//! method of that name for the type of `a`. The other operand and the result
//! are of the types that the method says. An ordering asks `compare`, which
//! answers a number below, equal to or above 0. The checker finds these
//! expressions; `arrange_method_calls` then writes them as calls, so that no
//! later pass knows of them.

use klassic_span::collections::{HashMap, HashSet};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{BinaryOp, Expr, UnaryOp};

use super::numeric::key;
use super::{Type, TypeChecker, display_type, resolve_user_extension_method_type, type_error};

/// The method for `-a`.
pub(super) const NEGATE: &str = "negate";

pub(super) const COMPARE: &str = "compare";

/// Every method that an operator can stand for.
pub(super) const METHODS: &[&str] = &[
    "plus",
    "minus",
    "times",
    "dividedBy",
    "remainder",
    COMPARE,
    NEGATE,
];

/// The method that `a op b` stands for, if `a` is of a type with one.
pub(super) fn method_of(op: BinaryOp) -> Option<&'static str> {
    Some(match op {
        BinaryOp::Add => "plus",
        BinaryOp::Subtract => "minus",
        BinaryOp::Multiply => "times",
        BinaryOp::Divide => "dividedBy",
        BinaryOp::Remainder => "remainder",
        BinaryOp::Less | BinaryOp::LessEqual | BinaryOp::Greater | BinaryOp::GreaterEqual => {
            COMPARE
        }
        _ => return None,
    })
}

/// In front of the method's name in a constraint for an operator. No method can
/// be called that.
pub(super) const OPERATOR: &str = "operator ";

/// The built-in type class with the operator that `method` is for.
pub(super) fn class_of(method: &str) -> &'static str {
    if method == "plus" { "Plus" } else { "Num" }
}

/// The methods for operators that `expressions` declare for their types.
pub(super) fn declared_in(expressions: &[Expr]) -> HashSet<&'static str> {
    let methods = expressions.iter().flat_map(|expression| match expression {
        Expr::ExtensionDeclaration { methods, .. } => methods.as_slice(),
        _ => &[],
    });
    methods
        .filter_map(|method| match method {
            Expr::DefDecl { name, .. } | Expr::CompiledBinding { name, .. } => METHODS
                .iter()
                .copied()
                .find(|known| *known == klassic_syntax::written_name(name)),
            _ => None,
        })
        .collect()
}

fn is_declared(ty: &Type) -> bool {
    matches!(ty, Type::Record(..) | Type::Enum(..) | Type::Named(_))
}

/// What to add to the message that a type has no such operator.
pub(super) fn hint(ty: &Type, op: BinaryOp) -> String {
    match method_of(op) {
        Some(method) if is_declared(ty) => {
            format!(" -- an extension method `{method}` for it would be used here")
        }
        _ => String::new(),
    }
}

impl TypeChecker {
    /// Whether an operator on a value of type `ty` stands for `method`.
    pub(super) fn has_operator(&self, ty: &Type, method: &str, span: Span) -> bool {
        let ty = self.resolve(ty);
        is_declared(&ty)
            && super::dispatch_key_for_type(&ty).is_some_and(|key| {
                let name = self.private_methods.visible_name(method, &key, span);
                resolve_user_extension_method_type(&ty, name).is_some()
            })
    }

    /// Whether an operator on a value of unknown type waits for that type: the
    /// program has a type with its own `method`. What it needs is a constraint
    /// of the function around it, as the methods called on such a value are.
    pub(super) fn leave_operator_open(&mut self, ty: &Type, method: &str, span: Span) -> bool {
        // The methods of the library are generic by its type classes.
        if self.in_extension || !self.own_operators.contains(method) {
            return false;
        }
        let used = Type::Function(Vec::new(), Box::new(ty.clone()));
        self.require_member(ty.clone(), &format!("{OPERATOR}{method}"), used, span);
        true
    }

    /// The type of an operator that was left open is known now.
    pub(super) fn solve_open_operator(
        &mut self,
        ty: &Type,
        method: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let ty = self.resolve(ty);
        if self.has_operator(&ty, method, span) {
            let receiver = super::dispatch_key_for_type(&ty).unwrap_or_default();
            let selected = self.private_methods.visible_name(method, &receiver, span);
            self.reached_operators.insert(selected.to_owned());
            self.operator_sites.push((span, selected.to_owned()));
            let found = self.member_type(&ty, method, span, false)?;
            self.select_method(None);
            let result = if method == COMPARE {
                Type::Int
            } else {
                ty.clone()
            };
            let params = if method == NEGATE { vec![] } else { vec![ty] };
            self.unify(
                self.resolve(&found),
                Type::Function(params, Box::new(result)),
                span,
            )?;
            return Ok(());
        }
        let is_known = method == COMPARE
            || ty.is_numeric()
            || ty.is_dynamic_like()
            || matches!(ty, Type::Var(_))
            || method == "plus" && matches!(ty, Type::String | Type::List(_));
        if is_known {
            return Ok(());
        }
        let class = class_of(method);
        let shown = display_type(&ty);
        let hint = if is_declared(&ty) {
            format!(" -- an extension method `{method}` for it would be used here")
        } else {
            String::new()
        };
        Err(type_error(
            span,
            format!("missing instance for {class}<{shown}>{hint}"),
        ))
    }

    /// The type of `lhs op rhs` if the operator stands for a method.
    pub(super) fn infer_own_operator(
        &mut self,
        left: &Type,
        op: BinaryOp,
        rhs: &Expr,
        right: &Type,
        expr: &Expr,
    ) -> Result<Option<Type>, Diagnostic> {
        let Some(method) = method_of(op) else {
            return Ok(None);
        };
        let span = expr.span();
        // `(a) => a + one`, where nothing says yet what `a` is.
        if matches!(self.resolve(left), Type::Var(_)) && self.has_operator(right, method, span) {
            self.unify(left.clone(), right.clone(), span)?;
        }
        if !self.has_operator(left, method, span) {
            return Ok(None);
        }
        let Type::Function(params, result) = self.own_operator(left, method, expr)? else {
            return Ok(None);
        };
        let [param] = params.as_slice() else {
            return Err(type_error(
                span,
                format!(
                    "the operator needs a method `{method}` with one parameter, but that of {} has {}",
                    display_type(&self.resolve(left)),
                    params.len()
                ),
            ));
        };
        let right = self.fit(rhs, right.clone(), param)?;
        self.enforce_assignable(param.clone(), right, rhs.span())?;
        if method != COMPARE {
            return Ok(Some(self.resolve(&result)));
        }
        self.unify(Type::Int, *result, span)?;
        Ok(Some(Type::Bool))
    }

    /// The type of `-operand` if it stands for a method.
    pub(super) fn infer_own_negation(
        &mut self,
        operand: &Type,
        expr: &Expr,
    ) -> Result<Option<Type>, Diagnostic> {
        if !self.has_operator(operand, NEGATE, expr.span()) {
            return Ok(None);
        }
        match self.own_operator(operand, NEGATE, expr)? {
            Type::Function(params, result) if params.is_empty() => Ok(Some(self.resolve(&result))),
            _ => Err(type_error(
                expr.span(),
                format!("the operator needs a method `{NEGATE}` without parameters"),
            )),
        }
    }

    /// The type of the method that the operator `expr` stands for.
    fn own_operator(
        &mut self,
        receiver: &Type,
        method: &'static str,
        expr: &Expr,
    ) -> Result<Type, Diagnostic> {
        let ty = self.member_type(receiver, method, expr.span(), true)?;
        self.select_method(None);
        if let Some(calls) = &mut self.method_calls {
            calls.operators.insert(key(expr), method);
        }
        Ok(self.resolve(&ty))
    }
}

/// Write the operators found as calls of their methods.
pub(super) fn replace(expr: &mut Expr, found: &HashMap<usize, &'static str>) {
    if found.is_empty() {
        return;
    }
    let method = found.get(&key(expr)).copied();
    expr.for_each_child_mut(&mut |child| replace(child, found));
    let Some(method) = method else {
        return;
    };
    let span = expr.span();
    let taken = std::mem::replace(expr, Expr::Unit { span });
    *expr = match taken {
        Expr::Unary {
            op: UnaryOp::Minus,
            expr: operand,
            ..
        } => method_call(operand, method, Vec::new(), span),
        Expr::Binary { lhs, op, rhs, .. } => {
            let call = method_call(lhs, method, vec![*rhs], span);
            if method != COMPARE {
                call
            } else {
                Expr::Binary {
                    lhs: Box::new(call),
                    op,
                    rhs: Box::new(super::numeric::int(0, span)),
                    span,
                }
            }
        }
        other => other,
    };
}

fn method_call(receiver: Box<Expr>, method: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::FieldAccess {
            target: receiver,
            field: method.to_string(),
            span,
        }),
        arguments,
        span,
    }
}
