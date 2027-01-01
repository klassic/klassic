//! Select operator instances before lowering to class calls. Built-in
//! selections keep the original expression for direct code generation.
//! Legacy extensions can also supply a method during type inference.

use klassic_span::collections::{HashMap, HashSet};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{BinaryOp, Expr, UnaryOp};

use super::numeric::key;
use super::{Constraint, free_vars};

#[derive(Clone)]
pub(super) enum Dispatch {
    Extension(&'static str),
    Class(&'static str),
    Dot(String),
    Range,
    Index(&'static str),
}

pub(super) fn binary(op: BinaryOp) -> Option<(&'static str, &'static str)> {
    use BinaryOp::*;
    Some(match op {
        Add => ("Add", "add"),
        Subtract => ("Sub", "sub"),
        Multiply => ("Mul", "mul"),
        Divide => ("Div", "div"),
        Remainder => ("Rem", "rem"),
        BitAnd => ("BitAnd", "bitAnd"),
        BitOr => ("BitOr", "bitOr"),
        BitXor => ("BitXor", "bitXor"),
        ShiftLeft => ("ShiftLeft", "shiftLeft"),
        ShiftRight => ("ShiftRight", "shiftRight"),
        Less | LessEqual | Greater | GreaterEqual => ("Compare", "compare"),
        _ => return None,
    })
}

pub(super) fn active_classes(expressions: &[Expr], active: &mut HashSet<&'static str>) {
    if expressions.iter().any(|e| {
        matches!(e,Expr::InstanceDeclaration{for_type_annotation:t,..}
        if t.operator.as_ref().is_some_and(|op|op.implementation.contains("$operator")))
    }) {
        active.insert("dot");
    }
    for e in expressions {
        match e {
            Expr::InstanceDeclaration {
                for_type_annotation,
                ..
            } if !for_type_annotation.primitive => {}
            Expr::DefDecl { details, .. } if !details.constraints.is_empty() => {}
            Expr::ExtensionDeclaration { methods, .. } => {
                active_classes(methods, active);
                continue;
            }
            _ => continue,
        }
        active.extend([
            "Add",
            "Sub",
            "Mul",
            "Div",
            "Rem",
            "BitAnd",
            "BitOr",
            "BitXor",
            "ShiftLeft",
            "ShiftRight",
            "Neg",
            "Compare",
            "Index",
        ]);
        break;
    }
}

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

    pub(super) fn has_integral_bound(&self, ty: &Type) -> bool {
        self.promised.iter().any(|c| {
            c.class_name == "Integral" && self.resolve(&c.arguments[0]) == self.resolve(ty)
        })
    }

    pub(super) fn index_operator(
        &mut self,
        expr: &Expr,
        callee: &Expr,
        arguments: &[Expr],
    ) -> Result<Option<Type>, Diagnostic> {
        let Expr::Identifier { name, .. } = callee else {
            return Ok(None);
        };
        let (class, method) = match (name.as_str(), arguments.len()) {
            ("Array#get", 2) => ("Index", "get"),
            ("Array#set", 3) => ("IndexSet", "set"),
            _ => return Ok(None),
        };
        if !self.typeclasses.contains_key(class)
            || (!self.promised.iter().any(|c| c.class_name == class)
                && !self.instances.iter().any(|i| {
                    !i.primitive && matches!(i.provided.class_name.as_str(), "Index" | "IndexSet")
                }))
        {
            return Ok(None);
        }
        let mut args = Vec::new();
        for arg in arguments {
            let ty = self.infer_expr(arg)?;
            args.push(self.resolve(&ty));
        }
        let known = self
            .promised
            .iter()
            .any(|c| c.class_name == class && self.resolve_constraint(c).arguments == args);
        if !known {
            let bound = Constraint::of_class(class, args.clone());
            match self.selected_instance(&bound, expr.span()) {
                Some((_, i)) if i.primitive => return Ok(None),
                None if is_declared(&args[0])
                    && !matches!(&args[0],Type::Enum(name,_) if name==super::ARRAY) =>
                {
                    let given = args.iter().map(display_type).collect::<Vec<_>>().join(", ");
                    return Err(type_error(
                        expr.span(),
                        format!("missing or ambiguous instance for {class}<{given}>"),
                    ));
                }
                None => return Ok(None),
                _ => {}
            }
        }
        self.method_calls
            .as_mut()
            .unwrap()
            .operators
            .insert(key(expr), Dispatch::Index(method));
        Ok(Some(if class == "IndexSet" {
            Type::Unit
        } else {
            self.resolve(&Type::Applied(
                Box::new(Type::Named(format!("{class}.Output"))),
                args,
            ))
        }))
    }

    pub(super) fn dot_operator(
        &mut self,
        expr: &Expr,
        callee: &Expr,
        arguments: &[Expr],
    ) -> Result<Option<Type>, Diagnostic> {
        let Expr::FieldAccess { field, target, .. } = callee else {
            return Ok(None);
        };
        let Some(class) = self
            .instances
            .iter()
            .find(|i| {
                i.operator
                    .as_ref()
                    .is_some_and(|o| o.method == *field && o.implementation.contains("$operator"))
            })
            .map(|i| i.provided.class_name.clone())
        else {
            return Ok(None);
        };
        let mut args = vec![self.infer_expr(target)?];
        for arg in arguments {
            args.push(self.infer_expr(arg)?);
        }
        if matches!(class.as_str(), "Index" | "IndexSet") {
            let end = args.len() - usize::from(class == "IndexSet");
            if end <= 1 {
                return Ok(None);
            }
            let key = klassic_syntax::index_key(args.drain(1..end).collect(), |parts| {
                Type::Enum(format!("__Tuple{}", parts.len()), parts)
            });
            args.insert(1, key);
        }
        let bound = Constraint::of_class(&class, args.iter().map(|t| self.resolve(t)).collect());
        let Some((_, instance)) = self.selected_instance(&bound, expr.span()) else {
            return Ok(None);
        };
        if instance
            .operator
            .as_ref()
            .is_none_or(|op| op.method != *field)
        {
            return Ok(None);
        }
        let method = self.typeclasses[&class].methods[0].name.clone();
        self.method_calls
            .as_mut()
            .unwrap()
            .operators
            .insert(key(expr), Dispatch::Dot(method));
        Ok(Some(if class == "Compare" {
            Type::Int
        } else if class == "IndexSet" {
            Type::Unit
        } else {
            self.resolve(&Type::Applied(
                Box::new(Type::Named(format!("{class}.Output"))),
                bound.arguments,
            ))
        }))
    }

    /// Preserve the operand order. During call arrangement, turn the operation
    /// into an ordinary class call so the checked unit records its evidence.
    fn operator_class(
        &mut self,
        class: &str,
        method: &'static str,
        args: Vec<Type>,
        expr: &Expr,
    ) -> Option<Type> {
        if self.method_calls.is_none() || !self.typeclasses.contains_key(class) {
            return None;
        }
        let args: Vec<_> = args.iter().map(|a| self.resolve(a)).collect();
        let known = self
            .promised
            .iter()
            .any(|c| c.class_name == class && self.resolve_constraint(c).arguments == args);
        if !known {
            if args.iter().any(|a| !free_vars(a).is_empty()) {
                return None;
            }
            if !self
                .instances
                .iter()
                .any(|i| !i.primitive && i.provided.class_name == class)
            {
                return None;
            }
            let required = Constraint::of_class(class, args.clone());
            let candidates = self.viable_instances(&required, expr.span(), &[]);
            if candidates.is_empty() {
                return None;
            }
            // Let the ordinary class call report competing candidates.
            if let Some((_, chosen)) = super::most_specific(&candidates) {
                if chosen.primitive {
                    return None;
                }
                // An inferred operation can be revisited after specialization.
                // Call the selected concrete extension directly when its spelling
                // names that unique implementation.
                if chosen.parameters.is_empty()
                    && !args.contains(&Type::String)
                    && chosen.operator.as_ref().is_some_and(|o| {
                        o.implementation == o.method
                            && matches!(
                                o.method.as_str(),
                                "plus"
                                    | "times"
                                    | "minus"
                                    | "dividedBy"
                                    | "remainder"
                                    | "negate"
                                    | "compare"
                            )
                    })
                    && self.has_operator(
                        &args[0],
                        chosen.operator.as_ref()?.method.as_str(),
                        expr.span(),
                    )
                {
                    return None;
                }
            }
        }
        self.method_calls
            .as_mut()?
            .operators
            .insert(key(expr), Dispatch::Class(method));
        if class == "Compare" {
            return Some(Type::Bool);
        }
        Some(self.resolve(&Type::Applied(
            Box::new(Type::Named(format!("{class}.Output"))),
            args,
        )))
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
        if let Some((class, method)) = binary(op)
            && let Some(ty) =
                self.operator_class(class, method, vec![left.clone(), right.clone()], expr)
        {
            return Ok(Some(ty));
        }
        // A non-matching legacy plus method must not shadow text concatenation.
        if op == BinaryOp::Add
            && (self.resolve(left) == Type::String || self.resolve(right) == Type::String)
        {
            return Ok(None);
        }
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
        if let Some(ty) = self.operator_class("Neg", "neg", vec![operand.clone()], expr) {
            return Ok(Some(ty));
        }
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
            calls
                .operators
                .insert(key(expr), Dispatch::Extension(method));
        }
        Ok(self.resolve(&ty))
    }
}

/// Write the operators found as calls of their methods.
pub(super) fn replace(expr: &mut Expr, found: &HashMap<usize, Dispatch>) {
    if found.is_empty() {
        return;
    }
    let method = found.get(&key(expr)).cloned();
    expr.for_each_child_mut(&mut |child| replace(child, found));
    let Some(method) = method else {
        return;
    };
    let span = expr.span();
    let taken = std::mem::replace(expr, Expr::Unit { span });
    *expr = match taken {
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => range_loop(binding, *iterable, *body, span),
        Expr::Call {
            callee,
            mut arguments,
            ..
        } => {
            if let Dispatch::Index(name) = method {
                *expr = Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(Expr::Identifier {
                        name: name.to_string(),
                        span,
                    }),
                    arguments,
                    span,
                };
                return;
            }
            let Dispatch::Dot(name) = method else {
                unreachable!()
            };
            if matches!(name.as_str(), "get" | "set") {
                let end = arguments.len() - usize::from(name == "set");
                let key = klassic_syntax::key_expression(arguments.drain(..end).collect(), span);
                arguments.insert(0, key);
            }
            let Expr::FieldAccess { target, .. } = *callee else {
                unreachable!()
            };
            arguments.insert(0, *target);
            Expr::Call {
                type_args: Default::default(),
                callee: Box::new(Expr::Identifier { name, span }),
                arguments,
                span,
            }
        }
        Expr::Unary {
            op: UnaryOp::Minus,
            expr: operand,
            ..
        } => method_call(operand, method, Vec::new(), span),
        Expr::Binary { lhs, op, rhs, .. } => {
            let call = method_call(lhs, method.clone(), vec![*rhs], span);
            if !matches!(
                method,
                Dispatch::Class(COMPARE) | Dispatch::Extension(COMPARE)
            ) {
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

fn method_call(
    receiver: Box<Expr>,
    dispatch: Dispatch,
    mut arguments: Vec<Expr>,
    span: Span,
) -> Expr {
    let callee = match dispatch {
        Dispatch::Dot(_) | Dispatch::Index(_) | Dispatch::Range => unreachable!(),
        Dispatch::Class(method) => {
            arguments.insert(0, *receiver);
            Expr::Identifier {
                name: method.into(),
                span,
            }
        }
        Dispatch::Extension(method) => Expr::FieldAccess {
            target: receiver,
            field: method.into(),
            span,
        },
    };
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(callee),
        arguments,
        span,
    }
}

// Advance before the body so continue and break keep their usual meaning.
// The private locals keep both the range and each bound single-evaluation.
fn range_loop(binding: String, iterable: Expr, body: Expr, span: Span) -> Expr {
    let id = |name: &str| Expr::Identifier {
        name: name.into(),
        span,
    };
    let var = |name: &str, value, mutable| Expr::VarDecl {
        name: name.into(),
        value: Box::new(value),
        annotation: None,
        mutable,
        span,
    };
    let call = |name: &str, arguments| Expr::Call {
        callee: Box::new(id(name)),
        arguments,
        type_args: Default::default(),
        span,
    };
    let block = |expressions| Expr::Block { expressions, span };
    let source = "$range";
    let cursor = "$cursor";
    let step = Expr::FieldAccess {
        target: Box::new(id(source)),
        field: "step".into(),
        span,
    };
    let next = Expr::Binary {
        lhs: Box::new(id(cursor)),
        op: BinaryOp::Add,
        rhs: Box::new(step),
        span,
    };
    let increment = Expr::Assign {
        name: cursor.into(),
        value: Box::new(next),
        span,
    };
    let each = var(&binding, call("int", vec![id(cursor)]), false);
    block(vec![
        var(source, iterable, false),
        var(cursor, call("__rangeStart", vec![id(source)]), true),
        Expr::While {
            condition: Box::new(call("__rangeHas", vec![id(source), id(cursor)])),
            body: Box::new(block(vec![each, increment, body])),
            span,
        },
    ])
}
