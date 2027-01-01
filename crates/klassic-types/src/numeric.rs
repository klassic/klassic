//! The numeric types, and their lowering to the two kinds the backends know.
//!
//! Klassic has `Int8` .. `Int64`, `UInt8` .. `UInt64`, `Float32` and
//! `Float64`, with the aliases `Byte` = `UInt8`, `Int` = `Int32`, `Long` =
//! `Int64`, `Float` = `Float32` and `Double` = `Float64`. The backends keep
//! every number in one 64-bit word and tell only two kinds apart: a signed
//! integer whose plain arithmetic is checked as `Int32`, and a `Float64`.
//! [`lower`] rewrites a checked program to those two:
//!
//! - an integer is its value, sign- or zero-extended; a `UInt64` is its bits;
//! - a `Float32` is the `Float64` of the same value, rounded after every
//!   operation. Rounding a `Float64` result of `+ - * /` over `Float32`
//!   operands once more gives the correctly rounded `Float32` result, because
//!   53 bits are more than twice 24 plus two;
//! - arithmetic on the other integer types becomes 64-bit arithmetic with an
//!   explicit range check, and every conversion becomes explicit;
//! - showing a `UInt64` or a `Float32`, alone or inside a collection, record
//!   or enum, becomes an explicit conversion to `String`, since the word alone
//!   no longer says how to print it.
//!
//! The lowering reads the type of each expression off the checker, so a
//! generic body must first be copied per numeric type it is used at
//! (`klassic_native::monomorphize`), and extension and type class methods on
//! these types must be resolved to plain functions ([`resolve_dispatch`]).

use super::*;
use klassic_syntax::{
    ArithOp, BinaryOp, DefDetails, MatchArm, NarrowKind, Pattern, ShiftKind, UnaryOp,
};

/// Every spelling of a numeric type. The first one listed for a type is the
/// one diagnostics use.
const NAMES: &[(&str, Type)] = &[
    ("Int", Type::Int),
    ("Int32", Type::Int),
    ("Double", Type::Double),
    ("Float64", Type::Double),
    ("Long", Type::Int64),
    ("Int64", Type::Int64),
    ("Byte", Type::UInt8),
    ("UInt8", Type::UInt8),
    ("Float", Type::Float32),
    ("Float32", Type::Float32),
    ("Int8", Type::Int8),
    ("Int16", Type::Int16),
    ("UInt16", Type::UInt16),
    ("UInt32", Type::UInt32),
    ("UInt64", Type::UInt64),
];

/// The conversion functions. Each takes any numeric type; an integer result
/// that cannot hold the value is an `integer overflow` error, and a fraction
/// is dropped.
const CONVERSIONS: &[(&str, Type)] = &[
    ("int8", Type::Int8),
    ("int16", Type::Int16),
    ("int32", Type::Int),
    ("int64", Type::Int64),
    ("uint8", Type::UInt8),
    ("uint16", Type::UInt16),
    ("uint32", Type::UInt32),
    ("uint64", Type::UInt64),
    ("float32", Type::Float32),
    ("float64", Type::Double),
    ("byte", Type::UInt8),
    ("int", Type::Int),
    ("long", Type::Int64),
    ("float", Type::Float32),
    ("double", Type::Double),
];

/// Prefix of the name an expression the lowering cannot express is replaced
/// by. A backend that reaches such an identifier reports the rest of the name
/// as an unsupported feature; one inside a function that is never called does
/// no harm.
pub const UNSUPPORTED_PREFIX: &str = "__unsupported:";

pub(crate) fn type_named(name: &str) -> Option<Type> {
    NAMES
        .iter()
        .find(|(spelling, _)| *spelling == name)
        .map(|(_, ty)| ty.clone())
}

/// The name diagnostics use for a numeric type.
pub(crate) fn type_name(ty: &Type) -> Option<&'static str> {
    NAMES
        .iter()
        .find(|(_, named)| named == ty)
        .map(|(spelling, _)| *spelling)
}

/// `Int` for `Int32` and the like, and any other name as it is.
pub fn usual_type_name(name: &str) -> &str {
    type_named(name)
        .and_then(|ty| type_name(&ty))
        .unwrap_or(name)
}

/// The inclusive value range of an integer type.
pub(crate) fn int_range(ty: &Type) -> Option<(i128, i128)> {
    Some(match ty {
        Type::Int8 => (i8::MIN.into(), i8::MAX.into()),
        Type::Int16 => (i16::MIN.into(), i16::MAX.into()),
        Type::Int => (i32::MIN.into(), i32::MAX.into()),
        Type::Int64 => (i64::MIN.into(), i64::MAX.into()),
        Type::UInt8 => (0, u8::MAX.into()),
        Type::UInt16 => (0, u16::MAX.into()),
        Type::UInt32 => (0, u32::MAX.into()),
        Type::UInt64 => (0, u64::MAX.into()),
        _ => return None,
    })
}

pub(crate) fn is_unsigned(ty: &Type) -> bool {
    int_range(ty).is_some_and(|(min, _)| min == 0)
}

/// A numeric type other than the backends' own two.
fn is_sized(ty: &Type) -> bool {
    ty.is_numeric() && !matches!(ty, Type::Int | Type::Double)
}

/// A type the backends would print wrongly from its word.
fn needs_own_display(ty: &Type) -> bool {
    matches!(ty, Type::UInt64 | Type::Float32)
}

/// Types of expressions, keyed by address. The checker borrows the program
/// for as long as the addresses are used, and the lowering edits it in place,
/// so an address keeps naming the same slot.
#[derive(Default)]
pub(super) struct NodeInfo {
    types: HashMap<usize, Type>,
    /// Literal expressions given a type by their context.
    adapted: HashMap<usize, Type>,
    /// Identifiers that name a builtin rather than a program's binding.
    builtins: HashSet<usize>,
    /// Identifiers that name a method of a type class.
    class_methods: HashSet<usize>,
    /// What may be null by its declaration and is not at this place.
    present: HashSet<usize>,
    /// Unsuffixed integer literals: value (negated under a unary minus) and
    /// where to report one no context gave a wider type.
    literals: HashMap<usize, (i128, Span)>,
}

pub(super) fn key(expr: &Expr) -> usize {
    std::ptr::from_ref(expr) as usize
}

impl NodeInfo {
    // These flags are indexed by address within one checker. A persistent
    // unit stores them in expression traversal order instead.
    pub(super) fn flags(&self, expr: &Expr) -> u8 {
        let at = key(expr);
        u8::from(self.builtins.contains(&at))
            | u8::from(self.class_methods.contains(&at)) << 1
            | u8::from(self.present.contains(&at)) << 2
            | u8::from(self.adapted.contains_key(&at)) << 3
    }

    pub(super) fn restore(&mut self, expr: &Expr, ty: Option<Type>, flags: u8) {
        self.forget_one(expr);
        if let Some(ty) = ty {
            if flags & 8 != 0 {
                self.adapted.insert(key(expr), ty);
            } else {
                self.types.insert(key(expr), ty);
            }
        }
        if flags & 1 != 0 {
            self.mark_builtin(expr);
        }
        if flags & 2 != 0 {
            self.mark_class_method(expr);
        }
        if flags & 4 != 0 {
            self.mark_present(expr);
        }
    }

    pub(super) fn record(&mut self, expr: &Expr, ty: &Type) {
        self.types.insert(key(expr), ty.clone());
        if let Expr::Int {
            value,
            kind: IntLiteralKind::Int,
            span,
        } = expr
        {
            self.literals.insert(key(expr), (i128::from(*value), *span));
        }
    }

    /// `block` declares a variable for the value of type `ty` that was in its
    /// place, and answers it.
    pub(super) fn declare_value(&mut self, block: &Expr, ty: &Type) {
        let Expr::Block { expressions, .. } = block else {
            return;
        };
        for expression in expressions {
            self.record_new(expression, &Type::Unit);
            match expression {
                Expr::VarDecl { value, .. } => self.record_new(value, ty),
                name => self.record_new(name, ty),
            }
        }
    }

    /// Forget what is known about `expr`, which is checked again, or about
    /// what was at its address before.
    pub(super) fn forget(&mut self, expr: &Expr) {
        self.forget_one(expr);
        expr.for_each_child(&mut |child| self.forget(child));
    }

    fn forget_one(&mut self, expr: &Expr) {
        let key = key(expr);
        self.types.remove(&key);
        self.adapted.remove(&key);
        self.literals.remove(&key);
        self.builtins.remove(&key);
        self.class_methods.remove(&key);
        self.present.remove(&key);
    }

    /// Like `record`, at an address where another expression may have been.
    pub(super) fn record_new(&mut self, expr: &Expr, ty: &Type) {
        self.forget_one(expr);
        self.types.insert(key(expr), ty.clone());
    }

    pub(super) fn mark_builtin(&mut self, expr: &Expr) {
        self.builtins.insert(key(expr));
    }

    pub(super) fn mark_class_method(&mut self, expr: &Expr) {
        self.class_methods.insert(key(expr));
    }

    pub(super) fn mark_present(&mut self, expr: &Expr) {
        self.present.insert(key(expr));
    }

    pub(super) fn negate_literal(&mut self, expr: &Expr) {
        if let Some((value, _)) = self.literals.get_mut(&key(expr)) {
            *value = -*value;
        }
    }

    fn get(&self, expr: &Expr) -> Option<&Type> {
        self.adapted
            .get(&key(expr))
            .or_else(|| self.types.get(&key(expr)))
    }
}

impl TypeChecker {
    /// What the lowering reads about `expr`, to compare two checks.
    #[cfg(debug_assertions)]
    pub(super) fn facts_at(&self, expr: &Expr) -> (Option<String>, bool, [bool; 3]) {
        let (nodes, key) = (&self.numeric, key(expr));
        (
            self.node_type(expr)
                .map(|ty| concrete_annotation(&ty).unwrap_or_else(|| "open".to_owned())),
            nodes.adapted.contains_key(&key),
            [&nodes.builtins, &nodes.class_methods, &nodes.present]
                .map(|marked| marked.contains(&key)),
        )
    }

    pub(super) fn install_numeric_conversions(&mut self) {
        for (name, ty) in CONVERSIONS {
            self.declare_mono(
                (*name).to_string(),
                false,
                Type::Function(vec![Type::Dynamic], Box::new(ty.clone())),
            );
        }
        for (name, params, result) in [
            ("String#parseLong", vec![Type::String], Type::Int64),
            ("String#isLong", vec![Type::String], Type::Bool),
        ] {
            self.declare_mono(
                name.to_string(),
                false,
                Type::Function(params, Box::new(result)),
            );
        }
    }

    pub(super) fn node_type(&self, expr: &Expr) -> Option<Type> {
        // A private associated type is visible at the original expression,
        // independently of which other definitions were rechecked last.
        let ty = self.numeric.get(expr)?;
        let previous = self.projection_site.replace(Some(expr.span()));
        let result = self.resolve(ty);
        self.projection_site.set(previous);
        Some(result)
    }

    /// Whether `pred` holds for `ty` or a type a value of it can contain.
    pub(super) fn mentions(&self, ty: &Type, pred: fn(&Type) -> bool) -> bool {
        if is_settled(ty) {
            self.mentions_within(ty, pred, &mut Vec::new())
        } else {
            self.mentions_within(&self.resolve(ty), pred, &mut Vec::new())
        }
    }

    /// The same for a type that is resolved already, but for the declared types
    /// in `seen`.
    fn mentions_within(&self, ty: &Type, pred: fn(&Type) -> bool, seen: &mut Vec<String>) -> bool {
        if pred(ty) {
            return true;
        }
        match ty {
            Type::List(inner)
            | Type::Set(inner)
            | Type::Nullable(inner)
            | Type::StructuralRecord(inner) => self.mentions_within(inner, pred, seen),
            Type::Map(key, value) => {
                self.mentions_within(key, pred, seen) || self.mentions_within(value, pred, seen)
            }
            Type::RowExtend(_, field, rest) => {
                self.mentions_within(field, pred, seen) || self.mentions_within(rest, pred, seen)
            }
            Type::Function(params, result) => {
                params
                    .iter()
                    .any(|param| self.mentions_within(param, pred, seen))
                    || self.mentions_within(result, pred, seen)
            }
            Type::Applied(head, args) => {
                self.mentions_within(head, pred, seen)
                    || args.iter().any(|arg| self.mentions_within(arg, pred, seen))
            }
            Type::Record(name, args) | Type::Enum(name, args) => {
                if args.iter().any(|arg| self.mentions_within(arg, pred, seen)) {
                    return true;
                }
                if seen.contains(name) {
                    return false;
                }
                seen.push(name.clone());
                let fields: Vec<Type> = if matches!(ty, Type::Enum(_, _)) {
                    self.enum_schemas
                        .get(name)
                        .into_iter()
                        .flat_map(|schema| &schema.variants)
                        .flat_map(|(_, fields)| fields.clone())
                        .collect()
                } else {
                    self.record_schemas
                        .get(name)
                        .into_iter()
                        .flat_map(|schema| &schema.fields)
                        .map(|(_, field)| field.clone())
                        .collect()
                };
                fields
                    .iter()
                    .any(|field| self.mentions_within(&self.resolve(field), pred, seen))
            }
            _ => false,
        }
    }

    /// Whether a value of the type can have an array inside.
    pub(crate) fn holds_array(&self, ty: &Type) -> bool {
        self.mentions(
            ty,
            |ty| matches!(ty, Type::Enum(name, _) if name == crate::ARRAY),
        )
    }

    /// Whether part of `ty` is not known.
    fn is_open(&self, ty: &Type) -> bool {
        match self.resolve(ty) {
            Type::Var(_) | Type::RowVar(_) | Type::Generic(_) | Type::Dynamic | Type::Null => true,
            Type::List(inner)
            | Type::Set(inner)
            | Type::Nullable(inner)
            | Type::StructuralRecord(inner) => self.is_open(&inner),
            Type::Map(first, second) | Type::RowExtend(_, first, second) => {
                self.is_open(&first) || self.is_open(&second)
            }
            Type::Function(params, result) => {
                params.iter().any(|param| self.is_open(param)) || self.is_open(&result)
            }
            Type::Applied(head, args) => {
                self.is_open(&head) || args.iter().any(|arg| self.is_open(arg))
            }
            Type::Record(_, args) | Type::Enum(_, args) => args.iter().any(|arg| self.is_open(arg)),
            _ => false,
        }
    }

    /// Whether only the result of a class method tells which of several
    /// instances a call means. The generator goes by the arguments.
    fn chosen_by_result(&self, name: &str) -> bool {
        self.typeclasses.iter().any(|(class, info)| {
            info.methods.iter().any(|method| {
                let Type::Function(params, _) = &method.ty else {
                    return false;
                };
                let mut mentioned = Vec::new();
                for param in params {
                    collect_generics(param, &mut mentioned);
                }
                method.name == name
                    && !info
                        .type_params
                        .iter()
                        .any(|param| mentioned.contains(param))
            }) && self
                .instances
                .iter()
                .filter(|instance| instance.provided.class_name == *class)
                .count()
                > 1
        })
    }

    /// A class parameter may be absent from the method type. Preserve the
    /// explicit application in that case, including when restoring a .klo.
    pub(super) fn explicit_obligation(&self, call: &Expr) -> Option<Constraint> {
        let Expr::Call {
            callee, type_args, ..
        } = call
        else {
            return None;
        };
        if type_args.is_empty() || !self.numeric.class_methods.contains(&key(callee)) {
            return None;
        }
        let Expr::Identifier { name, .. } = &**callee else {
            return None;
        };
        let binding = self
            .overloaded_methods
            .get(name)
            .or_else(|| self.lookup(name))?;
        let class = &binding.constraints.first()?.class_name;
        if self
            .class_arguments(class, name, &self.node_type(callee)?)
            .is_some()
        {
            return None;
        }
        let args = type_args
            .iter()
            .map(|arg| self.normalize_constraint_type(parse_schema_type_annotation(&arg.text, &[])))
            .collect();
        Some(Constraint::of_class(class, args))
    }

    /// The types that a type class method is about where it is used as a
    /// function of the type `used`: what stands for the parameters of its
    /// class.
    pub(super) fn class_arguments(
        &self,
        class_name: &str,
        method: &str,
        used: &Type,
    ) -> Option<Vec<Type>> {
        let class = self.typeclasses.get(class_name)?;
        let method = class.methods.iter().find(|found| found.name == method)?;
        let mut found = HashMap::default();
        match_generics(&method.ty, used, &mut found);
        class
            .type_params
            .iter()
            .map(|param| found.remove(param))
            .collect()
    }

    pub(super) fn mentions_sized_type(&self, ty: &Type) -> bool {
        self.mentions(ty, is_sized)
    }

    /// An integer literal pattern takes its scrutinee's integer type.
    pub(super) fn check_integer_pattern(
        &mut self,
        scrutinee: &Type,
        value: i64,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let resolved = self.resolve(scrutinee);
        let ty = if resolved.is_integral() {
            resolved
        } else {
            self.unify(resolved, Type::Int, span)?;
            Type::Int
        };
        check_literal_range(i128::from(value), &ty, span)
    }

    /// Give `expr` the type `expected` when it is built only from unsuffixed
    /// literals that `expected` can hold, and return its resulting type.
    pub(super) fn fit(
        &mut self,
        expr: &Expr,
        actual: Type,
        expected: &Type,
    ) -> Result<Type, Diagnostic> {
        self.reject_null_elements(expr, &self.resolve(expected))?;
        self.fit_undeclared(expr, actual, expected)
    }

    /// The same where nothing says that `expected` is the type: null can still
    /// make it that of a value that may be null.
    fn fit_undeclared(
        &mut self,
        expr: &Expr,
        actual: Type,
        expected: &Type,
    ) -> Result<Type, Diagnostic> {
        let expected = self.resolve(expected);
        let actual = self.resolve(&actual);
        // What an operator answers is never null, whatever its type will be.
        if let (Type::Var(_), Type::Nullable(present), Expr::Binary { .. } | Expr::Unary { .. }) =
            (&actual, &expected, expr)
        {
            return self.unify(actual, (**present).clone(), expr.span());
        }
        if actual == expected || !self.can_adapt(expr, &expected) {
            return Ok(actual);
        }
        self.adapt(expr, &expected)?;
        Ok(match actual {
            Type::Nullable(_) => expected,
            // The value is there, wherever it goes.
            _ => without_null(&expected).clone(),
        })
    }

    /// Like `fit`, for two expressions of which neither is the declared one.
    /// `Int` next to `Double` stays as it is: that pair widens at run time.
    pub(super) fn fit_sibling(
        &mut self,
        expr: &Expr,
        actual: Type,
        other: &Type,
    ) -> Result<Type, Diagnostic> {
        if self.mentions_sized_type(other) {
            self.fit_undeclared(expr, actual, other)
        } else {
            Ok(actual)
        }
    }

    pub(super) fn infer_siblings<'a>(
        &mut self,
        elements: impl Iterator<Item = &'a Expr>,
    ) -> Result<Vec<(&'a Expr, Type)>, Diagnostic> {
        let mut inferred = Vec::new();
        for element in elements {
            inferred.push((element, self.infer_expr(element)?));
        }
        self.fit_siblings(inferred)
    }

    pub(super) fn fit_siblings<'a>(
        &mut self,
        siblings: Vec<(&'a Expr, Type)>,
    ) -> Result<Vec<(&'a Expr, Type)>, Diagnostic> {
        let Some(target) = siblings
            .iter()
            .map(|(_, ty)| self.resolve(ty))
            .find(|ty| self.mentions_sized_type(ty))
        else {
            return Ok(siblings);
        };
        siblings
            .into_iter()
            .map(|(expr, ty)| Ok((expr, self.fit_undeclared(expr, ty, &target)?)))
            .collect()
    }

    fn can_adapt(&self, expr: &Expr, target: &Type) -> bool {
        if self.node_type(expr).as_ref() == Some(target) {
            return true;
        }
        let may_be_null = matches!(target, Type::Nullable(_));
        let whole = target;
        let target = without_null(target);
        match expr {
            Expr::Null { .. } => may_be_null,
            Expr::Int {
                kind: IntLiteralKind::Int,
                ..
            } => target.is_numeric(),
            Expr::Double {
                kind: FloatLiteralKind::Double,
                ..
            } => matches!(target, Type::Float32 | Type::Double),
            Expr::Unary {
                op: UnaryOp::Plus | UnaryOp::Minus,
                expr,
                ..
            } => target.is_numeric() && self.can_adapt(expr, target),
            Expr::Binary { lhs, op, rhs, .. } => {
                let allowed = match op {
                    BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide => {
                        target.is_numeric()
                    }
                    BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor | BinaryOp::Remainder => {
                        target.is_integral()
                    }
                    op if op.is_shift() => {
                        return target.is_integral() && self.can_adapt(lhs, target);
                    }
                    _ => false,
                };
                allowed && self.can_adapt(lhs, target) && self.can_adapt(rhs, target)
            }
            Expr::Block { expressions, .. } => expressions
                .last()
                .is_some_and(|last| self.can_adapt(last, whole)),
            Expr::Cleanup { body, .. } => self.can_adapt(body, whole),
            // Its own type is that of whatever comes instead of it.
            Expr::Exit { .. } => true,
            Expr::If {
                then_branch,
                else_branch: Some(else_branch),
                ..
            } => self.can_adapt(then_branch, whole) && self.can_adapt(else_branch, whole),
            Expr::Match { arms, .. } => arms.iter().all(|arm| self.can_adapt(&arm.body, whole)),
            Expr::ListLiteral { elements, .. } => {
                matches!(target, Type::List(inner)
                    if elements.iter().all(|element| self.can_adapt(element, inner)))
            }
            Expr::SetLiteral { elements, .. } => {
                matches!(target, Type::Set(inner)
                    if elements.iter().all(|element| self.can_adapt(element, inner)))
            }
            Expr::MapLiteral { entries, .. } => {
                matches!(target, Type::Map(key_type, value_type)
                if entries.iter().all(|(key, value)| {
                    self.can_adapt(key, key_type) && self.can_adapt(value, value_type)
                }))
            }
            Expr::Identifier { .. } => self.constructor_fields(expr, &[], target).is_some(),
            Expr::Call {
                callee, arguments, ..
            } => self
                .constructor_fields(callee, arguments, target)
                .is_some_and(|fields| {
                    arguments
                        .iter()
                        .zip(&fields)
                        .all(|(argument, field)| self.can_adapt(argument, field))
                }),
            _ => false,
        }
    }

    /// Whether `callee(arguments)` makes a value of the type `target`.
    pub(super) fn is_constructor(&self, callee: &Expr, arguments: &[Expr], target: &Type) -> bool {
        let empty_array = matches!(callee, Expr::Identifier { name, .. } if name == "Array#empty");
        empty_array || self.constructor_fields(callee, arguments, target).is_some()
    }

    /// The field types of the enum value `callee(arguments)` when `target` is
    /// its enum, so that `val x: Option<Long> = Some(5)` holds a `Long`.
    fn constructor_fields(
        &self,
        callee: &Expr,
        arguments: &[Expr],
        target: &Type,
    ) -> Option<Vec<Type>> {
        let (Expr::Identifier { name, .. }, Type::Enum(owner, type_arguments)) = (callee, target)
        else {
            return None;
        };
        if owner == crate::ARRAY {
            let [element] = type_arguments.as_slice() else {
                return None;
            };
            return match (name.as_str(), arguments) {
                ("Array#new", [_, _]) => Some(vec![Type::Int, element.clone()]),
                ("Array#fromList", [_]) => Some(vec![Type::List(Box::new(element.clone()))]),
                _ => None,
            };
        }
        let schema = self.enum_schemas.get(owner)?;
        let (_, fields) = schema
            .variants
            .iter()
            .find(|(variant, _)| variant == name)?;
        if fields.len() != arguments.len() {
            return None;
        }
        let substitutions = schema
            .type_params
            .iter()
            .cloned()
            .zip(type_arguments.iter().cloned())
            .collect();
        Some(
            fields
                .iter()
                .map(|field| self.resolve(&substitute_generics(field, &substitutions)))
                .collect(),
        )
    }

    /// Record `target` for an expression `can_adapt` accepted.
    fn adapt(&mut self, expr: &Expr, target: &Type) -> Result<(), Diagnostic> {
        if self.node_type(expr).as_ref() == Some(target) {
            return Ok(());
        }
        let whole = target;
        let target = without_null(target);
        let value_or_null = matches!(
            expr,
            Expr::Null { .. }
                | Expr::If { .. }
                | Expr::Match { .. }
                | Expr::Block { .. }
                | Expr::Cleanup { .. }
        );
        let adapted = if value_or_null { whole } else { target };
        self.numeric.adapted.insert(key(expr), adapted.clone());
        match expr {
            Expr::Int { value, span, .. } => {
                let value = self
                    .numeric
                    .literals
                    .get(&key(expr))
                    .map_or(i128::from(*value), |(value, _)| *value);
                check_literal_range(value, target, *span)
            }
            Expr::Unary {
                op: UnaryOp::Minus,
                expr: inner,
                span,
            } if is_unsigned(target) && !matches!(inner.as_ref(), Expr::Int { .. }) => {
                Err(type_error(
                    *span,
                    format!("{} has no negative values", display_type(target)),
                ))
            }
            Expr::Unary { expr, .. } => self.adapt(expr, target),
            Expr::Binary { lhs, op, .. } if op.is_shift() => self.adapt(lhs, target),
            Expr::Binary { lhs, rhs, .. } => {
                self.adapt(lhs, target)?;
                self.adapt(rhs, target)
            }
            Expr::Block { expressions, .. } => match expressions.last() {
                Some(last) => self.adapt(last, whole),
                None => Ok(()),
            },
            Expr::Cleanup { body, .. } => self.adapt(body, whole),
            Expr::Exit { .. } => Ok(()),
            Expr::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.adapt(then_branch, whole)?;
                match else_branch {
                    Some(branch) => self.adapt(branch, whole),
                    None => Ok(()),
                }
            }
            Expr::Match { arms, .. } => {
                arms.iter().try_for_each(|arm| self.adapt(&arm.body, whole))
            }
            Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
                let (Type::List(inner) | Type::Set(inner)) = target else {
                    return Ok(());
                };
                elements
                    .iter()
                    .try_for_each(|element| self.adapt(element, inner))
            }
            Expr::MapLiteral { entries, .. } => {
                let Type::Map(key_type, value_type) = target else {
                    return Ok(());
                };
                entries.iter().try_for_each(|(key, value)| {
                    self.adapt(key, key_type)?;
                    self.adapt(value, value_type)
                })
            }
            Expr::Call {
                callee, arguments, ..
            } => match self.constructor_fields(callee, arguments, target) {
                Some(fields) => {
                    // The function was used at the type before.
                    let site = callee.span();
                    let enclosing = &self.current_top_level_def;
                    if let Some(used) = self
                        .function_uses
                        .iter_mut()
                        .flatten()
                        .rfind(|used| used.span == site && used.enclosing_def == *enclosing)
                    {
                        used.ty = Type::Function(fields.clone(), Box::new(target.clone()));
                    }
                    arguments
                        .iter()
                        .zip(&fields)
                        .try_for_each(|(argument, field)| self.adapt(argument, field))
                }
                None => Ok(()),
            },
            _ => Ok(()),
        }
    }

    /// Reject the unsuffixed integer literals that stayed `Int` and do not
    /// fit it.
    pub(super) fn check_pending_literals(&mut self) -> Result<(), Diagnostic> {
        let literals = std::mem::take(&mut self.numeric.literals);
        literals
            .iter()
            .filter(|(key, _)| !self.numeric.adapted.contains_key(key))
            .filter_map(|(_, (value, span))| {
                check_literal_range(*value, &Type::Int, *span)
                    .err()
                    .map(|error| (span.start, error))
            })
            .min_by_key(|(start, _)| *start)
            .map_or(Ok(()), |(_, error)| Err(error))
    }

    /// Sharpen the result of a builtin whose declared type is `Dynamic`, so
    /// the type of a sized number is not lost on its way through.
    pub(super) fn refine_numeric_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        result: Type,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        let Expr::Identifier { name, .. } = callee else {
            return Ok(result);
        };
        if !self.numeric.builtins.contains(&key(callee)) {
            return Ok(result);
        }
        let types: Vec<Type> = arguments
            .iter()
            .map(|argument| self.node_type(argument).unwrap_or(Type::Dynamic))
            .collect();
        if let ([argument], [actual]) = (arguments, types.as_slice())
            && let Some((_, target)) = CONVERSIONS.iter().find(|(known, _)| known == name)
        {
            if target.is_integral() && self.can_adapt(argument, target) {
                self.adapt(argument, target)?;
            } else if let Type::Var(_) = actual {
                self.inferred_constraints
                    .push(Constraint::of_class("Num", vec![actual.clone()]));
            } else if !actual.is_numeric() && !actual.is_dynamic_like() {
                let hint = match (actual, name.as_str()) {
                    (Type::String, "int" | "long" | "double") => format!(
                        "; read it with `text.parse{}{}()`",
                        name[..1].to_uppercase(),
                        &name[1..]
                    ),
                    _ => String::new(),
                };
                return Err(type_error(
                    span,
                    format!(
                        "`{name}` expects a number, but got {}{hint}",
                        display_type(actual)
                    ),
                ));
            }
            return Ok(result);
        }
        let Some(container) = types
            .first()
            .filter(|ty| self.mentions_sized_type(ty))
            .cloned()
        else {
            return Ok(result);
        };
        let (expected, refined) = match (name.as_str(), &container) {
            ("Map#get", Type::Map(k, v)) => (vec![k], nullable((**v).clone())),
            ("Map#getOrElse", Type::Map(k, v)) => (vec![k, v], (**v).clone()),
            ("Map#put", Type::Map(k, v)) => (vec![k, v], container.clone()),
            ("Map#remove", Type::Map(k, _)) => (vec![k], container.clone()),
            ("Map#containsKey", Type::Map(k, _)) => (vec![k], result),
            ("Map#containsValue", Type::Map(_, v)) => (vec![v], result),
            ("Set#add" | "Set#remove", Type::Set(element)) => (vec![element], container.clone()),
            ("Set#contains" | "contains", Type::Set(element) | Type::List(element)) => {
                (vec![element], result)
            }
            ("Set#union" | "Set#intersect" | "Set#subtract", Type::Set(_)) => {
                (vec![], container.clone())
            }
            ("Set#fromList", Type::List(element)) => (vec![], Type::Set(element.clone())),
            ("Set#toList", Type::Set(element)) => (vec![], Type::List(element.clone())),
            _ => return Ok(result),
        };
        for ((argument, actual), expected) in arguments.iter().zip(&types).skip(1).zip(expected) {
            let actual = self.fit(argument, actual.clone(), expected)?;
            self.enforce_assignable((**expected).clone(), actual, argument.span())?;
        }
        Ok(refined)
    }
}

fn check_literal_range(value: i128, ty: &Type, span: Span) -> Result<(), Diagnostic> {
    match int_range(ty) {
        Some((min, max)) if value < min || value > max => {
            let hint = if matches!(ty, Type::Int) && i64::try_from(value).is_ok() {
                format!("; write `{value}L` for a Long")
            } else {
                String::new()
            };
            Err(type_error(
                span,
                format!(
                    "integer literal {value} is out of range for {}{hint}",
                    display_type(ty)
                ),
            ))
        }
        Some(_) => Ok(()),
        None => {
            let exact = match ty {
                Type::Float32 => (value as f32) as i128 == value,
                _ => (value as f64) as i128 == value,
            };
            if exact {
                Ok(())
            } else {
                Err(type_error(
                    span,
                    format!("{} cannot represent {value} exactly", display_type(ty)),
                ))
            }
        }
    }
}

/// The type names an annotation can use besides the numeric ones and what the
/// program declares.
const BUILTIN_TYPES: &[&str] = &[
    "Array", "Bool", "Boolean", "List", "Map", "Prop", "Set", "String", "Unit",
];

/// How many type parameters a type of the language has, if it has some.
pub(super) fn builtin_parameters(name: &str) -> Option<usize> {
    match name {
        "List" | "Set" | "Array" => Some(1),
        "Map" => Some(2),
        _ => None,
    }
}

/// The number of type arguments at the beginning of `text`, as in `<Int, a>`.
pub(super) fn argument_count(text: &str) -> usize {
    let Some(list) = text.trim_start().strip_prefix('<') else {
        return 0;
    };
    let mut depth = 0usize;
    let mut count = 1;
    let mut before = ' ';
    for ch in list.chars() {
        match ch {
            '>' if matches!(before, '=' | '-') => {}
            '>' if depth == 0 => break,
            '<' | '(' | '{' => depth += 1,
            '>' | ')' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => count += 1,
            _ => {}
        }
        before = ch;
    }
    count
}

/// Whether the language itself has a type of this name.
pub fn is_builtin_type(name: &str) -> bool {
    BUILTIN_TYPES.contains(&name) || type_named(name).is_some()
}

/// Report the annotations that name a type which does not exist. Declarations
/// of other programs are in `declared`.
pub(super) fn reject_unknown_types<'a>(
    expr: &Expr,
    declared: impl Iterator<Item = &'a String>,
) -> Result<(), Diagnostic> {
    #[derive(Default)]
    struct Found {
        declared: HashSet<String>,
        /// How many type parameters the declared types have.
        counts: HashMap<String, usize>,
        used: Vec<(String, Span)>,
        /// The types that are given arguments, with how many, and those of the
        /// language that are not.
        applied: Vec<(String, usize, Span)>,
        /// The type parameters of the declarations around.
        parameters: Vec<String>,
        /// Annotations like `List[Int]`.
        in_brackets: Vec<Span>,
    }
    fn visit(expr: &Expr, found: &mut Found) {
        let around = found.parameters.len();
        match expr {
            Expr::EnumDeclaration {
                name, type_params, ..
            }
            | Expr::RecordDeclaration {
                name, type_params, ..
            } => {
                found.declared.insert(name.clone());
                found.counts.insert(name.clone(), type_params.len());
                found.parameters.extend(type_params.iter().cloned());
            }
            Expr::DefDecl { .. }
            | Expr::TypeAlias { .. }
            | Expr::ExtensionDeclaration { .. }
            | Expr::InstanceDeclaration { .. } => {
                found.parameters.extend(expr.type_params().iter().cloned());
            }
            Expr::TypeClassDeclaration {
                name, type_params, ..
            } => {
                found.declared.insert(name.clone());
                found.parameters.extend(type_params.iter().cloned());
                found
                    .parameters
                    .extend_from_slice(type_params.associated_types());
            }
            _ => {}
        }
        // A function may use `a` without `<a>`; what a type is made of may not.
        let declares_type = matches!(
            expr,
            Expr::EnumDeclaration { .. } | Expr::RecordDeclaration { .. } | Expr::TypeAlias { .. }
        );
        let obligations: &[TypeClassConstraint] = match expr {
            Expr::DefDecl { details, .. } => &details.constraints,
            Expr::RecordDeclaration { type_params, .. }
            | Expr::EnumDeclaration { type_params, .. }
            | Expr::TypeClassDeclaration { type_params, .. } => type_params.constraints(),
            Expr::InstanceDeclaration { constraints, .. } => constraints,
            _ => &[],
        };
        expr.for_each_annotation(&mut |annotation| {
            if annotation.text.contains('[') {
                found.in_brackets.push(annotation.span);
            }
            let method_params = if let Expr::TypeClassDeclaration { methods, .. } = expr {
                methods
                    .iter()
                    .find(|m| {
                        m.annotation.span == annotation.span
                            || m.constraints.iter().any(|c| {
                                c.arguments.contains(annotation)
                                    || c.equalities.iter().any(|(_, ty)| ty == annotation)
                            })
                    })
                    .map(|m| m.type_params.as_slice())
                    .unwrap_or_default()
            } else {
                &[]
            };
            if !expr.type_params().is_empty()
                && obligations.iter().any(|c| {
                    c.arguments.contains(annotation)
                        || c.equalities.iter().any(|(_, ty)| ty == annotation)
                })
            {
                for name in bare_variables(&annotation.text) {
                    if !found
                        .parameters
                        .iter()
                        .chain(method_params)
                        .any(|parameter| parameter == name)
                    {
                        found.used.push((name.to_owned(), annotation.span));
                    }
                }
            }
            for name in type_names(&annotation.text) {
                if method_params.iter().any(|p| p == name) {
                    continue;
                }
                // `string` is a slip, and not a type parameter.
                let may_be_open = name.starts_with(char::is_lowercase)
                    && !declares_type
                    && crate::habits::type_name(name).is_none();
                if !may_be_open && !found.parameters.iter().any(|parameter| parameter == name) {
                    found.used.push((name.to_owned(), annotation.span));
                    let behind = name.as_ptr() as usize - annotation.text.as_ptr() as usize;
                    let given = argument_count(&annotation.text[behind + name.len()..]);
                    // `instance Functor<List>` is about the type without them.
                    let may_lack = matches!(expr, Expr::InstanceDeclaration { .. })
                        || builtin_parameters(name).is_none();
                    if given > 0 || !may_lack {
                        let used = (name.to_owned(), given, annotation.span);
                        found.applied.push(used);
                    }
                }
            }
        });
        expr.for_each_child(&mut |child| visit(child, found));
        found.parameters.truncate(around);
    }
    // A conflicting enum must not change the expected arity of a
    // built-in in the prelude before the declaration is diagnosed.
    if let Expr::Block { expressions, .. } = expr {
        for item in expressions {
            super::validate_enum_name(item)?;
        }
    }
    let mut found = Found::default();
    found.declared.extend(declared.cloned());
    visit(expr, &mut found);
    let known = |name: &str| found.declared.contains(name) || is_builtin_type(name);
    let brackets = "a type stands in `<...>` behind another: `List<Int>`";
    let in_brackets = found.in_brackets.iter();
    let mut errors: Vec<Diagnostic> = in_brackets
        .map(|span| type_error(*span, brackets.to_owned()))
        .collect();
    for (name, span) in &found.used {
        if known(name) || errors.iter().any(|error| error.span == Some(*span)) {
            continue;
        }
        let message = if name == "Short" {
            "the `Short` type was removed; use `Int16`".to_owned()
        } else if let Some(meant) = crate::habits::type_name(name) {
            format!("unknown type `{name}`; did you mean `{meant}`?")
        } else if name.len() == 1 && name.starts_with(|first: char| first.is_ascii_lowercase()) {
            format!(
                "unknown type `{name}`; a type parameter is declared behind the name, `<{name}>`"
            )
        } else {
            let mut hint = crate::type_import_hint(name);
            if hint.is_empty() {
                let names = found.declared.iter().map(String::as_str);
                let names = names.chain(BUILTIN_TYPES.iter().copied());
                hint = crate::similar::hint(
                    name,
                    names.chain(["Int", "Long", "Byte", "Float", "Double"]),
                );
            }
            format!("unknown type `{name}`{hint}")
        };
        errors.push(type_error(*span, message));
    }
    for (name, given, span) in &found.applied {
        let expected = match found.counts.get(name) {
            Some(count) => Some(*count),
            None => builtin_parameters(name).or(is_builtin_type(name).then_some(0)),
        };
        if let Some(expected) = expected
            && expected != *given
            && !errors.iter().any(|error| error.span == Some(*span))
        {
            let plural = if expected == 1 { "" } else { "s" };
            errors.push(type_error(
                *span,
                match expected {
                    0 => format!("`{name}` takes no type arguments"),
                    _ => format!("`{name}` takes {expected} type argument{plural} but got {given}"),
                },
            ));
        }
    }
    errors.sort_by_key(|error| error.span.map(|span| span.start));
    errors.truncate(crate::MAX_REPORTED_ERRORS);
    let mut errors = errors.into_iter();
    match errors.next() {
        Some(mut first) => {
            first.further = errors.collect();
            Err(first)
        }
        None => Ok(()),
    }
}

/// The names of types in an annotation: words with a capital letter, or of one
/// letter as type parameters are, that are neither type variables (`'A`) nor
/// fields (`{ X: Int }`).
fn type_names(text: &str) -> impl Iterator<Item = &str> {
    type_words(text).filter(move |word| {
        let start = word.as_ptr() as usize - text.as_ptr() as usize;
        let after = text[start + word.len()..].trim_start();
        let is_letter = word.len() == 1 && word.starts_with(|ch: char| ch.is_ascii_lowercase());
        let is_slip = crate::habits::type_name(word).is_some();
        (word.starts_with(char::is_uppercase) || is_letter || is_slip)
            && !text[..start].ends_with('.')
            && !text[..start].ends_with('\'')
            && !after.starts_with(':')
    })
}

/// The type variables an annotation names without a quote: words that begin
/// with a small letter and are no fields.
pub(super) fn bare_variables(text: &str) -> impl Iterator<Item = &str> {
    type_words(text).filter(move |word| {
        let start = word.as_ptr() as usize - text.as_ptr() as usize;
        let after = text[start + word.len()..].trim_start();
        word.starts_with(char::is_lowercase)
            && *word != "record"
            && !text[..start].ends_with(['\'', '#'])
            && !after.starts_with(':')
    })
}

/// Write the type variables that a signature uses without declaring them, as
/// in `def id(x: a): a`, the way that says what they are: `'a`.
pub fn quote_variables(expr: &mut Expr) {
    fn visit(expr: &mut Expr, declared: &mut Vec<String>) {
        let around = declared.len();
        declared.extend(expr.type_params().iter().cloned());
        expr.for_each_annotation_mut(&mut |annotation| {
            let places: Vec<usize> = bare_variables(&annotation.text)
                .filter(|name| !declared.iter().any(|known| known == name))
                .map(|name| name.as_ptr() as usize - annotation.text.as_ptr() as usize)
                .collect();
            for place in places.into_iter().rev() {
                annotation.text.insert(place, '\'');
            }
        });
        expr.for_each_child_mut(&mut |child| visit(child, declared));
        declared.truncate(around);
    }
    visit(expr, &mut Vec::new());
}

pub(super) fn type_words(text: &str) -> impl Iterator<Item = &str> {
    text.split(|ch: char| !(ch.is_alphanumeric() || ch == '_'))
}

/// What the backends' names for numbers in an array begin with.
pub const PACKED: &str = "__Packed";

/// What stands in place of such a name for elements that may be null.
pub const MAY_BE_NULL: &str = "__MayBeNull";

/// The backends' name for elements of an array of `ty`, which take as much
/// memory as the type needs, where `Int` or `Double` does not say how much.
/// The words of a `UInt64` and an `Int64` are kept alike.
fn packed_name(ty: &Type) -> Option<String> {
    if matches!(ty, Type::Nullable(_)) {
        return Some(MAY_BE_NULL.to_string());
    }
    is_sized(ty).then(|| match ty {
        Type::UInt64 => format!("{PACKED}Int64"),
        ty => format!("{PACKED}{ty:?}"),
    })
}

/// The type that what follows `text` is an argument of, and the number of
/// arguments before it: `Map` and 1 for `List<Map<Int, `. `None` in a function
/// type, a record and a tuple.
pub fn holder(text: &str) -> Option<(&str, usize)> {
    let mut depth = 0usize;
    let mut position = 0;
    let mut ends_arrow = false;
    for (at, ch) in text.char_indices().rev() {
        let is_arrow = matches!(ch, '=' | '-') && ends_arrow;
        ends_arrow = false;
        if is_arrow {
            // The `>` was that of an arrow.
            depth -= 1;
            if depth == 0 && position == 0 {
                return None;
            }
            continue;
        }
        match ch {
            '>' | ')' | '}' => {
                depth += 1;
                ends_arrow = ch == '>';
            }
            '<' if depth == 0 => {
                return Some((type_words(text[..at].trim_end()).last()?, position));
            }
            '(' | '{' if depth == 0 => return None,
            '<' | '(' | '{' => depth -= 1,
            ',' if depth == 0 => position += 1,
            _ => {}
        }
    }
    None
}

/// `text` with each numeric type name replaced by the backend's name for it.
/// How numbers are kept matters in an array, and in a type of the program
/// that may have one.
fn erase_annotation(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while !rest.is_empty() {
        let word = rest
            .find(|ch: char| !(ch.is_alphanumeric() || ch == '_'))
            .unwrap_or(rest.len());
        if word == 0 {
            let next = rest.chars().next().map_or(1, char::len_utf8);
            out.push_str(&rest[..next]);
            rest = &rest[next..];
            continue;
        }
        let name = &rest[..word];
        let ty = type_named(name);
        let packs = ty.is_some()
            && rest[word..].trim_start().starts_with(['>', ','])
            && holder(&out).is_some_and(|(name, _)| !matches!(name, "List" | "Set" | "Map"));
        match ty.as_ref().filter(|_| packs).and_then(packed_name) {
            Some(packed) => out.push_str(&packed),
            None => out.push_str(match ty {
                Some(ty) if ty.is_integral() => "Int",
                Some(_) => "Double",
                None => name,
            }),
        }
        rest = &rest[word..];
    }
    out
}

fn identifier(name: impl Into<String>, span: Span) -> Expr {
    Expr::Identifier {
        name: name.into(),
        span,
    }
}

fn call(name: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    apply(identifier(name, span), arguments, span)
}

fn apply(callee: Expr, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(callee),
        arguments,
        span,
    }
}

pub(super) fn int(value: i64, span: Span) -> Expr {
    Expr::Int {
        value,
        kind: IntLiteralKind::Int,
        span,
    }
}

fn string(value: impl Into<String>, span: Span) -> Expr {
    Expr::String {
        value: value.into(),
        span,
    }
}

fn binary(lhs: Expr, op: BinaryOp, rhs: Expr, span: Span) -> Expr {
    Expr::Binary {
        lhs: Box::new(lhs),
        op,
        rhs: Box::new(rhs),
        span,
    }
}

fn concat(parts: Vec<Expr>, span: Span) -> Expr {
    parts
        .into_iter()
        .reduce(|lhs, rhs| binary(lhs, BinaryOp::Add, rhs, span))
        .unwrap_or_else(|| string("", span))
}

fn narrow(kind: NarrowKind, expr: Expr) -> Expr {
    let span = expr.span();
    Expr::Unary {
        op: UnaryOp::Narrow(kind),
        expr: Box::new(expr),
        span,
    }
}

const NON_NEGATIVE: NarrowKind = NarrowKind::Range {
    min: 0,
    max: i64::MAX,
};

/// The check that a signed 64-bit value belongs to `ty`.
fn range_check(ty: &Type) -> NarrowKind {
    match int_range(ty) {
        Some((min, max)) => NarrowKind::Range {
            min: min as i64,
            max: i64::try_from(max).unwrap_or(i64::MAX),
        },
        None => NarrowKind::Float32,
    }
}

/// How many bits an integer type has and whether it has negative values.
fn integer_width(ty: &Type) -> Option<(u8, bool)> {
    let (min, max) = int_range(ty)?;
    Some(((max - min + 1).ilog2() as u8, min < 0))
}

fn unsupported(what: impl std::fmt::Display, span: Span) -> Expr {
    identifier(format!("{UNSUPPORTED_PREFIX}{what}"), span)
}

/// What the name of the function made out of an extension method begins with.
pub(super) const METHOD_FUNCTION: &str = "klassicSizedExt";

/// (receiver type name, method) for extensions, ("", method) for instances.
type Candidates = HashMap<(String, String), Vec<Candidate>>;

/// The methods declared in `expr` as functions.
// A method can be materialized independently of any other declaration.
// Keep the complete qualified head, escaping bytes so that generic
// arguments and underscores cannot introduce symbol separators.
fn dispatch_head(text: &str) -> String {
    use std::fmt::Write;
    let mut out = String::new();
    for b in text.bytes().filter(|b| !b.is_ascii_whitespace()) {
        if b.is_ascii_alphanumeric() {
            out.push(char::from(b));
        } else {
            write!(out, "_{b:02x}").unwrap();
        }
    }
    out
}

fn dispatch_candidates(expr: &Expr, checker: &mut TypeChecker) -> Candidates {
    let Expr::Block { expressions, .. } = expr else {
        return HashMap::default();
    };
    let mut methods = HashMap::default();
    for (index, declaration) in expressions.iter().enumerate() {
        match declaration {
            Expr::ExtensionDeclaration {
                type_params,
                this_name,
                receiver_type,
                methods: declared,
                ..
            } => {
                let receiver = normalise_receiver_annotation(receiver_type);
                for method in declared {
                    let mut function = method.clone();
                    if let Expr::DefDecl { name, details, .. } = &mut function {
                        let DefDetails {
                            type_params: own_type_params,
                            params,
                            param_annotations,
                            ..
                        } = &mut **details;
                        let key = (receiver.clone(), name.clone());
                        let known: &mut Vec<Candidate> = methods.entry(key).or_default();
                        // `List<Int>` and `List<Long>` can both have it.
                        let head = dispatch_head(&receiver_type.text);
                        *name = format!("{METHOD_FUNCTION}{receiver}__{name}__for_{head}");
                        own_type_params.splice(0..0, type_params.iter().cloned());
                        params.insert(0, (**this_name).clone());
                        param_annotations.insert(0, Some((**receiver_type).clone()));
                        known.push(Candidate {
                            index,
                            private_scope: None,
                            receiver: receiver_type.text.trim().to_owned(),
                            instance: None,
                            function,
                        });
                    }
                }
            }
            Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                constraints,
                methods: declared,
                private_to,
                ..
            } if checker.typeclasses.contains_key(class_name.as_str()) => {
                let class = dispatch_head(class_name);
                let head = dispatch_head(&for_type_annotation.text);
                let owner = private_to
                    .as_deref()
                    .map_or_else(String::new, |(path, _)| dispatch_head(path));
                for method in declared {
                    let mut function = method.clone();
                    if let Expr::DefDecl { name, details, .. } = &mut function {
                        details
                            .type_params
                            .splice(0..0, for_type_annotation.type_params.iter().cloned());
                        let own_constraints = &mut details.constraints;
                        let method = name.clone();
                        *name =
                            format!("klassicSizedInstance__{method}__for_{class}__{head}__{owner}");
                        own_constraints.extend(constraints.iter().cloned());
                        let mut variables = HashMap::default();
                        let instance = checker
                            .instance_arguments(for_type_annotation, &mut variables)
                            .into_iter()
                            .map(|ty| checker.resolve(&checker.normalize_constraint_type(ty)))
                            .collect();
                        methods
                            .entry((String::new(), method))
                            .or_insert_with(Vec::new)
                            .push(Candidate {
                                index,
                                private_scope: private_to.as_deref().cloned(),
                                receiver: String::new(),
                                instance: Some(((**class_name).clone(), instance)),
                                function,
                            });
                    }
                }
            }
            _ => {}
        }
    }
    methods
}

pub(super) fn exported_methods(expr: &Expr, checker: &mut TypeChecker, spans: &[Span]) -> Placed {
    let mut added = dispatch_candidates(expr, checker)
        .into_values()
        .flatten()
        .filter(|m| spans.contains(&m.function.span()) && m.instance.is_some())
        .map(|m| (m.index, m.function))
        .collect::<Vec<_>>();
    added.sort_by_key(|(index, function)| (*index, function.span().start));
    added
}

/// Expressions by their places in the program.
type Placed = Vec<(usize, Expr)>;

/// Whether `resolve_dispatch` would change `expr`, which `checker` has checked.
pub(super) fn has_dispatch(expr: &Expr, checker: &mut TypeChecker) -> bool {
    let methods = dispatch_candidates(expr, checker);
    let mut dispatch = Dispatch {
        checker,
        methods,
        owner: None,
        used: Vec::new(),
    };
    if let Expr::Block { expressions, .. } = expr {
        expressions.iter().any(|item| {
            dispatch.enter(item);
            dispatch.concerns(item)
        })
    } else {
        dispatch.concerns(expr)
    }
}

/// Rewrite extension method calls and type class method calls on receivers
/// that involve a sized numeric type into calls of plain top-level functions,
/// adding a copy of each method used that way. The backends dispatch on the
/// kind of the value they see, which cannot tell an `Int64` from an `Int32`.
/// `checker` has checked `expr`.
///
/// Answers what `CheckedProgram::check_changed` takes: the expressions of the
/// program that changed, taken out of it, and the functions to add.
pub(super) fn resolve_dispatch(expr: &mut Expr, checker: &mut TypeChecker) -> (Placed, Placed) {
    let methods = dispatch_candidates(expr, checker);
    let Expr::Block { expressions, .. } = expr else {
        return Default::default();
    };
    let mut existing: HashSet<String> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            _ => None,
        })
        .collect();
    let mut dispatch = Dispatch {
        checker,
        methods,
        owner: None,
        used: Vec::new(),
    };
    let mut changed = Vec::new();
    for (index, expression) in expressions.iter_mut().enumerate() {
        let used = dispatch.used.len();
        dispatch.enter(expression);
        dispatch.visit(expression);
        if dispatch.used.len() > used {
            let span = expression.span();
            let new = std::mem::replace(expression, Expr::Unit { span });
            changed.push((index, new));
        }
    }
    let mut added = dispatch.used;
    added.sort_by_key(|(index, _)| std::cmp::Reverse(*index));
    added.retain(|(_, function)| {
        matches!(function, Expr::DefDecl { name, .. } if existing.insert(name.clone()))
    });
    added.reverse();
    (changed, added)
}

struct Candidate {
    /// Position of the declaration the method comes from.
    index: usize,
    private_scope: Option<(String, Span)>,
    /// What an extension method is declared for, as written.
    receiver: String,
    /// The class of an instance and the types it is for; `None` for an
    /// extension method.
    instance: Option<(String, Vec<Type>)>,
    function: Expr,
}

struct Dispatch<'a> {
    checker: &'a TypeChecker,
    methods: Candidates,
    owner: Option<String>,
    used: Vec<(usize, Expr)>,
}

impl Dispatch<'_> {
    fn enter(&mut self, item: &Expr) {
        self.owner = item
            .function_header()
            .and_then(|(_, d)| d.evidence_owner.clone());
    }

    /// The function a method call stands for.
    fn called(&self, callee: &Expr) -> Option<(usize, Expr)> {
        let Expr::FieldAccess { target, field, .. } = callee else {
            return None;
        };
        self.find_extension(&self.checker.node_type(target)?, field)
    }

    /// The function a name stands for that is a method of a type class.
    fn named(&self, expr: &Expr) -> Option<(usize, Expr)> {
        let (callee, explicit) = match expr {
            Expr::Call { callee, .. } => (
                &**callee,
                Some(self.checker.explicit_obligation(expr)?.arguments),
            ),
            _ => (expr, None),
        };
        let Expr::Identifier { name, .. } = callee else {
            return None;
        };
        if !self.checker.numeric.class_methods.contains(&key(callee)) {
            return None;
        }
        let candidates = self.methods.get(&(String::new(), name.to_owned()))?;
        let class = &candidates.first()?.instance.as_ref()?.0;
        let args = explicit.or_else(|| {
            self.checker
                .class_arguments(class, name, &self.checker.node_type(callee)?)
        })?;
        self.find_instance(class, candidates, args, callee.span())
    }

    /// Whether `visit` would change `expr`.
    fn concerns(&self, expr: &Expr) -> bool {
        if matches!(expr, Expr::Call { callee, .. } if self.called(callee).is_some())
            || self.named(expr).is_some()
        {
            return true;
        }
        let mut found = false;
        expr.for_each_child(&mut |child| found = found || self.concerns(child));
        found
    }

    fn visit(&mut self, expr: &mut Expr) {
        if let Expr::Call {
            callee, arguments, ..
        } = expr
            && let Some((index, function)) = self.called(callee)
            && let Expr::DefDecl { name, .. } = &function
            && let Expr::FieldAccess { target, .. } = callee.as_mut()
        {
            let span = target.span();
            let target = std::mem::replace(target.as_mut(), Expr::Unit { span });
            // The receiver moves, so its own calls are resolved in the
            // next round, from fresh addresses.
            arguments.insert(0, target);
            **callee = identifier(name.clone(), callee.span());
            self.used.push((index, function));
            return;
        }
        if let Some((index, function)) = self.named(expr)
            && let Expr::DefDecl { name, .. } = &function
        {
            if let Expr::Call {
                callee, type_args, ..
            } = expr
            {
                **callee = identifier(name.clone(), callee.span());
                *type_args = Default::default();
            } else {
                *expr = identifier(name.clone(), expr.span());
            }
            self.used.push((index, function));
            return;
        }
        expr.for_each_child_mut(&mut |child| self.visit(child));
    }

    fn find_extension(&self, receiver: &Type, method: &str) -> Option<(usize, Expr)> {
        if !self.checker.mentions_sized_type(receiver) {
            return None;
        }
        let key = dispatch_key_for_type(receiver)?;
        let candidates = self.methods.get(&(key, method.to_string()))?;
        // As `resolve_user_extension_method_type` chooses.
        let written = concrete_annotation(receiver);
        let candidate = candidates
            .iter()
            .find(|candidate| Some(&candidate.receiver) == written.as_ref())
            .or_else(|| candidates.last())?;
        Some((candidate.index, candidate.function.clone()))
    }

    /// The instance method that `method` stands for as a function of the type
    /// `used`, once that says which instance it is.
    fn find_instance(
        &self,
        class: &str,
        candidates: &[Candidate],
        arguments: Vec<Type>,
        span: Span,
    ) -> Option<(usize, Expr)> {
        if arguments
            .iter()
            .any(|argument| self.checker.is_open(argument))
        {
            return None;
        }
        let span = self.checker.lexical_site(span);
        let matching: Vec<(Vec<Type>, &Candidate)> = candidates
            .iter()
            .filter(|candidate| {
                candidate
                    .private_scope
                    .as_ref()
                    .is_none_or(|(owner, scope)| {
                        Some(owner) == self.owner.as_ref()
                            || (scope.start <= span.start && span.end <= scope.end)
                    })
            })
            .filter_map(|candidate| Some((candidate.instance.as_ref()?.1.clone(), candidate)))
            .filter(|(provided, _)| match_types(provided, &arguments).is_some())
            .collect();
        let (_, candidate) = if matching.len() > 1 {
            let bound = Constraint::of_class(class, arguments);
            let (selected, _) = self.checker.selected_instance(&bound, span)?;
            matching.iter().find(|(head, _)| {
                match_types(&selected, head).is_some() && match_types(head, &selected).is_some()
            })?
        } else {
            most_specific(&matching)?
        };
        Some((candidate.index, candidate.function.clone()))
    }
}

/// Find out what the type variables written in `pattern` stand for in `ty`.
fn match_generics(pattern: &Type, ty: &Type, found: &mut HashMap<String, Type>) {
    match (pattern, ty) {
        (Type::Generic(name), ty) => {
            found.entry(name.clone()).or_insert_with(|| ty.clone());
        }
        (Type::Applied(head, args), ty) => {
            let Some((constructor, given)) = constructor_and_arguments(ty) else {
                return;
            };
            match_generics(head, &constructor, found);
            for (arg, given) in args.iter().zip(&given) {
                match_generics(arg, given, found);
            }
        }
        (Type::List(pattern), Type::List(ty))
        | (Type::Set(pattern), Type::Set(ty))
        | (Type::Nullable(pattern), Type::Nullable(ty)) => match_generics(pattern, ty, found),
        (Type::Map(key, value), Type::Map(given_key, given_value)) => {
            match_generics(key, given_key, found);
            match_generics(value, given_value, found);
        }
        (Type::Function(params, result), Type::Function(given, given_result)) => {
            for (param, given) in params.iter().zip(given) {
                match_generics(param, given, found);
            }
            match_generics(result, given_result, found);
        }
        (Type::Enum(name, args), Type::Enum(given_name, given))
        | (Type::Record(name, args), Type::Record(given_name, given))
            if name == given_name =>
        {
            for (arg, given) in args.iter().zip(given) {
                match_generics(arg, given, found);
            }
        }
        _ => {}
    }
}

/// Replace every reference listed in `sites` (enclosing top-level def, span)
/// by an unsupported marker: a generic function whose body could not be
/// copied for the sized numeric type it is used at there.
pub fn mark_unsupported_uses(expr: &mut Expr, uses: &[FunctionUse], declared: &HashSet<String>) {
    fn visit(expr: &mut Expr, enclosing: Option<&str>, uses: &[&FunctionUse]) {
        if let Expr::Identifier { name, span } = expr
            && uses.iter().any(|usage| {
                usage.name == *name
                    && usage.span == *span
                    && usage.enclosing_def.as_deref() == enclosing
            })
        {
            *expr = unsupported(
                format_args!("using the generic `{name}` at this numeric type"),
                *span,
            );
            return;
        }
        expr.for_each_child_mut(&mut |child| visit(child, enclosing, uses));
    }
    let uses: Vec<&FunctionUse> = uses
        .iter()
        .filter(|usage| usage.generic_at_sized_type)
        .filter(|usage| usage.local || declared.contains(&usage.name))
        .collect();
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    if uses.is_empty() {
        return;
    }
    for expression in expressions {
        let enclosing = match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            _ => None,
        };
        visit(expression, enclosing.as_deref(), &uses);
    }
}

/// Lower a program that passed the type checker to one that only uses `Int`
/// and `Double`. See the module documentation.
/// `checker` has checked `expr`.
pub(super) fn lower(expr: &mut Expr, checker: &TypeChecker) {
    let mut lowering = Lowering {
        checker,
        next_name: 0,
        shown_by_method: types_with_own_text(expr),
        showing: Vec::new(),
        shows: Vec::new(),
        made: Vec::new(),
        callee: None,
    };
    lowering.visit(expr);
    let made = std::mem::take(&mut lowering.made);
    if made.is_empty() {
        return;
    }
    let span = expr.span();
    let program = std::mem::replace(expr, Expr::Unit { span });
    let mut expressions = made;
    match program {
        Expr::Block {
            expressions: own, ..
        } => expressions.extend(own),
        single => expressions.push(single),
    }
    *expr = Expr::Block { expressions, span };
}

fn without_present(expr: &mut Expr) {
    if let Expr::Unary {
        op: UnaryOp::Present,
        expr: inner,
        span,
    } = expr
    {
        *expr = std::mem::replace(inner.as_mut(), Expr::Unit { span: *span });
    }
}

/// A record or an enum whose text is being written out.
struct Showing {
    ty: Type,
    /// What the function is called that shows one, if one contains another.
    function: String,
    contains_itself: bool,
}

struct Lowering<'a> {
    checker: &'a TypeChecker,
    next_name: usize,
    /// The types that the program declares a `toString` for.
    shown_by_method: HashSet<String>,
    /// The types whose text is being written out, the outermost first.
    showing: Vec<Showing>,
    /// The functions made for types that contain themselves, and what to put in
    /// front of the program for them.
    shows: Vec<(Type, String)>,
    made: Vec<Expr>,
    /// The function of the call that was entered last.
    callee: Option<usize>,
}

fn types_with_own_text(expr: &Expr) -> HashSet<String> {
    let Expr::Block { expressions, .. } = expr else {
        return HashSet::default();
    };
    let declares =
        |method: &Expr| matches!(method, Expr::DefDecl { name, .. } if name == "toString");
    expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                ..
            } if methods.iter().any(declares) => Some(normalise_receiver_annotation(receiver_type)),
            _ => None,
        })
        .collect()
}

impl Lowering<'_> {
    fn ty(&self, expr: &Expr) -> Type {
        self.checker.node_type(expr).unwrap_or(Type::Dynamic)
    }

    /// Children first; a child is replaced in its own slot, so its recorded
    /// type can still be read when its parent is lowered.
    fn visit(&mut self, expr: &mut Expr) {
        // A comparison introduced by operator resolution shares the source
        // span of the comparison. Keep the primitive predicate for floats:
        // unordered operands cannot be represented by the sign of an Int.
        if let Expr::Binary {
            lhs,
            op: BinaryOp::Less | BinaryOp::Greater | BinaryOp::LessEqual | BinaryOp::GreaterEqual,
            rhs,
            span,
        } = expr
            && let Expr::Call {
                arguments,
                span: call,
                ..
            } = lhs.as_mut()
            && *span == *call
            && arguments.len() == 2
            && matches!(rhs.as_ref(), Expr::Int { value: 0, .. })
            && matches!(self.ty(&arguments[0]), Type::Double | Type::Float32)
            && self.ty(&arguments[0]) == self.ty(&arguments[1])
        {
            for arg in arguments.iter_mut() {
                self.visit(arg);
            }
            **rhs = arguments.pop().unwrap();
            **lhs = arguments.pop().unwrap();
            return;
        }
        let dropped = match expr {
            Expr::ExtensionDeclaration { receiver_type, .. } => {
                type_named(&normalise_receiver_annotation(receiver_type))
                    .is_some_and(|ty| is_sized(&ty))
            }
            Expr::InstanceDeclaration {
                for_type_annotation,
                ..
            } => type_words(&for_type_annotation.text)
                .any(|word| type_named(word).is_some_and(|ty| is_sized(&ty))),
            _ => false,
        };
        if dropped {
            // Every use was resolved to a plain function.
            *expr = Expr::Block {
                expressions: Vec::new(),
                span: expr.span(),
            };
            return;
        }
        if klassic_syntax::is_present_test(expr)
            && self.ty(expr) == Type::Unit
            && let Expr::If { else_branch, .. } = expr
        {
            *else_branch = None;
        }
        let method = self.checker.numeric.class_methods.contains(&key(expr));
        if let (true, Expr::Identifier { name, span }) = (method, &*expr)
            && self.checker.chosen_by_result(name)
        {
            *expr = unsupported(
                format_args!("choosing the instance that `{name}` belongs to here"),
                *span,
            );
            return;
        }
        if let Expr::Call { callee, .. } = expr {
            self.callee = Some(key(callee));
        }
        expr.for_each_child_mut(&mut |child| self.visit(child));
        expr.for_each_annotation_mut(&mut |annotation| {
            annotation.text = erase_annotation(&annotation.text);
        });
        if let Expr::InstanceDeclaration {
            for_type_annotation,
            ..
        } = expr
        {
            for_type_annotation.name = erase_annotation(&for_type_annotation.name);
        }
        // Whether it is null is asked of the whole.
        match expr {
            Expr::Binary {
                lhs,
                op: BinaryOp::Equal | BinaryOp::NotEqual,
                rhs,
                ..
            } => {
                if matches!(rhs.as_ref(), Expr::Null { .. }) {
                    without_present(lhs);
                } else if matches!(lhs.as_ref(), Expr::Null { .. }) {
                    without_present(rhs);
                }
            }
            Expr::Match { scrutinee, .. } => without_present(scrutinee),
            _ => {}
        }
        let present = self.checker.numeric.present.contains(&key(expr))
            && matches!(
                self.checker.node_type(expr),
                Some(Type::List(_) | Type::Map(..) | Type::Set(_))
            );
        if let Some(lowered) = self.lowered(expr) {
            *expr = lowered;
        }
        if present {
            let span = expr.span();
            let whole = std::mem::replace(expr, Expr::Unit { span });
            *expr = Expr::Unary {
                op: UnaryOp::Present,
                expr: Box::new(whole),
                span,
            };
        }
    }

    fn lowered(&mut self, expr: &mut Expr) -> Option<Expr> {
        let at = key(expr);
        let span = expr.span();
        let ty = self.checker.node_type(expr);
        let builtin = self.checker.numeric.builtins.contains(&key(expr));
        match expr {
            // `t._2` of a tuple.
            Expr::FieldAccess { target, field, .. } => {
                let Type::Enum(name, _) = self.ty(target) else {
                    return None;
                };
                tuple_part(&name, field)?;
                let target = std::mem::replace(target.as_mut(), Expr::Unit { span });
                read_tuple_part(target, &name, field)
            }
            Expr::Int { value, kind, .. } => Some(match ty {
                Some(Type::Float32) => Expr::Double {
                    value: f64::from(*value as f32),
                    kind: FloatLiteralKind::Double,
                    span,
                },
                Some(Type::Double) => Expr::Double {
                    value: *value as f64,
                    kind: FloatLiteralKind::Double,
                    span,
                },
                _ => {
                    *kind = IntLiteralKind::Int;
                    return None;
                }
            }),
            Expr::Double { value, kind, .. } => {
                if ty == Some(Type::Float32) {
                    *value = f64::from(*value as f32);
                }
                *kind = FloatLiteralKind::Double;
                None
            }
            Expr::StringInterpolation { parts, .. } => {
                for part in parts {
                    if let klassic_syntax::StringPart::Interpolation(hole) = part {
                        self.show_in_place(hole);
                    }
                }
                None
            }
            Expr::Unary {
                op: UnaryOp::Minus, ..
            } => self.lower_negation(expr, span),
            Expr::Binary { .. } => self.lower_binary(expr, span),
            Expr::Call { .. } => self.lower_call(expr, span),
            // One that makes arrays, passed as a value.
            Expr::Identifier { name, .. }
                if builtin
                    && self.callee != Some(at)
                    && matches!(
                        name.as_str(),
                        "Array#new" | "Array#empty" | "Array#fromList"
                    ) =>
            {
                let Type::Function(params, result) = ty? else {
                    return None;
                };
                let packed = self.packed_elements(&self.checker.resolve(&result))?;
                let name = name.clone();
                let params: Vec<String> = params.iter().map(|_| self.fresh_name()).collect();
                let mut arguments: Vec<Expr> =
                    params.iter().map(|name| identifier(name, span)).collect();
                arguments.push(string(packed, span));
                Some(Expr::Lambda {
                    param_annotations: vec![None; params.len()].into(),
                    params: params.into(),
                    body: Box::new(call(&name, arguments, span)),
                    span,
                })
            }
            // A displaying builtin passed as a value: `map(xs)(toString)`.
            Expr::Identifier { name, .. }
                if builtin
                    && matches!(
                        name.as_str(),
                        "toString" | "println" | "print" | "printlnError" | "printError"
                    ) =>
            {
                let Type::Function(params, _) = ty? else {
                    return None;
                };
                let param = params.first()?;
                if !self.checker.mentions(param, needs_own_display) {
                    return None;
                }
                let name = name.clone();
                let bound = self.fresh_name();
                let shown = self.show(param, identifier(&bound, span), span);
                Some(Expr::Lambda {
                    params: vec![bound].into(),
                    param_annotations: vec![None].into(),
                    body: Box::new(if name == "toString" {
                        shown
                    } else {
                        call(&name, vec![shown], span)
                    }),
                    span,
                })
            }
            _ => None,
        }
    }

    /// How the backends keep the elements of an array of this type, if they
    /// have to be told.
    fn packed_elements(&self, array: &Type) -> Option<String> {
        match array {
            Type::Enum(name, elements) if name == crate::ARRAY => {
                packed_name(&self.checker.resolve(elements.first()?))
            }
            _ => None,
        }
    }

    fn lower_negation(&mut self, expr: &mut Expr, span: Span) -> Option<Expr> {
        let ty = self.ty(expr);
        let Expr::Unary { expr: inner, .. } = expr else {
            return None;
        };
        if let Expr::Int { value, .. } = inner.as_ref()
            && ty.is_integral()
            && int_range(&ty).is_some_and(|(min, _)| i128::from(*value) > min)
            && (ty != Type::Int || *value > i64::from(i32::MAX))
        {
            return Some(int(value.wrapping_neg(), span));
        }
        if !is_sized(&ty) || !ty.is_integral() {
            return None;
        }
        let inner = std::mem::replace(inner.as_mut(), Expr::Unit { span });
        let negated = binary(int(0, span), BinaryOp::Long(ArithOp::Subtract), inner, span);
        Some(if ty == Type::Int64 {
            negated
        } else {
            narrow(range_check(&ty), negated)
        })
    }

    fn lower_binary(&mut self, expr: &mut Expr, span: Span) -> Option<Expr> {
        let ty = self.ty(expr);
        let Expr::Binary { lhs, op, rhs, .. } = expr else {
            return None;
        };
        let arith = match op {
            BinaryOp::Add => ArithOp::Add,
            BinaryOp::Subtract => ArithOp::Subtract,
            BinaryOp::Multiply => ArithOp::Multiply,
            BinaryOp::Divide => ArithOp::Divide,
            // Not longer than its operands, so there is nothing to narrow.
            BinaryOp::Remainder => {
                match ty {
                    Type::UInt64 => *op = BinaryOp::ULong(ArithOp::Remainder),
                    _ => *op = BinaryOp::Long(ArithOp::Remainder),
                }
                return None;
            }
            BinaryOp::ShiftLeft | BinaryOp::ShiftRight => {
                if let Some((bits, signed)) = integer_width(&ty) {
                    let left = *op == BinaryOp::ShiftLeft;
                    *op = BinaryOp::Shift(ShiftKind { left, bits, signed });
                }
                return None;
            }
            BinaryOp::Less | BinaryOp::LessEqual | BinaryOp::Greater | BinaryOp::GreaterEqual => {
                if self.ty(lhs) == Type::UInt64 {
                    // Flipping the top bit turns unsigned order into signed.
                    for side in [lhs, rhs] {
                        let operand = std::mem::replace(side.as_mut(), Expr::Unit { span });
                        **side = match operand {
                            Expr::Int { value, span, .. } => int(value ^ i64::MIN, span),
                            operand => binary(operand, BinaryOp::BitXor, int(i64::MIN, span), span),
                        };
                    }
                }
                return None;
            }
            _ => return None,
        };
        match &ty {
            Type::String => {
                self.show_in_place(lhs);
                self.show_in_place(rhs);
                None
            }
            Type::Float32 => {
                let sum = std::mem::replace(expr, Expr::Unit { span });
                Some(narrow(NarrowKind::Float32, sum))
            }
            Type::Int64 => {
                *op = BinaryOp::Long(arith);
                None
            }
            Type::UInt64 => {
                *op = BinaryOp::ULong(arith);
                None
            }
            ty if is_sized(ty) => {
                *op = BinaryOp::Long(arith);
                let sum = std::mem::replace(expr, Expr::Unit { span });
                Some(narrow(range_check(ty), sum))
            }
            _ => None,
        }
    }

    fn lower_call(&mut self, expr: &mut Expr, span: Span) -> Option<Expr> {
        let result = self.ty(expr);
        let Expr::Call {
            callee, arguments, ..
        } = expr
        else {
            return None;
        };
        // `g(1, 2)` of `def g(a) = (b) => ...` is `g(1)(2)`.
        if let Some(Type::Function(params, mut answer)) = self.checker.node_type(callee)
            && !params.is_empty()
            && params.len() < arguments.len()
        {
            let mut rest = arguments.split_off(params.len());
            let mut call = std::mem::replace(expr, Expr::Unit { span });
            while !rest.is_empty() {
                let mut now = std::mem::take(&mut rest);
                if let Type::Function(params, next) = self.checker.resolve(&answer)
                    && !params.is_empty()
                    && params.len() < now.len()
                {
                    rest = now.split_off(params.len());
                    answer = next;
                }
                call = Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(call),
                    arguments: now,
                    span,
                };
            }
            return Some(call);
        }
        if let Expr::FieldAccess { target, field, .. } = callee.as_mut() {
            let receiver = self.ty(target);
            if !self.checker.mentions(&receiver, needs_own_display) {
                return None;
            }
            return match (field.as_str(), &receiver) {
                ("toString", _) if arguments.is_empty() => {
                    let value = std::mem::replace(target.as_mut(), Expr::Unit { span });
                    Some(self.show(&receiver, value, span))
                }
                ("join", Type::List(element)) => {
                    let list = std::mem::replace(target.as_mut(), Expr::Unit { span });
                    **target = self.map_shown(list, element, span);
                    None
                }
                _ => None,
            };
        }
        if !self.checker.numeric.builtins.contains(&key(callee)) {
            return None;
        }
        let Expr::Identifier { name, .. } = callee.as_mut() else {
            return None;
        };
        match name.as_str() {
            "Array#new" | "Array#empty" | "Array#fromList" => {
                arguments.push(string(self.packed_elements(&result)?, span));
                None
            }
            // It never returns, but the branch it stands in has a value.
            "ToDo" | "__fail" => {
                let value = match result {
                    Type::Double | Type::Float32 => Expr::Double {
                        value: 0.0,
                        kind: FloatLiteralKind::Double,
                        span,
                    },
                    Type::Bool => Expr::Bool { value: false, span },
                    Type::String => Expr::String {
                        value: String::new(),
                        span,
                    },
                    ref number if number.is_integral() => Expr::Int {
                        value: 0,
                        kind: IntLiteralKind::Int,
                        span,
                    },
                    _ => return None,
                };
                let call = std::mem::replace(expr, Expr::Unit { span });
                Some(Expr::Block {
                    expressions: vec![call, value],
                    span,
                })
            }
            "println" | "print" | "printlnError" | "printError" => {
                arguments.iter_mut().for_each(|it| self.show_in_place(it));
                None
            }
            "toString" => {
                let argument = arguments.first_mut()?;
                let ty = self.ty(argument);
                if !self.checker.mentions(&ty, needs_own_display) {
                    return None;
                }
                let value = std::mem::replace(argument, Expr::Unit { span });
                Some(self.show(&ty, value, span))
            }
            "format" => {
                match arguments.get_mut(1) {
                    Some(Expr::ListLiteral { elements, .. }) => {
                        elements.iter_mut().for_each(|it| self.show_in_place(it));
                    }
                    Some(list) => {
                        if let Type::List(element) = self.ty(list)
                            && self.checker.mentions(&element, needs_own_display)
                        {
                            let value = std::mem::replace(list, Expr::Unit { span });
                            *list = self.map_shown(value, &element, span);
                        }
                    }
                    None => {}
                }
                None
            }
            "abs" if is_sized(&result) && result.is_integral() => {
                let value = std::mem::replace(arguments.first_mut()?, Expr::Unit { span });
                Some(match &result {
                    ty if is_unsigned(ty) => value,
                    Type::Int64 => call("klassicNumericAbs", vec![value], span),
                    ty => narrow(
                        range_check(ty),
                        call("klassicNumericAbs", vec![value], span),
                    ),
                })
            }
            "String#parseLong" => {
                *name = "__parseInt64".to_string();
                None
            }
            "String#isLong" => {
                *name = "__isInt64".to_string();
                None
            }
            // These take any number, and see an unsigned word as signed.
            "sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "exp" | "log" | "log10" | "log2"
            | "pow" | "atan2" | "floor" | "ceil" | "round" => {
                for argument in arguments {
                    let ty = self.ty(argument);
                    if ty == Type::UInt64 || (is_sized(&ty) && result == Type::Int) {
                        let value = std::mem::replace(argument, Expr::Unit { span });
                        *argument = convert(value, &ty, &Type::Double, span);
                    }
                }
                None
            }
            name => {
                let (_, target) = CONVERSIONS.iter().find(|(known, _)| *known == name)?;
                let from = self.ty(arguments.first()?);
                let argument = arguments.first_mut()?;
                if !from.is_numeric() {
                    // Generic or untyped: the backends choose by operand kind.
                    let generic = match target {
                        Type::Int => "int",
                        Type::Double => "double",
                        _ => {
                            return Some(unsupported(
                                format_args!("`{name}` of a value of unknown numeric type"),
                                span,
                            ));
                        }
                    };
                    let value = std::mem::replace(argument, Expr::Unit { span });
                    return Some(call(generic, vec![value], span));
                }
                let value = std::mem::replace(argument, Expr::Unit { span });
                Some(convert(value, &from, target, span))
            }
        }
    }

    fn fresh_name(&mut self) -> String {
        self.next_name += 1;
        format!("klassicNumeric{}", self.next_name)
    }

    fn show_in_place(&mut self, expr: &mut Expr) {
        let ty = self.ty(expr);
        if self.checker.mentions(&ty, needs_own_display) {
            let span = expr.span();
            let value = std::mem::replace(expr, Expr::Unit { span });
            *expr = self.show(&ty, value, span);
        }
    }

    /// `map(list)((x) => <x shown>)`
    fn map_shown(&mut self, list: Expr, element: &Type, span: Span) -> Expr {
        let name = self.fresh_name();
        let body = self.show(element, identifier(&name, span), span);
        apply(
            call("map", vec![list], span),
            vec![Expr::Lambda {
                params: vec![name].into(),
                param_annotations: vec![None].into(),
                body: Box::new(body),
                span,
            }],
            span,
        )
    }

    /// An expression of type `String` that reads as `value` would print.
    fn show(&mut self, ty: &Type, value: Expr, span: Span) -> Expr {
        let ty = self.checker.resolve(ty);
        if !self.checker.mentions(&ty, needs_own_display) {
            return match ty {
                Type::String => value,
                _ => call("toString", vec![value], span),
            };
        }
        if dispatch_key_for_type(&ty).is_some_and(|name| self.shown_by_method.contains(&name)) {
            let access = Expr::FieldAccess {
                target: Box::new(value),
                field: "toString".to_owned(),
                span,
            };
            return apply(access, Vec::new(), span);
        }
        if !matches!(&ty, Type::Record(..) | Type::Enum(..)) {
            return self.show_parts(&ty, value, span);
        }
        if let Some(outer) = self.showing.iter_mut().find(|outer| outer.ty == ty) {
            outer.contains_itself = true;
            return call(&outer.function, vec![value], span);
        }
        if let Some((_, function)) = self.shows.iter().find(|(shown, _)| *shown == ty) {
            return call(function, vec![value], span);
        }
        // A type that grows with each level would never repeat.
        const DEEPEST: usize = 32;
        let refused = || {
            unsupported(
                format_args!("displaying a value of type {}", display_type(&ty)),
                span,
            )
        };
        if self.showing.len() >= DEEPEST {
            return refused();
        }
        let function = self.fresh_name();
        self.showing.push(Showing {
            ty: ty.clone(),
            function: function.clone(),
            contains_itself: false,
        });
        let bound = self.fresh_name();
        let shown = self.show_parts(&ty, identifier(&bound, span), span);
        if !self.showing.pop().is_some_and(|this| this.contains_itself) {
            return bind(bound, value, shown, span);
        }
        let Some(annotation) = crate::concrete_annotation(&ty) else {
            return refused();
        };
        let annotated = |text: &str| {
            Some(TypeAnnotation {
                text: erase_annotation(text),
                span,
            })
        };
        self.made.push(Expr::DefDecl {
            name: function.clone(),
            details: Box::new(DefDetails {
                operator: false,
                evidence_owner: None,
                type_params: Vec::new(),
                constraints: Vec::new(),
                params: vec![bound],
                param_annotations: vec![annotated(&annotation)],
                return_annotation: annotated("String"),
                deprecated: None,
                test: false,
            }),
            body: Box::new(shown),
            span,
        });
        self.shows.push((ty, function.clone()));
        call(&function, vec![value], span)
    }

    /// `show` for what has a type of its own inside.
    fn show_parts(&mut self, ty: &Type, value: Expr, span: Span) -> Expr {
        match ty {
            Type::Nullable(inner) => {
                let bound = self.fresh_name();
                let shown = self.show(inner, identifier(&bound, span), span);
                let shown = Expr::If {
                    condition: Box::new(Expr::Binary {
                        lhs: Box::new(identifier(&bound, span)),
                        op: BinaryOp::Equal,
                        rhs: Box::new(Expr::Null { span }),
                        span,
                    }),
                    then_branch: Box::new(string("null", span)),
                    else_branch: Some(Box::new(shown)),
                    span,
                };
                bind(bound, value, shown, span)
            }
            Type::UInt64 => call("klassicNumericUInt64ToString", vec![value], span),
            Type::Float32 => call("__float32ToString", vec![value], span),
            Type::List(element) => concat(
                vec![
                    string("[", span),
                    self.joined(value, element, span),
                    string("]", span),
                ],
                span,
            ),
            Type::Set(element) => {
                let list = call("Set#toList", vec![value], span);
                concat(
                    vec![
                        string("%(", span),
                        self.joined(list, element, span),
                        string(")", span),
                    ],
                    span,
                )
            }
            Type::Map(key_type, value_type) => {
                let map = self.fresh_name();
                let bound = self.fresh_name();
                let entry = concat(
                    vec![
                        self.show(key_type, identifier(&bound, span), span),
                        string(": ", span),
                        self.show(
                            value_type,
                            call(
                                "Map#get",
                                vec![identifier(&map, span), identifier(&bound, span)],
                                span,
                            ),
                            span,
                        ),
                    ],
                    span,
                );
                let entries = apply(
                    call(
                        "map",
                        vec![call("Map#keys", vec![identifier(&map, span)], span)],
                        span,
                    ),
                    vec![Expr::Lambda {
                        params: vec![bound].into(),
                        param_annotations: vec![None].into(),
                        body: Box::new(entry),
                        span,
                    }],
                    span,
                );
                let text = concat(
                    vec![
                        string("%[", span),
                        call("join", vec![entries, string(", ", span)], span),
                        string("]", span),
                    ],
                    span,
                );
                bind(map, value, text, span)
            }
            Type::Record(name, args) => {
                let fields: Vec<(String, Type)> =
                    self.checker
                        .record_schemas
                        .get(name)
                        .map_or(Vec::new(), |schema| {
                            let substitutions = schema
                                .type_params
                                .iter()
                                .cloned()
                                .zip(args.iter().cloned())
                                .collect();
                            schema
                                .fields
                                .iter()
                                .map(|(field, ty)| {
                                    (field.clone(), substitute_generics(ty, &substitutions))
                                })
                                .collect()
                        });
                self.show_record(name, fields, value, span)
            }
            Type::StructuralRecord(row) => {
                let mut fields = Vec::new();
                let mut row = row.as_ref();
                while let Type::RowExtend(name, field, rest) = row {
                    fields.push((name.clone(), field.as_ref().clone()));
                    row = rest;
                }
                self.show_record("", fields, value, span)
            }
            Type::Enum(name, args) if name == crate::ARRAY && args.len() == 1 => {
                let list = call("Array#toList", vec![value], span);
                concat(
                    vec![
                        string("[", span),
                        self.joined(list, &args[0], span),
                        string("]", span),
                    ],
                    span,
                )
            }
            Type::Enum(name, args) => {
                let Some(schema) = self.checker.enum_schemas.get(name).cloned() else {
                    return unsupported(format_args!("displaying `{name}`"), span);
                };
                let substitutions = schema
                    .type_params
                    .iter()
                    .cloned()
                    .zip(args.iter().cloned())
                    .collect();
                let arms = schema
                    .variants
                    .iter()
                    .map(|(variant, fields)| {
                        let names: Vec<String> = fields.iter().map(|_| self.fresh_name()).collect();
                        let shown = if is_tuple_name(variant) { "" } else { variant };
                        let mut parts = vec![string(shown, span)];
                        for (index, (field, bound)) in fields.iter().zip(&names).enumerate() {
                            parts.push(string(if index == 0 { "(" } else { ", " }, span));
                            let field = substitute_generics(field, &substitutions);
                            parts.push(self.show(&field, identifier(bound, span), span));
                        }
                        if !fields.is_empty() {
                            parts.push(string(")", span));
                        }
                        klassic_syntax::MatchArm {
                            pattern: klassic_syntax::Pattern::Constructor {
                                name: variant.clone(),
                                args: names
                                    .into_iter()
                                    .map(|name| klassic_syntax::Pattern::Variable { name, span })
                                    .collect(),
                                span,
                            },
                            guard: None,
                            body: concat(parts, span),
                            span,
                        }
                    })
                    .collect();
                Expr::Match {
                    scrutinee: Box::new(value),
                    arms,
                    span,
                }
            }
            other => unsupported(
                format_args!("displaying a value of type {}", display_type(other)),
                span,
            ),
        }
    }

    fn show_record(
        &mut self,
        name: &str,
        fields: Vec<(String, Type)>,
        value: Expr,
        span: Span,
    ) -> Expr {
        let bound = self.fresh_name();
        let mut parts = vec![string(format!("{name} {{"), span)];
        let end = if fields.is_empty() { "}" } else { " }" };
        for (index, (field, ty)) in fields.into_iter().enumerate() {
            let before = if index > 0 { "; " } else { " " };
            parts.push(string(format!("{before}{field} = "), span));
            let access = Expr::FieldAccess {
                target: Box::new(identifier(&bound, span)),
                field,
                span,
            };
            parts.push(self.show(&ty, access, span));
        }
        parts.push(string(end, span));
        bind(bound, value, concat(parts, span), span)
    }

    fn joined(&mut self, list: Expr, element: &Type, span: Span) -> Expr {
        let shown = self.map_shown(list, element, span);
        call("join", vec![shown, string(", ", span)], span)
    }
}

/// `{ val name = value; body }`
fn bind(name: String, value: Expr, body: Expr, span: Span) -> Expr {
    Expr::Block {
        expressions: vec![
            Expr::VarDecl {
                mutable: false,
                name,
                annotation: None,
                value: Box::new(value),
                span,
            },
            body,
        ],
        span,
    }
}

/// `value` of type `from`, already lowered, converted to `to`.
fn convert(value: Expr, from: &Type, to: &Type, span: Span) -> Expr {
    if from == to {
        return value;
    }
    match (int_range(from), int_range(to)) {
        (Some((from_min, from_max)), Some((to_min, to_max))) => {
            if from_min >= to_min && from_max <= to_max {
                value
            } else if *from == Type::UInt64 {
                // A word with the top bit set is above every other type.
                let value = narrow(NON_NEGATIVE, value);
                if *to == Type::Int64 {
                    value
                } else {
                    narrow(range_check(to), value)
                }
            } else {
                narrow(range_check(to), value)
            }
        }
        (Some(_), None) => {
            // Rounding to a Double and then to a Float32 is not rounding once.
            let double = match (from, to) {
                (Type::UInt64, Type::Float32) => "klassicNumericUInt64ToFloat32",
                (Type::Int64, Type::Float32) => "klassicNumericInt64ToFloat32",
                (Type::UInt64, _) => "klassicNumericUInt64ToDouble",
                _ => "double",
            };
            let double = call(double, vec![value], span);
            if *to == Type::Float32 {
                narrow(NarrowKind::Float32, double)
            } else {
                double
            }
        }
        (None, Some(_)) => match to {
            Type::Int => call("int", vec![value], span),
            Type::UInt64 => call("klassicNumericDoubleToUInt64", vec![value], span),
            Type::Int64 => call("__float64ToInt64", vec![value], span),
            _ => narrow(range_check(to), call("__float64ToInt64", vec![value], span)),
        },
        (None, None) => {
            if *to == Type::Float32 {
                narrow(NarrowKind::Float32, value)
            } else {
                value
            }
        }
    }
}

/// `target._2`, for a `target` of the tuple type `name`, as a `match`. `None`
/// when the tuple has no such part.
pub fn read_tuple_part(target: Expr, name: &str, field: &str) -> Option<Expr> {
    let position = tuple_part(name, field)?;
    let parts: usize = name.strip_prefix("__Tuple")?.parse().ok()?;
    let span = target.span();
    let part = format!("__part_{field}");
    let args = (0..parts)
        .map(|at| {
            if at == position {
                Pattern::Variable {
                    name: part.clone(),
                    span,
                }
            } else {
                Pattern::Wildcard { span }
            }
        })
        .collect();
    Some(Expr::Match {
        scrutinee: Box::new(target),
        arms: vec![MatchArm {
            pattern: Pattern::Constructor {
                name: name.to_string(),
                args,
                span,
            },
            guard: None,
            body: identifier(part, span),
            span,
        }],
        span,
    })
}
