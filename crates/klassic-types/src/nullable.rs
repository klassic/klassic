//! Values that may be `null`, of a type `T?`, and what the conditions around
//! an expression say about them.
//!
//! A `T` goes where a `T?` is expected, never the other way round. Behind
//! `if(x != null)`, an early `return`, or a match arm for `null`, the name
//! `x` stands for a `T` again.

use klassic_span::collections::HashSet;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{BinaryOp, Expr, Pattern, UnaryOp};

use super::numeric::key;
use super::{
    ARRAY, GenericVar, Type, TypeChecker, display_type, is_tuple_name, occurs_in, type_error,
};

/// A name, or a field read from one: `p.address.street`.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct Place {
    /// The number of the binding.
    binding: u32,
    mutable: bool,
    fields: Vec<String>,
}

/// What is known where the expression being checked stands.
#[derive(Clone, Default)]
pub(super) struct Flow {
    /// The places that do not hold `null`.
    present: HashSet<Place>,
    /// Nothing gets here: a `return` stands before it.
    dead: bool,
}

impl Flow {
    /// Go on where the place matched a non-null pattern.
    pub(super) fn assume_present(&mut self, place: &Option<Place>) {
        self.present.extend(place.iter().cloned());
    }

    /// What is known where two ways meet.
    pub(super) fn meet(self, other: Self) -> Self {
        match (self.dead, other.dead) {
            (true, _) => other,
            (_, true) => self,
            _ => Self {
                present: self.present.intersection(&other.present).cloned().collect(),
                dead: false,
            },
        }
    }
}

/// The type of `null`, or of a value that is `null` or a `ty`.
pub(super) fn nullable(ty: Type) -> Type {
    match ty {
        Type::Nullable(_) | Type::Dynamic => ty,
        ty => Type::Nullable(Box::new(ty)),
    }
}

/// What a value of the type is when it is not `null`.
pub(super) fn without_null(ty: &Type) -> &Type {
    match ty {
        Type::Nullable(inner) => inner,
        ty => ty,
    }
}

/// Whether `body` has a `null` where its value comes from, so that a function
/// that calls itself is known to answer with one before it is checked.
pub(super) fn ends_in_null(body: &Expr) -> bool {
    fn returns_null(expr: &Expr) -> bool {
        match expr {
            Expr::Exit {
                kind: klassic_syntax::ExitKind::Return,
                value,
                ..
            } => ends_in_null(value),
            Expr::Lambda { .. } | Expr::DefDecl { .. } => false,
            _ => {
                let mut found = false;
                expr.for_each_child(&mut |child| found = found || returns_null(child));
                found
            }
        }
    }
    match body {
        Expr::Null { .. } => true,
        Expr::Block { expressions, .. } => expressions.last().is_some_and(ends_in_null),
        Expr::Cleanup { body, .. } => ends_in_null(body),
        Expr::If {
            then_branch,
            else_branch: Some(else_branch),
            ..
        } => ends_in_null(then_branch) || ends_in_null(else_branch),
        Expr::Match { arms, .. } => arms.iter().any(|arm| ends_in_null(&arm.body)),
        Expr::ExitTarget { body, .. } => ends_in_null(body) || returns_null(body),
        _ => false,
    }
}

/// The names assigned in `expr`, those in functions included.
fn assigned_in(expr: &Expr, names: &mut HashSet<String>) {
    if let Expr::Assign { name, .. } = expr {
        names.insert(name.clone());
    }
    expr.for_each_child(&mut |child| assigned_in(child, names));
}

/// The names that functions in `expr` assign.
pub(super) fn assigned_by_functions(expr: &Expr, names: &mut HashSet<String>) {
    match expr {
        Expr::Lambda { .. } | Expr::DefDecl { .. } => {
            assigned_around(expr, &mut Vec::new(), names);
        }
        _ => expr.for_each_child(&mut |child| assigned_by_functions(child, names)),
    }
}

/// The names that `expr` assigns, except those it declares itself. `declared`
/// are the ones declared so far.
fn assigned_around(expr: &Expr, declared: &mut Vec<String>, names: &mut HashSet<String>) {
    if let Expr::Assign { name, .. } = expr
        && !declared.contains(name)
    {
        names.insert(name.clone());
    }
    let around = declared.len();
    expr.for_each_child(&mut |child| assigned_around(child, declared, names));
    declared.truncate(around);
    if let Expr::VarDecl { name, .. } = expr {
        declared.push(name.clone());
    }
}

impl TypeChecker {
    /// The place `expr` reads, if what it holds stays the same until an
    /// assignment that the checker sees.
    pub(super) fn place(&self, expr: &Expr) -> Option<Place> {
        match expr {
            Expr::Identifier { name, .. } => {
                let binding = self.lookup(name)?;
                (!binding.builtin && !binding.shared).then(|| Place {
                    binding: binding.number,
                    mutable: binding.mutable,
                    fields: Vec::new(),
                })
            }
            Expr::FieldAccess { target, field, .. } => {
                let mut place = self.place(target)?;
                place.fields.push(field.clone());
                Some(place)
            }
            _ => None,
        }
    }

    /// The places that hold no `null` when `condition` answers `outcome`.
    fn present_when(&self, condition: &Expr, outcome: bool) -> HashSet<Place> {
        match condition {
            Expr::Unary {
                op: UnaryOp::Not,
                expr,
                ..
            } => self.present_when(expr, !outcome),
            Expr::Binary { lhs, op, rhs, .. } => match op {
                BinaryOp::Equal | BinaryOp::NotEqual
                    if matches!(op, BinaryOp::NotEqual) == outcome =>
                {
                    match (lhs.as_ref(), rhs.as_ref()) {
                        (Expr::Null { .. }, other) | (other, Expr::Null { .. }) => {
                            self.place(other).into_iter().collect()
                        }
                        _ => HashSet::default(),
                    }
                }
                BinaryOp::LogicalAnd | BinaryOp::LogicalOr => {
                    let left = self.present_when(lhs, outcome);
                    let right = self.present_when(rhs, outcome);
                    if matches!(op, BinaryOp::LogicalAnd) == outcome {
                        left.union(&right).cloned().collect()
                    } else {
                        left.intersection(&right).cloned().collect()
                    }
                }
                _ => HashSet::default(),
            },
            _ => HashSet::default(),
        }
    }

    /// Go on where `condition` has answered `outcome`.
    pub(super) fn assume(&mut self, condition: &Expr, outcome: bool) {
        let present = self.present_when(condition, outcome);
        if present.is_empty() {
            return;
        }
        self.flow.present.extend(present);
        let mut assigned = HashSet::default();
        assigned_in(condition, &mut assigned);
        self.forget_places(&assigned);
    }

    /// A failed guard can change a variable even though the next pattern
    /// still matches the original value. Keep narrowing the pattern binding,
    /// but stop narrowing the place if its root was reassigned.
    pub(super) fn check_match_guard(
        &mut self,
        guard: &Expr,
        fallthrough: &mut Flow,
        subject: &mut Option<Place>,
    ) -> Result<(), Diagnostic> {
        self.guard_writes.push(HashSet::default());
        let ty = self.infer_expr(guard);
        let writes = self.guard_writes.pop().expect("checking a guard");
        self.unify(ty?, Type::Bool, guard.span())?;
        self.assume(guard, true);
        fallthrough
            .present
            .retain(|place| !writes.contains(&place.binding));
        if subject
            .as_ref()
            .is_some_and(|place| writes.contains(&place.binding))
        {
            *subject = None;
        }
        Ok(())
    }

    fn forget_places(&mut self, names: &HashSet<String>) {
        for name in names {
            if let Some(number) = self.lookup(name).map(|binding| binding.number) {
                self.flow.present.retain(|place| place.binding != number);
            }
        }
    }

    /// Get ready for `parts`, which can run more than once or stop halfway.
    pub(super) fn forget_assigned_in(&mut self, parts: &[&Expr]) {
        if self.flow.present.is_empty() {
            return;
        }
        let mut assigned = HashSet::default();
        for part in parts {
            assigned_in(part, &mut assigned);
        }
        self.forget_places(&assigned);
    }

    /// What `flow` says inside a function, which runs at any later time.
    pub(super) fn inside_function(flow: &Flow) -> Flow {
        let lasting = flow.present.iter().filter(|place| !place.mutable);
        Flow {
            present: lasting.cloned().collect(),
            dead: false,
        }
    }

    /// Meet the flow kept in `other`, after a part that may have been skipped.
    pub(super) fn meet_flow(&mut self, other: Flow) {
        self.flow = std::mem::take(&mut self.flow).meet(other);
    }

    pub(super) fn end_flow(&mut self) {
        self.flow.dead = true;
    }

    /// `name` holds a value of the type `ty` from now on.
    pub(super) fn assigned(&mut self, name: &str, ty: &Type) {
        let Some(binding) = self.lookup(name) else {
            return;
        };
        let place = Place {
            binding: binding.number,
            mutable: true,
            fields: Vec::new(),
        };
        let shared = binding.shared;
        for writes in &mut self.guard_writes {
            writes.insert(place.binding);
        }
        self.flow
            .present
            .retain(|known| known.binding != place.binding);
        let ty = self.resolve(ty);
        let known = !matches!(ty, Type::Nullable(_) | Type::Var(_)) && !ty.is_dynamic_like();
        if known && !shared {
            self.flow.present.insert(place);
        }
    }

    /// The type of `expr`, declared as `ty`, at this place.
    pub(super) fn present_type(&self, expr: &Expr, ty: Type) -> Type {
        if self.flow.present.is_empty() {
            return ty;
        }
        match self.resolve(&ty) {
            Type::Nullable(inner)
                if self
                    .place(expr)
                    .is_some_and(|place| self.flow.present.contains(&place)) =>
            {
                *inner
            }
            _ => ty,
        }
    }

    /// The same for a place that is read, which is noted for the lowering.
    pub(super) fn present_here(&mut self, expr: &Expr, ty: Type) -> Type {
        if self.flow.present.is_empty() {
            return ty;
        }
        let present = self.present_type(expr, ty.clone());
        if present != ty {
            self.numeric.mark_present(expr);
        }
        present
    }

    /// `expr` is about to be checked and has to be of type `expected`. For a
    /// constructor in it that says which of its parameters may be null, even
    /// where the first argument alone would say otherwise: `#Pair(1, null)`,
    /// and what the parameters of a lambda in it are: `#Lens((p) => p.name)`.
    pub(super) fn want(&mut self, expr: &Expr, expected: &Type) {
        let expected = self.resolve(expected);
        if let Expr::If { .. } | Expr::Match { .. } = expr {
            self.wanted_branches.insert(key(expr), expected.clone());
        }
        match (expr, without_null(&expected)) {
            (Expr::ExitTarget { body, .. }, _) => self.want(body, &expected),
            (Expr::Block { expressions, .. }, _) => {
                if let Some(last) = expressions.last() {
                    self.want(last, &expected);
                }
            }
            (
                Expr::If {
                    then_branch,
                    else_branch: Some(else_branch),
                    ..
                },
                _,
            ) => {
                self.want(then_branch, &expected);
                self.want(else_branch, &expected);
            }
            (Expr::Match { arms, .. }, _) => {
                for arm in arms {
                    self.want(&arm.body, &expected);
                }
            }
            (Expr::ListLiteral { elements, .. }, Type::List(element))
            | (Expr::SetLiteral { elements, .. }, Type::Set(element)) => {
                for held in elements {
                    self.want(held, element);
                }
            }
            (Expr::MapLiteral { entries, .. }, Type::Map(key, value)) => {
                for (held_key, held) in entries {
                    self.want(held_key, key);
                    self.want(held, value);
                }
            }
            (Expr::Call { arguments, .. } | Expr::RecordConstructor { arguments, .. }, _)
                if self.mentions(&expected, |ty| matches!(ty, Type::Nullable(_)))
                    || arguments
                        .iter()
                        .any(|held| matches!(held, Expr::Lambda { .. })) =>
            {
                self.wanted.insert(key(expr), expected);
            }
            _ => {}
        }
    }

    /// `error` says that the branches of `expr`, an `if` or a `match`, are of
    /// different types. Where it is known which type they should be of, the
    /// first one of another type is the one to change.
    pub(super) fn blame_branch<'e>(
        &mut self,
        expr: &Expr,
        branches: impl IntoIterator<Item = (&'e Expr, Type)>,
        error: Diagnostic,
    ) -> Diagnostic {
        let unclear = |ty: &Type| matches!(ty, Type::Var(_) | Type::Dynamic);
        let Some(wanted) = self.wanted_branches.get(&key(expr)).cloned() else {
            return error;
        };
        if self.mentions(&wanted, unclear) {
            return error;
        }
        for (branch, ty) in branches {
            let ty = self.resolve(&ty);
            if self.mentions(&ty, unclear) {
                return error;
            }
            if without_null(&ty) != without_null(&wanted) {
                return mismatch(&wanted, &ty, branch.span());
            }
        }
        error
    }

    /// The type that `want` noted for `expr`.
    pub(super) fn wanted_of(&mut self, expr: &Expr) -> Option<Type> {
        let wanted = self.wanted.remove(&key(expr))?;
        Some(without_null(&wanted).clone())
    }

    /// The type a call in a place for `wanted` is made for, null included, if
    /// only that place says which it is: `if(c) decode(text) else name` reads
    /// a `String?` where one is declared, not a `String` after its `else`.
    pub(super) fn answer_as_wanted(
        &mut self,
        expr: &Expr,
        function: &Type,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let Some(wanted @ Type::Nullable(_)) = self.wanted.get(&key(expr)).cloned() else {
            return Ok(());
        };
        let Expr::Call { callee, .. } = expr else {
            return Ok(());
        };
        let Expr::Identifier { name, .. } = callee.as_ref() else {
            return Ok(());
        };
        let Type::Function(params, result) = self.resolve(function) else {
            return Ok(());
        };
        let result = self.resolve(&result);
        // One of the function's own, not that of an argument, or of something
        // around the call whose type is not known yet.
        let declared = self.lookup(name).map(|binding| binding.ty.clone());
        let is_own = matches!(result, Type::Var(_))
            && !params
                .iter()
                .any(|param| self.mentions(param, |ty| matches!(ty, Type::Var(_))))
            && matches!(declared.map(|ty| self.resolve(&ty)), Some(Type::Function(_, declared))
                if self.resolve(&declared) != result);
        if is_own {
            self.unify(result, wanted, span)?;
        }
        Ok(())
    }

    /// Let the open arguments of `made`, the type a constructor makes, be those
    /// of `wanted`.
    pub(super) fn make_as_wanted(&mut self, made: &Type, wanted: Option<Type>) {
        let (name, made, wanted_name, wanted) = match (self.resolve(made), wanted) {
            (Type::Record(name, made), Some(Type::Record(wanted_name, wanted)))
            | (Type::Enum(name, made), Some(Type::Enum(wanted_name, wanted))) => {
                (name, made, wanted_name, wanted)
            }
            _ => return,
        };
        if name != wanted_name {
            return;
        }
        for (made, wanted) in made.into_iter().zip(wanted) {
            if let Type::Var(id) = made
                && !self.mentions(&wanted, |ty| matches!(ty, Type::Dynamic))
                && !occurs_in(GenericVar::Type(id), &wanted)
            {
                self.bind_var(GenericVar::Type(id), wanted);
            }
        }
    }

    /// The type of what is one of two values, like the branches of an `if`.
    pub(super) fn join(&mut self, left: Type, right: Type, span: Span) -> Result<Type, Diagnostic> {
        let (left, right) = (self.resolve(&left), self.resolve(&right));
        match (left, right) {
            (Type::Nullable(left), right) => Ok(nullable(self.join(
                *left,
                without_null(&right).clone(),
                span,
            )?)),
            (left, Type::Nullable(right)) => Ok(nullable(self.join(left, *right, span)?)),
            (Type::List(left), Type::List(right)) => {
                Ok(Type::List(Box::new(self.join(*left, *right, span)?)))
            }
            (Type::Set(left), Type::Set(right)) => {
                Ok(Type::Set(Box::new(self.join(*left, *right, span)?)))
            }
            (Type::Map(key, value), Type::Map(other_key, other_value)) => Ok(Type::Map(
                Box::new(self.join(*key, *other_key, span)?),
                Box::new(self.join(*value, *other_value, span)?),
            )),
            (Type::Enum(name, args), Type::Enum(other, others))
                if name == other
                    && args.len() == others.len()
                    && (is_tuple_name(&name)
                        || self.only_holds(&Type::Enum(name.clone(), args.clone()))) =>
            {
                let args = args
                    .into_iter()
                    .zip(others)
                    .map(|(left, right)| self.join(left, right, span))
                    .collect::<Result<_, _>>()?;
                Ok(Type::Enum(name, args))
            }
            (left, right) => self.unify(left, right, span),
        }
    }

    /// Whether values of the record or enum `ty` only hold values of its type
    /// arguments: none is taken by a function or put into an array, so that
    /// an `Option<Int>` is an `Option<Int?>` as well.
    pub(super) fn only_holds(&self, ty: &Type) -> bool {
        let (name, bare) = match ty {
            Type::Enum(name, _) => (name, Type::Enum(name.clone(), Vec::new())),
            Type::Record(name, _) => (name, Type::Record(name.clone(), Vec::new())),
            _ => return false,
        };
        name != ARRAY
            && !self.mentions(&bare, |ty| {
                matches!(ty, Type::Function(..))
                    || matches!(ty, Type::Enum(name, _) if name == ARRAY)
            })
    }

    /// Check that two values can be equal. One of a type that nothing says
    /// yet, compared with something that can be `null`, can be `null` too.
    pub(super) fn compare(
        &mut self,
        left: Type,
        right: Type,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let (left, right) = (self.resolve(&left), self.resolve(&right));
        match (&left, &right) {
            (Type::Var(_), Type::Nullable(_)) | (Type::Nullable(_), Type::Var(_)) => {
                self.unify(left, right, span)?;
            }
            _ => {
                self.join(left, right, span)?;
            }
        }
        Ok(())
    }

    /// Refuse to ask whether `expr` is `null` when its type says that it never
    /// is. Once more is fine where the program has found out already.
    pub(super) fn reject_vain_test(
        &self,
        expr: &Expr,
        ty: &Type,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let known = self
            .place(expr)
            .is_some_and(|place| self.flow.present.contains(&place));
        if known {
            return Ok(());
        }
        let element = matches!(expr, Expr::Call { callee, .. }
            if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "Array#get"));
        let ty = self.resolve(ty);
        match self.never_null(&ty) {
            Some(message) if element => Err(type_error(
                span,
                format!("{message}; for a key that a map may lack, use `m.get(key)`"),
            )),
            Some(message) => Err(type_error(span, message)),
            None => Ok(()),
        }
    }

    /// Why a value of the type `ty` cannot be `null`, if it cannot.
    pub(super) fn never_null(&self, ty: &Type) -> Option<String> {
        let ty = self.resolve(ty);
        let certain = ty.is_numeric()
            || matches!(
                ty,
                Type::Bool
                    | Type::String
                    | Type::Unit
                    | Type::List(_)
                    | Type::Set(_)
                    | Type::Map(..)
                    | Type::Enum(..)
                    | Type::Function(..)
                    | Type::Record(..)
                    | Type::StructuralRecord(_)
            );
        let instead = match &ty {
            Type::Enum(name, _) if name == "Option" => {
                "; test it with `x.isSome()`, `x.getOrElse(other)` or `x match { case Some(v) => ...; case None => ... }`"
            }
            _ => "",
        };
        certain.then(|| {
            format!(
                "this is never null, its type is {}{instead}",
                display_type(&ty)
            )
        })
    }

    /// Declare what `pattern` binds in a match on `scrutinee`, whose type is
    /// `ty`. `null_taken` says that an arm before takes `null`.
    pub(super) fn matched_type(&self, pattern: &Pattern, ty: &Type, null_taken: bool) -> Type {
        let ty = self.resolve(ty);
        match pattern {
            Pattern::Variable { .. } | Pattern::Wildcard { .. } if !null_taken => ty,
            _ => without_null(&ty).clone(),
        }
    }

    /// Refuse arguments that may be `null` to a builtin whose type does not say
    /// what it takes. Those that show or compare a value take any.
    pub(super) fn reject_null_arguments(
        &self,
        callee: &Expr,
        callee_type: &Type,
        arguments: &[Expr],
    ) -> Result<(), Diagnostic> {
        const TAKE_NULL: &[&str] = &[
            "assertResult",
            "print",
            "printError",
            "println",
            "printlnError",
            "toString",
        ];
        let Expr::Identifier { name, .. } = callee else {
            return Ok(());
        };
        let builtin = self.lookup(name).is_none_or(|binding| binding.builtin);
        if !builtin || TAKE_NULL.contains(&name.as_str()) {
            return Ok(());
        }
        let Type::Function(params, _) = self.resolve(callee_type) else {
            return Ok(());
        };
        for (argument, param) in arguments.iter().zip(params) {
            if matches!(param, Type::Dynamic)
                && let Some(ty) = self.node_type(argument)
            {
                self.reject_null(&ty, argument.span())?;
            }
        }
        Ok(())
    }

    /// Name the element of a list literal that may be `null` where the
    /// `expected` list holds none, rather than the whole list.
    pub(super) fn reject_null_elements(
        &self,
        list: &Expr,
        expected: &Type,
    ) -> Result<(), Diagnostic> {
        let (Expr::ListLiteral { elements, .. }, Type::List(expected)) = (list, expected) else {
            return Ok(());
        };
        let expected = self.resolve(expected);
        if matches!(expected, Type::Nullable(_) | Type::Var(_)) || expected.is_dynamic_like() {
            return Ok(());
        }
        for element in elements {
            if matches!(element, Expr::Null { .. }) {
                let null = nullable(Type::Var(0));
                return Err(mismatch(&expected, &null, element.span()));
            }
            if let Some(ty @ Type::Nullable(_)) = self.node_type(element) {
                return Err(mismatch(&expected, &ty, element.span()));
            }
        }
        Ok(())
    }

    /// Refuse a value that may be `null` where that would stop the program.
    pub(super) fn reject_null(&self, ty: &Type, span: Span) -> Result<(), Diagnostic> {
        match self.resolve(ty) {
            ty @ Type::Nullable(_) => Err(type_error(span, may_be_null(&ty))),
            _ => Ok(()),
        }
    }
}

/// What to say about a value of the type `ty` that is used like one that
/// cannot be `null`.
pub(super) fn may_be_null(ty: &Type) -> String {
    match ty {
        Type::Nullable(inner) if matches!(**inner, Type::Var(_)) => {
            "this is null, which cannot be used here".to_string()
        }
        _ => format!(
            "this may be null, its type is {}; test it with `if(x != null)` or a \
             `match` with `case null` first",
            display_type(ty)
        ),
    }
}

/// The error for a value of the type `found` where an `expected` belongs.
pub(super) fn mismatch(expected: &Type, found: &Type, span: Span) -> Diagnostic {
    let message = match (expected, found) {
        (Type::Nullable(_), Type::Nullable(_)) => None,
        (_, Type::Nullable(inner))
            if std::mem::discriminant(&**inner) == std::mem::discriminant(expected)
                || matches!(**inner, Type::Var(_)) =>
        {
            Some(format!(
                "type mismatch: expected {}, but {}",
                display_type(expected),
                may_be_null(found)
            ))
        }
        _ => None,
    };
    type_error(
        span,
        message.unwrap_or_else(|| {
            let instead = crate::habits::conversion(expected, found);
            format!(
                "type mismatch: expected {}, found {}{}",
                display_type(expected),
                display_type(found),
                instead.map_or(String::new(), |instead| format!("; {instead}"))
            )
        }),
    )
}
