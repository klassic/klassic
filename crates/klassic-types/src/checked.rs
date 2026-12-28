//! A program together with what checking it found out.
//!
//! The native compiler asks several questions about the types of a program
//! while it rewrites it. One check answers all of them as long as the program
//! stays the same, and a large program takes long to check.

use klassic_span::collections::HashSet;
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, TypeAnnotation};

use super::isolated::UserTypesGuard;
use super::{ProgramUses, TypeChecker, VariableType, concrete_annotation, numeric};

/// The checker knows an expression by its address, so the program is only lent
/// out for reading and for changes that leave every expression in its place.
pub struct CheckedProgram {
    expr: Expr,
    checker: TypeChecker,
    /// What `leave_out` took from functions that stay.
    removed: Vec<Expr>,
}

/// A program before and after `CheckedProgram::resolve_dispatch` changed it.
pub struct ResolvedDispatch {
    /// Only if it was asked for.
    pub before: Option<Expr>,
    pub after: Expr,
}

impl CheckedProgram {
    /// Check a standalone program like `typecheck_program_isolated`. One that
    /// has mistakes comes back with them.
    pub fn check(expr: Expr) -> Result<Self, Box<(Expr, Diagnostic)>> {
        let _scope = UserTypesGuard::enter();
        let mut checker = TypeChecker {
            function_uses: Some(Vec::new()),
            variable_types: Some(Vec::new()),
            ..TypeChecker::default()
        };
        checker.push_scope();
        checker.install_builtins();
        match checker.infer_program(&expr) {
            Ok(_) => Ok(Self {
                expr,
                checker,
                removed: Vec::new(),
            }),
            Err(error) => Err(Box::new((expr, error))),
        }
    }

    /// The same for a program as it was written, which can also name types that
    /// do not exist.
    pub fn check_written(expr: Expr) -> Result<Self, Box<(Expr, Diagnostic)>> {
        match numeric::reject_unknown_types(&expr, std::iter::empty()) {
            Ok(()) => Self::check(expr),
            Err(error) => Err(Box::new((expr, error))),
        }
    }

    /// The methods that operators in generic functions stand for, at the types
    /// the program uses these functions at.
    pub fn reached_operators(&self) -> &HashSet<String> {
        &self.checker.reached_operators
    }

    /// The names declared outside of functions with a type that uses had to
    /// settle, as that of `mutable xs = []`.
    pub fn open_names(&self) -> HashSet<String> {
        let outermost = self.checker.scopes.first().into_iter();
        let declared = outermost.flat_map(|scope| scope.iter());
        declared
            .filter(|(_, binding)| !binding.builtin && !binding.open.is_empty())
            .map(|(name, _)| name.clone())
            .collect()
    }

    /// The type, without its arguments, of the value whose member is taken at
    /// `span`, if it is the same in every use. `normalise_receiver_annotation`
    /// writes that of an extension in the same way.
    pub fn receiver_at(&self, span: Span) -> Option<&str> {
        self.checker.receivers.get(&span)?.as_deref()
    }

    /// Take the functions `names` out, and parts of others, which `remove`
    /// answers. It must do so without moving an expression outside of functions,
    /// and nothing left may use them.
    pub fn leave_out(
        &mut self,
        names: &HashSet<String>,
        remove: impl FnOnce(&mut Expr) -> Vec<Expr>,
    ) {
        let removed = remove(&mut self.expr);
        let mut places: Vec<Span> = removed.iter().map(Expr::span).collect();
        places.sort_unstable_by_key(|place| place.start);
        let is_removed = |span: Span| {
            let after = places.partition_point(|place| place.start <= span.start);
            after > 0 && span.end <= places[after - 1].end
        };
        // No new expression may get the address of one that had another type.
        self.removed.extend(removed);
        let functions = self.checker.function_uses.iter_mut();
        let variables = self.checker.variable_types.iter_mut();
        for uses in functions
            .chain(variables)
            .chain([&mut self.checker.method_uses])
        {
            uses.retain(|used| {
                let enclosing = used.enclosing_def.as_ref();
                enclosing.is_none_or(|enclosing| !names.contains(enclosing))
                    && !is_removed(used.span)
            });
        }
    }

    pub fn expr(&self) -> &Expr {
        &self.expr
    }

    pub fn into_expr(self) -> Expr {
        self.expr
    }

    /// For every reference to a function-typed name or an extension method
    /// whose type at that point is fully concrete, the parameter and result
    /// types it was used at. References inside extension methods that leave a type
    /// open are left out.
    ///
    /// With `defaults`, a type nothing in the program decides, like the element
    /// type of `last([])`, counts as `Int` in the uses outside every `def`: no
    /// value of it can exist, so any type will do.
    pub fn uses(&self, defaults: bool) -> ProgramUses {
        let functions = self.checker.function_uses.as_deref().unwrap_or_default();
        ProgramUses {
            functions: self.checker.concrete_uses(functions, defaults),
            methods: self
                .checker
                .concrete_uses(&self.checker.method_uses, defaults),
        }
    }

    /// The types of the unannotated variables, where fully concrete. What
    /// `mutable xs = []` holds is only settled by the assignments to it, which
    /// the native compiler reads after the declaration.
    pub fn variable_types(&self) -> Vec<VariableType> {
        let declarations = self.checker.variable_types.as_deref().unwrap_or_default();
        declarations
            .iter()
            .filter_map(|declared| {
                Some(VariableType {
                    enclosing_def: declared.enclosing_def.clone(),
                    name: declared.name.clone(),
                    span: declared.span,
                    // `generic` has no other meaning for a variable.
                    mutable: !declared.generic,
                    annotation: concrete_annotation(&self.checker.resolve(&declared.ty))?,
                })
            })
            .collect()
    }

    /// Write the types of `expr` in other words, or those that `variable_types`
    /// found into the declarations. `write` must change nothing else.
    pub fn annotate(&mut self, write: impl FnOnce(&mut Expr)) {
        write(&mut self.expr);
    }

    /// Let `visit` choose values to write the types of. For each it calls its
    /// second argument with the place, whether the variable is `mutable`, the
    /// type and a span, and `made` becomes `{ val $new: T = made; $new }`. Answers whether
    /// what the check found is still true: it is if each type is the one that
    /// the check found for the value, since that changes no other type.
    pub fn declare_values(
        &mut self,
        visit: impl FnOnce(&mut Expr, &mut dyn FnMut(&mut Expr, bool, &str, Span)),
    ) -> bool {
        const NEW: &str = "$new";
        let checker = &mut self.checker;
        let mut holds = true;
        visit(&mut self.expr, &mut |place, mutable, text, span| {
            let ty = checker.node_type(place).filter(|ty| {
                // A type with a variable in it has no annotation.
                !mutable && concrete_annotation(ty).as_deref() == Some(text)
            });
            let name = || Expr::Identifier {
                name: NEW.to_owned(),
                span,
            };
            let made = std::mem::replace(place, Expr::Unit { span });
            *place = Expr::Block {
                expressions: vec![
                    Expr::VarDecl {
                        mutable,
                        name: NEW.to_owned(),
                        annotation: Some(
                            TypeAnnotation {
                                text: text.to_owned(),
                                span,
                            }
                            .into(),
                        ),
                        value: Box::new(made),
                        span,
                    },
                    name(),
                ],
                span,
            };
            match ty {
                Some(ty) => checker.numeric.declare_value(place, &ty),
                None => holds = false,
            }
        });
        holds
    }

    /// See `numeric::resolve_dispatch`. Answers this program if there is
    /// nothing to resolve.
    pub fn resolve_dispatch(mut self, keep_before: bool) -> Result<Self, Box<ResolvedDispatch>> {
        if !numeric::has_dispatch(&self.expr, &mut self.checker) {
            return Ok(self);
        }
        let before = keep_before.then(|| self.expr.clone());
        numeric::resolve_dispatch(&mut self.expr, &mut self.checker);
        Err(Box::new(ResolvedDispatch {
            before,
            after: self.expr,
        }))
    }

    /// See `numeric::lower`.
    pub fn lower(mut self) -> Expr {
        numeric::lower(&mut self.expr, &self.checker);
        self.expr
    }
}
