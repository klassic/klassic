//! A program together with what checking it found out.
//!
//! The native compiler asks several questions about the types of a program
//! while it rewrites it. One check answers all of them as long as the program
//! stays the same, and a large program takes long to check.

use klassic_span::Diagnostic;
use klassic_syntax::Expr;

use super::isolated::UserTypesGuard;
use super::{ProgramUses, TypeChecker, VariableType, concrete_annotation, numeric};

/// The checker knows an expression by its address, so the program is only lent
/// out for reading and for changes that leave every expression in its place.
pub struct CheckedProgram {
    expr: Expr,
    checker: TypeChecker,
}

/// A program before and after `CheckedProgram::resolve_dispatch` changed it.
pub struct ResolvedDispatch {
    pub before: Expr,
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
            Ok(_) => Ok(Self { expr, checker }),
            Err(error) => Err(Box::new((expr, error))),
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
    /// types it was used at. References inside extension declarations are left
    /// out, since a method there has no name of its own.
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

    /// Write types found by `variable_types` into the declarations. `write`
    /// must change nothing but annotations.
    pub fn annotate(&mut self, write: impl FnOnce(&mut Expr)) {
        write(&mut self.expr);
    }

    /// See `numeric::resolve_dispatch`. Answers this program if there is
    /// nothing to resolve.
    pub fn resolve_dispatch(mut self) -> Result<Self, Box<ResolvedDispatch>> {
        if !numeric::has_dispatch(&self.expr, &mut self.checker) {
            return Ok(self);
        }
        let before = self.expr.clone();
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
