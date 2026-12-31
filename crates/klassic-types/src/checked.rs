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
    pub(super) inputs: super::LoweringInputs,
    expr: Expr,
    checker: TypeChecker,
    /// What `leave_out` took from functions that stay.
    removed: Vec<Expr>,
}

/// A program before and after `CheckedProgram::resolve_dispatch` changed it.
pub struct ResolvedDispatch {
    /// Only if it was asked for.
    pub before: Option<Expr>,
    /// The new program, checked, or with its mistakes.
    pub after: Result<CheckedProgram, Box<(Expr, Diagnostic)>>,
}

/// The driver resolves ownership and visibility. Only the checker
/// can produce a contract with settled type schemes and evidence.
pub struct PublicTypes<'a> {
    pub path: &'a str,
    pub prefix: &'a str,
    pub owned: &'a dyn Fn(Span) -> bool,
    pub visible: &'a dyn Fn(Span) -> bool,
    pub publish: &'a dyn Fn(super::ModuleTypes, super::CheckedUnit),
}

impl CheckedProgram {
    /// Check a standalone program like `typecheck_program_isolated`. One that
    /// has mistakes comes back with them.
    pub fn check(expr: Expr) -> Result<Self, Box<(Expr, Diagnostic)>> {
        let checker = TypeChecker {
            function_uses: Some(Vec::new()),
            variable_types: Some(Vec::new()),
            ..TypeChecker::default()
        };
        Self::check_with(checker, expr)
    }

    pub fn lowering_inputs(&self) -> super::LoweringInputs {
        self.inputs.clone()
    }

    pub(super) fn check_with(
        checker: TypeChecker,
        expr: Expr,
    ) -> Result<Self, Box<(Expr, Diagnostic)>> {
        Self::check_in(checker, expr, None, false, None, vec![], false)
    }
    fn check_in(
        mut checker: TypeChecker,
        mut expr: Expr,
        store: Option<&dyn klassic_syntax::ModuleStore>,
        explain: bool,
        publication: Option<PublicTypes<'_>>,
        units: Vec<(&str, usize, &[u8])>,
        written: bool,
    ) -> Result<Self, Box<(Expr, Diagnostic)>> {
        let _scope = UserTypesGuard::enter();
        checker.push_scope();
        checker.install_builtins();
        match checker.infer_cached(&expr, store, explain) {
            Ok(_) => {
                checker.private_methods.rename(&mut expr, &checker);
                let contracts = if written {
                    match super::resources::check_unit(
                        &checker,
                        &expr,
                        store,
                        &units,
                        publication.as_ref(),
                    ) {
                        Ok(contracts) => contracts,
                        Err(error) => return Err(Box::new((expr, error))),
                    }
                } else {
                    Default::default()
                };
                if let Some(output) = publication {
                    let items = match &expr {
                        Expr::Block { expressions, .. } => expressions.as_slice(),
                        one => std::slice::from_ref(one),
                    };
                    let types = super::ModuleTypes::project(
                        &checker,
                        items,
                        output.path,
                        output.prefix,
                        output.visible,
                    );
                    match types {
                        Ok(mut types) => {
                            types.resources = contracts;
                            match super::CheckedUnit::capture(
                                &checker,
                                items,
                                output.prefix,
                                output.owned,
                            ) {
                                Ok(body) => (output.publish)(types, body),
                                Err(error) => return Err(Box::new((expr, error))),
                            }
                        }
                        Err(error) => return Err(Box::new((expr, error))),
                    }
                }
                // Only lowering can request the implementation. A source
                // error must be diagnosed without decoding any dependency.
                let importing = !units.is_empty();
                for (path, base, bytes) in units {
                    let site = Span::new(base, base);
                    let Ok(unit) = klassic_span::with_span_base(base, || {
                        postcard::from_bytes::<super::CheckedUnit>(bytes)
                    }) else {
                        return Err(Box::new((
                            expr,
                            super::type_error(site, format!("invalid checked unit {path}")),
                        )));
                    };
                    if let Err(error) = unit.import(&mut checker, site) {
                        return Err(Box::new((expr, error)));
                    }
                }
                let inputs = if importing {
                    super::LoweringInputs::from_imports(&checker, &mut expr)
                } else {
                    super::LoweringInputs::default()
                };
                if let Err(error) = checker.attach_imports(&mut expr, explain) {
                    return Err(Box::new((expr, error)));
                }
                Ok(Self {
                    inputs,
                    expr,
                    checker,
                    removed: Vec::new(),
                })
            }
            Err(error) => Err(Box::new((expr, error))),
        }
    }

    /// Check the program after changes: `changed` has new expressions for some
    /// places, and `added` functions to go behind the places they are listed
    /// with, in ascending order. Answers what `check` would.
    pub fn check_changed(
        mut self,
        changed: Vec<(usize, Expr)>,
        added: Vec<(usize, Expr)>,
    ) -> Result<Self, Box<(Expr, Diagnostic)>> {
        let Expr::Block { expressions, .. } = &mut self.expr else {
            return self.inputs.check(self.expr);
        };
        let mut unchanged: HashSet<String> = HashSet::default();
        let mut has_new_methods = false;
        // No new expression may get the address of one that had another type, so
        // the replaced ones are kept, and the list that they all were in.
        let mut places = Vec::with_capacity(expressions.len() + added.len());
        let mut changed = changed.into_iter().peekable();
        let mut added = added.into_iter().peekable();
        for (place, expression) in expressions.iter_mut().enumerate() {
            if let Some((_, new)) = changed.next_if(|(changed, _)| *changed == place) {
                // What a method answers can reach every function.
                has_new_methods |= matches!(
                    new,
                    Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. }
                );
                places.push(new);
            } else {
                if let Expr::DefDecl { name, .. } = expression {
                    unchanged.insert(name.clone());
                }
                let span = expression.span();
                places.push(std::mem::replace(expression, Expr::Unit { span }));
            }
            while let Some((_, new)) = added.next_if(|(before, _)| *before == place) {
                places.push(new);
            }
        }
        let replaced = std::mem::replace(expressions, places);
        if has_new_methods || !self.inputs.is_empty() {
            return self.inputs.check(self.expr);
        }
        let span = self.expr.span();
        let mut removed = self.removed;
        removed.push(Expr::Block {
            expressions: replaced,
            span,
        });
        let checker = self.checker.for_changed(unchanged);
        let expr = self.expr;
        match Self::check_with(checker, expr) {
            Ok(mut checked) if checked.checker.stands_by_earlier(&checked.expr) => {
                checked.checker.earlier = None;
                checked.removed = removed;
                #[cfg(debug_assertions)]
                checked.compare_with_full_check();
                Ok(checked)
            }
            // Messages are those of a check of everything.
            Ok(checked) => Self::check(checked.expr),
            Err(failed) => Self::check(failed.0),
        }
    }

    /// The same for a program as it was written, which can also name types that
    /// do not exist.
    pub fn check_written(expr: Expr) -> Result<Self, Box<(Expr, Diagnostic)>> {
        Self::check_written_in(expr, None, false)
    }
    pub fn check_written_in(
        expr: Expr,
        store: Option<&dyn klassic_syntax::ModuleStore>,
        explain: bool,
    ) -> Result<Self, Box<(Expr, Diagnostic)>> {
        Self::check_unit(expr, store, explain, None, vec![])
    }

    pub fn check_unit(
        expr: Expr,
        store: Option<&dyn klassic_syntax::ModuleStore>,
        explain: bool,
        publication: Option<PublicTypes<'_>>,
        units: Vec<(&str, usize, &[u8])>,
    ) -> Result<Self, Box<(Expr, Diagnostic)>> {
        match numeric::reject_unknown_types(&expr, std::iter::empty()) {
            Ok(()) => Self::check_in(
                TypeChecker {
                    function_uses: Some(Vec::new()),
                    variable_types: Some(Vec::new()),
                    ..Default::default()
                },
                expr,
                store,
                explain,
                publication,
                units,
                true,
            ),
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
            .chain(self.checker.imported_open.iter().cloned())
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

    /// A class method needs an ordinary entry point even when no caller
    /// in the defining module selects it. Use the same names and argument
    /// conventions that dispatch resolution uses at a call site.
    pub fn with_exported_methods(mut self, spans: &[Span]) -> Result<Self, Diagnostic> {
        let added = numeric::exported_methods(&self.expr, &mut self.checker, spans);
        if added.is_empty() {
            return Ok(self);
        }
        self.check_changed(vec![], added).map_err(|failed| failed.1)
    }

    /// See `numeric::resolve_dispatch`. Answers this program if there is
    /// nothing to resolve.
    pub fn resolve_dispatch(mut self, keep_before: bool) -> Result<Self, Box<ResolvedDispatch>> {
        if !numeric::has_dispatch(&self.expr, &mut self.checker) {
            return Ok(self);
        }
        let before = keep_before.then(|| self.expr.clone());
        let (changed, added) = numeric::resolve_dispatch(&mut self.expr, &mut self.checker);
        Err(Box::new(ResolvedDispatch {
            before,
            after: self.check_changed(changed, added),
        }))
    }

    /// See `numeric::lower`.
    pub fn lower(mut self) -> Expr {
        numeric::lower(&mut self.expr, &self.checker);
        self.expr
    }

    /// See `again`: what `check_changed` found out has to be what `check` does.
    #[cfg(debug_assertions)]
    fn compare_with_full_check(&self) {
        fn facts(expr: &Expr, checker: &TypeChecker, found: &mut Vec<String>) {
            found.push(format!("{:?} {:?}", expr.span(), checker.facts_at(expr)));
            expr.for_each_child(&mut |child| facts(child, checker, found));
        }
        let Ok(full) = Self::check(self.expr.clone()) else {
            panic!("the check of changed functions missed a mistake");
        };
        for defaults in [false, true] {
            let (ours, theirs) = (self.uses(defaults), full.uses(defaults));
            assert_eq!(
                format!("{:?} {:?}", ours.functions, ours.methods),
                format!("{:?} {:?}", theirs.functions, theirs.methods)
            );
        }
        assert_eq!(
            format!("{:?}", self.variable_types()),
            format!("{:?}", full.variable_types())
        );
        assert_eq!(self.open_names(), full.open_names());
        assert!(
            self.reached_operators()
                .is_superset(full.reached_operators())
        );
        let (mut ours, mut theirs) = (Vec::new(), Vec::new());
        facts(&self.expr, &self.checker, &mut ours);
        facts(&full.expr, &full.checker, &mut theirs);
        for (ours, theirs) in ours.iter().zip(&theirs) {
            assert_eq!(ours, theirs);
        }
    }
}
