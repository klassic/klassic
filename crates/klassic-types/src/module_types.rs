//! The type checker's public module boundary. A reader gets only schemes
//! and schemas. There is no expression, producer checker or cache handle.
use super::*;
use std::collections::BTreeMap;

#[derive(Debug, Default, serde::Serialize, serde::Deserialize)]
pub struct ModuleTypes {
    path: String,
    pub(super) resources: resources::Interface,
    bindings: BTreeMap<String, StoredType>,
    records: BTreeMap<String, RecordSchema>,
    enums: Vec<(String, EnumSchema)>,
    classes: BTreeMap<String, TypeClassInfo>,
    instances: Vec<InstanceInfo>,
    extensions: BTreeMap<(String, String), Vec<(String, StoredType)>>,
}

// Number the scheme as one graph. A type parameter in a constraint can
// also appear in the arguments, the result or another constraint.
pub(super) fn freeze(mut scheme: StoredType) -> StoredType {
    let mut vars = scheme.generalized_vars.clone();
    collect_free_vars(&scheme.ty, &mut vars);
    for v in free_vars_in_constraints(&scheme.constraints) {
        push_unique(&mut vars, v);
    }
    let mut types = HashMap::default();
    let mut rows = HashMap::default();
    for (i, var) in vars.into_iter().enumerate() {
        match var {
            GenericVar::Type(id) => types.insert(id, i as u32),
            GenericVar::Row(id) => rows.insert(id, i as u32),
        };
    }
    scheme.ty = rewrite_var_ids(&scheme.ty, &types, &rows);
    for var in &mut scheme.generalized_vars {
        match var {
            GenericVar::Type(id) => *id = types[id],
            GenericVar::Row(id) => *id = rows[id],
        }
    }
    for bound in &mut scheme.constraints {
        *bound = bound.map_types(|ty| rewrite_var_ids(ty, &types, &rows));
        // The use site supplies the diagnostic range in a client.
        bound.origin = None;
    }
    scheme
}

impl ModuleTypes {
    pub fn resource_contracts(&self) -> Option<Vec<u8>> {
        postcard::to_allocvec(&self.resources).ok()
    }

    pub fn path(&self) -> &str {
        &self.path
    }

    /// Check a translation unit in a fresh environment, importing only
    /// the already checked contracts supplied by its caller.
    pub fn check(expr: &Expr, dependencies: &[&Self]) -> Result<Self, Diagnostic> {
        let _scope = isolated::UserTypesGuard::enter();
        Self::install(dependencies, expr.span())?;
        let mut api = Self::default();
        let local = Self::resolve_types(expr, dependencies);
        check_program(
            &local,
            std::iter::empty::<(String, KnownType)>(),
            None,
            Some(&mut api),
            dependencies,
        )?;
        Ok(api)
    }

    pub fn check_client(expr: &Expr, dependencies: &[&Self]) -> Result<String, Diagnostic> {
        let _scope = isolated::UserTypesGuard::enter();
        Self::install(dependencies, expr.span())?;
        let local = Self::resolve_types(expr, dependencies);
        check_program(
            &local,
            std::iter::empty::<(String, KnownType)>(),
            None,
            None,
            dependencies,
        )
    }

    // Public annotations use written names. Keep the provider-qualified
    // identity in type schemes, even when the client names it unambiguously.
    fn resolve_types(expr: &Expr, dependencies: &[&Self]) -> Expr {
        let mut names = HashMap::default();
        for api in dependencies {
            for name in api
                .records
                .keys()
                .chain(api.enums.iter().map(|(n, _)| n))
                .chain(api.classes.keys())
            {
                names
                    .entry(klassic_syntax::written_name(name))
                    .and_modify(|entry| *entry = None)
                    .or_insert(Some(name));
            }
        }
        fn resolve(
            expr: &mut Expr,
            names: &HashMap<&str, Option<&String>>,
            bound: &mut Vec<String>,
        ) {
            let start = bound.len();
            bound.extend_from_slice(expr.type_params());
            let lookup = |word: &str| {
                names
                    .get(word)
                    .copied()
                    .flatten()
                    .filter(|n| !bound.iter().any(|v| v == word) && n.as_str() != word)
                    .cloned()
            };
            expr.for_each_annotation_mut(&mut |annotation| {
                annotation.text = klassic_syntax::map_annotation_names(&annotation.text, lookup);
            });
            if let Expr::RecordConstructor { name, .. } = expr
                && let Some(declared) = lookup(name)
            {
                **name = declared;
            }
            expr.for_each_child_mut(&mut |child| resolve(child, names, bound));
            bound.truncate(start);
        }
        let mut local = expr.clone();
        resolve(&mut local, &names, &mut Vec::new());
        local
    }

    fn install(dependencies: &[&Self], at: Span) -> Result<(), Diagnostic> {
        let mut known = HashSet::default();
        for api in dependencies {
            if !known.insert(api.path.as_str()) {
                return Err(type_error(at, format!("duplicate module `{}`", api.path)));
            }
            export_current_module_types(&api.path, api.bindings.clone().into_iter().collect());
            export_user_record_schemas(api.records.clone().into_iter().collect());
            export_user_typeclass_infos(api.classes.clone().into_iter().collect());
            export_user_instance_types(api.instances.clone());
            // The persistent order is local to this module. Allocate
            // process ordinals only after dependency order is known.
            for (name, schema) in &api.enums {
                let mut schema = schema.clone();
                schema.declared_at = next_enum_declaration_order();
                USER_ENUM_SCHEMAS.with(|m| m.borrow_mut().insert(name.clone(), schema));
            }
            USER_EXTENSION_METHODS.with(|registry| {
                let mut registry = registry.borrow_mut();
                for (key, methods) in &api.extensions {
                    registry
                        .entry(key.clone())
                        .or_default()
                        .extend(methods.iter().cloned());
                }
            });
        }
        Ok(())
    }

    pub(super) fn capture(checker: &TypeChecker, expr: &Expr) -> Result<Self, Diagnostic> {
        let items = match expr {
            Expr::Block { expressions, .. } => expressions.as_slice(),
            single => std::slice::from_ref(single),
        };
        let Some(Expr::ModuleHeader { name, hidden, .. }) = items.first() else {
            return Err(type_error(expr.span(), "expected a module header"));
        };
        Self::project(checker, items, name, "", |span| !hidden.contains(&span))
    }

    pub(super) fn project(
        checker: &TypeChecker,
        items: &[Expr],
        path: &str,
        prefix: &str,
        visible: impl Fn(Span) -> bool,
    ) -> Result<Self, Diagnostic> {
        let mut api = Self {
            path: path.to_owned(),
            ..Default::default()
        };
        // predeclare_classes installs the instances in declaration order.
        let count = items
            .iter()
            .filter(|e| matches!(e, Expr::InstanceDeclaration { .. }))
            .count();
        let mut instance = checker.instances.len().saturating_sub(count);
        let mut export = |name: &str| {
            if let Some(b) = checker.lookup(name) {
                let mut constraints = b.constraints.clone();
                for c in &mut constraints {
                    *c = checker.resolve_constraint(c);
                }
                api.bindings.insert(
                    klassic_syntax::written_name(name.strip_prefix(prefix).unwrap_or(name))
                        .to_owned(),
                    freeze(StoredType {
                        ty: checker.resolve(&b.ty),
                        generalized_vars: b.generalized_vars.clone(),
                        constraints,
                    }),
                );
            }
        };
        for item in items {
            if let Expr::InstanceDeclaration { .. } = item {
                let info = checker
                    .instances
                    .get(instance)
                    .ok_or_else(|| type_error(item.span(), "unresolved module instance"))?;
                instance += 1;
                if visible(item.span()) && info.private_to.is_none() {
                    let mut info = info.clone();
                    info.freeze_variables();
                    api.instances.push(info);
                }
                continue;
            }
            if !visible(item.span()) {
                continue;
            }
            match item {
                Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => export(name),
                Expr::RecordDeclaration { name, .. } => {
                    api.records
                        .insert(name.clone(), checker.record_schemas[name].clone());
                }
                Expr::EnumDeclaration { name, variants, .. } => {
                    let mut schema = checker.enum_schemas.by_name[name].clone();
                    schema.declared_at = api.enums.len() as u64;
                    api.enums.push((name.clone(), schema));
                    for variant in variants {
                        export(&variant.name);
                    }
                }
                Expr::TypeClassDeclaration { name, .. } => {
                    let mut class = checker.typeclasses[name.as_str()].clone();
                    for method in &mut class.methods {
                        method.name = klassic_syntax::written_name(&method.name).to_owned();
                    }
                    api.classes.insert(name.to_string(), class);
                }
                Expr::ExtensionDeclaration {
                    receiver_type,
                    methods,
                    ..
                } => {
                    for method in methods {
                        let Expr::DefDecl { name, .. } = method else {
                            continue;
                        };
                        let key = (normalise_receiver_annotation(receiver_type), name.clone());
                        let receiver = receiver_type.text.trim();
                        let method = USER_EXTENSION_METHODS
                            .with(|registry| {
                                registry
                                    .borrow()
                                    .get(&key)?
                                    .iter()
                                    .find(|(n, _)| n == receiver)
                                    .cloned()
                            })
                            .ok_or_else(|| {
                                type_error(method.span(), format!("unresolved method `{name}`"))
                            })?;
                        api.extensions
                            .entry(key)
                            .or_default()
                            .push((method.0, freeze(method.1)));
                    }
                }
                _ => {}
            }
        }
        Ok(api)
    }
}

impl InstanceInfo {
    /// The head, conditions and associated definitions share a single
    /// variable namespace. Number them together, including phantom binders.
    pub(super) fn freeze_variables(&mut self) {
        let mut constraints = vec![self.provided.clone()];
        constraints.append(&mut self.requirements);
        for (name, ty) in &self.associated_types {
            constraints.push(Constraint::of_class(name, vec![ty.clone()]));
        }
        let mut frozen = freeze(StoredType {
            ty: Type::Unit,
            generalized_vars: vec![],
            constraints,
        })
        .constraints;
        for (_, ty) in self.associated_types.iter_mut().rev() {
            *ty = frozen.pop().unwrap().arguments.remove(0);
        }
        self.provided = frozen.remove(0);
        self.requirements = frozen;
    }
}
