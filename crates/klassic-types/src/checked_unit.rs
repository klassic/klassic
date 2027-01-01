//! Portable checker output for one module. All its definitions share one
//! variable namespace, including variables that are monomorphic but still
//! open at a declaration site. Capture after constraint solving.
use super::*;
use std::collections::BTreeMap;

#[derive(serde::Serialize, serde::Deserialize, Default)]
pub struct CheckedUnit {
    definitions: Vec<(String, Span, Definition)>,
    required: Requirements,
    // Liveness depends on the declarations that supplied evidence for
    // open types, even after the final substitution has closed them.
    open: std::collections::BTreeSet<String>,
    operators: std::collections::BTreeSet<String>,
    // A variable and a row variable can have the same local number.
    types: usize,
    rows: usize,
}

/// Retain the exact public facts a binary consumer used. An update
/// to a different symbol is compatible even in the same provider.
#[derive(Default, serde::Serialize, serde::Deserialize)]
pub(super) struct Requirements {
    bindings: BTreeMap<String, (Span, Vec<u8>)>,
    members: Vec<MemberUse>,
    evidence: Vec<(Span, Constraint, Vec<u8>)>,
    classes: BTreeMap<String, Vec<u8>>,
    layouts: BTreeMap<String, Vec<u8>>,
    site: Option<Span>,
}

/// An absent extension can be as significant as a selected one when
/// field access and method dispatch share a spelling.
#[derive(serde::Serialize, serde::Deserialize)]
struct MemberUse {
    span: Span,
    receiver: Type,
    name: String,
    expected: Option<Vec<u8>>,
}

fn method_signature(receiver: &Type, name: &str) -> Option<Vec<u8>> {
    let scheme = resolve_user_extension_method_type(receiver, name)?;
    postcard::to_allocvec(&module_types::freeze(scheme)).ok()
}

fn instance_signature(checker: &TypeChecker, bound: &Constraint, site: Span) -> Option<Vec<u8>> {
    let (head, selected) = checker.selected_instance(bound, site)?;
    let mut selected = selected.clone();
    selected.provided.arguments = head;
    selected.freeze_variables();
    let owner = selected.private_to.as_ref().map(|(path, _)| path);
    let class = checker.typeclasses.get(&bound.class_name);
    postcard::to_allocvec(&(
        class,
        &selected.provided,
        &selected.requirements,
        &selected.associated_types,
        selected.primitive,
        &selected.operator,
        owner,
    ))
    .ok()
}

// Lowering a primitive to an instruction removes the class call. Keep
// its concrete head so a later specialization cannot silently change
// what the importing module would have selected.
fn instruction_head(checker: &TypeChecker, node: &Expr) -> Option<(&'static str, Vec<Type>)> {
    let ty = |operand: &Expr| checker.node_type(operand).map(|t| checker.resolve(&t));
    match node {
        Expr::Binary { op, lhs, rhs, .. } => {
            let (class, _) = operators::binary(*op)?;
            Some((class, vec![ty(lhs)?, ty(rhs)?]))
        }
        Expr::Unary {
            op: klassic_syntax::UnaryOp::Minus,
            expr,
            ..
        } => Some(("Neg", vec![ty(expr)?])),
        Expr::Call {
            callee, arguments, ..
        } => {
            let Expr::Identifier { name, .. } = &**callee else {
                return None;
            };
            let class = match (name.as_str(), arguments.len()) {
                ("Array#get", 2) => "Index",
                ("Array#set", 3) => "IndexSet",
                _ => return None,
            };
            Some((class, arguments.iter().map(ty).collect::<Option<_>>()?))
        }
        _ => None,
    }
}

impl Requirements {
    fn member(&mut self, checker: &TypeChecker, node: &Expr) {
        let (target, name) = match node {
            Expr::FieldAccess { target, field, .. } => (target.as_ref(), field.as_str()),
            _ => match units::operator(node) {
                Some(pair) => pair,
                None => return,
            },
        };
        let Some(receiver) = checker.node_type(target) else {
            return;
        };
        if !free_vars(&receiver).is_empty() || dispatch_key_for_type(&receiver).is_none() {
            return;
        }
        let expected = method_signature(&receiver, name);
        if expected.is_none() && !matches!(node, Expr::FieldAccess { .. }) {
            return;
        }
        self.members.push(MemberUse {
            span: node.span(),
            name: name.to_owned(),
            receiver,
            expected,
        });
    }

    /// Follow the rules selected at concrete uses, including their own
    /// prerequisites. Open uses remain obligations on the template.
    fn evidence(&mut self, checker: &TypeChecker, usage: &RecordedUse) {
        if usage.local {
            return;
        }
        let Some(binding) = checker
            .overloaded_methods
            .get(&usage.name)
            .or_else(|| checker.lookup(&usage.name))
        else {
            return;
        };
        if binding.constraints.is_empty() {
            return;
        }
        let used = checker.resolve(&usage.ty);
        let replacements =
            match_types(&[checker.resolve(&binding.ty)], std::slice::from_ref(&used));
        let mut pending = Vec::new();
        for bound in &binding.constraints {
            if bound.is_method() {
                continue;
            }
            if let Some(args) = checker.class_arguments(&bound.class_name, &usage.name, &used) {
                pending.push(Constraint::of_class(&bound.class_name, args));
            } else if let Some(map) = &replacements {
                pending.push(replace_constraint_generics(bound, map));
            }
        }
        self.record_choices(checker, usage.span, pending);
    }

    fn record_choices(&mut self, checker: &TypeChecker, site: Span, mut pending: Vec<Constraint>) {
        while let Some(mut bound) = pending.pop() {
            bound.origin = None;
            if !free_vars_in_constraints(std::slice::from_ref(&bound)).is_empty()
                || self
                    .evidence
                    .iter()
                    .any(|(span, c, _)| *span == site && *c == bound)
            {
                continue;
            }
            let Some(signature) = instance_signature(checker, &bound, site) else {
                continue;
            };
            pending.extend(
                checker
                    .instance_requirements(&bound, site)
                    .unwrap_or_default(),
            );
            self.evidence.push((site, bound, signature));
        }
    }

    fn signature(checker: &TypeChecker, name: &str) -> Option<Vec<u8>> {
        let binding = checker.lookup(name)?;
        let mut constraints = binding.constraints.clone();
        for c in &mut constraints {
            *c = checker.resolve_constraint(c);
        }
        let ty = module_types::freeze(StoredType {
            ty: checker.resolve(&binding.ty),
            generalized_vars: binding.generalized_vars.clone(),
            constraints,
        });
        postcard::to_allocvec(&(binding.mutable, ty)).ok()
    }

    fn observe(
        &mut self,
        expr: &Expr,
        prefix: &str,
        checker: &TypeChecker,
    ) -> Result<(), Diagnostic> {
        let mut inputs = std::collections::BTreeSet::new();
        klassic_syntax::free_values(expr, &[], |name| {
            if name.starts_with(klassic_syntax::MODULE_PREFIX)
                && !name.starts_with(prefix)
                && !self.bindings.contains_key(name)
            {
                inputs.insert(name);
            }
        });
        for name in inputs {
            let signature = Self::signature(checker, name)
                .ok_or_else(|| type_error(expr.span(), format!("unresolved import {name}")))?;
            self.bindings
                .insert(name.to_owned(), (expr.span(), signature));
        }
        Ok(())
    }

    pub(super) fn validate(&self, checker: &TypeChecker) -> Result<(), Diagnostic> {
        for (name, (span, expected)) in &self.bindings {
            if Self::signature(checker, name).as_ref() != Some(expected) {
                return Err(type_error(
                    *span,
                    format!(
                        "incompatible compiled dependency `{name}`, rebuild the importing module"
                    ),
                ));
            }
        }
        for member in &self.members {
            if method_signature(&member.receiver, &member.name) != member.expected {
                return Err(type_error(
                    member.span,
                    format!(
                        "incompatible compiled member {}, rebuild the importing module",
                        member.name
                    ),
                ));
            }
        }
        for (site, bound, expected) in &self.evidence {
            if instance_signature(checker, bound, *site).as_ref() != Some(expected) {
                return Err(type_error(
                    *site,
                    format!(
                        "incompatible compiled instance {}, rebuild the importing module",
                        bound.class_name
                    ),
                ));
            }
        }
        for (name, expected) in &self.classes {
            if checker
                .typeclasses
                .get(name)
                .and_then(|c| postcard::to_allocvec(c).ok())
                .as_ref()
                != Some(expected)
            {
                return Err(type_error(
                    self.site.unwrap_or(Span::new(0, 0)),
                    format!("incompatible compiled class {name}"),
                ));
            }
        }
        for (name, expected) in &self.layouts {
            if checker.layout(name).as_ref() != Some(expected) {
                return Err(type_error(
                    self.site.unwrap_or(Span::new(0, 0)),
                    format!("incompatible compiled layout `{name}`, rebuild the importing module"),
                ));
            }
        }
        Ok(())
    }
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(super) struct Definition {
    code: Expr,
    member: bool,
    scheme: StoredType,
    mutable: bool,
    nodes: Vec<(Option<Type>, u8)>,
    receivers: Vec<(Span, Option<String>)>,
    uses: [Vec<RecordedUse>; 3],
}

#[derive(Default)]
struct Variables {
    types: HashMap<u32, u32>,
    rows: HashMap<u32, u32>,
}

impl Variables {
    fn observe(&mut self, var: &GenericVar) {
        let (map, id) = match var {
            GenericVar::Type(i) => (&mut self.types, *i),
            GenericVar::Row(i) => (&mut self.rows, *i),
        };
        let next = map.len() as u32;
        map.entry(id).or_insert(next);
    }
    fn bind(&self, ty: &Type) -> Type {
        rewrite_var_ids(ty, &self.types, &self.rows)
    }
}

impl Definition {
    fn signature(&self) -> Result<Vec<u8>, postcard::Error> {
        postcard::to_allocvec(&module_types::freeze(self.scheme.clone()))
    }
    fn map_types(&mut self, mut apply: impl FnMut(&mut Type)) {
        apply(&mut self.scheme.ty);
        for bound in &mut self.scheme.constraints {
            for arg in bound
                .arguments
                .iter_mut()
                .chain(bound.equalities.iter_mut().map(|(_, t)| t))
            {
                apply(arg);
            }
        }
        for (ty, _) in &mut self.nodes {
            if let Some(ty) = ty {
                apply(ty);
            }
        }
        for site in self.uses.iter_mut().flatten() {
            apply(&mut site.ty);
        }
    }

    fn relocate(&mut self, vars: &Variables) -> Option<()> {
        for var in &mut self.scheme.generalized_vars {
            match var {
                GenericVar::Type(i) => *i = *vars.types.get(i)?,
                GenericVar::Row(i) => *i = *vars.rows.get(i)?,
            }
        }
        self.map_types(|ty| *ty = vars.bind(ty));
        Some(())
    }
}

fn walk(expr: &Expr, visit: &mut impl FnMut(&Expr)) {
    visit(expr);
    expr.for_each_child(&mut |e| walk(e, visit));
}

pub(super) fn binding(expr: &Expr) -> Option<&str> {
    match expr {
        Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => Some(name),
        _ => None,
    }
}

impl CheckedUnit {
    pub(super) fn capture(
        checker: &TypeChecker,
        items: &[Expr],
        prefix: &str,
        owned: &dyn Fn(Span) -> bool,
    ) -> Result<Self, Diagnostic> {
        let mut unit = Self::default();
        let mut instructions = Vec::new();
        unit.open.extend(
            checker
                .scopes
                .first()
                .into_iter()
                .flat_map(|scope| scope.iter())
                .filter(|(name, b)| name.starts_with(prefix) && !b.builtin && !b.open.is_empty())
                .map(|(name, _)| name.clone()),
        );
        unit.operators.extend(
            checker
                .operator_sites
                .iter()
                .filter(|(span, _)| owned(*span))
                .map(|(_, method)| method.clone()),
        );
        let mut vars = Variables::default();
        let mut uses: [BTreeMap<&str, Vec<RecordedUse>>; 3] = Default::default();
        let mut initializers = [Vec::new(), Vec::new(), Vec::new()];
        for (index, group) in [
            checker.function_uses.as_deref().unwrap_or_default(),
            checker.variable_types.as_deref().unwrap_or_default(),
            checker.method_uses.as_slice(),
        ]
        .into_iter()
        .enumerate()
        {
            for site in group {
                match site.enclosing_def.as_deref() {
                    Some(n) if n.starts_with(prefix) => {
                        uses[index].entry(n).or_default().push(site.clone())
                    }
                    None => initializers[index].push(site),
                    _ => {}
                }
            }
        }
        let mut declarations = Vec::new();
        for item in items {
            if !owned(item.span()) {
                continue;
            }
            match item {
                Expr::ExtensionDeclaration {
                    receiver_type,
                    methods,
                    ..
                } => {
                    for method in methods {
                        let Some((name, _)) = method.function_header() else {
                            continue;
                        };
                        let key = (normalise_receiver_annotation(receiver_type), name.clone());
                        let scheme = USER_EXTENSION_METHODS
                            .with(|registry| {
                                registry
                                    .borrow()
                                    .get(&key)?
                                    .iter()
                                    .find(|(receiver, _)| receiver == receiver_type.text.trim())
                                    .map(|(_, scheme)| scheme.clone())
                            })
                            .ok_or_else(|| {
                                type_error(method.span(), format!("unresolved extension {name}"))
                            })?;
                        declarations.push((method, name.as_str(), scheme, false, true));
                    }
                }
                Expr::InstanceDeclaration {
                    class_name,
                    methods,
                    ..
                } => {
                    if let Some(info) = checker.typeclasses.get(class_name.as_str()) {
                        unit.required.classes.insert(
                            class_name.to_string(),
                            postcard::to_allocvec(info)
                                .map_err(|_| type_error(item.span(), "invalid class"))?,
                        );
                    }
                    for method in methods {
                        let Some((name, _)) = method.function_header() else {
                            continue;
                        };
                        let scheme = checker
                            .instance_members
                            .get(&method.span())
                            .cloned()
                            .ok_or_else(|| {
                                type_error(
                                    method.span(),
                                    format!("unresolved instance member {name}"),
                                )
                            })?;
                        declarations.push((method, name.as_str(), scheme, false, true));
                    }
                }
                _ => {
                    let Some(name) = binding(item).filter(|n| n.starts_with(prefix)) else {
                        continue;
                    };
                    let b = checker
                        .declared_at
                        .get(&item.span())
                        .or_else(|| checker.lookup(name))
                        .ok_or_else(|| {
                            type_error(item.span(), format!("no checked binding for {name}"))
                        })?;
                    declarations.push((
                        item,
                        name,
                        StoredType {
                            ty: b.ty.clone(),
                            generalized_vars: b.generalized_vars.clone(),
                            constraints: b.constraints.clone(),
                        },
                        b.mutable,
                        false,
                    ));
                }
            }
        }
        for (item, name, scheme, mutable, member) in declarations {
            unit.required.observe(item, prefix, checker)?;
            unit.required.site.get_or_insert(item.span());
            // A generic relay may use a prerequisite to establish an
            // associated equality before a concrete instance is chosen.
            for bound in &scheme.constraints {
                if let Some(info) = checker.typeclasses.get(&bound.class_name) {
                    unit.required.classes.insert(
                        bound.class_name.clone(),
                        postcard::to_allocvec(info)
                            .map_err(|_| type_error(item.span(), "invalid class"))?,
                    );
                }
            }
            let mut def = Definition {
                code: item.clone(),
                scheme,
                mutable,
                member,
                nodes: Vec::new(),
                receivers: Vec::new(),
                uses: std::array::from_fn(|i| {
                    if member || matches!(item, Expr::VarDecl { .. }) {
                        let range = item.span();
                        initializers[i]
                            .iter()
                            .filter(|s| s.span.start >= range.start && s.span.end <= range.end)
                            .map(|s| (*s).clone())
                            .collect()
                    } else {
                        uses[i].remove(name).unwrap_or_default()
                    }
                }),
            };
            for usage in &def.uses[0] {
                unit.required.evidence(checker, usage);
            }
            walk(item, &mut |node| {
                unit.required.member(checker, node);
                if let Some(head) = instruction_head(checker, node)
                    && !instructions.contains(&head)
                {
                    instructions.push(head.clone());
                    let bound = Constraint::of_class(head.0, head.1);
                    unit.required
                        .record_choices(checker, node.span(), vec![bound]);
                }
                if let Some(bound) = checker.explicit_obligation(node) {
                    unit.required
                        .record_choices(checker, node.span(), vec![bound]);
                }
                def.nodes
                    .push((checker.node_type(node), checker.numeric.flags(node)));
                if let Some(receiver) = checker.receivers.get(&node.span()) {
                    def.receivers.push((node.span(), receiver.clone()));
                }
            });
            for v in &def.scheme.generalized_vars {
                vars.observe(v);
            }
            let mut valid = true;
            def.map_types(|ty| {
                *ty = checker.resolve(ty);
                valid &= checker
                    .collect_layouts(ty, &mut unit.required.layouts)
                    .is_some();
                for v in free_vars(ty) {
                    vars.observe(&v);
                }
            });
            if !valid {
                return Err(type_error(item.span(), "cannot describe imported layout"));
            }
            def.relocate(&vars)
                .ok_or_else(|| type_error(item.span(), "invalid checked type variable"))?;
            unit.definitions.push((name.to_owned(), item.span(), def));
        }
        unit.types = vars.types.len();
        unit.rows = vars.rows.len();
        Ok(unit)
    }

    /// Replace declarations by bodyless import records before writing
    /// the declaration section. Resolved operations live only in the
    /// checked section. No syntax for an initializer is needed by a client.
    pub fn outline(&self, tree: &mut Expr, prefix: &str) -> Result<(), String> {
        use klassic_syntax::{BindingHeader, BindingShape, arguments::is_constant};
        let mut by_site: HashMap<_, _> = self
            .definitions
            .iter()
            .map(|(name, span, def)| {
                (
                    (
                        if def.member {
                            klassic_syntax::written_method(name)
                        } else {
                            name.clone()
                        },
                        *span,
                    ),
                    def,
                )
            })
            .collect();
        if by_site.len() != self.definitions.len() {
            return Err("duplicate checked definition".to_owned());
        }
        let Expr::Block { expressions, .. } = tree else {
            return Ok(());
        };
        for (item, member) in declarations_mut(expressions) {
            let (name, shape) = match item {
                Expr::DefDecl {
                    name,
                    details,
                    body,
                    ..
                } => (
                    name.clone(),
                    BindingShape::Function(details.clone(), is_constant(body)),
                ),
                Expr::VarDecl {
                    name,
                    mutable,
                    annotation,
                    ..
                } => (
                    name.clone(),
                    BindingShape::Value(*mutable, annotation.clone()),
                ),
                _ => continue,
            };
            let span = item.span();
            let symbol = if member {
                name.clone()
            } else {
                format!("{prefix}{name}")
            };
            let def = by_site
                .remove(&(symbol.clone(), span))
                .ok_or_else(|| format!("invalid declaration index for {symbol}"))?;
            let scheme = def.signature().map_err(|e| e.to_string())?;
            let mut inputs = klassic_syntax::DeclarationInputs::default();
            inputs.collect(item);
            inputs.collect_references(&def.code);
            super::proof::each_name(&def.code, &mut |name| {
                inputs.reads.insert(name.to_owned());
            });
            *item = Expr::CompiledBinding {
                name,
                header: Box::new(BindingHeader {
                    scheme,
                    shape,
                    inputs,
                }),
                span,
            };
        }
        if let Some(((name, _), _)) = by_site.into_iter().next() {
            return Err(format!("no declaration for checked definition {name}"));
        }
        Ok(())
    }

    // Allocate one contiguous namespace for the entire unit. Never use the
    // producer's inference IDs as keys in a new checker.
    pub(super) fn import(mut self, checker: &mut TypeChecker, at: Span) -> Result<(), Diagnostic> {
        let invalid = || type_error(at, "invalid compiled type graph");
        let mut vars = Variables::default();
        // Validate ordinals against the actual graph. No allocation
        // is proportional to an unchecked count from the input file.
        for (_, _, def) in &mut self.definitions {
            for var in &def.scheme.generalized_vars {
                vars.observe(var);
            }
            def.map_types(|ty| {
                for var in free_vars(ty) {
                    vars.observe(&var);
                }
            });
        }
        for (size, map) in [(self.types, &mut vars.types), (self.rows, &mut vars.rows)] {
            if map.len() != size || map.keys().any(|&id| id as usize >= size) {
                return Err(invalid());
            }
            let end = checker
                .next_var
                .checked_add(u32::try_from(size).map_err(|_| invalid())?)
                .ok_or_else(invalid)?;
            for (&ordinal, id) in map.iter_mut() {
                *id = checker.next_var + ordinal;
            }
            checker.next_var = end;
        }
        self.required.validate(checker)?;
        checker.imported_open.extend(self.open);
        checker.reached_operators.extend(self.operators);
        for (name, span, mut def) in self.definitions {
            def.relocate(&vars).ok_or_else(invalid)?;
            if checker.imported.insert((name, span), def).is_some() {
                return Err(invalid());
            }
        }
        Ok(())
    }
}

impl TypeChecker {
    /// Attach checked definitions after successful client inference. The
    /// top-level slots stay in place, preserving all local expression keys.
    pub(super) fn attach_imports(
        &mut self,
        expr: &mut Expr,
        explain: bool,
    ) -> Result<(), Diagnostic> {
        let Expr::Block { expressions, .. } = expr else {
            return Ok(());
        };
        for (item, member) in declarations_mut(expressions) {
            let Expr::CompiledBinding { name, header, span } = item else {
                continue;
            };
            let site = *span;
            let Some(def) = self.imported.remove(&(name.clone(), site)) else {
                return Err(type_error(
                    site,
                    format!("missing checked definition for {name}"),
                ));
            };
            if member != def.member
                || def.code.span() != site
                || binding(&def.code) != Some(name.as_str())
                || def.signature().as_ref().ok() != Some(&header.scheme)
                || def.mutable
                    != matches!(header.shape, klassic_syntax::BindingShape::Value(true, _))
            {
                return Err(type_error(
                    site,
                    format!("inconsistent checked definition for {name}"),
                ));
            }
            let name = name.clone();
            *item = def.code;
            let mut nodes = def.nodes.into_iter();
            let mut complete = true;
            walk(item, &mut |e| {
                if let Some((ty, flags)) = nodes.next() {
                    self.numeric.restore(e, ty, flags);
                } else {
                    complete = false;
                }
            });
            if !complete || nodes.next().is_some() {
                return Err(type_error(
                    item.span(),
                    format!("inconsistent checked body for {name}"),
                ));
            }
            self.receivers.extend(def.receivers);
            let [functions, variables, methods] = def.uses;
            self.function_uses.get_or_insert_default().extend(functions);
            self.variable_types
                .get_or_insert_default()
                .extend(variables);
            self.method_uses.extend(methods);
            if explain {
                if member {
                    klassic_syntax::build_log!("reuse checked methods {name}");
                } else if matches!(item, Expr::DefDecl { .. }) {
                    klassic_syntax::build_log!("reuse checked function {name}");
                } else {
                    klassic_syntax::build_log!("reuse checked binding {name}");
                }
            }
        }
        if let Some(((name, span), _)) = self.imported.iter().next() {
            return Err(type_error(
                *span,
                format!("unbound checked definition {name}"),
            ));
        }
        Ok(())
    }
}

/// Keep the same traversal for emission and attachment. Members carry the
/// receiver or class identity of the surrounding declaration.
fn declarations_mut(items: &mut [Expr]) -> impl Iterator<Item = (&mut Expr, bool)> {
    items.iter_mut().flat_map(|item| {
        let (group, member) = match item {
            Expr::InstanceDeclaration { methods, .. }
            | Expr::ExtensionDeclaration { methods, .. } => (methods.as_mut_slice(), true),
            other => (std::slice::from_mut(other), false),
        };
        group.iter_mut().map(move |item| (item, member))
    })
}

/// The immutable inputs to successive lowering passes. These are the
/// definitions from the already validated graph, before any rewriting.
/// A pass can introduce functions or rewrite the body of a template.
/// Neither operation turns its unchanged dependencies back into source.
#[derive(Clone, Default)]
pub struct LoweringInputs(std::sync::Arc<HashMap<Span, (Expr, Definition)>>);

impl LoweringInputs {
    pub(super) fn from_imports(checker: &TypeChecker, expr: &mut Expr) -> Self {
        if checker.imported.is_empty() {
            return Self::default();
        }
        let mut inputs = HashMap::default();
        if let Expr::Block { expressions, .. } = expr {
            for (item, _) in declarations_mut(expressions) {
                if let Expr::CompiledBinding { name, span, .. } = item
                    && let Some(def) = checker.imported.get(&(name.clone(), *span))
                {
                    inputs.insert(*span, (item.clone(), def.clone()));
                }
            }
        }
        Self(std::sync::Arc::new(inputs))
    }

    pub(super) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Enter a new inference namespace only for the changed program.
    /// Rebind the surviving definitions as one group, since their node
    /// types may refer to the same row or type variable. Keep the exact
    /// input expression for diagnostic recovery if a rewrite fails.
    pub fn check(&self, mut expr: Expr) -> Result<CheckedProgram, Box<(Expr, Diagnostic)>> {
        let Expr::Block { expressions, .. } = &mut expr else {
            return CheckedProgram::check(expr);
        };
        if self.is_empty() {
            return CheckedProgram::check(expr);
        }
        let mut checker = TypeChecker {
            function_uses: Some(Vec::new()),
            variable_types: Some(Vec::new()),
            ..Default::default()
        };
        let mut vars = Variables::default();
        let mut selected = HashMap::default();
        for (item, member) in declarations_mut(expressions) {
            let span = item.span();
            if let Some((header, def)) = self.0.get(&span)
                && member == def.member
                && *item == def.code
            {
                let mut copy = def.clone();
                for v in &copy.scheme.generalized_vars {
                    vars.observe(v);
                }
                copy.map_types(|ty| {
                    for v in free_vars(ty) {
                        vars.observe(&v);
                    }
                });
                selected.insert(span, std::mem::replace(item, header.clone()));
                let name = binding(&copy.code).expect("checked definition");
                checker.imported.insert((name.to_owned(), span), copy);
            }
        }
        for id in vars.rows.values_mut() {
            *id += vars.types.len() as u32;
        }
        checker.next_var = (vars.types.len() + vars.rows.len()) as u32;
        for def in checker.imported.values_mut() {
            def.relocate(&vars).expect("variables collected above");
        }
        match CheckedProgram::check_with(checker, expr) {
            Ok(mut program) => {
                program.inputs = self.clone();
                Ok(program)
            }
            Err(mut failed) => {
                if let Expr::Block { expressions, .. } = &mut failed.0 {
                    for (item, _) in declarations_mut(expressions) {
                        if matches!(item, Expr::CompiledBinding { .. })
                            && let Some(body) = selected.remove(&item.span())
                        {
                            *item = body;
                        }
                    }
                }
                Err(failed)
            }
        }
    }
}
