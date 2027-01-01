//! Reuse checked definitions. Keys describe the lowered syntax
//! and referenced signatures. Before restoring any inference state we also
//! validate nominal schemas, constructor choices and receiver dispatch.
use super::{
    Constraint, GenericVar, RecordedUse, StoredType, Type, TypeChecker, check_order::CheckOrder,
    replace_generic_vars,
};
use klassic_span::collections::HashMap;
use klassic_span::{Span, with_span_base};
use klassic_syntax::{Expr, ModuleStore, Pattern};
use std::collections::{BTreeMap, BTreeSet};

fn format(name: &str) -> &'static str {
    if name.starts_with("__mod_std_") {
        "std-checked-10"
    } else {
        "checked-10"
    }
}
pub(super) type Saved = (String, &'static str, Vec<u8>, Vec<u8>);

#[derive(serde::Serialize, serde::Deserialize)]
struct Facts {
    // A diverging expression or a locally polymorphic helper may leave
    // fresh variables absent from the exported signature. They belong
    // to this body, even when its signature is entirely concrete.
    locals: Vec<bool>,
    extension: Vec<MethodBinding>,
    // A check can solve variables owned by a previous binding. Encode
    // the resulting equations using the same namespace as the nodes.
    solutions: Vec<Type>,
    nodes: Vec<Option<Type>>,
    flags: Vec<u8>,
    functions: Vec<RecordedUse>,
    variables: Vec<RecordedUse>,
    methods: Vec<RecordedUse>,
    layouts: BTreeMap<String, Vec<u8>>,
    members: Vec<Member>,
    // The tree is stable across processes, pointer keys are not.
    operators: Vec<usize>,
    open_operators: BTreeMap<String, bool>,
    inferred: Vec<(String, Vec<Type>)>,
    // Operator constraints are resolved by callers. Their source locations
    // are relative to this body like the other recorded uses.
    origins: BTreeMap<usize, (Span, bool)>,
    // The binding of an unannotated private function, using positional IDs.
    inferred_type: Option<(Type, Vec<bool>)>,
}

// Method bodies can constrain their own receiver, infer a result or
// infer a class bound. Keep the actual checked scheme, including the
// identity of variables shared with uses inside the same body.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
struct MethodBinding {
    ty: Type,
    quantified: Vec<Type>,
    bounds: Vec<Constraint>,
}

impl MethodBinding {
    fn capture(binding: StoredType, map: &Substitution) -> Option<Self> {
        let bind = |ty: &Type| replace_generic_vars(ty, map);
        Some(Self {
            ty: bind(&binding.ty),
            quantified: binding
                .generalized_vars
                .iter()
                .map(|v| map.get(v).cloned())
                .collect::<Option<_>>()?,
            bounds: binding
                .constraints
                .into_iter()
                .map(|c| c.map_types(bind))
                .collect(),
        })
    }

    fn restore(self, map: &Substitution) -> Option<StoredType> {
        let bind = |ty: &Type| replace_generic_vars(ty, map);
        Some(StoredType {
            ty: bind(&self.ty),
            generalized_vars: self
                .quantified
                .iter()
                .map(|v| match bind(v) {
                    Type::Var(id) => Some(GenericVar::Type(id)),
                    Type::RowVar(id) => Some(GenericVar::Row(id)),
                    _ => None,
                })
                .collect::<Option<_>>()?,
            constraints: self.bounds.into_iter().map(|c| c.map_types(bind)).collect(),
        })
    }
}

impl Facts {
    fn register(&self, store: &dyn ModuleStore, consumer: &str) {
        for (name, schema) in &self.layouts {
            store.depends("layout", name, consumer, schema);
        }
        for m in &self.members {
            // Include the receiver and selection even for a missing extension:
            // adding one can change a previously legal field lookup.
            if let Ok(stamp) = postcard::to_allocvec(&(&m.selected, &m.signature)) {
                let lookup = format!("{consumer}/{:?}/{}", m.receiver, m.field);
                store.depends("member", &lookup, consumer, &stamp);
            }
        }
    }
}

pub(super) struct Candidate {
    invalidated: bool,
    method: Option<(String, Vec<Type>)>,
    base: usize,
    key: Vec<u8>,
    start: [usize; 3],
    first_local: u32,
    inputs: Vec<GenericVar>,
    constraints: usize,
    written: Option<StoredType>,
    infer_binding: bool,
}

// Persist quantified variables by position in the signature. Inference IDs
// are local to one run and may shift after edits in an unrelated module.
type Substitution = HashMap<GenericVar, Type>;
fn number(vars: &[GenericVar], restoring: bool) -> Option<Substitution> {
    vars.iter()
        .enumerate()
        .map(|(i, var)| {
            let i = u32::try_from(i).ok()?;
            Some(match (var, restoring) {
                (GenericVar::Type(id), true) => (GenericVar::Type(i), Type::Var(*id)),
                (GenericVar::Type(_), false) => (var.clone(), Type::Var(i)),
                (GenericVar::Row(id), true) => (GenericVar::Row(i), Type::RowVar(*id)),
                (GenericVar::Row(_), false) => (var.clone(), Type::RowVar(i)),
            })
        })
        .collect()
}

fn portable(ty: &Type, vars: &Substitution) -> bool {
    match ty {
        Type::Prop
        | Type::Dynamic
        | Type::Null
        | Type::RowEmpty
        | Type::Int8
        | Type::Int16
        | Type::Int
        | Type::Int64
        | Type::UInt8
        | Type::UInt16
        | Type::UInt32
        | Type::UInt64
        | Type::Float32
        | Type::Double
        | Type::Bool
        | Type::String
        | Type::Unit => true,
        Type::RowVar(id) => vars.contains_key(&GenericVar::Row(*id)),
        Type::Var(id) => vars.contains_key(&GenericVar::Type(*id)),
        Type::List(t) | Type::Set(t) | Type::Nullable(t) | Type::StructuralRecord(t) => {
            portable(t, vars)
        }
        Type::RowExtend(_, head, rest) => portable(head, vars) && portable(rest, vars),
        Type::Applied(head, args) => portable(head, vars) && args.iter().all(|t| portable(t, vars)),
        Type::Map(k, v) => portable(k, vars) && portable(v, vars),
        Type::Record(_, args) | Type::Enum(_, args) => args.iter().all(|arg| portable(arg, vars)),
        Type::Function(args, result) => {
            args.iter().all(|a| portable(a, vars)) && portable(result, vars)
        }
        _ => false,
    }
}

fn signature(
    ty: &Type,
    vars: &[GenericVar],
    constraints: &[Constraint],
) -> Option<Vec<(String, Vec<Type>)>> {
    let map = number(vars, false)?;
    let bind = |ty: &Type| portable(ty, &map).then(|| replace_generic_vars(ty, &map));
    let mut result = vec![(String::new(), vec![bind(ty)?])];
    for c in constraints {
        if c.origin.is_some() || c.class_name.is_empty() {
            return None;
        }
        result.push((
            c.class_name.clone(),
            c.arguments.iter().map(bind).collect::<Option<_>>()?,
        ));
        for (name, ty) in &c.equalities {
            result.push((format!("{}.{name}", c.class_name), vec![bind(ty)?]));
        }
    }
    Some(result)
}

pub(super) fn operator(node: &Expr) -> Option<(&Expr, &'static str)> {
    match node {
        Expr::Binary { lhs, op, .. } => Some((lhs, super::operators::method_of(*op)?)),
        Expr::Unary {
            expr,
            op: klassic_syntax::UnaryOp::Minus,
            ..
        } => Some((expr, super::operators::NEGATE)),
        _ => None,
    }
}

fn supported(e: &Expr) -> bool {
    match e {
        Expr::Block { .. }
        | Expr::Lambda { .. }
        | Expr::RecordLiteral { .. }
        | Expr::Null { .. }
        | Expr::StringInterpolation { .. }
        | Expr::Cleanup { .. }
        | Expr::ExitTarget { .. }
        | Expr::Exit { .. }
        | Expr::Foreach { .. }
        | Expr::VarDecl { .. }
        | Expr::Assign { .. }
        | Expr::Binary { .. }
        | Expr::Unary { .. }
        | Expr::Int { .. }
        | Expr::String { .. }
        | Expr::Bool { .. }
        | Expr::Double { .. }
        | Expr::Unit { .. }
        | Expr::Identifier { .. }
        | Expr::While { .. }
        | Expr::If { .. }
        | Expr::Match { .. }
        | Expr::RecordConstructor { .. }
        | Expr::FieldAccess { .. }
        | Expr::ListLiteral { .. }
        | Expr::SetLiteral { .. }
        | Expr::MapLiteral { .. } => {}
        Expr::Call { .. } => {}
        Expr::DefDecl { details, .. }
            if details.type_params.is_empty()
                && details.constraints.is_empty()
                && !details.test
                && details.deprecated.is_none() => {}
        _ => return false,
    }
    let mut ok = true;
    e.for_each_child(&mut |e| ok = ok && supported(e));
    ok
}

fn walk(e: &Expr, visit: &mut dyn FnMut(&Expr)) {
    visit(e);
    e.for_each_child(&mut |e| walk(e, visit));
}

// Capture the selected receiver and the alternatives that would change
// resolution. In particular, adding an extension can shadow a field.
#[derive(serde::Serialize, serde::Deserialize)]
struct Member {
    // No observation for an unused operator, or the dispatch key known
    // at the time of the access (possibly still unknown).
    observed: Option<Option<String>>,
    span: Span,
    field: String,
    receiver: Type,
    selected: Option<String>,
    signature: Vec<u8>,
}

impl Member {
    fn selection(
        checker: &TypeChecker,
        receiver: &Type,
        field: &str,
        span: Span,
        pending: Option<(&Expr, &[MethodBinding])>,
    ) -> Option<(Option<String>, Vec<u8>)> {
        // Structural fields are selected by their row, with no nominal owner.
        // Their types and the tail of an open row are in the checked signature.
        if matches!(receiver, Type::StructuralRecord(_)) {
            return Some((None, vec![]));
        }
        let owner = super::dispatch_key_for_type(receiver)?;
        // A local method needs a scope-specific rename before lowering.
        if checker
            .private_methods
            .lookup(field, Some(&owner), span)
            .is_some()
        {
            return None;
        }
        let sibling = if let Some((
            Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                ..
            },
            bindings,
        )) = pending
            && super::normalise_receiver_annotation(receiver_type) == owner
            && let Some(i) = methods
                .iter()
                .position(|m| matches!(m, Expr::DefDecl { name, .. } if name == field))
        {
            // The signature below renumbers all quantified variables.
            // No fresh inference variables are needed for this comparison.
            Some((
                receiver_type.text.trim(),
                bindings.get(i)?.clone().restore(&Substitution::default())?,
            ))
        } else {
            None
        };
        let method = super::resolve_with_pending_method(receiver, field, sibling);
        let bytes = match method {
            None => vec![],
            Some(method) if method.constraints.is_empty() => {
                postcard::to_allocvec(&signature(&method.ty, &method.generalized_vars, &[])?)
                    .ok()?
            }
            Some(_) => return None,
        };
        Some((Some(owner), bytes))
    }
}

fn pattern_names(pattern: &Pattern, visit: &mut impl FnMut(&str)) {
    match pattern {
        Pattern::Constructor { name, args, .. } => {
            visit(name.strip_prefix('#').unwrap_or(name));
            for arg in args {
                pattern_names(arg, visit);
            }
        }
        Pattern::Field { value, .. } => pattern_names(value, visit),
        _ => {}
    }
}

impl TypeChecker {
    // Store the schema itself, without source spans or the process-local
    // declaration counter. A recursive type visits its own name just once.
    pub(super) fn layout(&self, name: &str) -> Option<Vec<u8>> {
        let record = self
            .record_schemas
            .get(name)
            .map(|s| (&s.type_params, &s.fields));
        let enumeration = self
            .enum_schemas
            .get(name)
            .map(|s| (&s.type_params, &s.variants));
        postcard::to_allocvec(&(record, enumeration, self.enum_schemas.latest_with(name))).ok()
    }

    pub(super) fn collect_layouts(
        &self,
        ty: &Type,
        layouts: &mut BTreeMap<String, Vec<u8>>,
    ) -> Option<()> {
        match ty {
            Type::Record(_, args) | Type::Enum(_, args) | Type::Applied(_, args) => {
                if let Type::Applied(head, _) = ty {
                    self.collect_layouts(head, layouts)?;
                } else if let Type::Record(name, _) | Type::Enum(name, _) = ty {
                    self.collect_schema(name, layouts)?;
                }
                for arg in args {
                    self.collect_layouts(arg, layouts)?;
                }
            }
            Type::Named(name) => self.collect_schema(name, layouts)?,
            Type::Function(args, ret) => {
                for arg in args {
                    self.collect_layouts(arg, layouts)?;
                }
                self.collect_layouts(ret, layouts)?;
            }
            Type::List(t) | Type::Set(t) | Type::Nullable(t) | Type::StructuralRecord(t) => {
                self.collect_layouts(t, layouts)?
            }
            Type::Map(k, v) | Type::RowExtend(_, k, v) => {
                self.collect_layouts(k, layouts)?;
                self.collect_layouts(v, layouts)?;
            }
            _ => {}
        }
        Some(())
    }

    fn collect_schema(&self, name: &str, layouts: &mut BTreeMap<String, Vec<u8>>) -> Option<()> {
        if layouts.contains_key(name) {
            return Some(());
        }
        layouts.insert(name.to_string(), self.layout(name)?);
        if let Some(record) = self.record_schemas.get(name) {
            for (_, ty) in &record.fields {
                self.collect_layouts(ty, layouts)?;
            }
        }
        if let Some(enumeration) = self.enum_schemas.get(name) {
            for (_, fields) in &enumeration.variants {
                for ty in fields {
                    self.collect_layouts(ty, layouts)?;
                }
            }
        }
        Some(())
    }

    // Instance heads and requirements are alpha-renamed together. A
    // change to an instance body does not change the evidence required
    // by a call, but removing or specializing an instance can.
    fn class_environment(
        &self,
        mut pending: BTreeSet<String>,
        at: Span,
    ) -> Option<BTreeMap<String, Vec<u8>>> {
        let mut result = BTreeMap::new();
        while let Some(name) = pending.pop_first() {
            if result.contains_key(&name) {
                continue;
            }
            let class = self.typeclasses.get(&name);
            if let Some(info) = class {
                pending.extend(
                    info.prerequisites
                        .iter()
                        .map(|rule| rule.class_name.clone()),
                );
                pending.extend(info.methods.iter().flat_map(|method| {
                    method
                        .constraints
                        .iter()
                        .map(|rule| rule.class_name.clone())
                }));
            }
            let mut visible = Vec::new();
            for instance in &self.instances {
                if instance.provided.class_name != name
                    || !instance.visible_at(self.lexical_site(at))
                {
                    continue;
                }
                let mut instance = instance.clone();
                pending.extend(
                    instance
                        .requirements
                        .iter()
                        .map(|rule| rule.class_name.clone()),
                );
                instance.provided.arguments = instance
                    .provided
                    .arguments
                    .into_iter()
                    .map(|ty| self.normalize_constraint_type(ty))
                    .collect();
                instance.freeze_variables();
                let owner = instance.private_to.as_ref().map(|(path, _)| path);
                visible.push(
                    postcard::to_allocvec(&(
                        &instance.provided,
                        &instance.requirements,
                        &instance.associated_types,
                        instance.primitive,
                        &instance.operator,
                        owner,
                    ))
                    .ok()?,
                );
            }
            visible.sort();
            result.insert(name, postcard::to_allocvec(&(class, visible)).ok()?);
        }
        Some(result)
    }

    // Restore method bodies independently from registration. Class membership
    // and implementation signatures are still checked in the current scope.
    fn method_signature(&mut self, expr: &Expr) -> Option<(String, Vec<Type>)> {
        if let Expr::InstanceDeclaration { methods, .. }
        | Expr::ExtensionDeclaration { methods, .. } = expr
            && matches!(methods.first(), Some(Expr::CompiledBinding { .. }))
        {
            return None;
        }
        if let Expr::ExtensionDeclaration {
            receiver_type,
            type_params,
            private_to: None,
            methods,
            ..
        } = expr
        {
            let mut named = HashMap::default();
            for param in type_params.iter() {
                named.insert(param.clone(), self.fresh_var());
            }
            let ty = self.parse_annotation_with_named_vars(receiver_type, &mut named);
            let ty = self.resolve(&ty);
            let map = number(&super::free_vars(&ty), false)?;
            if !portable(&ty, &map) || !methods.iter().all(supported) {
                return None;
            }
            return Some((
                format!("methods@{}", expr.span().start),
                vec![replace_generic_vars(&ty, &map)],
            ));
        }
        let (receiver, methods) = match expr {
            Expr::InstanceDeclaration {
                for_type_annotation,
                methods,
                constraints,
                private_to: None,
                ..
            } if constraints.is_empty() => (for_type_annotation, methods),
            _ => return None,
        };
        let head = self.instance_arguments(receiver, &mut HashMap::default());
        let mut signature: Vec<_> = head.iter().map(|ty| self.resolve(ty)).collect();
        for method in methods.iter() {
            let Expr::DefDecl { details, body, .. } = method else {
                return None;
            };
            if !details.constraints.is_empty()
                || !details.type_params.is_empty()
                || !supported(body)
            {
                return None;
            }
            let written = self.written_signature(method)?;
            if !written.generalized_vars.is_empty() {
                return None;
            }
            signature.push(self.resolve(&written.ty));
        }
        if signature
            .iter()
            .any(|ty| !portable(ty, &HashMap::default()))
        {
            return None;
        }
        Some((format!("methods@{}", expr.span().start), signature))
    }

    pub(super) fn candidate(
        &mut self,
        expr: &Expr,
        order: &CheckOrder,
        position: usize,
        store: &dyn ModuleStore,
        explain: bool,
    ) -> Option<Candidate> {
        let method = self.method_signature(expr);
        let (name, body, span, infer_binding, polymorphic) = match expr {
            Expr::DefDecl {
                name,
                body,
                details,
                span,
            } => {
                let inferred = details.return_annotation.is_none()
                    || details.param_annotations.iter().any(Option::is_none)
                    || self
                        .predeclared_defs
                        .get(name)
                        .is_some_and(|(args, result)| {
                            args.iter().chain([result]).any(|ty| {
                                self.mentions(ty, |t| matches!(t, Type::Var(_) | Type::RowVar(_)))
                            })
                        });
                if !supported(body) || (inferred && !self.predeclared_defs.contains_key(name)) {
                    return None;
                }
                (
                    name,
                    &**body,
                    span,
                    inferred,
                    !details.type_params.is_empty() || !details.constraints.is_empty(),
                )
            }
            Expr::VarDecl {
                name, value, span, ..
            } => {
                if !name.starts_with("__mod_")
                    || self.lookup(name).is_some()
                    || !supported(value)
                    || order.used_early.contains(name)
                    || order.used[position].contains(name.as_str())
                {
                    return None;
                }
                (name, &**value, span, true, false)
            }
            Expr::InstanceDeclaration { span, .. } | Expr::ExtensionDeclaration { span, .. } => {
                (&method.as_ref()?.0, expr, span, false, false)
            }
            _ => return None,
        };
        let mut deps = BTreeMap::new();
        let mut inputs = Vec::new();
        let mut open = Vec::new();
        let mut variables = Vec::new();
        let mut mutable = Vec::new();
        // A preceding variable may have replaced the forward binding.
        // Recursion still sees the function itself. A closed predeclaration
        // supplies its exact signature and must replace the variable on a hit.
        let shadowing = matches!(expr, Expr::DefDecl { .. })
            && order.ambiguous.contains(name.as_str())
            && !order.shadowed_later.contains(&position);
        let written = if shadowing {
            if infer_binding || polymorphic {
                return None;
            }
            let (params, result) = self.predeclared_defs.get(name)?;
            let ty = Type::Function(params.clone(), Box::new(result.clone()));
            deps.insert(name.as_str(), signature(&ty, &[], &[])?);
            Some(StoredType {
                ty,
                generalized_vars: Vec::new(),
                constraints: Vec::new(),
            })
        } else if method.is_some()
            || matches!(expr, Expr::VarDecl { .. })
            || self.predeclared_defs.contains_key(name)
        {
            None
        } else {
            // Only import independent polymorphic signatures. A definition
            // involved in forward inference must participate in that check.
            if self.lookup(name).is_some() || order.used_early.contains(name) || !polymorphic {
                return None;
            }
            let written = self.written_signature(expr)?;
            deps.insert(
                name.as_str(),
                signature(
                    &self.resolve(&written.ty),
                    &written.generalized_vars,
                    &written.constraints,
                )?,
            );
            Some(written)
        };
        // Scheduling uses reads to preserve forward assignment semantics.
        // The cache must also track write-only globals and exclude locals.
        let mut referenced = BTreeSet::new();
        klassic_syntax::free_values(expr, &[], |value| {
            if order.declared.contains_key(value) {
                referenced.insert(value);
            }
        });
        for &used in referenced
            .iter()
            .chain(method.is_none().then_some(&name.as_str()))
        {
            if self.own_variables.contains(used) {
                variables.push(used);
            }
            // Readers use the binding visible at their position,
            // including whether it denotes a variable and can be assigned.
            if used == name
                && order.ambiguous.contains(used)
                && !shadowing
                && !(order.shadowed_later.contains(&position)
                    && self.predeclared_defs.contains_key(name))
            {
                return None;
            }
            // Forward references can constrain the provisional signature.
            // Include it in the input equations so a hit also binds the
            // variables that earlier readers share with this definition.
            if used == name
                && (written.is_some() || (infer_binding && !order.used_early.contains(name)))
            {
                continue;
            }
            let binding = self.lookup(used)?;
            if binding.mutable {
                mutable.push(used);
            }
            if binding.builtin {
                return None;
            }
            let ty = self.resolve(&binding.ty);
            let sig = if binding.generalized_vars.is_empty()
                && binding.constraints.is_empty()
                && self.mentions(&ty, |t| matches!(t, Type::Var(_) | Type::RowVar(_)))
            {
                // Distinguish two reads of one unknown from reads of two
                // independent unknowns, including across provider names.
                // An open monomorphic type is not a polymorphic signature.
                open.push(used);
                super::collect_free_vars(&ty, &mut inputs);
                signature(&ty, &inputs, &[])?
            } else {
                signature(&ty, &binding.generalized_vars, &binding.constraints)?
            };
            deps.insert(used, sig);
        }
        // Default argument helpers have the span of the default value
        // but can repeat parameter annotations that precede that value.
        let mut base = span.start;
        if let Expr::DefDecl { details, .. } = expr {
            for annotation in details
                .param_annotations
                .iter()
                .flatten()
                .chain(details.return_annotation.iter())
            {
                base = base.min(annotation.span.start);
            }
        }
        let mut classes = BTreeSet::new();
        if let Expr::InstanceDeclaration { class_name, .. } = expr {
            classes.insert((**class_name).clone());
        }
        for bounds in deps.values() {
            classes.extend(bounds.iter().skip(1).map(|(name, _)| name.clone()));
        }
        let mut methods = BTreeMap::new();
        if !self.typeclasses.is_empty() {
            walk(body, &mut |node| {
                if let Expr::Identifier { name, .. } = node
                    && let Some(binding) = self.overloaded_methods.get(name).or_else(|| {
                        self.lookup(name)
                            .filter(|b| self.class_methods.contains(&b.number))
                    })
                {
                    for c in &binding.constraints {
                        classes.insert(c.class_name.clone());
                        methods.insert(name.clone(), c.class_name.clone());
                    }
                }
            });
        }
        let evidence = self.class_environment(classes, *span)?;
        // A type annotation can be an alias whose target changed without
        // changing the spelling in this declaration.
        let mut annotations = Vec::new();
        if infer_binding && let Some((params, result)) = self.predeclared_defs.get(name) {
            let ty = Type::Function(params.clone(), Box::new(result.clone()));
            let ty = self.resolve(&ty);
            let map = number(&super::free_vars(&ty), false)?;
            if !portable(&ty, &map) {
                return None;
            }
            annotations.push(replace_generic_vars(&ty, &map));
        }
        let mut independent = true;
        walk(expr, &mut |node| {
            let mut annotate = |annotation: &klassic_syntax::TypeAnnotation| {
                let mut named = self.signature_variables.clone();
                let first = self.next_var;
                if let Expr::ExtensionDeclaration { type_params, .. } = expr {
                    for param in type_params.iter() {
                        named.insert(param.clone(), self.fresh_var());
                    }
                }
                let ty = self.parse_annotation_with_named_vars(annotation, &mut named);
                let ty = self.resolve(&ty);
                let vars = super::free_vars(&ty);
                if vars
                    .iter()
                    .any(|v| matches!(v, GenericVar::Type(i)|GenericVar::Row(i) if *i<first))
                {
                    independent = false;
                    return;
                }
                let Some(map) = number(&vars, false) else {
                    independent = false;
                    return;
                };
                independent &= portable(&ty, &map);
                annotations.push(replace_generic_vars(&ty, &map));
            };
            match node {
                Expr::VarDecl {
                    annotation: Some(annotation),
                    ..
                } => annotate(annotation),
                Expr::DefDecl { details, .. } if !std::ptr::eq(node, expr) => {
                    for annotation in details
                        .param_annotations
                        .iter()
                        .flatten()
                        .chain(details.return_annotation.iter())
                    {
                        annotate(annotation);
                    }
                }
                _ => {}
            }
        });
        if !independent {
            return None;
        }
        let mut invalidated = false;
        for (&provider, sig) in &deps {
            if provider != name && provider.starts_with("__mod_") {
                let stamp = postcard::to_allocvec(&(sig, mutable.contains(&provider))).ok()?;
                // With shadowing, distinct readers of one spelling can see
                // different signatures. Do not collapse their reverse edges.
                let scoped;
                let edge = if order.ambiguous.contains(provider) {
                    scoped = format!("{name}/{provider}");
                    scoped.as_str()
                } else {
                    provider
                };
                if store.depends("signature", edge, name, &stamp) {
                    invalidated = true;
                    if explain {
                        klassic_syntax::build_log!(
                            "invalidate checked {name}: signature {provider} changed"
                        );
                    }
                }
            }
        }
        for (class, stamp) in &evidence {
            // Different modules may see different private instances.
            if store.depends("instances", &format!("{name}/{class}"), name, stamp) {
                invalidated = true;
                if explain {
                    klassic_syntax::build_log!(
                        "invalidate checked {name}: visible instances of {class} changed"
                    );
                }
            }
        }
        let key = with_span_base(base, || {
            postcard::to_allocvec(&(
                expr,
                deps,
                open,
                variables,
                mutable,
                methods,
                evidence,
                annotations,
                method.as_ref().map(|m| &m.1),
            ))
            .ok()
        })?;
        let start = [
            self.function_uses.as_ref()?.len(),
            self.variable_types.as_ref()?.len(),
            self.method_uses.len(),
        ];
        Some(Candidate {
            invalidated,
            first_local: self.next_var,
            inputs,
            method,
            constraints: self.inferred_constraints.len(),
            base,
            key,
            start,
            written,
            infer_binding,
        })
    }

    pub(super) fn restore_checked(
        &mut self,
        expr: &Expr,
        candidate: &Candidate,
        store: &dyn ModuleStore,
        explain: bool,
    ) -> bool {
        let name = match expr {
            Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => name,
            _ => &candidate.method.as_ref().expect("checked methods").0,
        };
        if candidate.invalidated {
            return false;
        }
        let Some(bytes) = store.read(format(name), &candidate.key) else {
            return false;
        };
        let Ok(mut facts) =
            with_span_base(candidate.base, || postcard::from_bytes::<Facts>(&bytes))
        else {
            return false;
        };
        for (schema, value) in &facts.layouts {
            if self.layout(schema).as_ref() != Some(value) {
                if explain {
                    klassic_syntax::build_log!(
                        "invalidate checked {name}: layout {schema} changed"
                    );
                }
                return false;
            }
        }
        for m in &facts.members {
            if Member::selection(
                self,
                &m.receiver,
                &m.field,
                m.span,
                Some((expr, &facts.extension)),
            )
            .is_none_or(|(owner, sig)| owner != m.selected || sig != m.signature)
            {
                if explain {
                    klassic_syntax::build_log!(
                        "invalidate checked {name}: member {} changed",
                        m.field
                    );
                }
                return false;
            }
        }
        if facts
            .open_operators
            .iter()
            .any(|(method, active)| self.own_operators.contains(method.as_str()) != *active)
        {
            return false;
        }
        let mut operators = Vec::new();
        let mut count = 0;
        walk(expr, &mut |node| {
            if facts.operators.get(operators.len()) == Some(&count)
                && let Some((_, method)) = operator(node)
            {
                operators.push((
                    super::numeric::key(node),
                    super::operators::Dispatch::Extension(method),
                ));
            }
            count += 1;
        });
        if operators.len() != facts.operators.len()
            || (!operators.is_empty() && self.method_calls.is_none())
        {
            return false;
        }
        facts.register(store, name);
        if count != facts.nodes.len() || count != facts.flags.len() {
            return false;
        }
        if facts.solutions.len() != candidate.inputs.len() {
            return false;
        }
        let mut declaration = candidate.written.clone();
        if let Some((ty, rows)) = facts.inferred_type {
            if !candidate.infer_binding {
                return false;
            }
            let generalized_vars: Vec<_> = rows
                .into_iter()
                .map(|row| {
                    if row {
                        let Type::RowVar(id) = self.fresh_row_var() else {
                            unreachable!()
                        };
                        return GenericVar::Row(id);
                    }
                    let Type::Var(id) = self.fresh_var() else {
                        unreachable!()
                    };
                    GenericVar::Type(id)
                })
                .collect();
            declaration = Some(StoredType {
                ty,
                generalized_vars,
                constraints: vec![],
            });
        } else if candidate.infer_binding {
            return false;
        }
        let vars = declaration
            .as_ref()
            .map_or(&[][..], |d| d.generalized_vars.as_slice());
        let Some(mut map) = number(vars, true) else {
            return false;
        };
        for row in facts.locals {
            let Ok(i) = u32::try_from(map.len()) else {
                return false;
            };
            if row {
                map.insert(GenericVar::Row(i), self.fresh_row_var());
            } else {
                map.insert(GenericVar::Type(i), self.fresh_var());
            }
        }
        if let Expr::ExtensionDeclaration { methods, .. } = expr {
            if facts.extension.len() != methods.len() {
                return false;
            }
            let Some(bindings) = facts
                .extension
                .into_iter()
                .map(|b| b.restore(&map))
                .collect::<Option<Vec<_>>>()
            else {
                return false;
            };
            self.restored_extension = bindings;
        }
        if !map.is_empty() {
            for ty in facts.nodes.iter_mut().flatten().chain(
                facts
                    .functions
                    .iter_mut()
                    .chain(&mut facts.variables)
                    .chain(&mut facts.methods)
                    .map(|u| &mut u.ty),
            ) {
                *ty = replace_generic_vars(ty, &map);
            }
        }
        // All structural and dispatch checks have succeeded. The left
        // sides are unresolved in this run and the right sides can only
        // refer to fresh variables. Shared solutions stay shared.
        for (var, ty) in candidate.inputs.iter().zip(facts.solutions) {
            self.bind_var(var.clone(), replace_generic_vars(&ty, &map));
        }
        if let Some(mut restored) = declaration {
            if candidate.infer_binding {
                restored.ty = replace_generic_vars(&restored.ty, &map);
            }
            for (index, (class, args)) in facts.inferred.into_iter().enumerate() {
                let mut constraint = Constraint::of_class(
                    &class,
                    args.iter()
                        .map(|arg| replace_generic_vars(arg, &map))
                        .collect(),
                );
                if let Some(&(span, instantiated)) = facts.origins.get(&index) {
                    constraint.origin = Some(super::Origin { span, instantiated });
                }
                restored.constraints.push(constraint);
            }
            self.declare_stored(
                name.clone(),
                matches!(expr, Expr::VarDecl { mutable: true, .. }),
                &restored,
            );
        }
        store.reused(name, format(name), &candidate.key, &bytes);
        let mut nodes = facts.nodes.into_iter().zip(facts.flags);
        walk(expr, &mut |node| {
            let (ty, flags) = nodes.next().unwrap();
            self.numeric.restore(node, ty, flags);
        });
        self.function_uses
            .get_or_insert_default()
            .extend(facts.functions);
        self.variable_types
            .get_or_insert_default()
            .extend(facts.variables);
        self.method_uses.extend(facts.methods);
        if let Some(calls) = &mut self.method_calls {
            calls.operators.extend(operators);
        }
        for m in facts.members {
            let Some(observed) = m.observed else { continue };
            self.receivers
                .entry(m.span)
                .and_modify(|known| {
                    if *known != observed {
                        *known = None;
                    }
                })
                .or_insert(observed);
        }
        if matches!(expr, Expr::VarDecl { .. }) {
            if explain {
                klassic_syntax::build_log!("reuse checked binding {name}");
            }
        } else if candidate.method.is_none() {
            self.predeclared_defs.remove(name);
            if explain {
                klassic_syntax::build_log!("reuse checked function {name}");
            }
        } else if explain {
            klassic_syntax::build_log!("reuse checked methods {name}");
        }
        true
    }

    pub(super) fn save_checked(
        &self,
        expr: &Expr,
        candidate: Candidate,
        store: &dyn ModuleStore,
        explain: bool,
    ) -> Option<Saved> {
        let [functions, variables, methods] = candidate.start;
        let mut inferred = vec![];
        let mut origins = BTreeMap::new();
        let mut inferred_type = None;
        let mut layouts = BTreeMap::new();
        let mut locals = Vec::new();
        let mut solutions = Vec::new();
        if !candidate.inputs.is_empty() && self.inferred_constraints.len() != candidate.constraints
        {
            return None;
        }
        let mut roots = Vec::new();
        for var in &candidate.inputs {
            let ty = self.resolve(&match var {
                GenericVar::Type(i) => Type::Var(*i),
                GenericVar::Row(i) => Type::RowVar(*i),
            });
            self.collect_layouts(&ty, &mut layouts)?;
            super::collect_free_vars(&ty, &mut roots);
            solutions.push(ty);
        }
        let (name, generalized) = if let Some((name, types)) = &candidate.method {
            for ty in types {
                self.collect_layouts(ty, &mut layouts)?;
            }
            (name, Vec::new())
        } else {
            let (Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. }) = expr else {
                return None;
            };
            if matches!(expr, Expr::VarDecl { .. })
                && candidate.constraints != self.inferred_constraints.len()
            {
                return None;
            }
            let binding = self.lookup(name)?;
            if name.starts_with("__mod_")
                && let Some(sig) = signature(
                    &self.resolve(&binding.ty),
                    &binding.generalized_vars,
                    &binding.constraints,
                )
                && let Ok(stamp) = postcard::to_allocvec(&(sig, binding.mutable))
            {
                let readers = store.provide("signature", name, &stamp);
                if readers > 0 && explain {
                    klassic_syntax::build_log!(
                        "signature {name} changed: {readers} prior direct user(s)"
                    );
                }
            }
            let mut constraints = binding.constraints.clone();
            for c in &mut constraints {
                if c.is_operator() {
                    c.origin = None;
                }
            }
            if candidate.infer_binding {
                let mut vars = binding.generalized_vars.clone();
                for var in &roots {
                    super::push_unique(&mut vars, var.clone());
                }
                let mut actual = signature(&self.resolve(&binding.ty), &vars, &constraints)?;
                let ty = actual.remove(0).1.pop()?;
                inferred_type = Some((
                    ty,
                    binding
                        .generalized_vars
                        .iter()
                        .map(|v| matches!(v, GenericVar::Row(_)))
                        .collect(),
                ));
                inferred = actual;
            } else if let Some(written) = &candidate.written {
                let actual = signature(
                    &self.resolve(&binding.ty),
                    &binding.generalized_vars,
                    &constraints,
                )?;
                let expected = signature(
                    &self.resolve(&written.ty),
                    &written.generalized_vars,
                    &written.constraints,
                )?;
                if !actual.starts_with(&expected) {
                    return None;
                }
                // A closed arithmetic body can infer additional builtin bounds.
                // Restore them on the binding so later callers still check them.
                inferred.extend_from_slice(&actual[expected.len()..]);
            } else if !binding.generalized_vars.is_empty() || !binding.constraints.is_empty() {
                return None;
            }
            let offset = binding.constraints.len().checked_sub(inferred.len())?;
            for (i, c) in binding.constraints[offset..].iter().enumerate() {
                if c.is_operator() {
                    let origin = c.origin.as_ref()?;
                    origins.insert(i, (origin.span, origin.instantiated));
                } else if !matches!(
                    c.class_name.as_str(),
                    "Num" | "Plus" | "Integral" | "OrderedPrimitive"
                ) {
                    return None;
                }
            }
            self.collect_layouts(&self.resolve(&binding.ty), &mut layouts)?;
            (name, binding.generalized_vars.clone())
        };
        let mut extension = Vec::new();
        if let Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            ..
        } = expr
        {
            if self.inferred_constraints.len() != candidate.constraints {
                return None;
            }
            let mut seen = BTreeSet::new();
            for method in methods.iter() {
                let Expr::DefDecl { name, .. } = method else {
                    return None;
                };
                if !seen.insert(name) {
                    return None;
                }
                let key = (
                    super::normalise_receiver_annotation(receiver_type),
                    name.clone(),
                );
                // Other extensions can share both the constructor and the
                // method name. Look up the exact declaration in this scope.
                let binding = super::USER_EXTENSION_METHODS.with(|registry| {
                    registry
                        .borrow()
                        .get(&key)?
                        .iter()
                        .find(|(written, _)| written == receiver_type.text.trim())
                        .map(|(_, stored)| stored.clone())
                })?;
                // No unresolved variable from the surrounding program, or
                // delayed open method selection, may escape in a scheme.
                signature(&binding.ty, &binding.generalized_vars, &binding.constraints)?;
                self.collect_layouts(&binding.ty, &mut layouts)?;
                for c in &binding.constraints {
                    for ty in c.types() {
                        self.collect_layouts(ty, &mut layouts)?;
                    }
                }
                roots.extend(binding.generalized_vars.iter().cloned());
                extension.push(binding);
            }
        }
        let mut vars = generalized;
        for var in roots {
            if vars.contains(&var) {
                continue;
            }
            let (row, id) = match var {
                GenericVar::Type(i) => (false, i),
                GenericVar::Row(i) => (true, i),
            };
            // Never detach an unrelated variable belonging to the environment.
            if id < candidate.first_local && !candidate.inputs.contains(&var) {
                return None;
            }
            vars.push(var);
            locals.push(row);
        }
        let mut map = number(&vars, false)?;
        for ty in &mut solutions {
            if !portable(ty, &map) {
                return None;
            }
            *ty = replace_generic_vars(ty, &map);
        }
        let mut valid = true;
        let mut nodes = Vec::new();
        let mut flags = Vec::new();
        let mut members = Vec::new();
        let mut operators = Vec::new();
        let mut open_operators = BTreeMap::new();
        walk(expr, &mut |node| {
            flags.push(self.numeric.flags(node));
            let ty = self.node_type(node);
            if let Some(t) = &ty
                && !portable(t, &map)
            {
                // Only variables allocated while checking this definition
                // may be freshened. Never disconnect a forward declaration
                // or a constraint that is still waiting for its solution.
                if self.inferred_constraints.len() == candidate.constraints {
                    for var in super::free_vars(t) {
                        if map.contains_key(&var) {
                            continue;
                        }
                        let Ok(i) = u32::try_from(map.len()) else {
                            valid = false;
                            return;
                        };
                        let (row, normalized) = match var {
                            GenericVar::Type(id) if id >= candidate.first_local => {
                                (false, Type::Var(i))
                            }
                            GenericVar::Row(id) if id >= candidate.first_local => {
                                (true, Type::RowVar(i))
                            }
                            _ => {
                                valid = false;
                                return;
                            }
                        };
                        map.insert(var, normalized);
                        locals.push(row);
                    }
                }
                valid &= portable(t, &map);
            }
            if let Some(t) = &ty
                && self.collect_layouts(t, &mut layouts).is_none()
            {
                valid = false;
            }
            // An overload on a different receiver cannot affect
            // arithmetic on a concrete number. Only a still-open
            // receiver depends on whether any such method exists.
            if let Some((operand, method)) = operator(node) {
                let selected = self
                    .method_calls
                    .as_ref()
                    .is_some_and(|calls| calls.operators.contains_key(&super::numeric::key(node)));
                if selected {
                    operators.push(nodes.len());
                }
                match self.node_type(operand) {
                    Some(receiver @ (Type::Record(..) | Type::Enum(..) | Type::Named(_))) => {
                        let span = node.span();
                        let Some((owner, signature)) =
                            Member::selection(self, &receiver, method, span, None)
                        else {
                            valid = false;
                            return;
                        };
                        if !portable(&receiver, &map) || (selected && signature.is_empty()) {
                            valid = false;
                        }
                        members.push(Member {
                            observed: selected.then(|| owner.clone()),
                            span,
                            field: method.to_owned(),
                            receiver: replace_generic_vars(&receiver, &map),
                            selected: owner,
                            signature,
                        });
                    }
                    Some(Type::Var(_)) | None => {
                        let active = self.own_operators.contains(method);
                        open_operators.insert(method.to_owned(), active);
                        // An unresolved operation can only travel with the
                        // corresponding bound on the restored declaration.
                        let deferred = origins.iter().any(|(&i, &(at, _))| {
                            at == node.span()
                                && inferred[i]
                                    .0
                                    .strip_prefix('.')
                                    .and_then(|s| s.strip_prefix(super::operators::OPERATOR))
                                    == Some(method)
                        });
                        if (active && !deferred) || selected {
                            valid = false;
                        }
                    }
                    _ if selected => valid = false,
                    _ => {}
                }
            }
            match node {
                Expr::FieldAccess {
                    target,
                    field,
                    span,
                } => {
                    let Some(receiver) = self.node_type(target) else {
                        valid = false;
                        return;
                    };
                    let Some((selected, signature)) =
                        Member::selection(self, &receiver, field, *span, None)
                    else {
                        valid = false;
                        return;
                    };
                    // Selection is repeated on the normalized receiver.
                    // A generic element leaves the outer dispatch key
                    // intact, including the choice of a generic extension.
                    let observed = self.receivers.get(span).cloned();
                    if observed.is_none() || !portable(&receiver, &map) {
                        valid = false;
                    }
                    members.push(Member {
                        observed,
                        span: *span,
                        field: field.clone(),
                        receiver: replace_generic_vars(&receiver, &map),
                        selected,
                        signature,
                    });
                }
                Expr::Match { arms, .. } => {
                    for arm in arms {
                        pattern_names(&arm.pattern, &mut |name| {
                            if self.collect_schema(name, &mut layouts).is_none() {
                                valid = false;
                            }
                        });
                    }
                }
                Expr::Identifier { name, .. }
                    if self.enum_schemas.latest_with(name).is_some()
                        && self.collect_schema(name, &mut layouts).is_none() =>
                {
                    valid = false
                }
                _ => {}
            }
            nodes.push(ty.map(|t| {
                if map.is_empty() {
                    t
                } else {
                    replace_generic_vars(&t, &map)
                }
            }));
        });
        if !valid {
            return None;
        }
        let uses = |items: &[RecordedUse]| -> Option<Vec<RecordedUse>> {
            items
                .iter()
                .map(|item| {
                    let ty = self.resolve(&item.ty);
                    if item.open_methods || !portable(&ty, &map) {
                        return None;
                    }
                    Some(RecordedUse {
                        ty: replace_generic_vars(&ty, &map),
                        ..item.clone()
                    })
                })
                .collect()
        };
        let facts = Facts {
            extension: extension
                .into_iter()
                .map(|binding| MethodBinding::capture(binding, &map))
                .collect::<Option<_>>()?,
            locals,
            solutions,
            nodes,
            flags,
            functions: uses(&self.function_uses.as_ref()?[functions..])?,
            variables: uses(&self.variable_types.as_ref()?[variables..])?,
            methods: uses(&self.method_uses[methods..])?,
            layouts,
            members,
            operators,
            open_operators,
            inferred,
            origins,
            inferred_type,
        };
        facts.register(store, name);
        let bytes = with_span_base(candidate.base, || postcard::to_allocvec(&facts).ok())?;
        if explain {
            let kind = match expr {
                Expr::DefDecl { .. } => "function",
                Expr::VarDecl { .. } => "binding",
                _ => "methods",
            };
            klassic_syntax::build_log!("check {kind} {name}: new body or signature dependency");
        }
        Some((name.clone(), format(name), candidate.key, bytes))
    }
}
