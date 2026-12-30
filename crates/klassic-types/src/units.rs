//! Reuse explicitly typed definitions. Keys describe the lowered syntax
//! and referenced signatures. Before restoring any inference state we also
//! validate nominal schemas, constructor choices and receiver dispatch.
use super::{
    Constraint, GenericVar, RecordedUse, StoredType, Type, TypeChecker, check_order::CheckOrder,
    replace_generic_vars,
};
use klassic_span::collections::HashMap;
use klassic_span::{Span, with_span_base};
use klassic_syntax::{Expr, ModuleStore, Pattern};
use std::collections::BTreeMap;

fn format(name: &str) -> &'static str {
    if name.starts_with("__mod_std_") {
        "std-checked-3"
    } else {
        "checked-3"
    }
}
pub(super) type Saved = (&'static str, Vec<u8>, Vec<u8>);

#[derive(serde::Serialize, serde::Deserialize)]
struct Facts {
    nodes: Vec<Option<Type>>,
    functions: Vec<RecordedUse>,
    variables: Vec<RecordedUse>,
    methods: Vec<RecordedUse>,
    layouts: BTreeMap<String, Vec<u8>>,
    members: Vec<Member>,
    inferred: Vec<(String, Vec<Type>)>,
    // The binding of an unannotated private function, using positional IDs.
    inferred_type: Option<(Type, usize)>,
}

pub(super) struct Candidate {
    base: usize,
    key: Vec<u8>,
    start: [usize; 3],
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
            let GenericVar::Type(id) = var else {
                return None;
            };
            Some(if restoring {
                (GenericVar::Type(i as u32), Type::Var(*id))
            } else {
                (var.clone(), Type::Var(i as u32))
            })
        })
        .collect()
}

fn portable(ty: &Type, vars: &Substitution) -> bool {
    match ty {
        Type::Int8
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
        Type::Var(id) => vars.contains_key(&GenericVar::Type(*id)),
        Type::List(t) | Type::Set(t) | Type::Nullable(t) => portable(t, vars),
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
    if !matches!(ty, Type::Function(..)) {
        return None;
    }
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
    }
    Some(result)
}

fn supported(e: &Expr) -> bool {
    match e {
        Expr::Block { .. }
        | Expr::VarDecl {
            annotation: None, ..
        }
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
        Expr::Call { callee, .. }
            if matches!(
                &**callee,
                Expr::Identifier { .. } | Expr::FieldAccess { .. }
            ) => {}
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
    ) -> Option<(Option<String>, Vec<u8>)> {
        let owner = super::dispatch_key_for_type(receiver)?;
        // A local method needs a scope-specific rename before lowering.
        if checker
            .private_methods
            .lookup(field, Some(&owner), span)
            .is_some()
        {
            return None;
        }
        let method = super::resolve_user_extension_method_type(receiver, field);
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
    fn layout(&self, name: &str) -> Option<Vec<u8>> {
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

    fn collect_layouts(&self, ty: &Type, layouts: &mut BTreeMap<String, Vec<u8>>) -> Option<()> {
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

    pub(super) fn candidate(
        &mut self,
        expr: &Expr,
        order: &CheckOrder,
        position: usize,
    ) -> Option<Candidate> {
        let Expr::DefDecl {
            name,
            body,
            details,
            span,
        } = expr
        else {
            return None;
        };
        let infer_binding = details.return_annotation.is_none()
            || details.param_annotations.iter().any(Option::is_none);
        // A forward or recursive use can constrain an unwritten type.
        if !supported(body)
            || (infer_binding
                && (!self.predeclared_defs.contains_key(name)
                    || order.used_early.contains(name)
                    || order.used[position].contains(name.as_str())))
        {
            return None;
        }
        let mut deps = BTreeMap::new();
        let written = if self.predeclared_defs.contains_key(name) {
            None
        } else {
            // Only import independent polymorphic signatures. A definition
            // involved in forward inference must participate in that check.
            if self.lookup(name).is_some()
                || order.used_early.contains(name)
                || (details.type_params.is_empty() && details.constraints.is_empty())
            {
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
        for &used in order.used[position]
            .iter()
            .chain(std::iter::once(&name.as_str()))
        {
            if order.ambiguous.contains(used) || self.own_variables.contains(used) {
                return None;
            }
            if used == name && (written.is_some() || infer_binding) {
                continue;
            }
            let binding = self.lookup(used)?;
            if binding.builtin
                || binding.mutable
                || !binding.open.is_empty()
                || binding
                    .constraints
                    .iter()
                    .any(|c| !matches!(c.class_name.as_str(), "Num" | "Plus"))
            {
                return None;
            }
            deps.insert(
                used,
                signature(
                    &self.resolve(&binding.ty),
                    &binding.generalized_vars,
                    &binding.constraints,
                )?,
            );
        }
        let base = span.start;
        let mut has_overload = false;
        if !self.own_operators.is_empty() {
            walk(body, &mut |e| {
                let op = match e {
                    Expr::Binary { op, .. } => super::operators::method_of(*op),
                    Expr::Unary { .. } => Some(super::operators::NEGATE),
                    _ => None,
                };
                if let Some(method) = op
                    && self.own_operators.contains(method)
                {
                    has_overload = true;
                }
            });
        }
        if has_overload
            && (written.is_some()
                || infer_binding
                || deps.values().flatten().any(|(_, args)| {
                    args.iter().any(|ty| {
                        self.mentions(ty, |t| matches!(t, Type::Record(..) | Type::Enum(..)))
                    })
                }))
        {
            return None;
        }
        let key = with_span_base(base, || postcard::to_allocvec(&(expr, deps)).ok())?;
        let start = [
            self.function_uses.as_ref()?.len(),
            self.variable_types.as_ref()?.len(),
            self.method_uses.len(),
        ];
        Some(Candidate {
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
        let Expr::DefDecl { name, .. } = expr else {
            return false;
        };
        let Some(bytes) = store.read(format(name), &candidate.key) else {
            return false;
        };
        let Ok(mut facts) =
            with_span_base(candidate.base, || postcard::from_bytes::<Facts>(&bytes))
        else {
            return false;
        };
        if facts
            .layouts
            .iter()
            .any(|(name, value)| self.layout(name).as_ref() != Some(value))
            || facts.members.iter().any(|m| {
                Member::selection(self, &m.receiver, &m.field, m.span)
                    .is_none_or(|(owner, sig)| owner != m.selected || sig != m.signature)
            })
        {
            return false;
        }
        let mut count = 0;
        walk(expr, &mut |_| count += 1);
        if count != facts.nodes.len() {
            return false;
        }
        let mut declaration = candidate.written.clone();
        if let Some((ty, count)) = facts.inferred_type {
            if !candidate.infer_binding {
                return false;
            }
            let generalized_vars: Vec<_> = (0..count)
                .map(|_| {
                    let Type::Var(id) = self.fresh_var() else {
                        unreachable!()
                    };
                    GenericVar::Type(id)
                })
                .collect();
            let Some(map) = number(&generalized_vars, true) else {
                return false;
            };
            declaration = Some(StoredType {
                ty: replace_generic_vars(&ty, &map),
                generalized_vars,
                constraints: vec![],
            });
        } else if candidate.infer_binding {
            return false;
        }
        if let Some(mut restored) = declaration {
            let Some(map) = number(&restored.generalized_vars, true) else {
                return false;
            };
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
            for (class, args) in facts.inferred {
                restored.constraints.push(Constraint::of_class(
                    &class,
                    args.iter()
                        .map(|arg| replace_generic_vars(arg, &map))
                        .collect(),
                ));
            }
            self.declare_stored(name.clone(), false, &restored);
        }
        let mut nodes = facts.nodes.into_iter();
        walk(expr, &mut |node| {
            if let Some(ty) = nodes.next().flatten() {
                self.numeric.record_new(node, &ty);
            }
        });
        self.function_uses
            .get_or_insert_default()
            .extend(facts.functions);
        self.variable_types
            .get_or_insert_default()
            .extend(facts.variables);
        self.method_uses.extend(facts.methods);
        for m in facts.members {
            self.receivers
                .entry(m.span)
                .and_modify(|known| {
                    if *known != m.selected {
                        *known = None;
                    }
                })
                .or_insert(m.selected);
        }
        self.predeclared_defs.remove(name);
        if explain {
            eprintln!("reuse checked function {name}");
        }
        true
    }

    pub(super) fn save_checked(
        &self,
        expr: &Expr,
        candidate: Candidate,
        explain: bool,
    ) -> Option<Saved> {
        let Expr::DefDecl { name, .. } = expr else {
            return None;
        };
        let [functions, variables, methods] = candidate.start;
        let binding = self.lookup(name)?;
        let mut inferred = vec![];
        let mut inferred_type = None;
        if candidate.infer_binding {
            let mut actual = signature(
                &self.resolve(&binding.ty),
                &binding.generalized_vars,
                &binding.constraints,
            )?;
            let ty = actual.remove(0).1.pop()?;
            inferred_type = Some((ty, binding.generalized_vars.len()));
            inferred = actual;
        } else if let Some(written) = &candidate.written {
            let actual = signature(
                &self.resolve(&binding.ty),
                &binding.generalized_vars,
                &binding.constraints,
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
        if inferred
            .iter()
            .any(|(class, _)| !matches!(class.as_str(), "Num" | "Plus"))
        {
            return None;
        }
        let map = number(&binding.generalized_vars, false)?;
        let mut valid = true;
        let mut nodes = Vec::new();
        let mut layouts = BTreeMap::new();
        let mut members = Vec::new();
        self.collect_layouts(&self.resolve(&binding.ty), &mut layouts)?;
        walk(expr, &mut |node| {
            if !self.numeric.portable(node) {
                valid = false;
            }
            let ty = self.node_type(node);
            if ty.as_ref().is_some_and(|t| !portable(t, &map)) {
                valid = false;
            }
            if let Some(t) = &ty
                && self.collect_layouts(t, &mut layouts).is_none()
            {
                valid = false;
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
                        Member::selection(self, &receiver, field, *span)
                    else {
                        valid = false;
                        return;
                    };
                    if self.receivers.get(span) != Some(&selected)
                        || !portable(&receiver, &HashMap::default())
                    {
                        valid = false;
                    }
                    members.push(Member {
                        span: *span,
                        field: field.clone(),
                        receiver,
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
                    if item.constrained
                        && self.lookup(&item.name).is_none_or(|binding| {
                            binding
                                .constraints
                                .iter()
                                .any(|c| !matches!(c.class_name.as_str(), "Num" | "Plus"))
                        })
                    {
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
            nodes,
            functions: uses(&self.function_uses.as_ref()?[functions..])?,
            variables: uses(&self.variable_types.as_ref()?[variables..])?,
            methods: uses(&self.method_uses[methods..])?,
            layouts,
            members,
            inferred,
            inferred_type,
        };
        let bytes = with_span_base(candidate.base, || postcard::to_allocvec(&facts).ok())?;
        if explain {
            eprintln!("check function {name}: new body or signature dependency");
        }
        Some((format(name), candidate.key, bytes))
    }
}
