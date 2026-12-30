//! Reuse closed, explicitly typed definitions. The cache is indexed by
//! lowered syntax and the types of referenced top-level definitions.
//! Any dependence on an open type or implicit dispatch falls back to inference.
use super::{
    Constraint, GenericVar, RecordedUse, StoredType, Type, TypeChecker, check_order::CheckOrder,
    replace_generic_vars,
};
use klassic_span::collections::HashMap;
use klassic_span::with_span_base;
use klassic_syntax::{Expr, ModuleStore};
use std::collections::BTreeMap;

fn format(name: &str) -> &'static str {
    if name.starts_with("__mod_std_") {
        "std-checked-2"
    } else {
        "checked-2"
    }
}
pub(super) type Saved = (&'static str, Vec<u8>, Vec<u8>);

#[derive(serde::Serialize, serde::Deserialize)]
struct Facts {
    nodes: Vec<Option<Type>>,
    functions: Vec<RecordedUse>,
    variables: Vec<RecordedUse>,
}

pub(super) struct Candidate {
    base: usize,
    key: Vec<u8>,
    start: [usize; 3],
    written: Option<StoredType>,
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
        | Expr::If { .. } => {}
        Expr::Call { callee, .. } if matches!(&**callee, Expr::Identifier { .. }) => {}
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

impl TypeChecker {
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
        if !self.own_operators.is_empty()
            || details.return_annotation.is_none()
            || details.param_annotations.iter().any(Option::is_none)
            || !supported(body)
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
                signature(&written.ty, &written.generalized_vars, &written.constraints)?,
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
            if used == name && written.is_some() {
                continue;
            }
            let binding = self.lookup(used)?;
            if binding.builtin
                || binding.mutable
                || !binding.open.is_empty()
                || !binding.constraints.is_empty()
            {
                return None;
            }
            deps.insert(
                used,
                signature(&binding.ty, &binding.generalized_vars, &binding.constraints)?,
            );
        }
        let base = span.start;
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
        let mut count = 0;
        walk(expr, &mut |_| count += 1);
        if count != facts.nodes.len() {
            return false;
        }
        if let Some(written) = &candidate.written {
            let Some(map) = number(&written.generalized_vars, true) else {
                return false;
            };
            for ty in facts.nodes.iter_mut().flatten().chain(
                facts
                    .functions
                    .iter_mut()
                    .chain(&mut facts.variables)
                    .map(|u| &mut u.ty),
            ) {
                *ty = replace_generic_vars(ty, &map);
            }
            self.declare_stored(name.clone(), false, written);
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
        if methods != self.method_uses.len() {
            return None;
        }
        let binding = self.lookup(name)?;
        if let Some(written) = &candidate.written {
            // Inferred operator constraints or a less general body make
            // the declaration unsuitable for signature-only restoration.
            if signature(&binding.ty, &binding.generalized_vars, &binding.constraints)?
                != signature(&written.ty, &written.generalized_vars, &written.constraints)?
            {
                return None;
            }
        } else if !binding.generalized_vars.is_empty() || !binding.constraints.is_empty() {
            return None;
        }
        let map = number(&binding.generalized_vars, false)?;
        let mut valid = true;
        let mut nodes = Vec::new();
        walk(expr, &mut |node| {
            if !self.numeric.portable(node) {
                valid = false;
            }
            let ty = self.node_type(node);
            if ty.as_ref().is_some_and(|t| !portable(t, &map)) {
                valid = false;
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
                    if item.constrained || item.open_methods || !portable(&ty, &map) {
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
        };
        let bytes = with_span_base(candidate.base, || postcard::to_allocvec(&facts).ok())?;
        if explain {
            eprintln!("check function {name}: new body or signature dependency");
        }
        Some((format(name), candidate.key, bytes))
    }
}
