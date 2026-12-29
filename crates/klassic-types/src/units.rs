//! Reuse closed, explicitly typed definitions. The cache is indexed by
//! lowered syntax and the types of referenced top-level definitions.
//! Any dependence on an open type or implicit dispatch falls back to inference.
use super::{RecordedUse, Type, TypeChecker, check_order::CheckOrder};
use klassic_span::with_span_base;
use klassic_syntax::{Expr, ModuleStore};
use std::collections::BTreeMap;

fn format(name: &str) -> &'static str {
    if name.starts_with("__mod_std_") {
        "std-checked-1"
    } else {
        "checked-1"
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
}

fn scalar(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Int | Type::Bool | Type::String | Type::Unit | Type::Double
    )
}

fn signature(ty: &Type) -> bool {
    matches!(ty,Type::Function(args,result) if args.iter().all(scalar)&&scalar(result))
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
        &self,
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
        if !self.predeclared_defs.contains_key(name)
            || !self.own_operators.is_empty()
            || details.return_annotation.is_none()
            || details.param_annotations.iter().any(Option::is_none)
            || !details.type_params.is_empty()
            || !details.constraints.is_empty()
            || !supported(body)
        {
            return None;
        }
        let mut deps = BTreeMap::new();
        for &used in order.used[position]
            .iter()
            .chain(std::iter::once(&name.as_str()))
        {
            if order.ambiguous.contains(used) || self.own_variables.contains(used) {
                return None;
            }
            let binding = self.lookup(used)?;
            if binding.builtin
                || binding.mutable
                || !binding.generalized_vars.is_empty()
                || !binding.constraints.is_empty()
                || !signature(&binding.ty)
            {
                return None;
            }
            deps.insert(used, &binding.ty);
        }
        let base = span.start;
        let key = with_span_base(base, || postcard::to_allocvec(&(expr, deps)).ok())?;
        let start = [
            self.function_uses.as_ref()?.len(),
            self.variable_types.as_ref()?.len(),
            self.method_uses.len(),
        ];
        Some(Candidate { base, key, start })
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
        let Ok(facts) = with_span_base(candidate.base, || postcard::from_bytes::<Facts>(&bytes))
        else {
            return false;
        };
        let mut count = 0;
        walk(expr, &mut |_| count += 1);
        if count != facts.nodes.len() {
            return false;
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
        let mut valid = true;
        let mut nodes = Vec::new();
        walk(expr, &mut |node| {
            if !self.numeric.portable(node) {
                valid = false;
            }
            let ty = self.node_type(node);
            if ty.as_ref().is_some_and(|t| !scalar(t) && !signature(t)) {
                valid = false;
            }
            nodes.push(ty);
        });
        if !valid {
            return None;
        }
        let uses = |items: &[RecordedUse]| -> Option<Vec<RecordedUse>> {
            items
                .iter()
                .map(|item| {
                    let ty = self.resolve(&item.ty);
                    if item.generic
                        || item.constrained
                        || item.open_methods
                        || (!scalar(&ty) && !signature(&ty))
                    {
                        return None;
                    }
                    Some(RecordedUse { ty, ..item.clone() })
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
