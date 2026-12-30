//! Proof / trust analysis used by `klassic-native`.
//!
//! Collects `theorem` and `axiom` declarations, computes how far each proof
//! rests on trusted ones, and warns about trusted proofs (`--warn-trust`) or
//! rejects them (`--deny-trust`).

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, StringPart};

#[derive(Clone, Debug)]
pub struct ProofDefinition {
    pub name: String,
    pub span: Span,
    pub proposition: Expr,
    pub body: Option<Expr>,
    pub trusted: bool,
    pub is_axiom: bool,
}

#[derive(Clone, Debug)]
pub struct ProofMetadata {
    pub name: String,
    pub span: Span,
    pub level: usize,
    pub trusted: bool,
    pub dependencies: HashSet<String>,
}

/// Flags that drive [`analyze_proofs`].
pub struct ProofConfig {
    pub deny_trust: bool,
    pub warn_trust: bool,
}

pub fn analyze_proofs(expr: &Expr, config: ProofConfig) -> Result<(), Diagnostic> {
    let definitions = collect_proof_definitions(expr);
    if definitions.is_empty() {
        return Ok(());
    }
    let metadata = compute_proof_metadata(&definitions)?;
    if config.deny_trust
        && let Some(proof) = definitions
            .iter()
            .filter_map(|definition| metadata.get(&definition.name))
            .find(|proof| proof.trusted)
    {
        return Err(Diagnostic::compile(
            proof.span,
            format!(
                "trusted proof '{}' is not allowed (level {})",
                proof.name, proof.level
            ),
        ));
    }
    if config.warn_trust {
        let mut proofs = metadata
            .values()
            .filter(|proof| proof.trusted)
            .cloned()
            .collect::<Vec<_>>();
        proofs.sort_by(|lhs, rhs| lhs.name.cmp(&rhs.name));
        for proof in proofs {
            let mut deps = proof.dependencies.iter().cloned().collect::<Vec<_>>();
            deps.sort();
            klassic_syntax::build_log!(
                "[trust] proof '{}' is trusted (level {}); depends on [{}]",
                proof.name,
                proof.level,
                deps.join(", ")
            );
        }
    }
    Ok(())
}

pub fn collect_proof_definitions(expr: &Expr) -> Vec<ProofDefinition> {
    let expressions = match expr {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        other => std::slice::from_ref(other),
    };
    expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::TheoremDeclaration {
                name,
                proposition,
                body,
                trusted,
                span,
                ..
            } => Some(ProofDefinition {
                name: (**name).clone(),
                span: *span,
                proposition: proposition.as_ref().clone(),
                body: Some(body.as_ref().clone()),
                trusted: *trusted,
                is_axiom: false,
            }),
            Expr::AxiomDeclaration {
                name,
                proposition,
                span,
                ..
            } => Some(ProofDefinition {
                name: (**name).clone(),
                span: *span,
                proposition: proposition.as_ref().clone(),
                body: None,
                trusted: true,
                is_axiom: true,
            }),
            _ => None,
        })
        .collect()
}

pub fn compute_proof_metadata(
    definitions: &[ProofDefinition],
) -> Result<HashMap<String, ProofMetadata>, Diagnostic> {
    let by_name = definitions
        .iter()
        .map(|definition| (definition.name.clone(), definition))
        .collect::<HashMap<_, _>>();
    let proof_names = by_name.keys().cloned().collect::<HashSet<_>>();
    let deps = definitions
        .iter()
        .map(|definition| {
            (
                definition.name.clone(),
                proof_dependencies(definition, &proof_names),
            )
        })
        .collect::<HashMap<_, _>>();

    fn compute_level(
        name: &str,
        by_name: &HashMap<String, &ProofDefinition>,
        deps: &HashMap<String, HashSet<String>>,
        memo: &mut HashMap<String, usize>,
        visiting: &mut HashSet<String>,
    ) -> Result<usize, Diagnostic> {
        if let Some(level) = memo.get(name) {
            return Ok(*level);
        }
        if !visiting.insert(name.to_string()) {
            let span = by_name
                .get(name)
                .map(|definition| definition.span)
                .unwrap_or(Span::new(0, 0));
            return Err(Diagnostic::compile(
                span,
                format!("cyclic proof dependency detected for '{name}'"),
            ));
        }
        let definition = by_name
            .get(name)
            .expect("proof definition should exist for level computation");
        let base = if definition.is_axiom || definition.trusted {
            1
        } else {
            0
        };
        let mut level = base;
        if let Some(children) = deps.get(name) {
            for dependency in children {
                let dep_level = compute_level(dependency, by_name, deps, memo, visiting)?;
                if dep_level > 0 {
                    level = level.max(dep_level + 1);
                }
            }
        }
        visiting.remove(name);
        memo.insert(name.to_string(), level);
        Ok(level)
    }

    let mut memo = HashMap::default();
    let mut visiting = HashSet::default();
    for definition in definitions {
        compute_level(&definition.name, &by_name, &deps, &mut memo, &mut visiting)?;
    }

    Ok(definitions
        .iter()
        .map(|definition| {
            let level = *memo
                .get(&definition.name)
                .expect("proof level should exist after computation");
            (
                definition.name.clone(),
                ProofMetadata {
                    name: definition.name.clone(),
                    span: definition.span,
                    level,
                    trusted: level > 0,
                    dependencies: deps.get(&definition.name).cloned().unwrap_or_default(),
                },
            )
        })
        .collect())
}

pub fn proof_dependencies(
    definition: &ProofDefinition,
    names: &HashSet<String>,
) -> HashSet<String> {
    let mut dependencies = HashSet::default();
    collect_referenced_names(&definition.proposition, names, &mut dependencies);
    if let Some(body) = &definition.body {
        collect_referenced_names(body, names, &mut dependencies);
    }
    dependencies.remove(&definition.name);
    dependencies
}

/// Add those of `names` that `expr` mentions.
fn collect_referenced_names(
    expr: &Expr,
    names: &HashSet<String>,
    dependencies: &mut HashSet<String>,
) {
    each_name(expr, &mut |name| {
        if names.contains(name) && !dependencies.contains(name) {
            dependencies.insert(name.to_owned());
        }
    });
}

/// Call `visit` with each name that `expr` mentions, whatever it means there.
pub(super) fn each_name<'a>(expr: &'a Expr, visit: &mut impl FnMut(&'a str)) {
    match expr {
        Expr::Identifier { name, .. } => {
            visit(name);
        }
        Expr::CompiledBinding { header, .. } => {
            for name in &header.inputs.reads {
                visit(name);
            }
        }
        Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::PegRuleBlock { .. }
        | Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. } => {}
        Expr::StringInterpolation { parts, .. } => {
            for part in parts {
                if let StringPart::Interpolation(hole) = part {
                    each_name(hole, visit);
                }
            }
        }
        Expr::InstanceDeclaration { methods, .. } | Expr::ExtensionDeclaration { methods, .. } => {
            for method in methods {
                each_name(method, visit);
            }
        }
        Expr::Block { expressions, .. } => {
            for expression in expressions {
                each_name(expression, visit);
            }
        }
        Expr::EnumDeclaration { .. } | Expr::TypeAlias { .. } => {}
        Expr::Match {
            scrutinee, arms, ..
        } => {
            each_name(scrutinee, visit);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    each_name(guard, visit);
                }
                each_name(&arm.body, visit);
            }
        }
        Expr::TheoremDeclaration {
            proposition, body, ..
        } => {
            each_name(proposition, visit);
            each_name(body, visit);
        }
        Expr::AxiomDeclaration { proposition, .. } => {
            each_name(proposition, visit);
        }
        Expr::VarDecl { value, .. }
        | Expr::Assign { value, .. }
        | Expr::NamedArgument { value, .. } => {
            each_name(value, visit);
        }
        Expr::Unary { expr: value, .. } => {
            each_name(value, visit);
        }
        Expr::DefDecl { body, .. }
        | Expr::Lambda { body, .. }
        | Expr::ExitTarget { body, .. }
        | Expr::Exit { value: body, .. } => {
            each_name(body, visit);
        }
        Expr::Binary { lhs, rhs, .. } => {
            each_name(lhs, visit);
            each_name(rhs, visit);
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            each_name(callee, visit);
            for argument in arguments {
                each_name(argument, visit);
            }
        }
        Expr::FieldAccess { target, .. } => {
            each_name(target, visit);
        }
        Expr::Cleanup { body, cleanup, .. } => {
            each_name(body, visit);
            each_name(cleanup, visit);
        }
        Expr::While {
            condition, body, ..
        } => {
            each_name(condition, visit);
            each_name(body, visit);
        }
        Expr::RecordConstructor { arguments, .. }
        | Expr::ListLiteral {
            elements: arguments,
            ..
        }
        | Expr::SetLiteral {
            elements: arguments,
            ..
        } => {
            for argument in arguments {
                each_name(argument, visit);
            }
        }
        Expr::RecordLiteral { fields, .. } => {
            for (_, value) in fields {
                each_name(value, visit);
            }
        }
        Expr::MapLiteral { entries, .. } => {
            for (key, value) in entries {
                each_name(key, visit);
                each_name(value, visit);
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            each_name(condition, visit);
            each_name(then_branch, visit);
            if let Some(branch) = else_branch {
                each_name(branch, visit);
            }
        }
        Expr::Foreach { iterable, body, .. } => {
            each_name(iterable, visit);
            each_name(body, visit);
        }
    }
}
