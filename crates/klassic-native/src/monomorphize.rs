//! Specialize recursive generic functions per concrete use.
//!
//! The x86_64 backend compiles a generic (or partly unannotated) function by
//! expanding it at each call site, which a recursive function cannot allow.
//! When the type checker can tell the concrete types a recursive function is
//! called at, this pass gives each distinct use its own copy with those types
//! written in as annotations, so the backend compiles it once as an ordinary
//! monomorphic function. `def filter(xs: List<'a>, p: ('a) => Boolean)`
//! called on a `List<Int>` becomes a separate
//! `def filter__at_0(xs: List<Int>, p: (Int) => Boolean): List<Int>`, its
//! recursive calls renamed to match.
//!
//! The pass runs a few rounds, because a specialized body can itself call
//! another recursive generic function at concrete types only once it exists.
//! Anything it cannot make concrete is left alone, so the backend reports it
//! exactly as before.

use std::collections::{HashMap, HashSet};

use klassic_span::Span;
use klassic_syntax::{Expr, MatchArm, Pattern, StringPart, TypeAnnotation};
use klassic_types::{
    FunctionUse, typecheck_program_function_uses, typecheck_program_mutable_types,
};

/// Each round specializes one more level of a chain of generic functions; a
/// polymorphically recursive one would otherwise never settle.
const MAX_ROUNDS: usize = 8;

/// Specialize every recursive generic function in `expr` that is used at
/// concrete types. Returns `expr` unchanged when nothing applies, or when
/// the specialized program would not type-check (a polymorphically
/// recursive function, for example), so the original diagnostic stands.
pub(crate) fn specialize_recursive_functions(expr: Expr) -> Expr {
    let mut current = expr.clone();
    let mut next_id = 0usize;
    let mut changed = false;
    for _ in 0..MAX_ROUNDS {
        let Ok(uses) = typecheck_program_function_uses(&current) else {
            break;
        };
        let Some(specialized) = specialize_round(&current, &uses, &mut next_id) else {
            break;
        };
        current = specialized;
        changed = true;
    }
    if changed && typecheck_program_function_uses(&current).is_err() {
        return expr;
    }
    current
}

/// Write the element type of each `mutable` list the program declares
/// without one into the declaration. `mutable xs = []` does not say what the
/// list holds, and a loop can read it above the assignment that does.
pub(crate) fn annotate_mutable_lists(mut expr: Expr) -> Expr {
    let mut unannotated = false;
    walk(&mut expr, &HashSet::new(), &mut |site, _locals| {
        unannotated |= matches!(
            site,
            Site::Declaration {
                mutable: true,
                annotation: None,
                ..
            }
        );
    });
    if !unannotated {
        return expr;
    }
    let Ok(types) = typecheck_program_mutable_types(&expr) else {
        return expr;
    };
    // A declaration checked at several types has none to write down.
    let mut lists: HashMap<DeclarationSite, Option<String>> = HashMap::new();
    for declared in types {
        if !declared.annotation.starts_with("List<") {
            continue;
        }
        let site = (
            declared.enclosing_def,
            declared.name,
            (declared.span.start, declared.span.end),
        );
        lists
            .entry(site)
            .and_modify(|known| {
                if known.as_ref() != Some(&declared.annotation) {
                    *known = None;
                }
            })
            .or_insert(Some(declared.annotation));
    }
    let Expr::Block { expressions, .. } = &mut expr else {
        return expr;
    };
    for expression in expressions {
        let enclosing = match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            _ => None,
        };
        walk(expression, &HashSet::new(), &mut |site, _locals| {
            if let Site::Declaration {
                name,
                span,
                mutable: true,
                annotation: annotation @ None,
            } = site
                && let Some(Some(text)) =
                    lists.get(&(enclosing.clone(), name.to_string(), (span.start, span.end)))
            {
                *annotation = Some(TypeAnnotation {
                    text: text.clone(),
                    span,
                });
            }
        });
    }
    expr
}

/// One round: find the candidates, specialize their concrete uses, and
/// return the rewritten program, or `None` when no use changed.
fn specialize_round(expr: &Expr, uses: &[FunctionUse], next_id: &mut usize) -> Option<Expr> {
    let Expr::Block { expressions, span } = expr else {
        return None;
    };
    let mut candidates: HashMap<&str, &Expr> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, .. } if is_candidate(expression) => {
                Some((name.as_str(), expression))
            }
            _ => None,
        })
        .collect();
    if candidates.is_empty() {
        return None;
    }
    add_generic_callers(expressions, &mut candidates);

    // (enclosing def, span) -> specialized name. A use inside the
    // candidate's own body is its recursion and follows the copy instead.
    let mut renames: HashMap<(Option<String>, (usize, usize)), String> = HashMap::new();
    let mut conflicting: HashSet<(Option<String>, (usize, usize))> = HashSet::new();
    let mut specializations: HashMap<(String, Vec<String>, String), String> = HashMap::new();
    let mut new_defs: HashMap<String, Vec<Expr>> = HashMap::new();
    for usage in uses {
        let Some(original) = candidates.get(usage.name.as_str()) else {
            continue;
        };
        if usage.enclosing_def.as_deref() == Some(usage.name.as_str()) {
            continue;
        }
        if !use_needs_specialization(original, usage) {
            continue;
        }
        let key = (
            usage.name.clone(),
            usage.params.clone(),
            usage.result.clone(),
        );
        let specialized_name = match specializations.get(&key) {
            Some(existing) => existing.clone(),
            None => {
                let fresh = format!("{}__at_{}", usage.name, *next_id);
                *next_id += 1;
                let Some(copy) = specialize_def(original, &fresh, &usage.params, &usage.result)
                else {
                    continue;
                };
                new_defs.entry(usage.name.clone()).or_default().push(copy);
                specializations.insert(key, fresh.clone());
                fresh
            }
        };
        let site = (
            usage.enclosing_def.clone(),
            (usage.span.start, usage.span.end),
        );
        match renames.get(&site) {
            Some(existing) if *existing != specialized_name => {
                conflicting.insert(site);
            }
            Some(_) => {}
            None => {
                renames.insert(site, specialized_name);
            }
        }
    }
    for site in conflicting {
        renames.remove(&site);
    }
    if renames.is_empty() {
        return None;
    }

    let mut out = Vec::with_capacity(expressions.len() + new_defs.len());
    for expression in expressions {
        let enclosing = match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            _ => None,
        };
        let mut rewritten = expression.clone();
        rename_sites(&mut rewritten, &enclosing, &renames);
        out.push(rewritten);
        if let Some(name) = &enclosing
            && let Some(copies) = new_defs.remove(name)
        {
            for mut copy in copies {
                // A copy's own uses of other candidates are renamed in the
                // next round, once the checker has seen the copy.
                let copy_name = match &copy {
                    Expr::DefDecl { name, .. } => Some(name.clone()),
                    _ => None,
                };
                rename_sites(&mut copy, &copy_name, &renames);
                out.push(copy);
            }
        }
    }
    Some(Expr::Block {
        expressions: out,
        span: *span,
    })
}

/// Add the non-recursive generic functions that reach a candidate. Such a
/// function (`partition`, which calls the recursive `filter` twice) uses the
/// candidate at its own type variables, so the use only becomes concrete
/// once the caller itself has a copy per concrete type.
fn add_generic_callers<'a>(expressions: &'a [Expr], candidates: &mut HashMap<&'a str, &'a Expr>) {
    loop {
        let found: Vec<(&str, &Expr)> = expressions
            .iter()
            .filter_map(|expression| {
                let Expr::DefDecl {
                    name, params, body, ..
                } = expression
                else {
                    return None;
                };
                if candidates.contains_key(name.as_str()) || !is_specializable(expression) {
                    return None;
                }
                let locals: HashSet<String> = params.iter().cloned().collect();
                candidates
                    .keys()
                    .any(|candidate| refers_to(body, candidate, &locals))
                    .then_some((name.as_str(), expression))
            })
            .collect();
        if found.is_empty() {
            return;
        }
        candidates.extend(found);
    }
}

/// A top-level `def` worth specializing on its own account: it calls itself,
/// and it is generic or leaves a parameter or its result unannotated.
fn is_candidate(def: &Expr) -> bool {
    let Expr::DefDecl {
        name, params, body, ..
    } = def
    else {
        return false;
    };
    is_specializable(def) && refers_to(body, name, &params.iter().cloned().collect())
}

/// A `def` a copy with concrete annotations can be made of.
fn is_specializable(def: &Expr) -> bool {
    let Expr::DefDecl {
        name,
        type_params,
        param_annotations,
        return_annotation,
        body,
        ..
    } = def
    else {
        return false;
    };
    if name.contains("__at_") {
        return false;
    }
    let generic = !type_params.is_empty()
        || param_annotations
            .iter()
            .flatten()
            .any(|annotation| has_type_variable(&annotation.text, type_params))
        || return_annotation
            .as_ref()
            .is_some_and(|annotation| has_type_variable(&annotation.text, type_params));
    let unannotated = param_annotations.iter().any(Option::is_none) || return_annotation.is_none();
    // A body that can produce `null` joins it with the other branch's type;
    // the backends infer that nullable shape from the unannotated form, and a
    // concrete scalar result annotation would hide it.
    (generic || unannotated) && !contains_null(body)
}

fn contains_null(expr: &Expr) -> bool {
    match expr {
        Expr::Null { .. } => true,
        Expr::Block { expressions, .. } => expressions.iter().any(contains_null),
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            contains_null(condition)
                || contains_null(then_branch)
                || else_branch.as_deref().is_some_and(contains_null)
        }
        Expr::Match { arms, .. } => arms.iter().any(|arm| contains_null(&arm.body)),
        Expr::Cleanup { body, .. } => contains_null(body),
        _ => false,
    }
}

/// Whether a use at these concrete types is one the backend cannot already
/// compile: a generic slot, or an unannotated parameter that is not a plain
/// scalar or string (those default correctly without help).
fn use_needs_specialization(def: &Expr, usage: &FunctionUse) -> bool {
    let Expr::DefDecl {
        type_params,
        param_annotations,
        return_annotation,
        ..
    } = def
    else {
        return false;
    };
    if usage.params.len() != param_annotations.len() {
        return false;
    }
    let generic = !type_params.is_empty()
        || param_annotations
            .iter()
            .flatten()
            .any(|annotation| has_type_variable(&annotation.text, type_params))
        || return_annotation
            .as_ref()
            .is_some_and(|annotation| has_type_variable(&annotation.text, type_params));
    generic
        || return_annotation.is_none()
        || param_annotations
            .iter()
            .zip(&usage.params)
            .any(|(annotation, concrete)| {
                annotation.is_none() && !matches!(concrete.as_str(), "Int" | "Boolean" | "String")
            })
}

/// The `'a` form anywhere, or a bare declared type parameter name.
fn has_type_variable(text: &str, type_params: &[String]) -> bool {
    text.contains('\'')
        || text
            .split(|c: char| !(c.is_alphanumeric() || c == '_'))
            .any(|word| type_params.iter().any(|param| param == word))
}

/// `def` copied under `name`, with every parameter and the result annotated
/// at the concrete types, and its recursive calls renamed to the copy.
fn specialize_def(def: &Expr, name: &str, params: &[String], result: &str) -> Option<Expr> {
    let Expr::DefDecl {
        name: original,
        params: param_names,
        param_annotations,
        return_annotation,
        body,
        span,
        ..
    } = def
    else {
        return None;
    };
    let annotation = |text: &str, at: Option<&TypeAnnotation>| TypeAnnotation {
        text: text.to_string(),
        span: at.map_or(*span, |annotation| annotation.span),
    };
    let mut body = body.as_ref().clone();
    let locals: HashSet<String> = param_names.iter().cloned().collect();
    rename_free(&mut body, original, name, &locals);
    Some(Expr::DefDecl {
        deprecated: None,
        name: name.to_string(),
        type_params: Vec::new(),
        constraints: Vec::new(),
        params: param_names.clone(),
        param_annotations: params
            .iter()
            .zip(param_annotations)
            .map(|(text, at)| Some(annotation(text, at.as_ref())))
            .collect(),
        return_annotation: Some(annotation(result, return_annotation.as_ref())),
        body: Box::new(body),
        span: *span,
    })
}

fn rename_sites(
    expr: &mut Expr,
    enclosing: &Option<String>,
    renames: &HashMap<(Option<String>, (usize, usize)), String>,
) {
    walk(expr, &HashSet::new(), &mut |site, _locals| {
        if let Site::Reference { name, span } = site
            && let Some(new_name) = renames.get(&(enclosing.clone(), (span.start, span.end)))
            && strip_suffix(new_name) == strip_suffix(name)
        {
            *name = new_name.clone();
        }
    });
}

fn strip_suffix(name: &str) -> &str {
    name.rsplit_once("__at_").map_or(name, |(base, _)| base)
}

/// Rename free (not locally rebound) references to `from` as `to`.
fn rename_free(expr: &mut Expr, from: &str, to: &str, locals: &HashSet<String>) {
    walk(expr, locals, &mut |site, locals| {
        if let Site::Reference { name, .. } = site
            && name == from
            && !locals.contains(from)
        {
            *name = to.to_string();
        }
    });
}

fn refers_to(expr: &Expr, target: &str, locals: &HashSet<String>) -> bool {
    let mut copy = expr.clone();
    let mut found = false;
    walk(&mut copy, locals, &mut |site, locals| {
        if let Site::Reference { name, .. } = site
            && name == target
            && !locals.contains(target)
        {
            found = true;
        }
    });
    found
}

/// (enclosing top-level def, name, span) of a declaration.
type DeclarationSite = (Option<String>, String, (usize, usize));

/// What `walk` stops at.
enum Site<'a> {
    /// A name being read.
    Reference { name: &'a mut String, span: Span },
    /// A `val` or `mutable`.
    Declaration {
        name: &'a str,
        span: Span,
        mutable: bool,
        annotation: &'a mut Option<TypeAnnotation>,
    },
}

/// Visit every identifier reference and variable declaration in `expr` with
/// the names bound locally at that point.
fn walk(expr: &mut Expr, locals: &HashSet<String>, f: &mut dyn FnMut(Site<'_>, &HashSet<String>)) {
    match expr {
        Expr::Identifier { name, span } => f(Site::Reference { name, span: *span }, locals),
        Expr::Block { expressions, .. } => {
            let mut locals = locals.clone();
            for expression in expressions {
                walk(expression, &locals, f);
                match expression {
                    Expr::VarDecl { name, .. } | Expr::DefDecl { name, .. } => {
                        locals.insert(name.clone());
                    }
                    _ => {}
                }
            }
        }
        Expr::DefDecl { params, body, .. } | Expr::Lambda { params, body, .. } => {
            let mut inner = locals.clone();
            inner.extend(params.iter().cloned());
            walk(body, &inner, f);
        }
        Expr::TheoremDeclaration {
            params,
            proposition,
            body,
            ..
        } => {
            let mut inner = locals.clone();
            inner.extend(params.iter().cloned());
            walk(proposition, &inner, f);
            walk(body, &inner, f);
        }
        Expr::AxiomDeclaration {
            params,
            proposition,
            ..
        } => {
            let mut inner = locals.clone();
            inner.extend(params.iter().cloned());
            walk(proposition, &inner, f);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            walk(iterable, locals, f);
            let mut inner = locals.clone();
            inner.insert(binding.clone());
            walk(body, &inner, f);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            walk(scrutinee, locals, f);
            for MatchArm {
                pattern,
                guard,
                body,
                ..
            } in arms
            {
                let mut inner = locals.clone();
                pattern_bindings(pattern, &mut inner);
                if let Some(guard) = guard {
                    walk(guard, &inner, f);
                }
                walk(body, &inner, f);
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            walk(condition, locals, f);
            walk(then_branch, locals, f);
            if let Some(else_branch) = else_branch {
                walk(else_branch, locals, f);
            }
        }
        Expr::While {
            condition, body, ..
        } => {
            walk(condition, locals, f);
            walk(body, locals, f);
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            walk(callee, locals, f);
            for argument in arguments {
                walk(argument, locals, f);
            }
        }
        Expr::VarDecl {
            name,
            value,
            mutable,
            annotation,
            span,
        } => {
            f(
                Site::Declaration {
                    name,
                    span: *span,
                    mutable: *mutable,
                    annotation,
                },
                locals,
            );
            walk(value, locals, f);
        }
        Expr::Assign { value, .. } => walk(value, locals, f),
        Expr::Cleanup { body, cleanup, .. } => {
            walk(body, locals, f);
            walk(cleanup, locals, f);
        }
        Expr::Unary { expr, .. } => walk(expr, locals, f),
        Expr::Binary { lhs, rhs, .. } => {
            walk(lhs, locals, f);
            walk(rhs, locals, f);
        }
        Expr::FieldAccess { target, .. } => walk(target, locals, f),
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
            for element in elements {
                walk(element, locals, f);
            }
        }
        Expr::RecordConstructor { arguments, .. } => {
            for argument in arguments {
                walk(argument, locals, f);
            }
        }
        Expr::MapLiteral { entries, .. } => {
            for (key, value) in entries {
                walk(key, locals, f);
                walk(value, locals, f);
            }
        }
        Expr::RecordLiteral { fields, .. } => {
            for (_, value) in fields {
                walk(value, locals, f);
            }
        }
        Expr::StringInterpolation { parts, .. } => {
            for part in parts {
                if let StringPart::Interpolation(inner) = part {
                    walk(inner, locals, f);
                }
            }
        }
        Expr::ExtensionDeclaration {
            this_name, methods, ..
        } => {
            let mut inner = locals.clone();
            inner.insert(this_name.clone());
            for method in methods {
                walk(method, &inner, f);
            }
        }
        Expr::InstanceDeclaration { methods, .. } => {
            for method in methods {
                walk(method, locals, f);
            }
        }
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::PegRuleBlock { .. } => {}
    }
}

fn pattern_bindings(pattern: &Pattern, out: &mut HashSet<String>) {
    let mut set = HashSet::new();
    crate::collect_pattern_bindings(pattern, &mut set);
    out.extend(set);
}
