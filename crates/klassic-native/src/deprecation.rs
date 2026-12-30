//! Warnings for the old byte suffix and uses of `@deprecated` definitions.
//!
//! A `def` (top level or inside an `extension`) may carry
//! `@deprecated("message")`. Every use of it in the user's own program is
//! reported as a warning; the build still succeeds. Uses inside the prelude,
//! the stdlib, or the body of another deprecated def are not reported, so a
//! deprecated wrapper may keep calling the old name.
//!
//! The scan runs on the parsed program before modules are spliced in, so
//! every span in the user's region still points into the user's file.
//! Imported modules are parsed here only to learn which of their exports
//! are deprecated, honoring the same bulk / selective / aliased forms as
//! `import` itself. Resolution is by name: a local binding with the same
//! name anywhere in the user's code suppresses the warning for that name.

use std::borrow::Cow;

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Severity, SourceFile, Span};
use klassic_syntax::{DefDetails, Expr, StringPart, deprecated_byte_suffixes, parse_source};

use crate::{ParsedModule, UserSourceView, stdlib_module_source};

#[derive(Default)]
struct Deprecations {
    /// Bare names usable without a qualifier.
    free: HashMap<String, String>,
    /// `alias.name` for `import m as alias`.
    qualified: HashMap<(String, String), String>,
    /// Extension method names (called as `receiver.name(...)`).
    methods: HashMap<String, String>,
}

/// Deprecated free defs and extension methods declared at the top of `expr`.
fn declared(expr: &Expr, imported: bool) -> (HashMap<String, String>, HashMap<String, String>) {
    let mut free = HashMap::default();
    let mut methods = HashMap::default();
    for item in declarations(expr, imported) {
        match item {
            // `klassic test` calls the tests, and nobody can change that call.
            Expr::CompiledBinding { name, header, .. } => {
                if let klassic_syntax::BindingShape::Function(details, _) = &header.shape
                    && let Some(message) = &details.deprecated
                    && !details.test
                {
                    free.insert(name.clone(), message.clone());
                }
            }
            Expr::DefDecl { name, details, .. } => {
                if let Some(message) = &details.deprecated
                    && !details.test
                {
                    free.insert(name.clone(), message.clone());
                }
            }
            Expr::ExtensionDeclaration {
                methods: declared, ..
            } => {
                for method in declared {
                    if let Expr::DefDecl { name, details, .. } = method
                        && let Some(message) = &details.deprecated
                    {
                        methods.insert(name.clone(), message.clone());
                    }
                }
            }
            _ => {}
        }
    }
    (free, methods)
}

pub(crate) fn top_level(expr: &Expr) -> &[Expr] {
    match expr {
        Expr::Block { expressions, .. } => expressions,
        other => std::slice::from_ref(other),
    }
}

pub(crate) fn declarations(expr: &Expr, imported: bool) -> impl Iterator<Item = &Expr> {
    let hidden: HashSet<Span> = match top_level(expr).first() {
        Some(Expr::ModuleHeader { hidden, .. }) if imported => hidden.iter().copied().collect(),
        _ => HashSet::default(),
    };
    top_level(expr)
        .iter()
        .filter(move |item| !hidden.contains(&item.span()))
}

/// The module `path` as it was parsed, if there is one and it has no syntax
/// errors.
pub(crate) fn parsed_module<'a>(path: &str, modules: &'a [ParsedModule]) -> Option<Cow<'a, Expr>> {
    if let Some(module) = modules.iter().find(|module| module.path == path) {
        return module.parsed.as_ref().ok().map(Cow::Borrowed);
    }
    let source = stdlib_module_source(path)?;
    let parsed = parse_source(&SourceFile::new(path.to_owned(), source.to_owned()));
    parsed.ok().map(Cow::Owned)
}

/// Warnings about deprecations in the user's region of `expr`.
pub(crate) fn deprecation_warnings(
    expr: &Expr,
    view: &UserSourceView,
    modules: &[ParsedModule],
) -> Vec<Diagnostic> {
    let prelude_offset = view.prelude_byte_offset;
    let mut warnings: Vec<_> = deprecated_byte_suffixes(&view.source)
        .into_iter()
        .map(|suffix| {
            let span = Span::new(prelude_offset + suffix.start, prelude_offset + suffix.end);
            warning(span, "BY", "use `B` for a `UInt8` literal")
        })
        .collect();
    let mut table = Deprecations::default();
    let (free, methods) = declared(expr, false);
    table.free.extend(free);
    table.methods.extend(methods);

    let user_items: Vec<&Expr> = top_level(expr)
        .iter()
        .filter(|item| item.span().start >= prelude_offset)
        .collect();

    for item in &user_items {
        let Expr::Import {
            path,
            alias,
            members,
            excludes,
            ..
        } = item
        else {
            continue;
        };
        let Some(parsed) = parsed_module(path, modules) else {
            continue;
        };
        let (free, methods) = declared(&parsed, true);
        table.methods.extend(methods);
        for (name, message) in free {
            if let Some(alias) = alias {
                table.qualified.insert(((**alias).clone(), name), message);
            } else if let Some(members) = members {
                if members.contains(&name) {
                    table.free.insert(name, message);
                }
            } else if !excludes.contains(&name) {
                table.free.insert(name, message);
            }
        }
    }

    if table.free.is_empty() && table.qualified.is_empty() && table.methods.is_empty() {
        return warnings;
    }

    // A user binding with the same name shadows a deprecated free def.
    let mut bound = HashSet::default();
    for item in &user_items {
        collect_bindings(item, &mut bound);
    }
    table.free.retain(|name, _| !bound.contains(name));
    let aliases: HashSet<String> = table
        .qualified
        .keys()
        .map(|(alias, _)| alias.clone())
        .collect();

    for item in user_items {
        scan(item, &table, &aliases, &mut warnings);
    }
    warnings
}

fn collect_bindings(expr: &Expr, bound: &mut HashSet<String>) {
    match expr {
        Expr::VarDecl { name, .. } => {
            bound.insert(name.clone());
        }
        Expr::DefDecl { name, details, .. } => {
            let DefDetails {
                params, deprecated, ..
            } = &**details;
            if deprecated.is_none() {
                bound.insert(name.clone());
            }
            bound.extend(params.iter().cloned());
        }
        Expr::Lambda { params, .. } => bound.extend(params.iter().cloned()),
        Expr::Foreach { binding, .. } => {
            bound.insert(binding.clone());
        }
        _ => {}
    }
    for child in children(expr) {
        collect_bindings(child, bound);
    }
}

fn warning(span: Span, name: &str, message: &str) -> Diagnostic {
    let text = if message.is_empty() {
        format!("`{name}` is deprecated")
    } else {
        format!("`{name}` is deprecated: {message}")
    };
    let mut diagnostic = Diagnostic::compile(span, text);
    diagnostic.severity = Severity::Warning;
    diagnostic
}

fn scan(expr: &Expr, table: &Deprecations, aliases: &HashSet<String>, out: &mut Vec<Diagnostic>) {
    match expr {
        Expr::DefDecl { details, .. } if details.deprecated.is_some() => return,
        Expr::Identifier { name, span } => {
            if let Some(message) = table.free.get(name) {
                out.push(warning(*span, name, message));
            }
            return;
        }
        Expr::FieldAccess {
            target,
            field,
            span,
        } => {
            if let Expr::Identifier { name: alias, .. } = target.as_ref()
                && aliases.contains(alias)
            {
                if let Some(message) = table.qualified.get(&(alias.clone(), field.clone())) {
                    out.push(warning(*span, &format!("{alias}.{field}"), message));
                }
                return;
            }
            if let Some(message) = table.methods.get(field) {
                out.push(warning(*span, field, message));
            }
        }
        _ => {}
    }
    for child in children(expr) {
        scan(child, table, aliases, out);
    }
}

fn children(expr: &Expr) -> Vec<&Expr> {
    match expr {
        Expr::StringInterpolation { parts, .. } => parts
            .iter()
            .filter_map(|part| match part {
                StringPart::Interpolation(expr) => Some(expr.as_ref()),
                StringPart::Literal(_) => None,
            })
            .collect(),
        Expr::RecordLiteral { fields, .. } => fields.iter().map(|(_, value)| value).collect(),
        Expr::InstanceDeclaration { methods, .. } | Expr::ExtensionDeclaration { methods, .. } => {
            methods.iter().collect()
        }
        Expr::TheoremDeclaration {
            proposition, body, ..
        } => vec![proposition, body],
        Expr::AxiomDeclaration { proposition, .. } => vec![proposition],
        Expr::Match {
            scrutinee, arms, ..
        } => {
            let mut out: Vec<&Expr> = vec![scrutinee];
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    out.push(guard);
                }
                out.push(&arm.body);
            }
            out
        }
        Expr::VarDecl { value, .. }
        | Expr::Assign { value, .. }
        | Expr::NamedArgument { value, .. } => vec![value],
        Expr::DefDecl { body, .. }
        | Expr::Lambda { body, .. }
        | Expr::ExitTarget { body, .. }
        | Expr::Exit { value: body, .. } => vec![body],
        Expr::Unary { expr, .. } => vec![expr],
        Expr::Binary { lhs, rhs, .. } => vec![lhs, rhs],
        Expr::Call {
            callee, arguments, ..
        } => {
            let mut out: Vec<&Expr> = vec![callee];
            out.extend(arguments);
            out
        }
        Expr::FieldAccess { target, .. } => vec![target],
        Expr::Cleanup { body, cleanup, .. } => vec![body, cleanup],
        Expr::RecordConstructor { arguments, .. } => arguments.iter().collect(),
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
            elements.iter().collect()
        }
        Expr::MapLiteral { entries, .. } => entries.iter().flat_map(|(k, v)| [k, v]).collect(),
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            let mut out: Vec<&Expr> = vec![condition, then_branch];
            if let Some(else_branch) = else_branch {
                out.push(else_branch);
            }
            out
        }
        Expr::While {
            condition, body, ..
        } => vec![condition, body],
        Expr::Foreach { iterable, body, .. } => vec![iterable, body],
        Expr::Block { expressions, .. } => expressions.iter().collect(),
        _ => Vec::new(),
    }
}
