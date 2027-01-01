//! For a call with too few or too many arguments: what the function, method,
//! constructor or record is declared with. A type alone does not say which
//! argument is missing.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{DefDetails, Expr, TypeAnnotation, with_written_names};

use crate::builtin_docs::{builtin_doc, builtin_method_doc, without_first};
use crate::has_builtin_method;

/// More declarations than this say nothing about the one that was meant.
const MOST_SHOWN: usize = 2;

/// What a message about a function or method ends with, before its type.
pub(super) const TYPE_OF_CALLED: &str = " -- it is a ";

/// Append the declaration to a message about the number of arguments, and to
/// those that were found with it.
pub(super) fn explain_counts(program: &Expr, error: &mut Diagnostic) {
    explain(program, error);
    for error in &mut error.further {
        explain(program, error);
    }
}

fn explain(program: &Expr, error: &mut Diagnostic) {
    let Some(((count, given), span)) = expected_count(&error.message).zip(error.span) else {
        return;
    };
    let Some(called) = called_at(program, span) else {
        return;
    };
    // A generic sibling can be absent from the environment until its
    // declaration is checked. Its written parameter count is already known.
    if let Called::Function(name) = &called
        && let Expr::Block {expressions,..} = program
        && let by = format!("{name}By")
        && expressions.iter().any(|expr|matches!(expr,Expr::DefDecl{name,details,..} if *name==by && details.params.len()==given))
    {
        error.message += &format!("; `{by}` takes {given}");
        return;
    }
    let mut known = Vec::new();
    declarations(program, &called, count, &mut known);
    if known.is_empty() {
        known.extend(builtin(&called, count));
    }
    if !known.is_empty() && known.len() <= MOST_SHOWN {
        let known = known.join("` or `");
        error.message = match error.message.split_once(TYPE_OF_CALLED) {
            Some((message, ty)) => format!("{message} -- it is `{known}`, a {ty}"),
            None => format!("{}; it is `{known}`", error.message),
        };
    }
}

/// The 2 of "function expects 2 arguments but got 1".
fn expected_count(message: &str) -> Option<(usize, usize)> {
    let (_, rest) = message.split_once(" expects ")?;
    let (count, rest) = rest.split_once(' ')?;
    let (noun, given) = rest.split_once(" but got ")?;
    // Something else may be said about it already.
    let given = given.split(TYPE_OF_CALLED).next()?;
    let given = given.parse::<usize>().ok()?;
    if !matches!(noun, "argument" | "arguments" | "field" | "fields") {
        return None;
    }
    Some((count.parse().ok()?, given))
}

enum Called {
    Function(String),
    Method(String),
    Record(String),
}

/// What is called by the expression at `span`.
fn called_at(expr: &Expr, span: Span) -> Option<Called> {
    match expr {
        Expr::Call {
            callee, span: here, ..
        } if *here == span => match callee.as_ref() {
            Expr::Identifier { name, .. } => return Some(Called::Function(name.clone())),
            Expr::FieldAccess { field, .. } => return Some(Called::Method(field.clone())),
            _ => {}
        },
        Expr::RecordConstructor {
            name, span: here, ..
        } if *here == span => return Some(Called::Record((**name).clone())),
        _ => {}
    }
    let mut found = None;
    expr.for_each_child(&mut |child| {
        if found.is_none() {
            found = called_at(child, span);
        }
    });
    found
}

/// The declarations below `expr` that `called` can mean and that take `count`
/// arguments, each once.
fn declarations(expr: &Expr, called: &Called, count: usize, known: &mut Vec<String>) {
    let mut add = |shown: String| {
        if !known.contains(&shown) {
            known.push(shown);
        }
    };
    match (expr, called) {
        (Expr::DefDecl { name, .. }, Called::Function(wanted)) if name == wanted => {
            function(expr, count).into_iter().for_each(add);
        }
        (Expr::ExtensionDeclaration { methods, .. }, Called::Method(wanted)) => {
            for method in methods {
                if matches!(method, Expr::DefDecl { name, .. } if name == wanted) {
                    function(method, count).into_iter().for_each(&mut add);
                }
            }
        }
        (Expr::EnumDeclaration { variants, .. }, Called::Function(wanted)) => {
            for variant in variants {
                if variant.name == *wanted && variant.params.len() == count {
                    let params = variant.params.iter();
                    let params = params.map(|(name, ty)| (name.as_str(), Some(ty)));
                    add(format!(
                        "{}({})",
                        with_written_names(wanted),
                        listed(params, ", ")
                    ));
                }
            }
        }
        (Expr::RecordDeclaration { name, fields, .. }, Called::Record(wanted))
            if name == wanted && fields.len() == count =>
        {
            let fields = fields
                .iter()
                .map(|field| (field.name.as_str(), field.annotation.as_ref()));
            add(format!(
                "{} {{ {} }}",
                with_written_names(wanted),
                listed(fields, "; ")
            ));
        }
        _ => {}
    }
    expr.for_each_child(&mut |child| declarations(child, called, count, known));
}

fn function(declared: &Expr, count: usize) -> Option<String> {
    let Expr::DefDecl { name, details, .. } = declared else {
        return None;
    };
    let DefDetails {
        params,
        param_annotations,
        ..
    } = &**details;
    let annotated = params
        .iter()
        .zip(param_annotations)
        .map(|(name, ty)| (name.as_str(), ty.as_ref()))
        .filter(|(name, _)| *name != "this");
    (annotated.clone().count() == count)
        .then(|| format!("{}({})", with_written_names(name), listed(annotated, ", ")))
}

fn listed<'a>(
    params: impl Iterator<Item = (&'a str, Option<&'a TypeAnnotation>)>,
    between: &str,
) -> String {
    let params: Vec<String> = params
        .map(|(name, ty)| match ty {
            Some(ty) => format!("{name}: {}", with_written_names(ty.text.trim())),
            None => name.to_owned(),
        })
        .collect();
    params.join(between)
}

fn builtin(called: &Called, count: usize) -> Vec<String> {
    let mut known = Vec::new();
    let mut add = |name: &str, params: &str| {
        let shown = format!("{name}{params}");
        let first = params[1..].split(')').next().unwrap_or_default();
        let has = first.split(", ").filter(|param| !param.is_empty()).count();
        if has == count && !known.contains(&shown) {
            known.push(shown);
        }
    };
    match called {
        // A function with the name of a builtin has an ending behind `$`.
        Called::Function(name) => {
            let name = name.split('$').next().unwrap_or(name);
            if let Some(doc) = builtin_doc(name) {
                add(name, &doc.params);
            }
        }
        Called::Method(name) => {
            for receiver in ["String", "List", "Map", "Set"] {
                if has_builtin_method(receiver, name)
                    && let Some(doc) = builtin_method_doc(receiver, name)
                {
                    add(name, &doc.params);
                }
            }
            if let Some(doc) = builtin_doc(&format!("Array#{name}")) {
                add(name, &without_first(&doc.params));
            }
        }
        Called::Record(_) => {}
    }
    known
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn counts_are_read_from_messages() {
        let count = |message| expected_count(message);
        assert_eq!(
            count("function expects 2 arguments but got 1"),
            Some((2, 1))
        );
        assert_eq!(count("record `P` expects 1 field but got 3"), Some((1, 3)));
        assert_eq!(
            count("function expects 2 arguments but got 1; `f(a, b)`"),
            None
        );
        assert_eq!(count("typeclass `C` expects 1 type but got 2"), None);
    }
}
