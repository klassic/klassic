//! Extension methods that something else would silently take the place of.
//!
//! A method belongs to its type everywhere in a program, so two of one name
//! would change what the calls in other modules mean. Those of a program and
//! its modules must therefore differ, from each other and from the methods
//! that a type has anyway.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, is_default_name, written_name};
use klassic_types::{has_builtin_method, is_basic_type, receiver_type_name};

use crate::source_view::UserSourceView;

struct Method<'a> {
    receiver: String,
    /// The receiver as written, without spaces.
    whole: String,
    general: bool,
    name: &'a str,
    parameters: usize,
    span: Span,
}

pub(crate) fn reject_clashes(expr: &Expr, view: &UserSourceView) -> Result<(), Diagnostic> {
    let mut methods = Vec::new();
    collect(expr, &mut methods);
    let file = |span: Span| view.origin(span.start).map(|(source, _)| source.name());
    let is_library = |span: Span| file(span).is_none_or(|name| name.starts_with("<stdlib"));
    // What the program declares comes last, to be the one that is wrong.
    methods.sort_by_key(|method| {
        let own = file(method.span) == Some(view.source.name());
        (!is_library(method.span), own, method.span.start)
    });
    let mut errors = Vec::new();
    for (index, method) in methods.iter().enumerate() {
        let shown = written_name(&method.receiver);
        if method.name == "toString" && !is_basic_type(&method.receiver) {
            if method.whole.contains('<') {
                errors.push(Diagnostic::compile(
                    method.span,
                    "a type with type parameters cannot have a `toString` of its own yet",
                ));
                continue;
            }
            if method.parameters > 0 {
                errors.push(Diagnostic::compile(
                    method.span,
                    "`toString` is how values are shown, and takes no parameters",
                ));
                continue;
            }
        } else if !is_library(method.span) && has_builtin_method(&method.receiver, method.name) {
            errors.push(Diagnostic::compile(
                method.span,
                format!("`{shown}` has a method `{}` already", method.name),
            ));
            continue;
        }
        let same = methods[..index].iter().find(|other| {
            other.name == method.name
                && other.receiver == method.receiver
                && (other.whole == method.whole
                    || file(other.span) != file(method.span) && (other.general || method.general))
        });
        if let Some(same) = same {
            let place = match file(same.span) {
                None => String::new(),
                Some(name) if Some(name) == file(method.span) => String::new(),
                Some(name) => {
                    let module = name
                        .strip_prefix("<stdlib ")
                        .map_or(name, |name| name.trim_end_matches('>'));
                    format!(", from the module `{module}`")
                }
            };
            errors.push(Diagnostic::compile(
                method.span,
                format!("`{shown}` has a method `{}` already{place}", method.name),
            ));
        }
    }
    let mut errors = errors.into_iter();
    match errors.next() {
        Some(mut error) => {
            error.further = errors.collect();
            Err(error)
        }
        None => Ok(()),
    }
}

/// Whether a receiver stands for a type with any arguments, like `List<a>`.
fn is_general(receiver: &str, params: &[String]) -> bool {
    match receiver.split_once('<') {
        None => true,
        Some((_, arguments)) => arguments.trim_end_matches('>').split(',').all(|argument| {
            params.iter().any(|p| p == argument)
                || argument.starts_with(|c: char| c == '\'' || c.is_ascii_lowercase())
        }),
    }
}

fn collect<'a>(expr: &'a Expr, methods: &mut Vec<Method<'a>>) {
    match expr {
        Expr::ExtensionDeclaration {
            receiver_type,
            type_params,
            methods: declared,
            ..
        } => {
            let whole = receiver_type.text.replace([' ', '#'], "");
            for method in declared {
                if let Some((name, details)) = method.function_header()
                    && let params = &details.params
                    && !is_default_name(name)
                {
                    methods.push(Method {
                        receiver: receiver_type_name(receiver_type),
                        whole: whole.clone(),
                        general: is_general(&whole, type_params),
                        name,
                        parameters: params.len(),
                        span: method.span(),
                    });
                }
            }
        }
        Expr::Block { expressions, .. } => {
            expressions.iter().for_each(|item| collect(item, methods));
        }
        _ => {}
    }
}
