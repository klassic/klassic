//! Two declarations of one name side by side.
//!
//! The later one would silently replace the earlier one. That is what a `val`
//! that shadows another is for, but two functions, records or enums of one
//! name are a mistake.

use klassic_span::collections::HashMap;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, is_default_name};

/// The declarations from `first` on that repeat a name of the same block.
pub(crate) fn reject_duplicates(expr: &Expr, first: usize) -> Result<(), Diagnostic> {
    fn declared(expr: &Expr) -> Option<(&'static str, &str, Span)> {
        match expr {
            Expr::DefDecl { name, span, .. } if !is_default_name(name) => {
                Some(("function", name, *span))
            }
            Expr::RecordDeclaration { name, span, .. } | Expr::TypeAlias { name, span, .. } => {
                Some(("type", name, *span))
            }
            Expr::EnumDeclaration { name, span, .. } => Some(("type", name, *span)),
            _ => None,
        }
    }
    fn visit(expr: &mut Expr, first: usize, errors: &mut Vec<Diagnostic>) {
        if let Expr::Block { expressions, .. } = &*expr {
            let mut seen = HashMap::default();
            for (kind, name, span) in expressions.iter().filter_map(declared) {
                if span.start >= first && seen.insert((kind, name), span).is_some() {
                    errors.push(Diagnostic::compile(
                        span,
                        format!("{kind} `{name}` is declared twice"),
                    ));
                }
            }
        }
        expr.for_each_child_mut(&mut |child| visit(child, first, errors));
    }
    let mut errors = Vec::new();
    visit(&mut expr.clone(), first, &mut errors);
    errors.sort_by_key(|error| error.span.map(|span| span.start));
    let mut errors = errors.into_iter();
    match errors.next() {
        Some(mut error) => {
            error.further = errors.collect();
            Err(error)
        }
        None => Ok(()),
    }
}
