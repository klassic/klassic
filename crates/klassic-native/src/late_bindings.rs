//! Variables that a function reads and that are made after it is used.
//!
//! ```text
//! button(bar, "Clear", () => clear())
//! val list = listBox(win, [])
//! def clear() = setItems(list, [])
//! ```
//!
//! The function value takes along what `clear` reads, as a call would, and
//! `list` is not there yet. So such a variable is also put into an array that exists from the
//! start, and functions read it there. One that is read too early is a run-time
//! error.

use klassic_span::Span;
use klassic_span::collections::{HashMap, HashSet};
use klassic_syntax::{BinaryOp, Expr, IntLiteralKind, TypeAnnotation, written_name};

use crate::expr_walk::make_names_unique;
use crate::generator::GlobalUses;
use crate::{en_call, en_ident, en_if, en_vardecl};

fn shared_name(name: &str) -> String {
    format!("__late_{name}")
}

/// `program` with these variables shared, or `None` if it has none.
pub(crate) fn share_late(program: &Expr) -> Option<Expr> {
    let Expr::Block { expressions, span } = program else {
        return None;
    };
    let mut places: HashMap<&str, Option<usize>> = HashMap::default();
    for (at, expression) in expressions.iter().enumerate() {
        // What is a function has no value that could be missing.
        if let Expr::VarDecl { name, value, .. } = expression
            && !matches!(**value, Expr::Lambda { .. })
        {
            // One of two variables of a name cannot be told from the other.
            places
                .entry(name)
                .and_modify(|place| *place = None)
                .or_insert(Some(at));
        }
    }
    let uses = GlobalUses::of_program(program);
    let mut first = usize::MAX;
    let mut late: Vec<String> = Vec::new();
    for (at, expression) in expressions.iter().enumerate() {
        if matches!(
            expression,
            Expr::DefDecl { .. }
                | Expr::InstanceDeclaration { .. }
                | Expr::ExtensionDeclaration { .. }
        ) {
            continue;
        }
        for name in uses.reached_through_calls(&[], expression) {
            let made = places.get(name.as_str()).copied().flatten();
            if made.is_some_and(|made| made >= at) {
                first = first.min(at);
                late.push(name);
            }
        }
    }
    late.sort();
    late.dedup();
    if late.is_empty() {
        return None;
    }

    let mut shared = Vec::with_capacity(expressions.len() + 2 * late.len());
    // The names that everything, and that only functions read in the arrays.
    let mut everywhere: HashMap<String, String> = HashMap::default();
    let mut in_functions: HashMap<String, String> = HashMap::default();
    for (at, expression) in expressions.iter().enumerate() {
        if at == first {
            for name in &late {
                let declared = places[name.as_str()].expect("a late variable has a place");
                shared.push(declare_shared(name, &expressions[declared]));
            }
        }
        let mut expression = expression.clone();
        let scope = match expression {
            Expr::DefDecl { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::ExtensionDeclaration { .. } => &in_functions,
            _ => &everywhere,
        };
        if !scope.is_empty() {
            make_names_unique(&mut expression, scope, &mut HashSet::default());
            let arrays = scope.values().map(String::as_str).collect();
            use_shared(&mut expression, &arrays);
        }
        let Expr::VarDecl {
            name,
            mutable,
            span,
            ..
        } = &mut expression
        else {
            shared.push(expression);
            continue;
        };
        if late.binary_search(name).is_err() {
            shared.push(expression);
            continue;
        }
        let (name, span) = (name.clone(), *span);
        let array = shared_name(&name);
        if std::mem::replace(mutable, false) {
            everywhere.insert(name.clone(), array.clone());
        }
        in_functions.insert(name.clone(), array.clone());
        shared.push(expression);
        let arguments = vec![en_ident(&array, span), en_ident(&name, span)];
        shared.push(en_call("Array#push", arguments, span));
    }
    Some(Expr::Block {
        expressions: shared,
        span: *span,
    })
}

fn declare_shared(name: &str, declaration: &Expr) -> Expr {
    let span = declaration.span();
    let empty = en_call("Array#empty", Vec::new(), span);
    let mut declared = en_vardecl(&shared_name(name), empty, span);
    if let Expr::VarDecl {
        annotation: Some(of),
        ..
    } = declaration
        && let Expr::VarDecl { annotation, .. } = &mut declared
    {
        *annotation = Some(
            TypeAnnotation {
                text: format!("Array<{}>", of.text),
                span: of.span,
            }
            .into(),
        );
    }
    declared
}

/// Read and assign the variables named in `arrays` as elements.
fn use_shared(expr: &mut Expr, arrays: &HashSet<&str>) {
    expr.for_each_child_mut(&mut |child| use_shared(child, arrays));
    let zero = |span: Span| Expr::Int {
        value: 0,
        kind: IntLiteralKind::Int,
        span,
    };
    match expr {
        Expr::Identifier { name, span } if arrays.contains(name.as_str()) => {
            let span = *span;
            let written = name.strip_prefix("__late_").unwrap_or(name);
            let early = Expr::String {
                value: format!("`{}` is used before it is made", written_name(written)),
                span,
            };
            let size = en_call("Array#size", vec![en_ident(name, span)], span);
            *expr = en_if(
                Expr::Binary {
                    lhs: Box::new(size),
                    op: BinaryOp::Equal,
                    rhs: Box::new(zero(span)),
                    span,
                },
                en_call("__fail", vec![early], span),
                en_call("Array#get", vec![en_ident(name, span), zero(span)], span),
                span,
            );
        }
        Expr::Assign { name, value, span } if arrays.contains(name.as_str()) => {
            let span = *span;
            let unit = Expr::Unit { span };
            let value = std::mem::replace(&mut **value, unit);
            let arguments = vec![en_ident(name, span), zero(span), value];
            *expr = en_call("Array#set", arguments, span);
        }
        _ => {}
    }
}
