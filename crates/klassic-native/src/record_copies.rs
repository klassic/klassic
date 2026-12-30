//! `p.copy(y = 3)`: a record like `p` with other values in some fields.
//!
//! A program that says so gets an extension method `copy` for its records,
//! with the fields as parameters and those of the receiver as their defaults.

use klassic_span::collections::HashSet;

use klassic_span::SourceFile;
use klassic_syntax::{Expr, RecordField, parse_source};

/// Declare `copy` behind the records that a `copy` with named arguments can
/// be meant for. `offset` is `UserSourceView::end`, so that the positions in
/// what is declared here are its own.
pub(crate) fn declare_copies(mut expr: Expr, offset: usize) -> Expr {
    let mut named = HashSet::default();
    let mut own = HashSet::default();
    collect(&mut expr, &mut named, &mut own);
    if named.is_empty() {
        return expr;
    }
    let mut text = " ".repeat(offset);
    let mut declared = Vec::new();
    let Expr::Block { expressions, .. } = &expr else {
        return expr;
    };
    for expression in expressions {
        if let Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            ..
        } = expression
            && !own.contains(name)
            && !fields.iter().any(|field| field.name == "copy")
            && (!name.starts_with("__mod_") || fields.iter().any(|f| named.contains(&f.name)))
        {
            text.push_str(&copy_method(name, type_params, fields));
            declared.push(name.clone());
        }
    }
    let source = SourceFile::new("<record copies>", text);
    let Ok(Expr::Block {
        expressions: methods,
        ..
    }) = parse_source(&source)
    else {
        return expr;
    };
    let mut methods = methods
        .into_iter()
        .filter(|method| matches!(method, Expr::ExtensionDeclaration { .. }));
    let Expr::Block { expressions, span } = expr else {
        return expr;
    };
    let mut all = Vec::with_capacity(expressions.len() + declared.len());
    for expression in expressions {
        let copied = matches!(&expression, Expr::RecordDeclaration { name, .. }
            if declared.contains(name));
        all.push(expression);
        if copied {
            all.extend(methods.next());
        }
    }
    Expr::Block {
        expressions: all,
        span,
    }
}

/// The field names that calls of a `copy` give, and the types that have a
/// `copy` of their own.
fn collect(expr: &mut Expr, named: &mut HashSet<String>, own: &mut HashSet<String>) {
    match expr {
        Expr::CompiledBinding { header, .. } => {
            if let Some(fields) = header.inputs.named_fields.get("copy") {
                named.extend(fields.iter().cloned());
            }
        }
        Expr::Call {
            callee, arguments, ..
        } if matches!(callee.as_ref(), Expr::FieldAccess { field, .. } if field == "copy") => {
            named.extend(arguments.iter().filter_map(|argument| match argument {
                Expr::NamedArgument { name, .. } => Some(name.clone()),
                _ => None,
            }));
        }
        Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            ..
        } if methods.iter().any(|method| {
            method
                .function_header()
                .is_some_and(|(name, _)| name == "copy")
        }) =>
        {
            let receiver = receiver_type.text.trim().trim_start_matches('#');
            let name = receiver.split('<').next().unwrap_or(receiver);
            own.insert(name.trim().to_string());
        }
        _ => {}
    }
    expr.for_each_child_mut(&mut |child| collect(child, named, own));
}

fn copy_method(name: &str, type_params: &[String], fields: &[RecordField]) -> String {
    let list = match type_params {
        [] => String::new(),
        params => format!("<{}>", params.join(", ")),
    };
    let params: Vec<String> = fields
        .iter()
        .map(|field| match &field.annotation {
            Some(annotation) if !annotation.text.contains('*') => {
                format!("{0}: {1} = this.{0}", field.name, annotation.text)
            }
            _ => format!("{0} = this.{0}", field.name),
        })
        .collect();
    let names: Vec<&str> = fields.iter().map(|field| field.name.as_str()).collect();
    // The record is declared again for the parser to know its constructor.
    format!(
        "record {name} {{ }}\nextension {list}(this: {name}{list}) {{\n  def copy({}) = #{name}({})\n}}\n",
        params.join(", "),
        names.join(", "),
    )
}
