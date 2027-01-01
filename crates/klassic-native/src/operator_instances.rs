//! Lower an operator extension before writing a module interface. The generated
//! instance calls the original implementation with its original visibility.
//! Consumers see a normal instance, including its head and prerequisites.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, InstanceTarget, TypeAnnotation, written_name};

fn operation(name: &str, marked: bool) -> Option<(&'static str, &'static str)> {
    Some(match name {
        "plus" => ("Add", "add"),
        "minus" => ("Sub", "sub"),
        "times" => ("Mul", "mul"),
        "dividedBy" => ("Div", "div"),
        "remainder" => ("Rem", "rem"),
        "negate" => ("Neg", "neg"),
        "compare" => ("Compare", "compare"),
        _ if !marked => return None,
        "add" => ("Add", "add"),
        "sub" => ("Sub", "sub"),
        "mul" => ("Mul", "mul"),
        "div" => ("Div", "div"),
        "rem" => ("Rem", "rem"),
        "neg" => ("Neg", "neg"),
        "bitAnd" => ("BitAnd", "bitAnd"),
        "bitOr" => ("BitOr", "bitOr"),
        "bitXor" => ("BitXor", "bitXor"),
        "shiftLeft" => ("ShiftLeft", "shiftLeft"),
        "shiftRight" => ("ShiftRight", "shiftRight"),
        "get" => ("Index", "get"),
        "set" => ("IndexSet", "set"),
        "matMul" => ("MatMul", "matMul"),
        _ => return None,
    })
}

pub(crate) fn bind_infix(tree: &mut Expr) {
    if let Expr::Identifier { name, .. } = tree
        && name == "$matMul"
    {
        *name = "matMul".into();
    }
    tree.for_each_child_mut(&mut bind_infix);
}

pub(crate) fn derive(tree: &mut Expr) -> Result<(), Diagnostic> {
    let Expr::Block { expressions, .. } = tree else {
        return Ok(());
    };
    let origins: Vec<_> = expressions
        .iter()
        .filter_map(|item| match item {
            Expr::InstanceDeclaration {
                for_type_annotation,
                ..
            } => for_type_annotation.derived_at,
            _ => None,
        })
        .collect();
    let mut overloads = std::collections::BTreeMap::new();
    for item in expressions.iter() {
        if let Expr::ExtensionDeclaration {
            methods,
            receiver_type,
            ..
        } = item
        {
            for method in methods {
                if let Some((name, _)) = method.function_header() {
                    *overloads
                        .entry((receiver_type.text.clone(), name.clone()))
                        .or_insert(0usize) += 1;
                }
            }
        }
    }
    let mut generated = Vec::new();
    for (index, item) in expressions.iter_mut().enumerate() {
        let Expr::ExtensionDeclaration {
            private_to,
            type_params,
            this_name,
            receiver_type,
            methods,
            ..
        } = item
        else {
            continue;
        };
        for method in methods {
            let Expr::DefDecl {
                name,
                details,
                span: origin,
                ..
            } = method
            else {
                continue;
            };
            if origins.contains(origin) {
                continue;
            }
            let Some((class, member)) = operation(written_name(name), details.operator) else {
                if details.operator {
                    return Err(Diagnostic::compile(
                        *origin,
                        format!("unknown operator method {name}"),
                    ));
                }
                continue;
            };
            let arity = match class {
                "Index" => !details.params.is_empty(),
                "IndexSet" => details.params.len() >= 2,
                "Neg" => details.params.is_empty(),
                _ => details.params.len() == 1,
            };
            let Some(result) = details
                .return_annotation
                .clone()
                .filter(|_| arity && details.param_annotations.iter().all(Option::is_some))
            else {
                if details.operator {
                    return Err(Diagnostic::compile(
                        *origin,
                        format!("operator {name} needs its operand types and a result type"),
                    ));
                }
                continue;
            };
            let span = Span::new(origin.start + 1, origin.end);
            let mut signature = details.clone();
            let mut binders = type_params.to_vec();
            binders.append(&mut signature.type_params);
            let constraints = std::mem::take(&mut signature.constraints);
            let original = written_name(name).to_string();
            if details.operator
                || overloads
                    .get(&(receiver_type.text.clone(), name.clone()))
                    .copied()
                    .unwrap_or_default()
                    > 1
            {
                use std::fmt::Write;
                // Encode the ordered argument types, independently of declaration order.
                name.push_str("$operator");
                for ty in signature.param_annotations.iter().flatten() {
                    name.push('_');
                    for b in ty.text.bytes().filter(|c| !c.is_ascii_whitespace()) {
                        write!(name, "{b:02x}").unwrap();
                    }
                }
            }
            let operator = Some(klassic_syntax::OperatorOrigin {
                method: original,
                implementation: name.clone(),
            });
            let receiver = Expr::Identifier {
                name: this_name.to_string(),
                span,
            };
            let callee = Expr::FieldAccess {
                target: Box::new(receiver),
                field: name.clone(),
                span,
            };
            let mut args: Vec<_> = signature
                .params
                .iter()
                .map(|param| Expr::Identifier {
                    name: param.clone(),
                    span,
                })
                .collect();
            if matches!(class, "Index" | "IndexSet") {
                let n = args.len() - usize::from(class == "IndexSet");
                if n > 1 {
                    let key = "$key".to_string();
                    let components = signature
                        .param_annotations
                        .drain(..n)
                        .flatten()
                        .map(|a| a.text)
                        .collect();
                    let text = klassic_syntax::index_key(components, |parts| {
                        format!("__Tuple{}<{}>", parts.len(), parts.join(", "))
                    });
                    signature
                        .param_annotations
                        .insert(0, Some(TypeAnnotation { text, span }));
                    signature.params.splice(..n, [key.clone()]);
                    for (i, value) in args[..n].iter_mut().enumerate() {
                        *value = klassic_syntax::key_component(
                            Expr::Identifier {
                                name: key.clone(),
                                span,
                            },
                            i,
                            n,
                            span,
                        );
                    }
                }
            }
            let body = Expr::Call {
                callee: Box::new(callee),
                type_args: Default::default(),
                arguments: args,
                span,
            };
            signature.params.insert(0, this_name.to_string());
            signature
                .param_annotations
                .insert(0, Some(*receiver_type.clone()));
            let text = signature
                .param_annotations
                .iter()
                .flatten()
                .map(|ty| ty.text.as_str())
                .collect::<Vec<_>>()
                .join(", ");
            let associated_types = if matches!(class, "Compare" | "IndexSet") {
                vec![]
            } else {
                vec![("Output".to_string(), result)]
            };
            let target = InstanceTarget {
                primitive: false,
                operator,
                name: receiver_type
                    .text
                    .split('<')
                    .next()
                    .unwrap_or_default()
                    .trim()
                    .to_owned(),
                type_params: binders,
                associated_types,
                derived_at: Some(*origin),
                annotation: TypeAnnotation { text, span },
            };
            let implementation = Expr::DefDecl {
                name: member.into(),
                details: signature,
                body: Box::new(body),
                span,
            };
            generated.push((
                index + 1,
                Expr::InstanceDeclaration {
                    private_to: private_to.clone(),
                    class_name: Box::new(class.into()),
                    for_type_annotation: Box::new(target),
                    constraints: constraints.into(),
                    methods: vec![implementation].into(),
                    span,
                },
            ));
        }
    }
    for (at, item) in generated.into_iter().rev() {
        if let Expr::InstanceDeclaration {
            private_to: Some(_),
            span,
            ..
        } = &item
            && let Some(Expr::ModuleHeader { hidden, .. }) = expressions.first_mut()
        {
            hidden.push(*span);
        }
        expressions.insert(at, item);
    }
    Ok(())
}

/// Keep the view implementations out of programs that do not use ranges.
/// Check declarations in binary interfaces too, including imported results.
pub(crate) fn include_slices(
    tree: &mut Expr,
    view: &mut crate::source_view::UserSourceView,
    prelude: usize,
) -> Result<(), Diagnostic> {
    fn needs_views(e: &Expr) -> bool {
        if matches!(e,Expr::Identifier{name,..} if matches!(name.as_str(),"__makeRange"|"buffer")) {
            return true;
        }
        let mut found = false;
        e.for_each_annotation(&mut |a| {
            found |= a
                .text
                .split(|c: char| !c.is_alphanumeric() && c != '_')
                .any(|word| matches!(word, "Slice" | "MutableSlice" | "Range" | "Buffer"));
        });
        e.for_each_child(&mut |child| found = found || needs_views(child));
        found
    }
    let Expr::Block { expressions, .. } = tree else {
        return Ok(());
    };
    if prelude == 0
        || !expressions
            .iter()
            .any(|item| item.span().start >= prelude && needs_views(item))
    {
        return Ok(());
    }
    let source =
        klassic_span::SourceFile::new("<stdlib slices>", include_str!("../../../stdlib/slices.kl"));
    let offset = view.add_module(source.clone());
    let parsed = klassic_syntax::parse_source_at(&source, offset)?;
    if let Expr::Block {
        expressions: views, ..
    } = klassic_rewrite::rewrite_expression(parsed)
    {
        let at = expressions.partition_point(|e| e.span().start < prelude);
        expressions.splice(at..at, views);
    }
    Ok(())
}
