//! Placeholders: `_ + 1` stands for `(x) => x + 1`.
//!
//! The function is the whole expression around `_`: an argument, an element of
//! a literal, what a variable gets. What operators and method calls work on is
//! only a part of an expression, so `_ * 2 + 1` and `_.trim().length()` are one
//! function each, and `f(_)`, an argument that is nothing but a placeholder,
//! belongs to the call. Each `_` is a parameter of its own.

use klassic_syntax::{BinaryOp, Expr, MatchArm, present_name};

/// The call that `x[i]` is.
const INDEX: &str = "Array#get";

pub fn rewrite_expression(mut expr: Expr) -> Expr {
    // Most code has no placeholder, and then nothing changes.
    if has_placeholder(&expr) {
        close(&mut expr);
    }
    if let Expr::Block { expressions, .. } = &mut expr {
        for item in expressions {
            let base = item.span().start;
            write_out_null_tests(item, base);
        }
    } else {
        let base = expr.span().start;
        write_out_null_tests(&mut expr, base);
    }
    keep_tests_in_traces(&mut expr);
    expr
}

/// A test often is a single call, as in `@test def adds() = assertEquals(1 + 1, 2)`.
/// As a tail call it would leave no trace of the test, which is where one looks
/// for what failed.
fn keep_tests_in_traces(expr: &mut Expr) {
    match expr {
        Expr::Block { expressions, .. } => expressions.iter_mut().for_each(keep_tests_in_traces),
        Expr::DefDecl { details, body, .. } if details.test => {
            let span = body.span();
            let value = std::mem::replace(&mut **body, Expr::Unit { span });
            let name = "__outcome".to_owned();
            let expressions = vec![
                Expr::VarDecl {
                    mutable: false,
                    name: name.clone(),
                    annotation: None,
                    value: Box::new(value),
                    span,
                },
                Expr::Identifier { name, span },
            ];
            **body = Expr::Block { expressions, span };
        }
        _ => {}
    }
}

/// `a ?? b` becomes `{ val v = a; if(v != null) v else b }`, and `a?.f`
/// becomes `{ val v = a; if(v != null) v.f else null }`.
fn write_out_null_tests(expr: &mut Expr, base: usize) {
    // The parser records a placeholder for the left operand of each
    // safe access. Move its name and the binding together, including
    // when the loader has already relocated the operand's source span.
    let temporary = |place: klassic_span::Span| {
        present_name(klassic_span::Span::new(
            place.start.saturating_sub(base),
            place.end.saturating_sub(base),
        ))
    };
    if let Expr::Identifier { name, span } = expr
        && name.starts_with(klassic_syntax::PRESENT)
    {
        *name = temporary(*span);
        return;
    }
    if let Expr::Binary {
        lhs,
        op: op @ (BinaryOp::OrElse | BinaryOp::IfPresent),
        rhs,
        span,
    } = expr
    {
        let span = *span;
        let place = lhs.span();
        let name = temporary(place);
        let take = |expr: &mut Expr| std::mem::replace(expr, Expr::Unit { span });
        let value = take(lhs);
        let rest = take(rhs);
        let present = Expr::Identifier {
            name: name.clone(),
            span: place,
        };
        let (then_branch, else_branch) = match op {
            BinaryOp::OrElse => (present.clone(), rest),
            _ => (rest, Expr::Null { span }),
        };
        *expr = Expr::Block {
            expressions: vec![
                Expr::VarDecl {
                    mutable: false,
                    name,
                    annotation: None,
                    value: Box::new(value),
                    span: place,
                },
                Expr::If {
                    condition: Box::new(Expr::Binary {
                        lhs: Box::new(present),
                        op: BinaryOp::NotEqual,
                        rhs: Box::new(Expr::Null { span: place }),
                        span: place,
                    }),
                    then_branch: Box::new(then_branch),
                    else_branch: Some(Box::new(else_branch)),
                    span,
                },
            ],
            span,
        };
    }
    expr.for_each_child_mut(&mut |child| write_out_null_tests(child, base));
}

fn is_placeholder(expr: &Expr) -> bool {
    matches!(expr, Expr::Identifier { name, .. } if name == "_")
}

fn has_placeholder(expr: &Expr) -> bool {
    if is_placeholder(expr) {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |child| found = found || has_placeholder(child));
    found
}

/// Rewrite an expression with nothing around it that a placeholder could
/// belong to.
fn close(expr: &mut Expr) {
    if whole(expr) {
        make_function(expr);
    }
}

/// Rewrite a whole expression. Answers whether it is a placeholder itself,
/// which belongs to what is around it.
fn whole(expr: &mut Expr) -> bool {
    if is_placeholder(expr) {
        return true;
    }
    let open = parts(expr);
    if open && !matches!(expr, Expr::NamedArgument { .. }) {
        make_function(expr);
        return false;
    }
    open
}

/// Rewrite something that an operator or a method call works on. Answers
/// whether it has placeholders that belong to what is around it.
fn operand(expr: &mut Expr) -> bool {
    match expr {
        Expr::Unary { .. }
        | Expr::Binary { .. }
        | Expr::Call { .. }
        | Expr::FieldAccess { .. }
        | Expr::StringInterpolation { .. } => parts(expr),
        _ => whole(expr),
    }
}

/// Rewrite what is called or selected from. An operator there was in
/// parentheses, as in `(_ + 1)(2)`, and is an expression of its own.
fn receiver(expr: &mut Expr) -> bool {
    match expr {
        Expr::Unary { .. } | Expr::Binary { .. } => whole(expr),
        _ => operand(expr),
    }
}

/// Rewrite what `expr` consists of. Answers whether that leaves placeholders
/// that belong to `expr` or to what is around it.
fn parts(expr: &mut Expr) -> bool {
    let mut open = false;
    match expr {
        Expr::Unary { .. } | Expr::Binary { .. } | Expr::StringInterpolation { .. } => {
            expr.for_each_child_mut(&mut |child| open |= operand(child));
        }
        Expr::FieldAccess { target, .. } => open = receiver(target),
        Expr::Call {
            callee, arguments, ..
        } => {
            let is_index = matches!(&**callee, Expr::Identifier { name, .. } if name == INDEX);
            open = receiver(callee);
            for (position, argument) in arguments.iter_mut().enumerate() {
                open |= if is_index && position == 0 {
                    receiver(argument)
                } else {
                    whole(argument)
                };
            }
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            open = receiver(scrutinee);
            for MatchArm { guard, body, .. } in arms {
                guard.iter_mut().for_each(close);
                close(body);
            }
        }
        Expr::RecordLiteral { .. }
        | Expr::RecordConstructor { .. }
        | Expr::NamedArgument { .. }
        | Expr::ListLiteral { .. }
        | Expr::MapLiteral { .. }
        | Expr::SetLiteral { .. }
        | Expr::If { .. }
        | Expr::While { .. }
        | Expr::Foreach { .. }
        | Expr::Cleanup { .. } => {
            expr.for_each_child_mut(&mut |child| open |= whole(child));
        }
        _ => expr.for_each_child_mut(&mut close),
    }
    open
}

/// Make `expr` a function of the placeholders left in it.
fn make_function(expr: &mut Expr) {
    let mut params = Vec::new();
    name_placeholders(expr, &mut params);
    let span = expr.span();
    let body = std::mem::replace(expr, Expr::Unit { span });
    *expr = Expr::Lambda {
        param_annotations: params.iter().map(|_| None).collect(),
        params: params.into(),
        body: Box::new(body),
        span,
    };
}

fn name_placeholders(expr: &mut Expr, params: &mut Vec<String>) {
    match expr {
        Expr::Identifier { name, .. } if name == "_" => {
            *name = format!("__placeholder{}", params.len());
            params.push(name.clone());
        }
        _ => expr.for_each_child_mut(&mut |child| name_placeholders(child, params)),
    }
}

#[cfg(test)]
mod tests {
    use super::rewrite_expression;
    use klassic_span::{SourceFile, Span};
    use klassic_syntax::{Expr, IntLiteralKind, parse_source};

    #[test]
    fn thin_slice_rewrite_is_identity() {
        let _file = SourceFile::new("test.kl", "1");
        let expr = Expr::Int {
            value: 1,
            kind: IntLiteralKind::Int,
            span: Span::new(0, 1),
        };
        assert_eq!(rewrite_expression(expr.clone()), expr);
    }

    #[test]
    fn desugars_single_placeholder_into_lambda() {
        let parsed = parse_source(&SourceFile::new("test.kl", "_ + 1")).expect("should parse");
        let rewritten = rewrite_expression(parsed);
        match rewritten {
            Expr::Lambda { params, .. } => assert_eq!(*params, vec!["__placeholder0"]),
            other => panic!("unexpected rewritten expression: {other:?}"),
        }
    }

    #[test]
    fn desugars_multiple_placeholders_left_to_right() {
        let parsed = parse_source(&SourceFile::new("test.kl", "_ + _")).expect("should parse");
        let rewritten = rewrite_expression(parsed);
        match rewritten {
            Expr::Lambda { params, body, .. } => {
                assert_eq!(*params, vec!["__placeholder0", "__placeholder1"]);
                match *body {
                    Expr::Binary { .. } => {}
                    other => panic!("unexpected body: {other:?}"),
                }
            }
            other => panic!("unexpected rewritten expression: {other:?}"),
        }
    }
}
