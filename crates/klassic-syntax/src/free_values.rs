//! Value dependencies are lexical. A local binding does not depend on
//! an unrelated global with the same spelling. A write alone is a use.
use crate::{Expr, Pattern};

pub fn free_values<'a>(expr: &'a Expr, params: &'a [String], mut visit: impl FnMut(&'a str)) {
    let mut bound = params.iter().map(String::as_str).collect();
    walk(expr, &mut bound, &mut visit);
}

fn bind<'a>(pattern: &'a Pattern, bound: &mut Vec<&'a str>) {
    match pattern {
        Pattern::Variable { name, .. } => bound.push(name),
        Pattern::Constructor { args, .. } => {
            for arg in args {
                bind(arg, bound);
            }
        }
        Pattern::Field { value, .. } => bind(value, bound),
        _ => {}
    }
}

fn walk<'a>(expr: &'a Expr, bound: &mut Vec<&'a str>, visit: &mut dyn FnMut(&'a str)) {
    let mark = bound.len();
    match expr {
        Expr::Block { expressions, .. } => {
            for item in expressions {
                walk(item, bound, visit);
                if let Expr::VarDecl { name, .. } = item {
                    bound.push(name);
                }
            }
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            walk(scrutinee, bound, visit);
            for arm in arms {
                bind(&arm.pattern, bound);
                if let Some(guard) = &arm.guard {
                    walk(guard, bound, visit);
                }
                walk(&arm.body, bound, visit);
                bound.truncate(mark);
            }
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            walk(iterable, bound, visit);
            bound.push(binding);
            walk(body, bound, visit);
        }
        _ => {
            if let Expr::Identifier { name, .. } | Expr::Assign { name, .. } = expr
                && !bound.contains(&name.as_str())
            {
                visit(name);
            }
            if let Expr::ExtensionDeclaration { this_name, .. } = expr {
                bound.push(this_name);
            }
            bound.extend(expr.parameters().iter().map(String::as_str));
            expr.for_each_child(&mut |e| walk(e, bound, visit));
        }
    }
    bound.truncate(mark);
}
