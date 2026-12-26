//! Leave out the functions and extension methods that nothing uses.
//!
//! The generator only writes what a program reaches. Everything in between
//! would still work through all of it, and a program that imports one function
//! of a large module has mostly code it does not use. So once the whole program
//! has been checked, and its mistakes are reported, the rest goes.

use klassic_span::collections::{HashMap, HashSet};

use klassic_syntax::Expr;
use klassic_types::CheckedProgram;

/// Leave only the parts of `program` that can run or say something about what
/// does.
///
/// A name counts as used wherever it is written, whatever it means there.
/// Everything declared before `prelude_offset` stays, since later passes put in
/// calls of it. So does a function that mentions a name whose type its uses
/// settle, since it can be what settles it.
pub(crate) fn keep_reachable(program: &mut CheckedProgram, prelude_offset: usize) {
    let Expr::Block { expressions, .. } = program.expr() else {
        return;
    };
    let mut open = program.open_names();
    let mut declared = HashSet::default();
    for expression in expressions {
        // `open` knows only the last of several declarations of a name.
        if let Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } = expression
            && !declared.insert(name)
        {
            open.insert(name.clone());
        }
    }

    // What can be left out, by the name that brings it back.
    let mut waiting: HashMap<&str, Vec<&Expr>> = HashMap::default();
    let mut pending: Vec<&Expr> = Vec::new();
    for expression in expressions {
        let functions = match expression {
            _ if expression.span().start < prelude_offset => &[],
            Expr::DefDecl { .. } => std::slice::from_ref(expression),
            Expr::ExtensionDeclaration { methods, .. } => methods.as_slice(),
            _ => &[],
        };
        if functions.is_empty() {
            pending.push(expression);
        }
        for function in functions {
            match function {
                // Showing a value uses it without writing its name.
                Expr::DefDecl { name, .. } if name == "toString" => pending.push(function),
                Expr::DefDecl { name, .. }
                    if !open.contains(name) && !mentions_any(function, &open) =>
                {
                    waiting.entry(name).or_default().push(function);
                }
                _ => pending.push(function),
            }
        }
    }
    while let Some(used) = pending.pop() {
        for_each_name(used, &mut |name| {
            if let Some(found) = waiting.remove(name) {
                pending.extend(found);
            }
        });
    }
    let unused: HashSet<String> = waiting.into_keys().map(str::to_owned).collect();
    if unused.is_empty() {
        return;
    }

    let is_unused = |function: &Expr| {
        function.span().start >= prelude_offset
            && matches!(function, Expr::DefDecl { name, .. } if unused.contains(name))
    };
    program.leave_out(&unused, |expr| {
        let Expr::Block { expressions, .. } = expr else {
            return;
        };
        for expression in expressions {
            if let Expr::ExtensionDeclaration { methods, .. } = expression {
                methods.retain(|method| !is_unused(method));
            } else if is_unused(expression) {
                *expression = Expr::Block {
                    expressions: Vec::new(),
                    span: expression.span(),
                };
            }
        }
    });
}

fn mentions_any(expr: &Expr, names: &HashSet<String>) -> bool {
    let mut found = false;
    if !names.is_empty() {
        for_each_name(expr, &mut |name| found |= names.contains(name));
    }
    found
}

/// Every name that `expr` reads, assigns or selects.
fn for_each_name<'a>(expr: &'a Expr, found: &mut dyn FnMut(&str)) {
    match expr {
        Expr::Identifier { name, .. } | Expr::Assign { name, .. } => found(name),
        Expr::FieldAccess { field, .. } => found(field),
        _ => {}
    }
    expr.for_each_child(&mut |child| for_each_name(child, found));
}
