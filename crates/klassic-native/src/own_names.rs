//! Names of builtins that a program gives to something of its own.
//!
//! The type checker, the generator and the bundled library know a builtin by
//! its name. So a program's own `size` or `add` gets another name before
//! any of them sees it, in the program alone: the library goes on using the
//! builtin.

use klassic_span::collections::{HashMap, HashSet};
use std::ops::Range;

use klassic_syntax::{Expr, default_name, default_position};

use crate::monomorphize::rename_free;

const OWN: &str = "$own";

/// The name that the program gave to what is now called `name`.
pub(crate) fn given_name(name: &str) -> &str {
    name.split_once(OWN).map_or(name, |(given, _)| given)
}

/// Rename the top-level `def`s and `val`s at `program`, a range of the source,
/// that have the name of a builtin.
pub(crate) fn rename_own_builtins(mut expr: Expr, program: Range<usize>) -> Expr {
    let Expr::Block { expressions, .. } = &mut expr else {
        return expr;
    };
    let own: Vec<usize> = (0..expressions.len())
        .filter(|at| program.contains(&expressions[*at].span().start))
        .collect();
    let mut builtins = klassic_types::builtin_names();
    for item in expressions.iter() {
        if let Expr::TypeClassDeclaration { methods, span, .. } = item
            && span.start < program.start
        {
            builtins.extend(methods.iter().map(|m| m.name.clone()));
        }
    }
    // Each name with its declarations: where, and whether by a `def`.
    let mut redefined: HashMap<String, Vec<(usize, bool)>> = HashMap::default();
    for at in &own {
        let (name, by_def) = match &expressions[*at] {
            Expr::DefDecl { name, .. } => (name, true),
            Expr::VarDecl {
                name,
                mutable: false,
                ..
            } => (name, false),
            _ => continue,
        };
        if builtins.contains(name) {
            redefined
                .entry(name.clone())
                .or_default()
                .push((*at, by_def));
        }
    }
    let nothing_local = HashSet::default();
    for (name, declarations) in redefined {
        let renamed = |at: usize| format!("{name}{OWN}{at}");
        for at in &own {
            // A `def` can be called above its declaration when it is the
            // first; a `val` does not see itself.
            let meant = declarations
                .iter()
                .rev()
                .find(|(declared, by_def)| declared < at || (declared == at && *by_def))
                .or_else(|| declarations.first().filter(|(_, by_def)| *by_def));
            if let Some((declared, _)) = meant {
                rename_free(
                    &mut expressions[*at],
                    &name,
                    &renamed(*declared),
                    &nothing_local,
                );
            }
        }
        for at in &own {
            let (Expr::DefDecl { name: declared, .. } | Expr::VarDecl { name: declared, .. }) =
                &mut expressions[*at]
            else {
                continue;
            };
            if declarations.iter().any(|(declared, _)| declared == at) {
                *declared = renamed(*at);
            } else if let Some(parameter) = default_position(declared, &name)
                // The functions for default values are right before theirs.
                && let Some((function, _)) = declarations.iter().find(|(function, _)| function > at)
            {
                *declared = default_name(&renamed(*function), parameter);
            }
        }
    }
    expr
}
