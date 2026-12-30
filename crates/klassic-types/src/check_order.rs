//! The order in which the expressions of a program are checked.
//!
//! A function is generic only once its own body has been checked. So that the
//! place where it is declared does not matter, a function waits until
//! something needs its type, and the functions it uses are checked before it.

use klassic_span::collections::{HashMap, HashSet};

use klassic_syntax::Expr;

use super::proof::each_name;

pub(super) struct CheckOrder<'a> {
    /// The positions of the expressions in the order to check them in.
    pub(super) positions: Vec<usize>,
    /// The functions that something checked before them uses: those that call
    /// each other, for example.
    pub(super) used_early: HashSet<String>,
    /// The names declared here that each expression uses.
    pub(super) used: Vec<HashSet<&'a str>>,
    pub(super) declared: HashMap<&'a str, usize>,
    /// Those declared more than once, or with another meaning before.
    pub(super) ambiguous: HashSet<&'a str>,
    /// First definitions that will be shadowed, but have no earlier binding.
    pub(super) shadowed_later: HashSet<usize>,
}

/// The order to check `expressions` in. Types come first, so that they can be
/// used above their declaration. Everything else that is not a function keeps
/// its place. `is_bound` says whether a name means something before any
/// of them is declared.
pub(super) fn check_order(expressions: &[Expr], is_bound: impl Fn(&str) -> bool) -> CheckOrder<'_> {
    let mut declared: HashMap<&str, usize> = HashMap::default();
    for expression in expressions {
        if let Expr::DefDecl { name, .. }
        | Expr::CompiledBinding { name, .. }
        | Expr::VarDecl { name, .. } = expression
        {
            *declared.entry(name).or_default() += 1;
        }
    }
    let used: Vec<HashSet<&str>> = expressions
        .iter()
        .map(|expression| {
            let mut used = HashSet::default();
            each_name(expression, &mut |name| {
                if declared.contains_key(name) {
                    used.insert(name);
                }
            });
            used
        })
        .collect();
    let mut order = Order {
        used: &used,
        waiting: HashMap::default(),
        names: HashMap::default(),
        positions: Vec::with_capacity(expressions.len()),
    };
    let declares_type = |expression: &Expr| {
        matches!(
            expression,
            Expr::RecordDeclaration { .. } | Expr::EnumDeclaration { .. }
        )
    };
    order
        .positions
        .extend((0..expressions.len()).filter(|position| declares_type(&expressions[*position])));
    for (position, expression) in expressions.iter().enumerate() {
        if declares_type(expression) {
            continue;
        }
        match expression {
            // One of several things of a name is what the name means until
            // the next one.
            Expr::DefDecl { name, .. } | Expr::CompiledBinding { name, .. }
                if expression.function_header().is_some()
                    && declared[name.as_str()] == 1
                    && !is_bound(name) =>
            {
                order.waiting.insert(name, position);
                order.names.insert(position, name);
                continue;
            }
            // From here on the name means something else.
            Expr::VarDecl { name, .. }
            | Expr::DefDecl { name, .. }
            | Expr::CompiledBinding { name, .. } => {
                order.check_waiting(|other| used[other].contains(name.as_str()));
            }
            Expr::Import { .. }
            | Expr::ModuleHeader { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::InstanceDeclaration { .. } => order.check_waiting(|_| true),
            _ => {}
        }
        order.check_used_by(position);
        order.positions.push(position);
    }
    order.check_waiting(|_| true);
    let positions = order.positions;
    let mut used_early = HashSet::default();
    let mut checked: HashSet<&str> = HashSet::default();
    let mut shadowed_later = HashSet::default();
    for &position in &positions {
        let own = match &expressions[position] {
            Expr::DefDecl { name, .. }
            | Expr::CompiledBinding { name, .. }
            | Expr::VarDecl { name, .. } => Some(name.as_str()),
            _ => None,
        };
        used_early.extend(
            used[position]
                .iter()
                .filter(|name| !checked.contains(*name) && own != Some(**name))
                .map(|name| name.to_string()),
        );
        if let Some(name) = own
            && declared[name] > 1
            && !checked.contains(name)
            && !is_bound(name)
        {
            shadowed_later.insert(position);
        }
        checked.extend(own);
    }
    let mut ambiguous = HashSet::default();
    for (&name, &count) in &declared {
        if count > 1 || is_bound(name) {
            ambiguous.insert(name);
        }
    }
    CheckOrder {
        positions,
        used_early,
        used,
        ambiguous,
        shadowed_later,
        declared,
    }
}

struct Order<'a> {
    used: &'a [HashSet<&'a str>],
    /// The functions passed by and not checked yet.
    waiting: HashMap<&'a str, usize>,
    /// Their names by their positions.
    names: HashMap<usize, &'a str>,
    positions: Vec<usize>,
}

impl Order<'_> {
    fn check_waiting(&mut self, wanted: impl Fn(usize) -> bool) {
        let mut found: Vec<usize> = self.waiting.values().copied().collect();
        found.retain(|position| wanted(*position));
        found.sort_unstable();
        for position in found {
            self.check(position);
        }
    }

    fn check(&mut self, position: usize) {
        if let Some(name) = self.names.remove(&position) {
            self.waiting.remove(name);
            self.check_used_by(position);
            self.positions.push(position);
        }
    }

    fn check_used_by(&mut self, position: usize) {
        let mut found: Vec<usize> = self.used[position]
            .iter()
            .filter_map(|name| self.waiting.get(name).copied())
            .collect();
        found.sort_unstable();
        for position in found {
            self.check(position);
        }
    }
}
