//! Checking a program again of which only a few functions changed.
//!
//! The native compiler copies generic functions for the types they are used at,
//! a few of thousands, and has to know the types in the copies and in what calls
//! them. The check goes through the program as always, in the same order, but
//! takes over what an earlier one found out about a function if that cannot have
//! become different: the function is the same, and so is the type of every name
//! that it uses. Everything outside of functions is checked again.
//!
//! Where a type depends on more than that, `check_changed` checks all. A debug
//! build always does so as well, and compares.

use klassic_span::collections::{HashMap, HashSet};
use klassic_syntax::Expr;

use super::check_order::CheckOrder;
use super::{Binding, GenericVar, RecordedUse, Scope, Type, TypeChecker, replace_generic_vars};

/// What was recorded in functions, to be taken out by the function.
#[derive(Default)]
struct UsesByFunction {
    uses: Vec<Option<RecordedUse>>,
    /// Where those of a function begin and end. Its body is checked at one go.
    places: HashMap<String, (usize, usize)>,
}

impl UsesByFunction {
    fn of(uses: Vec<RecordedUse>) -> Self {
        let mut places: HashMap<String, (usize, usize)> = HashMap::default();
        let mut start = 0;
        while start < uses.len() {
            let function = &uses[start].enclosing_def;
            let others = uses[start..].iter();
            let end = start
                + others
                    .take_while(|other| other.enclosing_def == *function)
                    .count();
            if let Some(function) = function {
                places.insert(function.clone(), (start, end));
            }
            start = end;
        }
        Self {
            uses: uses.into_iter().map(Some).collect(),
            places,
        }
    }

    fn take(&mut self, function: &str) -> impl Iterator<Item = RecordedUse> {
        let (start, end) = self.places.get(function).copied().unwrap_or_default();
        self.uses[start..end].iter_mut().filter_map(Option::take)
    }
}

pub(super) struct Earlier {
    /// What the names of the program meant.
    declared: Scope,
    /// The functions that are the same as then.
    unchanged: HashSet<String>,
    /// The names found to have the same type as then.
    same: HashSet<String>,
    functions: UsesByFunction,
    methods: UsesByFunction,
    variables: UsesByFunction,
}

impl TypeChecker {
    /// A checker for the program that this one checked, after changes of all
    /// functions but `unchanged`. What it knows about them stays: the types of
    /// their expressions, and what the variables in these types stand for.
    pub(super) fn for_changed(mut self, unchanged: HashSet<String>) -> Self {
        let earlier = Earlier {
            declared: self.scopes.swap_remove(0),
            unchanged,
            same: HashSet::default(),
            functions: UsesByFunction::of(self.function_uses.unwrap_or_default()),
            methods: UsesByFunction::of(self.method_uses),
            variables: UsesByFunction::of(self.variable_types.unwrap_or_default()),
        };
        Self {
            function_uses: Some(Vec::new()),
            variable_types: Some(Vec::new()),
            next_var: self.next_var,
            next_binding: self.next_binding,
            substitutions: self.substitutions,
            records_behind_rows: self.records_behind_rows,
            reached_operators: self.reached_operators,
            imported_open: self.imported_open,
            operator_sites: self.operator_sites,
            receivers: self.receivers,
            numeric: self.numeric,
            earlier: Some(Box::new(earlier)),
            ..Self::default()
        }
    }

    /// Whether `expression` is a function about which all is known. Then this
    /// takes it over, and else forgets what was known.
    pub(super) fn is_known(
        &mut self,
        position: usize,
        expression: &Expr,
        order: &CheckOrder,
    ) -> bool {
        let Some(mut earlier) = self.earlier.take() else {
            return false;
        };
        let known = match expression {
            Expr::DefDecl { name, .. } => {
                earlier.unchanged.contains(name)
                    && !order.ambiguous.contains(name.as_str())
                    // Something checked before it relied on its signature.
                    && (!order.used_early.contains(name)
                        || self.means_the_same(name, &mut earlier, order))
                    && order.used[position]
                        .iter()
                        .filter(|used| *used != name)
                        .all(|used| self.means_the_same(used, &mut earlier, order))
            }
            _ => false,
        };
        if known
            && let Expr::DefDecl { name, .. } = expression
            && let Some(binding) = earlier.declared.remove(name)
        {
            self.predeclared_defs.remove(name);
            let scope = self.scopes.last_mut().expect("there is a scope");
            scope.remove(name);
            scope.bindings.insert(name.clone(), binding);
            earlier.same.insert(name.clone());
            let functions = self.function_uses.get_or_insert_default();
            functions.extend(earlier.functions.take(name));
            self.method_uses.extend(earlier.methods.take(name));
            let variables = self.variable_types.get_or_insert_default();
            variables.extend(earlier.variables.take(name));
            self.numeric.record_new(expression, &Type::Unit);
        } else {
            self.numeric.forget(expression);
        }
        self.earlier = Some(earlier);
        known
    }

    fn means_the_same(&self, name: &str, earlier: &mut Earlier, order: &CheckOrder) -> bool {
        if earlier.same.contains(name) {
            return true;
        }
        let (Some(now), Some(before)) = (self.lookup(name), earlier.declared.get(name)) else {
            return false;
        };
        let early = order.used_early.contains(name);
        let is_same = !order.ambiguous.contains(name)
            && !(early && !(now.generalized_vars.is_empty() && now.constraints.is_empty()))
            && self.is_same_binding(now, before);
        if is_same && !early {
            earlier.same.insert(name.to_owned());
        }
        is_same
    }

    fn is_same_binding(&self, now: &Binding, before: &Binding) -> bool {
        now.mutable == before.mutable
            && now.shared == before.shared
            && now.open.is_empty()
            && before.open.is_empty()
            && now.constraints.len() == before.constraints.len()
            && self
                .numbered(now)
                .is_some_and(|now| Some(now) == self.numbered(before))
    }

    /// The type and what is asked of its variables, which are counted. `None` if
    /// it has a row for any other fields.
    fn numbered(&self, binding: &Binding) -> Option<Vec<(String, Type)>> {
        let mut numbers = HashMap::default();
        for (number, variable) in binding.generalized_vars.iter().enumerate() {
            let GenericVar::Type(_) = variable else {
                return None;
            };
            numbers.insert(variable.clone(), Type::Generic(format!("${number}")));
        }
        let write = |ty: &Type| replace_generic_vars(&self.resolve(ty), &numbers);
        let mut all = vec![(String::new(), write(&binding.ty))];
        for constraint in &binding.constraints {
            if constraint.origin.is_some() {
                return None;
            }
            let class = &constraint.class_name;
            let arguments = constraint.arguments.iter();
            all.extend(arguments.map(|argument| (class.clone(), write(argument))));
            all.extend(
                constraint
                    .equalities
                    .iter()
                    .map(|(member, ty)| (format!("{class}.{member}"), write(ty))),
            );
        }
        Some(all)
    }

    /// Whether nothing outside of functions got another type, or one that the
    /// functions decide. Then those taken over were right to rely on it.
    pub(super) fn stands_by_earlier(&self, program: &Expr) -> bool {
        let (Some(earlier), Expr::Block { expressions, .. }) = (&self.earlier, program) else {
            return false;
        };
        !self.has_open_method
            && expressions.iter().all(|expression| match expression {
                Expr::VarDecl { name, .. } => match (self.lookup(name), earlier.declared.get(name))
                {
                    (Some(now), Some(before)) => self.is_same_binding(now, before),
                    _ => false,
                },
                _ => true,
            })
    }
}
