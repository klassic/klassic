//! Which maps and sets can be changed in place.
//!
//! A map is a value: `m.put(k, v)` leaves `m` as it was, and copies the nodes
//! on the way to what it changes. In `m = m.put(k, v)` nobody asks for the old
//! map again, unless something else has got hold of it. So a variable that is
//! assigned like that has an owner beside it, a number no other variable of the
//! program ever has, and the nodes that such an assignment makes carry it. A
//! node with the owner of the variable can be reached through the variable only
//! and is changed in place (`tables.kl`).
//!
//! Where the variable is read in a way that may keep the map, as in `val old =
//! m` or `f(m)`, the owner is given up before: it is set to 0, and the next
//! assignment takes a new number. That holds as long as the read is over before
//! the next assignment, which is so when they are in different statements. A
//! variable that is used in another way, or in a function or lambda inside the
//! scope it is declared in, has no owner.

use klassic_span::Span;
use klassic_span::collections::{HashMap, HashSet};
use klassic_syntax::{Expr, IntLiteralKind};

use crate::expr_walk::{children, free_names};
use crate::generator::pattern_binds_any;

/// The variable that holds the owner of the assignment `m = m.put(k, v)` whose
/// call is at this place.
pub(crate) type Owners = HashMap<Span, String>;

/// Declare the owners in `program`, and give them up where the maps are read.
pub(crate) fn find_owners(mut program: Expr) -> (Expr, Owners) {
    let mut functions: HashMap<String, Vec<(Vec<String>, Expr)>> = HashMap::default();
    let mut variables = HashSet::default();
    if !has_update(&program) {
        return (program, Owners::default());
    }
    collect_names(&program, &mut functions, &mut variables);
    let mut finder = Finder {
        functions,
        variables,
        asked: HashMap::default(),
        owners: Owners::default(),
    };
    finder.look_through(&mut program);
    (program, finder.owners)
}

/// `name = name.put(..)` and its like: the arguments and the place of the call.
fn update(expr: &Expr) -> Option<(&str, &str, &[Expr], Span)> {
    let Expr::Assign { name, value, .. } = expr else {
        return None;
    };
    let Expr::Call {
        callee,
        arguments,
        span,
    } = value.as_ref()
    else {
        return None;
    };
    let is_variable =
        |expr: &Expr| matches!(expr, Expr::Identifier { name: read, .. } if read == name);
    let (method, rest) = match callee.as_ref() {
        Expr::FieldAccess { target, field, .. } if is_variable(target) => {
            (field.as_str(), &arguments[..])
        }
        Expr::Identifier { name: function, .. } if arguments.first().is_some_and(is_variable) => {
            (function.as_str(), &arguments[1..])
        }
        _ => return None,
    };
    let known = matches!(
        (method, rest.len()),
        ("put" | "Map#put", 2)
            | (
                "add" | "Set#add" | "remove" | "Map#remove" | "Set#remove",
                1
            )
    );
    (known && !rest.iter().any(|argument| assigns(argument, name)))
        .then_some((name, method, rest, *span))
}

fn has_update(expr: &Expr) -> bool {
    update(expr).is_some() || children(expr).into_iter().any(has_update)
}

pub(crate) fn assigns(expr: &Expr, name: &str) -> bool {
    matches!(expr, Expr::Assign { name: assigned, .. } if assigned == name)
        || children(expr).into_iter().any(|child| assigns(child, name))
}

/// Whether `name` is declared again somewhere in `expr`, or used by a function
/// in it, which may run at any time.
pub(crate) fn is_unclear(expr: &Expr, name: &str) -> bool {
    let here = match expr {
        Expr::VarDecl { name: bound, .. } => bound == name,
        Expr::Foreach { binding, .. } => binding == name,
        Expr::Lambda { .. } | Expr::DefDecl { .. } => return free_names(expr).contains(name),
        Expr::InstanceDeclaration { .. } | Expr::ExtensionDeclaration { .. } => {
            return children(expr)
                .into_iter()
                .any(|method| is_unclear(method, name));
        }
        Expr::Match { arms, .. } => {
            let names = HashSet::from_iter([name.to_owned()]);
            arms.iter()
                .any(|arm| pattern_binds_any(&arm.pattern, &names))
        }
        _ => false,
    };
    here || children(expr)
        .into_iter()
        .any(|child| is_unclear(child, name))
}

/// The functions of a program, and the names of its variables, some of which are
/// functions as well.
fn collect_names(
    expr: &Expr,
    functions: &mut HashMap<String, Vec<(Vec<String>, Expr)>>,
    variables: &mut HashSet<String>,
) {
    match expr {
        Expr::DefDecl {
            name,
            details,
            body,
            ..
        } => {
            let params = &details.params;
            let same_name = functions.entry(name.clone()).or_default();
            same_name.push((params.clone(), body.as_ref().clone()));
            variables.extend(params.iter().cloned());
        }
        Expr::Lambda { params, .. } => variables.extend(params.iter().cloned()),
        Expr::VarDecl { name, .. } | Expr::Foreach { binding: name, .. } => {
            variables.insert(name.clone());
        }
        _ => {}
    }
    for child in children(expr) {
        collect_names(child, functions, variables);
    }
}

/// The builtins that answer something about their first argument, a map or a
/// set, and do not keep it. `m[k]` is an `Array#get` until its type is known.
fn only_asks(function: &str) -> bool {
    if function == "Array#get" {
        return true;
    }
    let name = ["Map#", "Set#"]
        .iter()
        .find_map(|module| function.strip_prefix(module))
        .unwrap_or(function);
    matches!(
        name,
        "get" | "getOrElse" | "containsKey" | "contains" | "size" | "isEmpty" | "klassicMapAt"
    )
}

/// The builtins that answer a changed version of their first argument.
fn changes(function: &str) -> bool {
    matches!(
        function,
        "put" | "add" | "remove" | "Map#put" | "Set#add" | "Map#remove" | "Set#remove"
    )
}

/// The types whose extension methods no map or set has.
const OTHER_TYPES: [&str; 3] = ["List", "String", "Array"];

struct Finder {
    functions: HashMap<String, Vec<(Vec<String>, Expr)>>,
    variables: HashSet<String>,
    /// Whether a function may keep an argument, by its name and the argument's
    /// place. A function being looked at may.
    asked: HashMap<(String, usize), bool>,
    owners: Owners,
}

impl Finder {
    /// Find the variables of `expr` that can have owners, inner scopes first.
    fn look_through(&mut self, expr: &mut Expr) {
        expr.for_each_child_mut(&mut |child| self.look_through(child));
        let Expr::Block { expressions, .. } = expr else {
            return;
        };
        let mut names = HashSet::default();
        for at in (0..expressions.len()).rev() {
            let Expr::VarDecl {
                mutable: true,
                name,
                span: declared,
                ..
            } = &expressions[at]
            else {
                continue;
            };
            let (name, declared) = (name.clone(), *declared);
            // The scopes inside have been looked through already, and one name
            // twice in a block is left alone.
            if names.insert(name.clone())
                && let Some(rest) = self.with_owner(&name, expressions, at)
            {
                expressions.truncate(at + 1);
                expressions.push(Expr::VarDecl {
                    mutable: true,
                    name: owner_of(&name),
                    annotation: None,
                    value: Box::new(nothing(declared)),
                    span: declared,
                });
                expressions.extend(rest);
            }
        }
    }

    /// What follows the declaration of `name` in its block, with the owner given
    /// up where that is due, if `name` can have one.
    fn with_owner(&mut self, name: &str, block: &[Expr], at: usize) -> Option<Vec<Expr>> {
        let rest = &block[at + 1..];
        let mut places = Vec::new();
        self.updates(rest, name, &mut places);
        if places.is_empty()
            || block
                .iter()
                .enumerate()
                .any(|(other, expr)| other != at && is_unclear(expr, name))
        {
            return None;
        }
        let mut found = Vec::with_capacity(rest.len());
        for expr in rest {
            self.guard(expr.clone(), name, &mut found)?;
        }
        for place in places {
            self.owners.insert(place, owner_of(name));
        }
        Some(found)
    }

    fn updates(&self, expressions: &[Expr], name: &str, places: &mut Vec<Span>) {
        let mut open: Vec<&Expr> = expressions.iter().collect();
        while let Some(expr) = open.pop() {
            if let Some((updated, _, _, place)) = update(expr)
                && updated == name
            {
                places.push(place);
            }
            open.extend(children(expr));
        }
    }

    /// Append `expr` to `found`, with the owner of `name` given up before each
    /// part that may keep the map. `None` if that cannot be done.
    fn guard(&mut self, expr: Expr, name: &str, found: &mut Vec<Expr>) -> Option<()> {
        if !self.keeps(&expr, name) {
            found.push(expr);
            return Some(());
        }
        let is_simple = match &expr {
            Expr::Assign {
                name: assigned,
                value,
                ..
            } if assigned == name => update(&expr).is_some() || !assigns(value, name),
            _ => !assigns(&expr, name),
        };
        if is_simple {
            found.push(give_up(name, expr.span()));
            found.push(expr);
            return Some(());
        }
        // What is evaluated once, before anything is assigned.
        let mut first = |finder: &mut Self, part: &Expr| {
            if assigns(part, name) {
                return None;
            }
            if finder.keeps(part, name) {
                found.push(give_up(name, part.span()));
            }
            Some(())
        };
        let guarded = match expr {
            Expr::Block { expressions, span } => {
                let mut inside = Vec::with_capacity(expressions.len());
                for expression in expressions {
                    self.guard(expression, name, &mut inside)?;
                }
                Expr::Block {
                    expressions: inside,
                    span,
                }
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                span,
            } => {
                first(self, &condition)?;
                Expr::If {
                    condition,
                    then_branch: Box::new(self.guard_alone(*then_branch, name)?),
                    else_branch: match else_branch {
                        Some(branch) => Some(Box::new(self.guard_alone(*branch, name)?)),
                        None => None,
                    },
                    span,
                }
            }
            Expr::While {
                condition,
                body,
                span,
            } => {
                if assigns(&condition, name) || self.keeps(&condition, name) {
                    return None;
                }
                Expr::While {
                    condition,
                    body: Box::new(self.guard_alone(*body, name)?),
                    span,
                }
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                span,
            } => {
                first(self, &iterable)?;
                Expr::Foreach {
                    binding,
                    iterable,
                    body: Box::new(self.guard_alone(*body, name)?),
                    span,
                }
            }
            Expr::Match {
                scrutinee,
                mut arms,
                span,
            } => {
                first(self, &scrutinee)?;
                for guard in arms.iter().filter_map(|arm| arm.guard.as_ref()) {
                    first(self, guard)?;
                }
                for arm in &mut arms {
                    let body = std::mem::replace(&mut arm.body, Expr::Unit { span });
                    arm.body = self.guard_alone(body, name)?;
                }
                Expr::Match {
                    scrutinee,
                    arms,
                    span,
                }
            }
            Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
                kind,
                body: Box::new(self.guard_alone(*body, name)?),
                span,
            },
            _ => return None,
        };
        found.push(guarded);
        Some(())
    }

    fn guard_alone(&mut self, expr: Expr, name: &str) -> Option<Expr> {
        let span = expr.span();
        let mut found = Vec::new();
        self.guard(expr, name, &mut found)?;
        Some(match found.len() {
            1 => found.remove(0),
            _ => Expr::Block {
                expressions: found,
                span,
            },
        })
    }

    /// Whether a value that `expr` leaves behind, in a variable, an object or
    /// as its result, may hold the map in `name`.
    fn keeps(&mut self, expr: &Expr, name: &str) -> bool {
        let is_variable =
            |expr: &Expr| matches!(expr, Expr::Identifier { name: read, .. } if read == name);
        if is_variable(expr) {
            return true;
        }
        if let Some((updated, method, rest, _)) = update(expr)
            && updated == name
        {
            return self.may_keep(method, 0) || rest.iter().any(|part| self.keeps(part, name));
        }
        if let Expr::Call {
            callee, arguments, ..
        } = expr
        {
            let (function, receiver) = match callee.as_ref() {
                Expr::Identifier { name, .. } if !self.variables.contains(name) => (name, None),
                Expr::FieldAccess { target, field, .. } => (field, Some(target.as_ref())),
                _ => return self.any_child_keeps(expr, name),
            };
            // An argument could assign to the variable while the call has the
            // map already.
            let is_assigned = arguments.iter().any(|argument| assigns(argument, name));
            let method = usize::from(receiver.is_some());
            return receiver
                .map(|receiver| (0, receiver))
                .into_iter()
                .chain((method..).zip(arguments))
                .any(|(at, argument)| match is_variable(argument) {
                    // The new version shares nodes with the map.
                    true => {
                        is_assigned || at == 0 && changes(function) || self.may_keep(function, at)
                    }
                    false => self.keeps(argument, name),
                });
        }
        self.any_child_keeps(expr, name)
    }

    fn any_child_keeps(&mut self, expr: &Expr, name: &str) -> bool {
        children(expr)
            .into_iter()
            .any(|child| self.keeps(child, name))
    }

    /// Whether what `function` names, a method perhaps, may keep the map or set
    /// it gets as argument `at`.
    fn may_keep(&mut self, function: &str, at: usize) -> bool {
        let key = (function.to_owned(), at);
        if let Some(known) = self.asked.get(&key) {
            return *known;
        }
        self.asked.insert(key.clone(), true);
        let method = format!("_{function}");
        let candidates: Vec<(Vec<String>, Expr)> = self
            .functions
            .iter()
            .filter(|(name, _)| {
                *name == function
                    || name
                        .strip_prefix("__ext_")
                        .and_then(|name| name.strip_suffix(&method))
                        .is_some_and(|ty| !OTHER_TYPES.contains(&ty))
            })
            .flat_map(|(_, functions)| functions.iter().cloned())
            .collect();
        // An update of the variable lets the old map go.
        let is_known = at == 0 && (only_asks(function) || changes(function));
        let keeps = (candidates.is_empty() && !is_known)
            || candidates
                .iter()
                .any(|(params, body)| match params.get(at) {
                    Some(param) => self.keeps(body, param),
                    None => true,
                });
        self.asked.insert(key, keeps);
        keeps
    }
}

fn owner_of(name: &str) -> String {
    format!("{name}$owner")
}

fn nothing(span: Span) -> Expr {
    Expr::Int {
        value: 0,
        kind: IntLiteralKind::Int,
        span,
    }
}

fn give_up(name: &str, span: Span) -> Expr {
    Expr::Assign {
        name: owner_of(name),
        value: Box::new(nothing(span)),
        span,
    }
}
