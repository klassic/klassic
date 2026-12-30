//! Leave out the functions, extension methods and variables of the library that
//! nothing uses.
//!
//! The generator only writes what a program reaches. Everything in between
//! would still work through all of it, and a program that imports one function
//! of a large module has mostly code it does not use. So once the whole program
//! has been checked, and its mistakes are reported, the rest goes.

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::Span;
use klassic_syntax::{BinaryOp, Expr, MODULE_PREFIX, UnaryOp};
use klassic_types::{CheckedProgram, normalise_receiver_annotation};

fn is_library_variable(expr: &Expr) -> bool {
    matches!(expr, Expr::VarDecl { name, .. }
        if name.strip_prefix(MODULE_PREFIX).is_some_and(|rest| rest.starts_with("std_")))
}

/// Leave only the parts of `program` that can run or say something about what
/// does.
///
/// A name counts as used wherever it is written, whatever it means there. A
/// method is used by `value.name` only, where `value` may have its type.
/// Everything declared before `prelude_offset` stays, since later passes put in
/// calls of it. So does a function that mentions a name whose type its uses
/// settle, since it can be what settles it.
///
/// A variable of a user's module stays, since making its value may do something
/// that shows. Those of the library must not, so they go like functions. They
/// would bring back a lot: a table computed for one format leads to the names
/// `at` and `size`, and these to half of the library.
pub(crate) fn keep_reachable(
    program: &mut CheckedProgram,
    prelude_offset: usize,
    roots: &[String],
    published_methods: &[klassic_span::Span],
) {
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
    struct Method<'a> {
        receiver: String,
        definition: &'a Expr,
        scope: Option<Span>,
    }
    let mut waiting_methods: HashMap<&str, Vec<Method<'_>>> = HashMap::default();
    let mut pending: Vec<&Expr> = Vec::new();
    for expression in expressions {
        let mut receiver = None;
        let mut scope = None;
        let functions = match expression {
            _ if expression.span().start < prelude_offset => &[],
            Expr::DefDecl { .. } => std::slice::from_ref(expression),
            _ if is_library_variable(expression) => std::slice::from_ref(expression),
            Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                private_to,
                ..
            } => {
                scope = private_to.as_ref().map(|owner| owner.1);
                receiver = Some(normalise_receiver_annotation(receiver_type));
                methods.as_slice()
            }
            _ => &[],
        };
        if functions.is_empty() {
            pending.push(expression);
        }
        for function in functions {
            match function {
                _ if receiver.is_some() && published_methods.contains(&function.span()) => {
                    pending.push(function)
                }
                // Showing a value uses it without writing its name.
                Expr::DefDecl { name, .. }
                    if name == "toString" || program.reached_operators().contains(name) =>
                {
                    pending.push(function)
                }
                Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. }
                    if !open.contains(name) && !mentions_any(function, &open) =>
                {
                    match &receiver {
                        Some(receiver) => waiting_methods
                            .entry(klassic_syntax::written_name(name))
                            .or_default()
                            .push(Method {
                                receiver: receiver.clone(),
                                definition: function,
                                scope,
                            }),
                        None => waiting.entry(name).or_default().push(function),
                    }
                }
                _ => pending.push(function),
            }
        }
    }
    for name in roots {
        if let Some(found) = waiting.remove(name.as_str()) {
            pending.extend(found);
        }
    }
    // What is reached decides which switches are ever set, and the switches
    // decide what is reached: begin with none set, and go on until no more are.
    let mut switches = Switches::find(expressions);
    let mut reached: Vec<&Expr> = Vec::new();
    loop {
        let mut set = HashSet::default();
        while let Some(used) = pending.pop() {
            reached.push(used);
            switches.for_each_live_name(used, &mut |name, mention| {
                if mention == Mention::Assigned && switches.unset.contains_key(name) {
                    set.insert(name.to_owned());
                }
                if let Some(found) = waiting.remove(name) {
                    pending.extend(found);
                }
                if let Mention::Member(span) = mention
                    && let Some(methods) =
                        waiting_methods.get_mut(klassic_syntax::written_name(name))
                {
                    let kind = program.receiver_at(span);
                    // A generic receiver can acquire its concrete
                    // private method only after specialization. Keep
                    // every visible candidate until that point.
                    let used = methods.extract_if(.., |m| {
                        m.scope
                            .is_none_or(|scope| scope.start <= span.start && span.end <= scope.end)
                            && kind.is_none_or(|kind| kind == m.receiver)
                    });
                    pending.extend(used.map(|m| m.definition));
                }
            });
        }
        if set.is_empty() {
            break;
        }
        switches.unset.retain(|name, _| !set.contains(*name));
        // Parts of these are no longer dead.
        pending = std::mem::take(&mut reached);
    }
    let mut dead = HashSet::default();
    for used in reached {
        switches.find_dead(used, &mut dead);
    }
    let unused: HashSet<String> = waiting.into_keys().map(str::to_owned).collect();
    let unused_methods: HashSet<Span> = waiting_methods
        .into_values()
        .flatten()
        .map(|m| m.definition.span())
        .collect();
    if unused.is_empty() && unused_methods.is_empty() && dead.is_empty() {
        return;
    }

    let is_unused = |function: &Expr| {
        function.span().start >= prelude_offset
            && match function {
                Expr::DefDecl { name, .. } => unused.contains(name),
                Expr::VarDecl { name, .. } => {
                    is_library_variable(function) && unused.contains(name)
                }
                _ => false,
            }
    };
    program.leave_out(&unused, |expr| {
        let Expr::Block { expressions, .. } = expr else {
            return Vec::new();
        };
        let mut removed = Vec::new();
        for expression in &mut *expressions {
            if let Expr::ExtensionDeclaration { methods, .. } = expression {
                methods.retain(|method| !unused_methods.contains(&method.span()));
            } else if is_unused(expression) {
                let nothing = Expr::Block {
                    expressions: Vec::new(),
                    span: expression.span(),
                };
                let unused = std::mem::replace(expression, nothing);
                if matches!(unused, Expr::VarDecl { .. }) {
                    removed.push(unused);
                }
            }
        }
        if !dead.is_empty() {
            for expression in expressions {
                take_dead(expression, &dead, &mut removed);
            }
        }
        removed
    });
}

/// Variables of modules that begin as `true` or `false` and are only assigned
/// by functions that nothing uses. A module can so say which of its parts a
/// program needs: `if(hasTrees) ...` costs nothing where no tree is made.
struct Switches<'a> {
    /// The value each one keeps.
    unset: HashMap<&'a str, bool>,
    /// The functions of the program that have one name each.
    functions: HashMap<&'a str, &'a Expr>,
}

/// The address of a part of the program that never runs.
type Place = *const Expr;

impl<'a> Switches<'a> {
    fn find(expressions: &'a [Expr]) -> Self {
        let mut unset = HashMap::default();
        let mut functions = HashMap::default();
        let mut twice = HashSet::default();
        for expression in expressions {
            match expression {
                // Nothing else can have a name that a module's variable got.
                Expr::VarDecl {
                    mutable: true,
                    name,
                    value,
                    ..
                } if name.starts_with(MODULE_PREFIX) => {
                    if let Expr::Bool { value, .. } = **value {
                        unset.insert(name.as_str(), value);
                    }
                }
                Expr::DefDecl { name, body, .. }
                    if name.starts_with(MODULE_PREFIX)
                        && functions.insert(name.as_str(), &**body).is_some() =>
                {
                    twice.insert(name.as_str());
                }
                _ => {}
            }
        }
        functions.retain(|name, _| !twice.contains(name));
        Self { unset, functions }
    }

    /// What `expr` answers, if it answers and that is always the same.
    fn value(&self, expr: &Expr, depth: usize) -> Option<bool> {
        if self.unset.is_empty() || depth > 8 {
            return None;
        }
        match expr {
            Expr::Bool { value, .. } => Some(*value),
            Expr::Identifier { name, .. } => self.unset.get(name.as_str()).copied(),
            Expr::Unary {
                op: UnaryOp::Not,
                expr,
                ..
            } => self.value(expr, depth + 1).map(|value| !value),
            Expr::Binary { lhs, op, rhs, .. } => {
                let decides = match op {
                    BinaryOp::LogicalAnd => false,
                    BinaryOp::LogicalOr => true,
                    _ => return None,
                };
                let (lhs, rhs) = (self.value(lhs, depth + 1), self.value(rhs, depth + 1));
                if lhs == Some(decides) || rhs == Some(decides) {
                    Some(decides)
                } else {
                    lhs.and(rhs)
                }
            }
            Expr::Call { callee, .. } => match &**callee {
                Expr::Identifier { name, .. } => {
                    self.value(self.functions.get(name.as_str())?, depth + 1)
                }
                _ => None,
            },
            Expr::Block { expressions, .. } => match expressions.as_slice() {
                [only] => self.value(only, depth + 1),
                _ => None,
            },
            _ => None,
        }
    }

    /// The part directly inside `expr` that never runs.
    fn dead_part<'e>(&self, expr: &'e Expr) -> Option<&'e Expr> {
        match expr {
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                if self.value(condition, 0)? {
                    else_branch.as_deref()
                } else {
                    Some(then_branch)
                }
            }
            Expr::Binary {
                lhs,
                op: op @ (BinaryOp::LogicalAnd | BinaryOp::LogicalOr),
                rhs,
                ..
            } => {
                let runs = *op == BinaryOp::LogicalAnd;
                (self.value(lhs, 0)? != runs).then_some(rhs)
            }
            _ => None,
        }
    }

    /// Every name that `expr` reads, assigns or selects where it can run, and
    /// whether it is assigned there.
    fn for_each_live_name(&self, expr: &Expr, found: &mut dyn FnMut(&str, Mention)) {
        found_here(expr, found);
        let dead = self.dead_part(expr).map(std::ptr::from_ref);
        expr.for_each_child(&mut |child| {
            if dead != Some(std::ptr::from_ref(child)) {
                self.for_each_live_name(child, found);
            }
        });
    }

    fn find_dead(&self, expr: &Expr, places: &mut HashSet<Place>) {
        let dead = self.dead_part(expr).map(std::ptr::from_ref);
        places.extend(dead);
        expr.for_each_child(&mut |child| {
            if dead != Some(std::ptr::from_ref(child)) {
                self.find_dead(child, places);
            }
        });
    }
}

/// Put something in the places of `dead` that fits there and uses nothing.
fn take_dead(expr: &mut Expr, dead: &HashSet<Place>, removed: &mut Vec<Expr>) {
    let span = expr.span();
    let without_else = matches!(
        expr,
        Expr::If {
            else_branch: None,
            ..
        }
    );
    let is_logical = matches!(expr, Expr::Binary { .. });
    expr.for_each_child_mut(&mut |child| {
        if !dead.contains(&std::ptr::from_ref(&*child)) {
            take_dead(child, dead, removed);
            return;
        }
        let instead = if is_logical {
            Expr::Bool { value: false, span }
        } else if without_else {
            Expr::Unit { span }
        } else {
            // It has the type of the other branch, whatever that is.
            let message = Expr::String {
                value: String::new(),
                span,
            };
            crate::en_call("__fail", vec![message], span)
        };
        removed.push(std::mem::replace(child, instead));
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
fn for_each_name(expr: &Expr, found: &mut dyn FnMut(&str)) {
    found_here(expr, &mut |name, _| found(name));
    expr.for_each_child(&mut |child| for_each_name(child, found));
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Mention {
    Read,
    Assigned,
    /// Behind the dot of `value.name`, which stands at this place.
    Member(Span),
}

/// The name that `expr` itself has.
fn found_here(expr: &Expr, found: &mut dyn FnMut(&str, Mention)) {
    match expr {
        Expr::Identifier { name, .. } => found(name, Mention::Read),
        Expr::Assign { name, .. } => found(name, Mention::Assigned),
        Expr::FieldAccess { field, span, .. } => found(field, Mention::Member(*span)),
        _ => {}
    }
}
