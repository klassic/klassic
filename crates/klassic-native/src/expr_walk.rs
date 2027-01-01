//! Walks over the syntax tree that the lowerings share.

use klassic_span::collections::{HashMap, HashSet};

use klassic_syntax::{Expr, MatchArm, Pattern, StringPart};

/// The variables `expr` reads or assigns that it does not bind itself.
pub(crate) fn free_names(expr: &Expr) -> HashSet<String> {
    let mut free = HashSet::default();
    collect_free_names(expr, &mut Vec::new(), &mut free);
    free
}

/// Every variable that a lambda or a `def` assigns and does not declare.
pub(crate) fn assigned_by_functions(expr: &Expr) -> HashSet<String> {
    fn assigned(expr: &Expr, names: &mut HashSet<String>) {
        if let Expr::Assign { name, .. } = expr {
            names.insert(name.clone());
        }
        for child in children(expr) {
            assigned(child, names);
        }
    }
    let mut names = HashSet::default();
    let mut rest = vec![expr];
    while let Some(expr) = rest.pop() {
        if let Expr::Lambda { .. } | Expr::DefDecl { .. } = expr {
            let mut within = HashSet::default();
            assigned(expr, &mut within);
            if !within.is_empty() {
                let free = free_names(expr);
                names.extend(within.into_iter().filter(|name| free.contains(name)));
            }
        }
        rest.extend(children(expr));
    }
    names
}

/// Every variable that a lambda or a `def` uses and does not declare.
pub(crate) fn used_by_functions(expr: &Expr) -> HashSet<String> {
    let mut names = HashSet::default();
    let mut rest = vec![expr];
    while let Some(expr) = rest.pop() {
        if let Expr::Lambda { .. } | Expr::DefDecl { .. } = expr {
            names.extend(free_names(expr));
        }
        rest.extend(children(expr));
    }
    names
}

fn collect_free_names<'a>(expr: &'a Expr, bound: &mut Vec<&'a str>, free: &mut HashSet<String>) {
    let depth = bound.len();
    let mut read = |name: &str, bound: &[&str]| {
        if !bound.contains(&name) && !free.contains(name) {
            free.insert(name.to_string());
        }
    };
    match expr {
        Expr::Identifier { name, .. } => read(name, bound),
        Expr::Assign { name, value, .. } => {
            read(name, bound);
            collect_free_names(value, bound, free);
        }
        Expr::Block { expressions, .. } => {
            // A `def` may be called above the line it is on.
            bound.extend(
                expressions
                    .iter()
                    .filter_map(|expression| match expression {
                        Expr::DefDecl { name, .. } => Some(name.as_str()),
                        _ => None,
                    }),
            );
            for expression in expressions {
                collect_free_names(expression, bound, free);
                if let Expr::VarDecl { name, .. } = expression {
                    bound.push(name);
                }
            }
        }
        Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } => {
            bound.extend(expr.parameters().iter().map(String::as_str));
            collect_free_names(body, bound, free);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            collect_free_names(iterable, bound, free);
            bound.push(binding);
            collect_free_names(body, bound, free);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            collect_free_names(scrutinee, bound, free);
            for arm in arms {
                collect_pattern_names(&arm.pattern, bound);
                for part in arm.guard.iter().chain([&arm.body]) {
                    collect_free_names(part, bound, free);
                }
                bound.truncate(depth);
            }
        }
        other => {
            for child in children(other) {
                collect_free_names(child, bound, free);
            }
        }
    }
    bound.truncate(depth);
}

fn collect_pattern_names<'a>(pattern: &'a Pattern, out: &mut Vec<&'a str>) {
    match pattern {
        Pattern::Variable { name, .. } => out.push(name),
        Pattern::Constructor { args, .. } => {
            for arg in args {
                collect_pattern_names(arg, out);
            }
        }
        Pattern::Field { value, .. } => collect_pattern_names(value, out),
        _ => {}
    }
}

fn make_parameters_unique(
    params: &mut [String],
    body: &mut Expr,
    scope: &HashMap<String, String>,
    taken: &mut HashSet<String>,
) {
    let mut scope = scope.clone();
    for param in params {
        bind(param, &mut scope, taken);
    }
    make_names_unique(body, &scope, taken);
}

fn bind(name: &mut String, scope: &mut HashMap<String, String>, taken: &mut HashSet<String>) {
    let original = name.clone();
    let mut copy = 2;
    while !taken.insert(name.clone()) {
        *name = klassic_syntax::another_name(&original, copy);
        copy += 1;
    }
    scope.insert(original, name.clone());
}

fn bind_pattern(
    pattern: &mut Pattern,
    scope: &mut HashMap<String, String>,
    taken: &mut HashSet<String>,
) {
    match pattern {
        Pattern::Variable { name, .. } => bind(name, scope, taken),
        Pattern::Constructor { args, .. } => {
            for arg in args {
                bind_pattern(arg, scope, taken);
            }
        }
        Pattern::Field { value, .. } => bind_pattern(value, scope, taken),
        _ => {}
    }
}

/// Give each binding inside `expr` a name that is not in `taken`, and add it
/// there. Code can then move between scopes without one variable standing in
/// for another. `scope` holds the names already changed around `expr`.
pub(crate) fn make_names_unique(
    expr: &mut Expr,
    scope: &HashMap<String, String>,
    taken: &mut HashSet<String>,
) {
    match expr {
        Expr::Identifier { name, .. } => {
            if let Some(unique) = scope.get(name) {
                name.clone_from(unique);
            }
        }
        Expr::Assign { name, value, .. } => {
            if let Some(unique) = scope.get(name) {
                name.clone_from(unique);
            }
            make_names_unique(value, scope, taken);
        }
        Expr::Block { expressions, .. } => {
            let mut scope = scope.clone();
            // A `def` may be called above the line it is on.
            for expression in expressions.iter_mut() {
                if let Expr::DefDecl { name, .. } = expression {
                    bind(name, &mut scope, taken);
                }
            }
            for expression in expressions {
                make_names_unique(expression, &scope, taken);
                if let Expr::VarDecl { name, .. } = expression {
                    bind(name, &mut scope, taken);
                }
            }
        }
        Expr::DefDecl { details, body, .. } => {
            make_parameters_unique(&mut details.params, body, scope, taken);
        }
        Expr::Lambda { params, body, .. } => {
            make_parameters_unique(params, body, scope, taken);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            make_names_unique(iterable, scope, taken);
            let mut scope = scope.clone();
            bind(binding, &mut scope, taken);
            make_names_unique(body, &scope, taken);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            make_names_unique(scrutinee, scope, taken);
            for arm in arms {
                let mut scope = scope.clone();
                bind_pattern(&mut arm.pattern, &mut scope, taken);
                if let Some(guard) = &mut arm.guard {
                    make_names_unique(guard, &scope, taken);
                }
                make_names_unique(&mut arm.body, &scope, taken);
            }
        }
        other => {
            other.for_each_child_mut(&mut |child| make_names_unique(child, scope, taken));
        }
    }
}

/// The children of an expression, found without a list of them in memory: the
/// program is walked many times.
pub(crate) struct Children<'a> {
    first: [Option<&'a Expr>; 3],
    next: usize,
    slice: std::slice::Iter<'a, Expr>,
    /// The children of what few expressions are.
    others: std::vec::IntoIter<&'a Expr>,
}

impl<'a> Iterator for Children<'a> {
    type Item = &'a Expr;

    fn next(&mut self) -> Option<&'a Expr> {
        if let Some(Some(child)) = self.first.get(self.next) {
            self.next += 1;
            return Some(child);
        }
        self.slice.next().or_else(|| self.others.next())
    }
}

/// The children of an expression.
pub(crate) fn children(expr: &Expr) -> Children<'_> {
    let mut first = [None; 3];
    let mut slice: &[Expr] = &[];
    let mut others = Vec::new();
    match expr {
        Expr::Block { expressions, .. } => slice = expressions,
        Expr::Call {
            callee, arguments, ..
        } => {
            first[0] = Some(callee.as_ref());
            slice = arguments;
        }
        Expr::Binary { lhs, rhs, .. } => {
            first = [Some(lhs.as_ref()), Some(rhs.as_ref()), None];
        }
        Expr::Unary { expr, .. } => first[0] = Some(expr.as_ref()),
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            first = [
                Some(condition.as_ref()),
                Some(then_branch.as_ref()),
                else_branch.as_deref(),
            ];
        }
        Expr::While {
            condition, body, ..
        } => first = [Some(condition.as_ref()), Some(body.as_ref()), None],
        Expr::Foreach { iterable, body, .. } => {
            first = [Some(iterable.as_ref()), Some(body.as_ref()), None];
        }
        Expr::VarDecl { value, .. }
        | Expr::Assign { value, .. }
        | Expr::NamedArgument { value, .. }
        | Expr::Lambda { body: value, .. }
        | Expr::DefDecl { body: value, .. }
        | Expr::ExitTarget { body: value, .. }
        | Expr::Exit { value, .. }
        | Expr::FieldAccess { target: value, .. } => first[0] = Some(value.as_ref()),
        Expr::Cleanup { body, cleanup, .. } => {
            first = [Some(body.as_ref()), Some(cleanup.as_ref()), None];
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            first[0] = Some(scrutinee.as_ref());
            others.extend(
                arms.iter()
                    .flat_map(|arm| arm.guard.iter().chain([&arm.body])),
            );
        }
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
            slice = elements;
        }
        Expr::RecordConstructor { arguments, .. } => slice = arguments,
        Expr::RecordLiteral { fields, .. } => others.extend(fields.iter().map(|(_, value)| value)),
        Expr::MapLiteral { entries, .. } => {
            others.extend(entries.iter().flat_map(|(key, value)| [key, value]));
        }
        Expr::InstanceDeclaration { methods, .. } => slice = methods,
        Expr::ExtensionDeclaration { methods, .. } => slice = methods,
        Expr::StringInterpolation { parts, .. } => {
            others.extend(parts.iter().filter_map(|part| match part {
                StringPart::Interpolation(hole) => Some(hole.as_ref()),
                StringPart::Literal(_) => None,
            }));
        }
        // Declarations and literals with nothing to walk. Listed rather than
        // caught by a wildcard, so a new kind of expression is a compile error
        // here instead of a silently unchecked one.
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::Identifier { .. }
        | Expr::CompiledBinding { .. }
        | Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::TheoremDeclaration { .. }
        | Expr::AxiomDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::PegRuleBlock { .. } => {}
    }
    Children {
        first,
        next: 0,
        slice: slice.iter(),
        others: others.into_iter(),
    }
}

/// Rebuild an expression with each child mapped, for the shapes a
/// pass does not handle itself.
pub(crate) fn map_children(expr: Expr, f: &mut impl FnMut(Expr) -> Expr) -> Expr {
    match expr {
        Expr::Block { expressions, span } => Expr::Block {
            expressions: expressions.into_iter().map(&mut *f).collect(),
            span,
        },
        Expr::Binary { lhs, op, rhs, span } => Expr::Binary {
            lhs: Box::new(f(*lhs)),
            op,
            rhs: Box::new(f(*rhs)),
            span,
        },
        Expr::Unary { op, expr, span } => Expr::Unary {
            op,
            expr: Box::new(f(*expr)),
            span,
        },
        Expr::If {
            condition,
            then_branch,
            else_branch,
            span,
        } => Expr::If {
            condition: Box::new(f(*condition)),
            then_branch: Box::new(f(*then_branch)),
            else_branch: else_branch.map(|branch| Box::new(f(*branch))),
            span,
        },
        Expr::While {
            condition,
            body,
            span,
        } => Expr::While {
            condition: Box::new(f(*condition)),
            body: Box::new(f(*body)),
            span,
        },
        Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        } => Expr::Foreach {
            binding,
            iterable: Box::new(f(*iterable)),
            body: Box::new(f(*body)),
            span,
        },
        Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            span,
        } => Expr::VarDecl {
            mutable,
            name,
            annotation,
            value: Box::new(f(*value)),
            span,
        },
        Expr::Assign { name, value, span } => Expr::Assign {
            name,
            value: Box::new(f(*value)),
            span,
        },
        Expr::NamedArgument { name, value, span } => Expr::NamedArgument {
            name,
            value: Box::new(f(*value)),
            span,
        },
        Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
            kind,
            body: Box::new(f(*body)),
            span,
        },
        Expr::Exit { kind, value, span } => Expr::Exit {
            kind,
            value: Box::new(f(*value)),
            span,
        },
        Expr::Cleanup {
            using,
            body,
            cleanup,
            span,
        } => Expr::Cleanup {
            using,
            body: Box::new(f(*body)),
            cleanup: Box::new(f(*cleanup)),
            span,
        },
        Expr::Match {
            scrutinee,
            arms,
            span,
        } => Expr::Match {
            scrutinee: Box::new(f(*scrutinee)),
            arms: arms
                .into_iter()
                .map(|arm| MatchArm {
                    pattern: arm.pattern,
                    guard: arm.guard,
                    body: f(arm.body),
                    span: arm.span,
                })
                .collect(),
            span,
        },
        Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        } => Expr::Call {
            type_args,
            callee: Box::new(f(*callee)),
            arguments: arguments.into_iter().map(&mut *f).collect(),
            span,
        },
        Expr::FieldAccess {
            target,
            field,
            span,
        } => Expr::FieldAccess {
            target: Box::new(f(*target)),
            field,
            span,
        },
        Expr::RecordConstructor {
            name,
            arguments,
            span,
        } => Expr::RecordConstructor {
            name,
            arguments: arguments.into_iter().map(&mut *f).collect(),
            span,
        },
        Expr::RecordLiteral { fields, span } => Expr::RecordLiteral {
            fields: fields
                .into_iter()
                .map(|(name, value)| (name, f(value)))
                .collect(),
            span,
        },
        Expr::MapLiteral { entries, span } => Expr::MapLiteral {
            entries: entries
                .into_iter()
                .map(|(key, value)| (f(key), f(value)))
                .collect(),
            span,
        },
        Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        } => Expr::Lambda {
            params,
            param_annotations,
            body: Box::new(f(*body)),
            span,
        },
        Expr::ListLiteral { elements, span } => Expr::ListLiteral {
            elements: elements.into_iter().map(&mut *f).collect(),
            span,
        },
        Expr::SetLiteral { elements, span } => Expr::SetLiteral {
            elements: elements.into_iter().map(&mut *f).collect(),
            span,
        },
        Expr::StringInterpolation { parts, span } => Expr::StringInterpolation {
            parts: parts
                .into_iter()
                .map(|part| match part {
                    StringPart::Interpolation(hole) => {
                        StringPart::Interpolation(Box::new(f(*hole)))
                    }
                    literal => literal,
                })
                .collect(),
            span,
        },
        other => other,
    }
}
