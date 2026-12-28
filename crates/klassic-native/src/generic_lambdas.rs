//! `val same = (x) => x` used at a `UInt8` and at a `String`.
//!
//! The generator expands the body of such a function for the kinds of values
//! it can tell apart, and the numeric types other than `Int` and `Double` are
//! not among them. A `def` gets a copy for each of these types in
//! `monomorphize.rs`; this does the same for a variable that holds a lambda:
//!
//! ```text
//! val same__at_0: (UInt8) => UInt8 = (x: UInt8) => x
//! val same = (x) => x
//! ```
//!
//! So do uses with a type that has its own operators, as in
//! `val add = (a, b) => a + b`.

use klassic_span::Span;
use klassic_span::collections::{HashMap, HashSet};
use klassic_syntax::{Expr, TypeAnnotation};
use klassic_types::{FunctionUse, ProgramUses, WrittenInstances};

use crate::monomorphize::{Site, instantiate_annotations, rename_free, walk};

/// The uses of each name, by place and in the order of the program. A lambda
/// that was copied reads other functions at one place in every copy, so that
/// a place can have uses of several types.
type Uses<'a> = HashMap<&'a str, HashMap<Place, Vec<&'a FunctionUse>>>;

/// The top-level `def` around a reference, and its span.
type Place = (Option<String>, usize, usize);

/// Between the name of a lambda and the number of its copy.
const COPY: &str = "__at_";

/// Make the copies that `uses` asks for, or answer `None` if there are none.
pub(crate) fn copy_for_sized_types(
    expr: &Expr,
    uses: &ProgramUses,
    own_operators: bool,
    next_id: &mut usize,
) -> Option<Expr> {
    let needs_copy =
        |usage: &FunctionUse| usage.generic_at_sized_type || own_operators && usage.open_methods;
    let sized: HashSet<&str> = uses
        .functions
        .iter()
        .filter(|usage| needs_copy(usage))
        .map(|usage| written_name(&usage.name))
        .collect();
    if sized.is_empty() {
        return None;
    }
    let mut wanted: Uses = HashMap::default();
    for usage in &uses.functions {
        if sized.contains(written_name(&usage.name)) {
            let places = wanted.entry(usage.name.as_str()).or_default();
            let place = (
                usage.enclosing_def.clone(),
                usage.span.start,
                usage.span.end,
            );
            places.entry(place).or_default().push(usage);
        }
    }
    // Most programs hold no such lambda, and need not be copied to see that.
    if !holds_wanted(expr, &wanted) {
        return None;
    }
    let mut copier = Copier {
        wanted,
        own_operators,
        next_id,
        copied: false,
    };
    let mut expr = expr.clone();
    let Expr::Block { expressions, .. } = &mut expr else {
        return None;
    };
    copier.copy_in(expressions, None, true);
    for expression in expressions {
        let enclosing = match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            // Uses in there are not known by the place alone.
            Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. } => continue,
            _ => None,
        };
        copier.visit(expression, enclosing.as_deref());
    }
    copier.copied.then_some(expr)
}

/// Whether a variable somewhere in `expr` holds a lambda that `wanted` names.
fn holds_wanted(expr: &Expr, wanted: &Uses) -> bool {
    if held_lambda(expr).is_some_and(|name| wanted.contains_key(name)) {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |child| found = found || holds_wanted(child, wanted));
    found
}

/// The name in the program of a lambda that may be a copy.
fn written_name(name: &str) -> &str {
    name.split_once(COPY).map_or(name, |(written, _)| written)
}

/// Whether two uses are of the same type.
fn same_type(a: &FunctionUse, b: &FunctionUse) -> bool {
    a.params == b.params && a.result == b.result
}

/// Call `f` with each reference to the variable `name` that `expressions[at]`
/// declares, and with the `def` around it. Answers whether an extension or an
/// instance, whose uses are not known by their places, may have more.
fn for_each_reference(
    expressions: &mut [Expr],
    at: usize,
    name: &str,
    enclosing: Option<&str>,
    program: bool,
    f: &mut dyn FnMut(&mut String, Place),
) -> bool {
    let mut others = false;
    // The variables of the program itself are read by all of its functions,
    // also by those above.
    let first = if program { 0 } else { at + 1 };
    for (index, expression) in expressions.iter_mut().enumerate().skip(first) {
        if index == at {
            continue;
        }
        let own = match expression {
            Expr::DefDecl { name, .. } if program => Some(name.clone()),
            Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. } => {
                others = true;
                continue;
            }
            _ => None,
        };
        let enclosing = own.or(enclosing.map(str::to_owned));
        walk(expression, &HashSet::default(), &mut |site, locals| {
            if let Site::Reference { name: read, span } = site
                && *read == name
                && !locals.contains(name)
            {
                f(read, (enclosing.clone(), span.start, span.end));
            }
        });
        // From here on the name is that of another one.
        if index > at
            && matches!(expression,
                Expr::VarDecl { name: next, .. } | Expr::DefDecl { name: next, .. }
                    if *next == name)
        {
            break;
        }
    }
    others
}

struct Copier<'a, 'b> {
    wanted: Uses<'a>,
    /// Whether functions are used at types with their own operators.
    own_operators: bool,
    next_id: &'b mut usize,
    copied: bool,
}

impl Copier<'_, '_> {
    fn visit(&mut self, expr: &mut Expr, enclosing: Option<&str>) {
        if let Expr::Block { expressions, .. } = expr {
            self.copy_in(expressions, enclosing, false);
        }
        expr.for_each_child_mut(&mut |child| self.visit(child, enclosing));
    }

    /// Copy the lambdas that variables of this block hold.
    fn copy_in(&mut self, expressions: &mut Vec<Expr>, enclosing: Option<&str>, program: bool) {
        let mut at = 0;
        while at < expressions.len() {
            let held = held_lambda(&expressions[at]).map(str::to_owned);
            let Some((name, places)) =
                held.and_then(|name| Some((name.clone(), self.wanted.get(name.as_str())?)))
            else {
                at += 1;
                continue;
            };
            let mut found: HashMap<Place, usize> = HashMap::default();
            let mut others = for_each_reference(
                expressions,
                at,
                &name,
                enclosing,
                program,
                &mut |_, place| *found.entry(place).or_default() += 1,
            );
            // With a copy for one of its uses it gets one for the others as well,
            // and so do the lambdas that were one with it before the function
            // around them was copied: what stays without types has uses that are
            // not known, at the places of those that are.
            let needed = name.contains(COPY)
                || found.keys().any(|place| {
                    let uses = places.get(place).map_or(&[][..], Vec::as_slice);
                    uses.iter().any(|usage| {
                        usage.generic_at_sized_type || self.own_operators && usage.open_methods
                    })
                });
            let mut copies: Vec<(&FunctionUse, String)> = Vec::new();
            let mut seen: HashMap<Place, usize> = HashMap::default();
            let next_id = &mut *self.next_id;
            for_each_reference(
                expressions,
                at,
                &name,
                enclosing,
                program,
                &mut |read, place| {
                    let uses = places.get(&place).map_or(&[][..], Vec::as_slice);
                    let count = found[&place];
                    let index = seen.entry(place).or_default();
                    let usage = match uses {
                        [first, rest @ ..] if rest.iter().all(|usage| same_type(first, usage)) => {
                            Some(*first)
                        }
                        _ if uses.len() == count => Some(uses[*index]),
                        _ => None,
                    };
                    *index += 1;
                    let Some(usage) = usage.filter(|_| needed) else {
                        others = true;
                        return;
                    };
                    let known = copies.iter().find(|(copy, _)| same_type(copy, usage));
                    *read = match known {
                        Some((_, copy)) => copy.clone(),
                        None => {
                            let copy = format!("{name}{COPY}{next_id}");
                            *next_id += 1;
                            copies.push((usage, copy.clone()));
                            copy
                        }
                    };
                },
            );
            if copies.is_empty() {
                at += 1;
                continue;
            }
            self.copied = true;
            let original = expressions[at].clone();
            if !others {
                expressions.remove(at);
            }
            let made = copies.len();
            for (index, (usage, copy)) in copies.into_iter().enumerate() {
                let declaration = self.copy(&original, usage, copy);
                expressions.insert(at + index, declaration);
            }
            at += made + usize::from(others);
        }
    }

    fn copy(&mut self, original: &Expr, usage: &FunctionUse, copy: String) -> Expr {
        let mut declaration = original.clone();
        let Expr::VarDecl {
            name,
            annotation,
            value,
            span,
            ..
        } = &mut declaration
        else {
            unreachable!("`held_lambda` found a variable")
        };
        *name = copy;
        let written = |text: &str, span: Span| TypeAnnotation {
            text: text.to_owned(),
            span,
        };
        if !usage.result_unknown {
            let text = format!("({}) => {}", usage.params.join(", "), usage.result);
            *annotation = Some(written(&text, *span).into());
        }
        let mut instances = WrittenInstances::new(&[]);
        if let Expr::Lambda {
            param_annotations,
            span,
            ..
        } = value.as_mut()
        {
            for (annotation, text) in param_annotations.iter_mut().zip(&usage.params) {
                if let Some(annotation) = annotation {
                    instances.add(&annotation.text, text);
                }
                *annotation = Some(written(text, *span));
            }
        }
        instantiate_annotations(value, &[], &instances);
        self.rename_inner(value);
        declaration
    }

    /// The uses are known by name and place, and what the lambda declares is
    /// now at one place in every copy: give it names of its own.
    fn rename_inner(&mut self, expr: &mut Expr) {
        if let Expr::Block { expressions, .. } = expr {
            for at in 0..expressions.len() {
                let Some(name) = held_lambda(&expressions[at]).map(str::to_owned) else {
                    continue;
                };
                let fresh = format!("{name}{COPY}{}", *self.next_id);
                *self.next_id += 1;
                if let Expr::VarDecl { name, .. } = &mut expressions[at] {
                    *name = fresh.clone();
                }
                for expression in &mut expressions[at + 1..] {
                    rename_free(expression, &name, &fresh, &HashSet::default());
                    if matches!(expression,
                        Expr::VarDecl { name: next, .. } | Expr::DefDecl { name: next, .. }
                            if *next == name)
                    {
                        break;
                    }
                }
            }
        }
        expr.for_each_child_mut(&mut |child| self.rename_inner(child));
    }
}

/// The name of the variable `expr` declares, if it always holds one lambda
/// whose type is left to its uses.
fn held_lambda(expr: &Expr) -> Option<&str> {
    match expr {
        Expr::VarDecl {
            mutable: false,
            name,
            annotation: None,
            value,
            ..
        } if matches!(value.as_ref(), Expr::Lambda { .. }) => Some(name),
        _ => None,
    }
}
