//! Specialize recursive generic functions per concrete use.
//!
//! The x86_64 backend compiles a generic (or partly unannotated) function by
//! expanding it at each call site, which a recursive function cannot allow.
//! When the type checker can tell the concrete types a recursive function is
//! called at, this pass gives each distinct use its own copy with those types
//! written in as annotations, so the backend compiles it once as an ordinary
//! monomorphic function. `def filter(xs: List<'a>, p: ('a) => Boolean)`
//! called on a `List<Int>` becomes a separate
//! `def filter__at_0(xs: List<Int>, p: (Int) => Boolean): List<Int>`, its
//! recursive calls renamed to match.
//!
//! A generic function used at a numeric type other than `Int` and `Double`
//! gets a copy too, recursive or not: which arithmetic a body needs follows
//! from its types, and the backends only tell those two apart.
//!
//! The pass runs a few rounds, because a specialized body can itself call
//! another recursive generic function at concrete types only once it exists.
//! Anything it cannot make concrete is left alone, so the backend reports it
//! exactly as before.

use std::cell::OnceCell;

use klassic_span::collections::{HashMap, HashSet};

use crate::expr_walk::assigned_by_functions;
use crate::generator::function_type_parts;
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{DefDetails, Expr, MatchArm, Pattern, StringPart, TypeAnnotation};
use klassic_types::{CheckedProgram, FunctionUse, ProgramUses, WrittenInstances, numeric};

use crate::generic_lambdas::copy_for_sized_types;

/// A round reaches one call deeper into generic functions that call generic
/// functions, so this bounds that nesting, not the size of the program.
const MAX_ROUNDS: usize = 16;

/// A program on its way through the passes. Checking a large one takes longer
/// than everything else here, so what a check found out is kept until a pass
/// changes the program.
// There is one of them at a time.
#[allow(clippy::large_enum_variant)]
pub(crate) enum Program {
    Unchecked(Expr, klassic_types::LoweringInputs),
    Checked(CheckedProgram),
}

impl Program {
    fn expr(&self) -> &Expr {
        match self {
            Self::Unchecked(expr, _) => expr,
            Self::Checked(checked) => checked.expr(),
        }
    }

    fn inputs(&self) -> klassic_types::LoweringInputs {
        match self {
            Self::Unchecked(_, inputs) => inputs.clone(),
            Self::Checked(checked) => checked.lowering_inputs(),
        }
    }

    fn check(self) -> Result<CheckedProgram, Box<(Expr, Diagnostic)>> {
        match self {
            Self::Unchecked(expr, inputs) => inputs.check(expr),
            Self::Checked(checked) => Ok(checked),
        }
    }

    /// The program a pass made of this one, or this one if the pass changed
    /// nothing or its result has type errors.
    fn rewritten(self, pass: impl FnOnce(&Expr) -> Option<Expr>) -> Self {
        match pass(self.expr()).map(|expr| self.inputs().check(expr)) {
            Some(Ok(checked)) => Self::Checked(checked),
            Some(Err(_)) | None => self,
        }
    }
}

/// Give every recursive curried function a companion that takes all of its
/// arguments at once. `def fold(xs) = (z) => (f) => ... fold(tail(xs))(...)(f)`
/// builds two closures per step, which a backend that compiles a function
/// value where it is called cannot express; `fold__uncurried(xs, z, f)` is an
/// ordinary recursive function. Calls that pass every argument go to the
/// companion, and the curried definition stays for the others.
fn uncurry_recursive_functions(expr: &Expr) -> Option<Expr> {
    let Expr::Block { expressions, .. } = expr else {
        return None;
    };
    let mut arities: HashMap<String, usize> = HashMap::default();
    for expression in expressions {
        if let Some((curried, _)) = uncurry(expression)
            && let Expr::DefDecl { name, .. } = &curried
        {
            let groups = curried_params(expression).len();
            arities.insert(name.clone(), groups);
        }
    }
    if arities.is_empty() {
        return None;
    }
    let mut out = Vec::with_capacity(expressions.len() + arities.len());
    for expression in expressions {
        match uncurry(expression) {
            Some((curried, companion)) => out.extend([companion, curried]),
            None => out.push(expression.clone()),
        }
    }
    let mut rewritten = Expr::Block {
        expressions: out,
        span: expr.span(),
    };
    walk(&mut rewritten, &HashSet::default(), &mut |site, locals| {
        let Site::Call { call } = site else {
            return;
        };
        let mut groups = 1;
        let mut root: &Expr = match call {
            Expr::Call { callee, .. } => callee,
            _ => return,
        };
        while let Expr::Call { callee, .. } = root {
            groups += 1;
            root = callee;
        }
        let Expr::Identifier { name, span } = root else {
            return;
        };
        if locals.contains(name) || arities.get(name) != Some(&groups) {
            return;
        }
        let root = Expr::Identifier {
            name: format!("{name}{UNCURRIED}"),
            span: *span,
        };
        let call_span = call.span();
        let mut arguments = Vec::new();
        let mut current = std::mem::replace(call, Expr::Unit { span: call_span });
        while let Expr::Call {
            callee,
            arguments: group,
            ..
        } = current
        {
            arguments.splice(0..0, group);
            current = *callee;
        }
        *call = Expr::Call {
            type_args: Default::default(),
            callee: Box::new(root),
            arguments,
            span: call_span,
        };
    });
    Some(rewritten)
}

const UNCURRIED: &str = "__uncurried";

/// The parameter lists of `def f(a) = (b) => (c) => ...`, outermost first.
fn curried_params(def: &Expr) -> Vec<&[String]> {
    let Expr::DefDecl { body, details, .. } = def else {
        return Vec::new();
    };
    let params = &details.params;
    let mut groups = vec![params.as_slice()];
    let mut current = body.as_ref();
    while let Expr::Lambda { params, body, .. } = current {
        groups.push(params);
        current = body;
    }
    groups
}

/// `def` with its body handed to its companion, and that companion.
fn uncurry(def: &Expr) -> Option<(Expr, Expr)> {
    let Expr::DefDecl {
        name,
        details,
        body,
        span,
        ..
    } = def
    else {
        return None;
    };
    let DefDetails {
        type_params,
        constraints,
        param_annotations,
        ..
    } = &**details;
    let groups = curried_params(def);
    let params: Vec<String> = groups.iter().copied().flatten().cloned().collect();
    let locals: HashSet<String> = params.iter().cloned().collect();
    if groups.len() < 2 || locals.len() != params.len() || !refers_to(body, name, &locals) {
        return None;
    }
    let mut annotations = param_annotations.clone();
    let mut curried = def.clone();
    let Expr::DefDecl {
        body: curried_body, ..
    } = &mut curried
    else {
        return None;
    };
    let mut innermost = curried_body.as_mut();
    while let Expr::Lambda {
        param_annotations,
        body,
        ..
    } = innermost
    {
        annotations.extend(param_annotations.iter().cloned());
        innermost = body;
    }
    let call = Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::Identifier {
            name: format!("{name}{UNCURRIED}"),
            span: *span,
        }),
        arguments: params
            .iter()
            .map(|param| Expr::Identifier {
                name: param.clone(),
                span: *span,
            })
            .collect(),
        span: *span,
    };
    let body = std::mem::replace(innermost, call);
    let companion = Expr::DefDecl {
        name: format!("{name}{UNCURRIED}"),
        details: Box::new(DefDetails {
            operator: false,
            evidence_owner: None,
            deprecated: None,
            test: false,
            type_params: type_params.clone(),
            constraints: constraints.clone(),
            params,
            param_annotations: annotations,
            return_annotation: None,
        }),
        body: Box::new(body),
        span: *span,
    };
    Some((curried, companion))
}

/// Turn a checked program into the one the backends compile: generic
/// functions copied where they have to be, and every numeric type expressed
/// through `Int` and `Double` (see `klassic_types::numeric`).
pub(crate) fn specialize_and_lower_numerics(
    mut checked: CheckedProgram,
    published_methods: &[klassic_span::Span],
) -> Result<Expr, Diagnostic> {
    checked.annotate(numeric::quote_variables);
    let program = annotate_variables(Program::Checked(checked), Annotate::AroundLocalFunctions)
        .rewritten(crate::local_functions::lift_local_functions)
        .rewritten(crate::function_values::expand_function_makers)
        .rewritten(uncurry_recursive_functions);
    // Apply annotation, lifting and uncurrying before materializing methods,
    // in the same order as dispatch driven by a downstream call.
    let program = if published_methods.is_empty() {
        program
    } else {
        Program::Checked(
            program
                .check()
                .map_err(|failed| failed.1)?
                .with_exported_methods(published_methods)?,
        )
    };
    let program = specialize_generic_functions(program);
    let program = annotate_variables(program, Annotate::MutableCollections);
    let checked = program.check().map_err(|failed| failed.1)?;
    let uses = checked.uses(false);
    let resolved = match checked.expr() {
        Expr::Block { expressions, .. } => resolved_methods(&extension_methods(expressions)),
        _ => HashSet::default(),
    };
    let mut declared = HashSet::default();
    collect_declared(checked.expr(), &mut declared);
    let start_values = start_value_types(&uses);
    let unsupported = uses
        .functions
        .iter()
        .any(|usage| usage.generic_at_sized_type && declared.contains(&usage.name));
    let checked = if unsupported || !start_values.is_empty() {
        let mut checked = checked;
        let holds = checked.declare_values(|expr, declare| {
            numeric::mark_unsupported_uses(expr, &uses.functions, &declared);
            annotate_start_values(expr, &start_values, declare);
        });
        if holds && !unsupported {
            checked
        } else {
            checked
                .lowering_inputs()
                .check(checked.into_expr())
                .map_err(|failed| failed.1)?
        }
    } else {
        checked
    };
    let mut expr = checked.lower();
    drop_methods(&mut expr, &resolved);
    Ok(expr)
}

/// The builtins that make an array.
const ARRAY_MAKERS: [&str; 3] = ["Array#new", "Array#empty", "Array#fromList"];

const FOLD: &str = "foldLeft";

/// Turn `Array#empty()` into `{ val $new: Array<Int> = Array#empty(); $new }`,
/// and likewise the other ways to make an array: what is put into it later
/// can say more about the element type than what it starts with. The same goes
/// for the start value of a `foldLeft` that builds up a function.
fn annotate_start_values(
    expr: &mut Expr,
    types: &StartValueTypes,
    declare: &mut dyn FnMut(&mut Expr, bool, &str, Span),
) {
    fn visit(
        expr: &mut Expr,
        enclosing: Option<&str>,
        types: &StartValueTypes,
        declare: &mut dyn FnMut(&mut Expr, bool, &str, Span),
    ) {
        let own = match expr {
            Expr::DefDecl { name, .. } if enclosing.is_none() => Some(name.clone()),
            _ => None,
        };
        let enclosing = own.as_deref().or(enclosing);
        expr.for_each_child_mut(&mut |child| visit(child, enclosing, types, declare));
        let Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } = &mut *expr
        else {
            return;
        };
        let span = *span;
        let (callee, start) = match callee.as_ref() {
            Expr::Call { callee, .. } if matches!(callee.as_ref(), Expr::Identifier { .. }) => {
                (callee, arguments.first_mut())
            }
            Expr::FieldAccess { .. } => (&*callee, arguments.first_mut()),
            _ => (&*callee, None),
        };
        let (Expr::Identifier { name, span: at }
        | Expr::FieldAccess {
            field: name,
            span: at,
            ..
        }) = callee.as_ref()
        else {
            return;
        };
        if (name == FOLD) != start.is_some() {
            return;
        }
        let site = (
            enclosing.map(str::to_owned),
            name.clone(),
            (at.start, at.end),
        );
        let Some(Some(text)) = types.get(&site) else {
            return;
        };
        match start {
            Some(start) => declare(start, true, text, span),
            None => declare(expr, false, text, span),
        }
    }
    if !types.is_empty() {
        visit(expr, None, types, declare);
    }
}

/// What to write for the values `annotate_start_values` is about, by the place
/// of the call. A call that makes several types has none.
type StartValueTypes = HashMap<DeclarationSite, Option<String>>;

fn start_value_types(uses: &ProgramUses) -> StartValueTypes {
    let mut types: HashMap<DeclarationSite, Option<String>> = HashMap::default();
    for usage in uses.functions.iter().chain(&uses.methods) {
        let made = if ARRAY_MAKERS.contains(&usage.name.as_str()) {
            usage.result.clone()
        } else if usage.name == FOLD
            && let Some(start) = match usage.params.as_slice() {
                // `foldLeft(xs)` takes the start value next, the method has
                // it behind the receiver.
                [_] => function_type_parts(&usage.result).map(|(start, _)| start.concat()),
                [_, start, _] => Some(start.clone()),
                _ => None,
            }
            && start.contains("=>")
        {
            start
        } else {
            continue;
        };
        let site = (
            usage.enclosing_def.clone(),
            usage.name.clone(),
            (usage.span.start, usage.span.end),
        );
        types
            .entry(site)
            .and_modify(|known| {
                if known.as_ref() != Some(&made) {
                    *known = None;
                }
            })
            .or_insert(Some(made.clone()));
    }
    types
}

/// The names declared outside functions. One declared inside a function can be
/// that of a builtin, which it hides there and nowhere else.
fn collect_declared(expr: &Expr, out: &mut HashSet<String>) {
    match expr {
        Expr::DefDecl { name, .. } => {
            out.insert(name.clone());
            return;
        }
        Expr::VarDecl { name, .. } => {
            out.insert(name.clone());
        }
        // A method is not in scope by its name alone.
        Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. } => return,
        _ => {}
    }
    expr.for_each_child(&mut |child| collect_declared(child, out));
}

/// Specialize the generic functions in `expr` that need it. Leaves `expr`
/// unchanged when nothing applies, or when the specialized program would not
/// type-check (a polymorphically recursive function, for example), so the
/// original diagnostic stands.
fn specialize_generic_functions(program: Program) -> Program {
    let mut next_id = 0usize;
    let mut copies = Copies::default();
    let known = specialize_with(program, false, &mut next_id, &mut copies);
    // The same for uses with a type that nothing in the program decides.
    specialize_with(known, true, &mut next_id, &mut copies)
}

fn specialize_with(
    program: Program,
    defaults: bool,
    next_id: &mut usize,
    copies: &mut Copies,
) -> Program {
    let inputs = program.inputs();
    let mut original = None;
    let mut current = program;
    let mut with_operators = false;
    for round in 0.. {
        let checked = match current.check() {
            Ok(checked) => checked,
            Err(failed) => return Program::Unchecked(original.unwrap_or(failed.0), inputs),
        };
        if round == MAX_ROUNDS {
            return Program::Checked(checked);
        }
        let uses = checked.uses(defaults);
        with_operators |= !checked.reached_operators().is_empty();
        let mut copied = true;
        let sized = copy_for_sized_types(checked.expr(), &uses, with_operators, next_id);
        let checked = match sized {
            None => match specialize_round(checked.expr(), &uses, copies) {
                Some(copies) if with_operators => {
                    let specialized = copies.put_into(checked.expr().clone());
                    Err((checked, specialized))
                }
                Some(copies) => {
                    original.get_or_insert_with(|| checked.expr().clone());
                    match checked.check_changed(copies.changed, copies.added) {
                        Ok(checked) => Ok(checked),
                        Err(failed) => {
                            return Program::Unchecked(original.unwrap_or(failed.0), inputs);
                        }
                    }
                }
                None => {
                    copied = false;
                    Ok(checked)
                }
            },
            Some(specialized) => Err((checked, specialized)),
        };
        let checked = match checked {
            Ok(checked) => checked,
            Err((checked, mut specialized)) => {
                original.get_or_insert(checked.into_expr());
                // The operators in a copy can stand for methods, now that it has types.
                let arranged = if with_operators {
                    klassic_types::arrange_calls_up_to_error(&mut specialized)
                } else {
                    Ok(())
                };
                let checked = match arranged {
                    Ok(()) => inputs.check(specialized),
                    Err(problem) => Err(Box::new((specialized, problem))),
                };
                match checked {
                    Ok(checked) => checked,
                    Err(failed) => {
                        return Program::Unchecked(original.unwrap_or(failed.0), inputs);
                    }
                }
            }
        };
        // Extension and type class methods become plain functions, which the
        // next round can copy, once their receiver's type is concrete.
        current = match checked.resolve_dispatch(original.is_none()) {
            Ok(checked) if copied => Program::Checked(checked),
            Ok(checked) => return Program::Checked(checked),
            Err(dispatch) => {
                original = original.or(dispatch.before);
                match dispatch.after {
                    Ok(checked) => Program::Checked(checked),
                    Err(failed) => return Program::Unchecked(original.unwrap_or(failed.0), inputs),
                }
            }
        };
    }
    unreachable!("the last round returns")
}

/// Which variables get their type written into the declaration.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Annotate {
    /// Each `mutable` collection, generic enum or function. `mutable xs = []`
    /// does not say what the list holds, and a loop can read it above the
    /// assignment that does.
    MutableCollections,
    /// All in a declaration with local functions, which are passed what they
    /// read. Without a type for the parameter, `x >> 1` would take an `Int`.
    AroundLocalFunctions,
}

impl Annotate {
    fn wants(self, mutable: bool, annotation: &str) -> bool {
        match self {
            Self::MutableCollections => {
                mutable && (annotation.contains('<') || annotation.contains("=>"))
            }
            Self::AroundLocalFunctions => !annotation.contains("=>"),
        }
    }

    fn is_for(self, declaration: &Expr) -> bool {
        self == Self::MutableCollections || crate::local_functions::has_local_functions(declaration)
    }
}

/// Whether `expr` declares a variable without a type that `which` may want.
fn has_unannotated(expr: &Expr, which: Annotate) -> bool {
    if let Expr::VarDecl {
        mutable,
        annotation: None,
        ..
    } = expr
        && (*mutable || which == Annotate::AroundLocalFunctions)
    {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |child| found = found || has_unannotated(child, which));
    found
}

fn annotate_variables(program: Program, which: Annotate) -> Program {
    let Expr::Block { expressions, .. } = program.expr() else {
        return program;
    };
    let mut unannotated = false;
    for expression in expressions {
        if which.is_for(expression) {
            unannotated |= has_unannotated(expression, which);
        }
    }
    if !unannotated {
        return program;
    }
    let inputs = program.inputs();
    let mut checked = match program.check() {
        Ok(checked) => checked,
        Err(failed) => return Program::Unchecked(failed.0, inputs),
    };
    // A declaration checked at several types has none to write down.
    let mut settled: HashMap<DeclarationSite, Option<String>> = HashMap::default();
    for declared in checked.variable_types() {
        if !which.wants(declared.mutable, &declared.annotation) {
            continue;
        }
        let site = (
            declared.enclosing_def,
            declared.name,
            (declared.span.start, declared.span.end),
        );
        settled
            .entry(site)
            .and_modify(|known| {
                if known.as_ref() != Some(&declared.annotation) {
                    *known = None;
                }
            })
            .or_insert(Some(declared.annotation));
    }
    // The types are those the check found, so what it found stays true.
    checked.annotate(|expr| {
        let Expr::Block { expressions, .. } = expr else {
            return;
        };
        for expression in expressions {
            if !which.is_for(expression) {
                continue;
            }
            let enclosing = match expression {
                Expr::DefDecl { name, .. } => Some(name.clone()),
                _ => None,
            };
            walk(expression, &HashSet::default(), &mut |site, _locals| {
                if let Site::Declaration {
                    name,
                    span,
                    annotation: annotation @ None,
                    ..
                } = site
                    && let Some(Some(text)) =
                        settled.get(&(enclosing.clone(), name.to_string(), (span.start, span.end)))
                {
                    *annotation = Some(
                        TypeAnnotation {
                            text: text.clone(),
                            span,
                        }
                        .into(),
                    );
                }
            });
        }
    });
    Program::Checked(checked)
}

/// One round: find the candidates, specialize their concrete uses, and
/// return the rewritten program, or `None` when no use changed.
/// The copies made so far: which function, at which parameter types and, if
/// known, result type. A copy that comes to use its original at its own types,
/// as a class method that calls itself does, has to find itself here.
type InstanceKey = (String, Vec<String>, Option<String>, Option<String>);
type Copies = HashMap<InstanceKey, String>;

// Instance references survive independent compilation and reachability
// pruning. A worklist position has no meaning outside its current round.
fn instance_symbol(base: &str, key: &InstanceKey) -> String {
    let identity = postcard::to_allocvec(key).expect("instance names and types are strings");
    format!("{base}__at_{:032x}", xxhash_rust::xxh3::xxh3_128(&identity))
}

fn specialize_round(
    expr: &Expr,
    uses: &ProgramUses,
    specializations: &mut Copies,
) -> Option<Specialized> {
    let Expr::Block { expressions, .. } = expr else {
        return None;
    };
    let definitions = || {
        expressions
            .iter()
            .filter_map(|expression| match expression {
                Expr::DefDecl { name, .. } => Some((name.as_str(), expression)),
                _ => None,
            })
    };
    let used_at_sized_type: HashSet<&str> = uses
        .functions
        .iter()
        .filter(|usage| usage.generic_at_sized_type)
        .map(|usage| usage.name.as_str())
        .collect();
    // Worth a copy at a sized numeric type only.
    let sized_candidates: HashMap<&str, &Expr> = definitions()
        .filter(|(name, _)| used_at_sized_type.contains(name))
        .collect();
    let mut makers_and_class_methods = ARRAY_MAKERS.to_vec();
    let class_methods = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::TypeClassDeclaration { methods, .. } => Some(methods),
            _ => None,
        })
        .flatten()
        .map(|method| method.name.as_str());
    makers_and_class_methods.extend(class_methods);
    // Worth a copy at any concrete type: the type picks the instance whose
    // methods a function calls, itself or through others, or says how an array
    // is stored.
    let extensions: Vec<ExtensionMethod> = extension_methods(expressions);
    let mentioned = AllMentions::new(expressions, &extensions);
    // Or which of several methods is meant: `sum` of a `List<Int>` is not
    // that of a `List<Double>`.
    let mut type_users: HashMap<&str, &Expr> = HashMap::default();
    let mut type_methods: HashSet<&str> = overloaded_methods(&extensions);
    add_generic_callers(
        expressions,
        &extensions,
        &mentioned,
        &makers_and_class_methods,
        &mut type_users,
        &mut type_methods,
    );
    // Worth a copy when it answers with a function: a fold has to know the
    // type of the function it builds up.
    let mut folders: HashMap<&str, &Expr> = HashMap::default();
    let mut folding_methods: HashSet<&str> = HashSet::from_iter([FOLD]);
    add_generic_callers(
        expressions,
        &extensions,
        &mentioned,
        &[FOLD],
        &mut folders,
        &mut folding_methods,
    );
    let builds_function = |usage: &FunctionUse| usage.result.contains("=>");
    // What a method call means, and answers, depends on the receiver.
    let open: HashSet<&str> = uses
        .functions
        .iter()
        .filter(|usage| usage.open_methods)
        .map(|usage| usage.name.as_str())
        .collect();
    let mut candidates: HashMap<&str, &Expr> = definitions()
        .filter(|(name, definition)| {
            is_candidate(definition) || (open.contains(name) && is_specializable(definition))
        })
        .collect();
    let mut methods = type_methods.clone();
    candidates.extend(type_users.iter().map(|(name, def)| (*name, *def)));
    if candidates.is_empty()
        && sized_candidates.is_empty()
        && methods.is_empty()
        && !uses
            .functions
            .iter()
            .chain(&uses.methods)
            .any(builds_function)
    {
        return None;
    }
    add_generic_callers(
        expressions,
        &extensions,
        &mentioned,
        &[],
        &mut candidates,
        &mut methods,
    );

    // (enclosing def, span) -> specialized name. A use inside the
    // candidate's own body is its recursion and follows the copy instead.
    let mut renames = Renames::default();
    let mut order = UseOrder::of(expressions, uses);
    let mut new_defs: HashMap<String, Vec<Expr>> = HashMap::default();
    for usage in uses.functions.iter().filter(|usage| !usage.local) {
        let candidate = candidates.get(usage.name.as_str()).or_else(|| {
            sized_candidates
                .get(usage.name.as_str())
                .filter(|_| usage.generic_at_sized_type)
                .or_else(|| {
                    folders
                        .get(usage.name.as_str())
                        .filter(|_| builds_function(usage))
                })
        });
        let index = order.next(usage);
        let Some(original) = candidate else {
            continue;
        };
        // The arithmetic classes need no copy: the operators work on the
        // values as they are.
        if usage.constrained
            && !usage.generic_at_sized_type
            && !usage.open_methods
            && !type_users.contains_key(usage.name.as_str())
        {
            continue;
        }
        if usage.enclosing_def.as_deref() == Some(usage.name.as_str()) {
            continue;
        }
        if !use_needs_specialization(original, usage) {
            continue;
        }
        let key = (
            usage.name.clone(),
            usage.params.clone(),
            decided_result(usage).map(str::to_string),
            usage.evidence_owner.clone(),
        );
        let specialized_name = match specializations.get(&key) {
            Some(existing) => existing.clone(),
            None => {
                let fresh = instance_symbol(&usage.name, &key);
                let Some(copy) = specialize_def(
                    original,
                    &fresh,
                    &usage.params,
                    decided_result(usage),
                    usage.evidence_owner.as_ref(),
                ) else {
                    continue;
                };
                new_defs.entry(usage.name.clone()).or_default().push(copy);
                specializations.insert(key, fresh.clone());
                fresh
            }
        };
        renames.add(usage, index, specialized_name);
    }
    let mut method_copies = Vec::new();
    for usage in &uses.methods {
        let index = order.next(usage);
        let folds = builds_function(usage) && folding_methods.contains(usage.name.as_str());
        if (!methods.contains(usage.name.as_str()) && !folds)
            || (usage.constrained
                && !usage.generic_at_sized_type
                && !type_methods.contains(usage.name.as_str()))
        {
            continue;
        }
        let Some(method) = extension_method_for(&extensions, usage) else {
            continue;
        };
        let key = (
            format!(".{}", usage.name),
            usage.params.clone(),
            decided_result(usage).map(str::to_string),
            usage.evidence_owner.clone(),
        );
        let copy_name = match specializations.get(&key) {
            Some(existing) => existing.clone(),
            None => {
                let fresh = instance_symbol(&format!("__method_{}", usage.name), &key);
                let def = method.as_function();
                let Some(copy) = specialize_def(
                    &def,
                    &fresh,
                    &usage.params,
                    decided_result(usage),
                    usage.evidence_owner.as_ref(),
                ) else {
                    continue;
                };
                method_copies.push(copy);
                specializations.insert(key, fresh.clone());
                fresh
            }
        };
        renames.add(usage, index, copy_name);
    }
    renames.drop_conflicting();
    if renames.is_empty() {
        return None;
    }

    // A method's copy follows every definition: until it has been checked, an
    // unannotated function has one type, which a use above it would fix.
    let last_definition = expressions.iter().rposition(|expression| {
        matches!(
            expression,
            Expr::DefDecl { .. } | Expr::ExtensionDeclaration { .. }
        )
    });
    let mut out = Specialized::default();
    for (index, expression) in expressions.iter().enumerate() {
        let enclosing = match expression {
            Expr::DefDecl { name, .. } => Some(name.clone()),
            _ => None,
        };
        if renames.concerns(&enclosing) {
            let mut rewritten = expression.clone();
            let before = renames.done;
            rename_sites(&mut rewritten, &enclosing, &mut renames);
            if renames.done > before {
                out.changed.push((index, rewritten));
            }
        }
        if let Some(name) = &enclosing
            && let Some(copies) = new_defs.remove(name)
        {
            for mut copy in copies {
                // A copy's own uses of other candidates are renamed in the
                // next round, once the checker has seen the copy.
                let copy_name = match &copy {
                    Expr::DefDecl { name, .. } => Some(name.clone()),
                    _ => None,
                };
                rename_sites(&mut copy, &copy_name, &mut renames);
                out.added.push((index, copy));
            }
        }
        if Some(index) == last_definition {
            let copies = method_copies.drain(..);
            out.added.extend(copies.map(|copy| (index, copy)));
        }
    }
    Some(out)
}

/// What a round of `specialize_round` does to the expressions of a program, by
/// their places, in ascending order.
#[derive(Default)]
struct Specialized {
    /// What some expressions become.
    changed: Vec<(usize, Expr)>,
    /// Functions that go behind some.
    added: Vec<(usize, Expr)>,
}

impl Specialized {
    fn put_into(self, mut program: Expr) -> Expr {
        if let Expr::Block { expressions, .. } = &mut program {
            for (index, expression) in self.changed {
                expressions[index] = expression;
            }
            let mut added = self.added.into_iter().peekable();
            let before = std::mem::take(expressions);
            for (index, expression) in before.into_iter().enumerate() {
                expressions.push(expression);
                while let Some((_, copy)) = added.next_if(|(behind, _)| *behind == index) {
                    expressions.push(copy);
                }
            }
        }
        program
    }
}

/// Where a function or method is used: the top-level `def` around it and the
/// span of its name.
type UseSite = (Option<String>, (usize, usize));

/// Which of the uses at one place comes next. A lambda copied for several types
/// uses the same functions at the same places as its other copies do, at types
/// of its own. The check records them in the order of the program.
#[derive(Default)]
struct UseOrder {
    /// The number of uses met, for the places where the order tells them apart.
    met: HashMap<(UseSite, String), usize>,
}

impl UseOrder {
    fn of(expressions: &[Expr], uses: &ProgramUses) -> Self {
        let mut found: HashMap<(UseSite, &str), (usize, bool, &FunctionUse)> = HashMap::default();
        for usage in uses.functions.iter().chain(&uses.methods) {
            let site = (
                usage.enclosing_def.clone(),
                (usage.span.start, usage.span.end),
            );
            let (count, differ, first) = found
                .entry((site, usage.name.as_str()))
                .or_insert((0, false, usage));
            *count += 1;
            *differ |= first.params != usage.params || first.result != usage.result;
        }
        found.retain(|_, (_, differ, _)| *differ);
        if found.is_empty() {
            return Self::default();
        }
        // The check looks at some expressions more than once: then the number of
        // uses is not that of the places in the program.
        let mut written: HashMap<(UseSite, String), usize> = HashMap::default();
        for expression in expressions {
            let enclosing = match expression {
                Expr::DefDecl { name, .. } => Some(name.clone()),
                Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. } => continue,
                _ => None,
            };
            let mut note = |name: &str, span: Span| {
                let site = (enclosing.clone(), (span.start, span.end));
                if found.contains_key(&(site.clone(), name)) {
                    *written.entry((site, name.to_owned())).or_default() += 1;
                }
            };
            walk(
                &mut expression.clone(),
                &HashSet::default(),
                &mut |site, _| match site {
                    Site::Reference { name, span } => note(name, span),
                    Site::MethodCall { call } => {
                        if let Expr::Call { callee, .. } = call
                            && let Expr::FieldAccess { field, span, .. } = callee.as_ref()
                        {
                            note(field, *span);
                        }
                    }
                    Site::Declaration { .. } | Site::Call { .. } => {}
                },
            );
        }
        let met = written
            .into_iter()
            .filter(|((site, name), count)| found[&(site.clone(), name.as_str())].0 == *count)
            .map(|(place, _)| (place, 0))
            .collect();
        Self { met }
    }

    /// Which one at its place `usage` is, if that matters. To be called with
    /// every use in turn.
    fn next(&mut self, usage: &FunctionUse) -> Option<usize> {
        if self.met.is_empty() {
            return None;
        }
        let site = (
            usage.enclosing_def.clone(),
            (usage.span.start, usage.span.end),
        );
        let met = self.met.get_mut(&(site, usage.name.clone()))?;
        *met += 1;
        Some(*met - 1)
    }
}

/// The copies that take the place of functions and methods, by the place and
/// name of the use: a call and the default value of an argument it leaves out
/// are at one place.
#[derive(Default)]
struct Renames {
    /// The places alone: most names in a program are at none of them.
    places: HashSet<(usize, usize)>,
    /// The functions they are in.
    functions: HashSet<Option<String>>,
    /// How many names were changed.
    done: usize,
    everywhere: HashMap<(UseSite, String), String>,
    conflicting: HashSet<(UseSite, String)>,
    /// The copies for single uses at a place, see `UseOrder`.
    ordered: HashMap<(UseSite, String), HashMap<usize, String>>,
    met: HashMap<(UseSite, String), usize>,
}

impl Renames {
    fn add(&mut self, usage: &FunctionUse, index: Option<usize>, copy: String) {
        let site = (
            usage.enclosing_def.clone(),
            (usage.span.start, usage.span.end),
        );
        self.places.insert(site.1);
        self.functions.insert(site.0.clone());
        let used = (site, usage.name.clone());
        if let Some(index) = index {
            self.ordered.entry(used).or_default().insert(index, copy);
            return;
        }
        match self.everywhere.get(&used) {
            Some(existing) if *existing != copy => {
                self.conflicting.insert(used);
            }
            Some(_) => {}
            None => {
                self.everywhere.insert(used, copy);
            }
        }
    }

    fn drop_conflicting(&mut self) {
        for used in self.conflicting.drain() {
            self.everywhere.remove(&used);
        }
    }

    fn is_empty(&self) -> bool {
        self.everywhere.is_empty() && self.ordered.is_empty()
    }

    /// Whether something in the function `enclosing` may be called differently.
    fn concerns(&self, enclosing: &Option<String>) -> bool {
        self.functions.contains(enclosing)
    }

    /// What the next use of `name` at `span` in `enclosing` is to be called.
    fn next(&mut self, enclosing: &Option<String>, span: Span, name: &str) -> Option<String> {
        let place = (span.start, span.end);
        if !self.places.contains(&place) {
            return None;
        }
        let used = ((enclosing.clone(), place), name.to_owned());
        if let Some(copies) = self.ordered.get(&used) {
            let met = self.met.entry(used).or_default();
            *met += 1;
            let copy = copies.get(&(*met - 1)).cloned();
            self.done += usize::from(copy.is_some());
            return copy;
        }
        let copy = self.everywhere.get(&used).cloned();
        self.done += usize::from(copy.is_some());
        copy
    }
}

/// One method of an `extension` declaration.
struct ExtensionMethod<'a> {
    /// The parameters of the extension, `a` in `extension <a>(this: List<a>)`.
    type_params: &'a [String],
    this_name: &'a str,
    receiver: &'a TypeAnnotation,
    def: &'a Expr,
}

impl ExtensionMethod<'_> {
    fn name(&self) -> &str {
        match self.def {
            Expr::DefDecl { name, .. } => name,
            _ => "",
        }
    }

    /// The method as a function that takes its receiver first.
    fn as_function(&self) -> Expr {
        let mut def = self.def.clone();
        if let Expr::DefDecl { details, .. } = &mut def {
            let DefDetails {
                type_params,
                params,
                param_annotations,
                ..
            } = &mut **details;
            type_params.extend_from_slice(self.type_params);
            params.insert(0, self.this_name.to_string());
            param_annotations.insert(0, Some(self.receiver.clone()));
        }
        def
    }
}

fn extension_methods(expressions: &[Expr]) -> Vec<ExtensionMethod<'_>> {
    expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::ExtensionDeclaration {
                type_params,
                this_name,
                receiver_type,
                methods,
                ..
            } => Some(methods.iter().map(move |def| ExtensionMethod {
                type_params,
                this_name,
                receiver: receiver_type,
                def,
            })),
            _ => None,
        })
        .flatten()
        .collect()
}

/// The methods declared more than once for a type constructor. The backends
/// only see the constructor, so every use is resolved here.
fn overloaded_methods<'a>(extensions: &[ExtensionMethod<'a>]) -> HashSet<&'a str> {
    let resolved = resolved_methods(extensions);
    extensions
        .iter()
        .filter_map(|method| match method.def {
            Expr::DefDecl { name, .. } => Some(name.as_str()),
            _ => None,
        })
        .filter(|name| resolved.iter().any(|(_, method)| method == name))
        .collect()
}

/// The type constructor and name of the methods `overloaded_methods` finds.
/// Their uses have become calls of copies.
fn resolved_methods(extensions: &[ExtensionMethod]) -> HashSet<(String, String)> {
    let mut receivers: HashMap<(String, &str), HashSet<&str>> = HashMap::default();
    for method in extensions {
        let receiver = method.receiver.text.trim();
        receivers
            .entry((crate::normalise_native_receiver(receiver), method.name()))
            .or_default()
            .insert(receiver);
    }
    receivers
        .into_iter()
        .filter(|(_, receivers)| receivers.len() > 1)
        .map(|((constructor, name), _)| (constructor, name.to_owned()))
        .collect()
}

/// Take the declarations of `methods` out: a use that is still there must not
/// end up with the wrong one.
fn drop_methods(expr: &mut Expr, dropped: &HashSet<(String, String)>) {
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    for expression in expressions {
        if let Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            ..
        } = expression
        {
            let constructor = crate::normalise_native_receiver(&receiver_type.text);
            methods.retain(|method| {
                !matches!(method, Expr::DefDecl { name, .. }
                    if dropped.contains(&(constructor.clone(), name.clone())))
            });
        }
    }
}

/// The declaration `usage` selects. Several extensions of one type
/// constructor can declare a method of the same name; the one written for
/// exactly this receiver type is meant, or else the last.
fn extension_method_for<'a, 'b>(
    extensions: &'b [ExtensionMethod<'a>],
    usage: &FunctionUse,
) -> Option<&'b ExtensionMethod<'a>> {
    let receiver = usage.params.first()?;
    let constructor = crate::normalise_native_receiver(receiver);
    let mut matching = extensions.iter().filter(|method| {
        method.name() == usage.name
            && crate::normalise_native_receiver(&method.receiver.text) == constructor
    });
    let exact = matching
        .clone()
        .find(|method| method.receiver.text.trim() == receiver);
    exact.or_else(|| matching.next_back())
}

/// Add the non-recursive generic functions and the extension methods that
/// reach a candidate. Such a function (`partition`, which calls the recursive
/// `filter` twice) uses the candidate at its own type variables, so the use
/// only becomes concrete once the caller itself has a copy per concrete type.
/// The names in `roots` count as candidates.
fn add_generic_callers<'a>(
    expressions: &'a [Expr],
    extensions: &'a [ExtensionMethod<'a>],
    mentioned: &AllMentions,
    roots: &[&str],
    candidates: &mut HashMap<&'a str, &'a Expr>,
    methods: &mut HashSet<&'a str>,
) {
    let reaches =
        |mentions: &Mentions, candidates: &HashMap<&str, &Expr>, methods: &HashSet<&str>| {
            let known = |name: &String| {
                candidates.contains_key(name.as_str()) || roots.contains(&name.as_str())
            };
            mentions.names.iter().any(known)
                || mentions.methods.iter().any(|name| {
                    methods.contains(name.as_str())
                        || methods
                            .iter()
                            .any(|method| klassic_syntax::written_name(method) == name)
                })
        };
    loop {
        let found_methods: Vec<&str> = extensions
            .iter()
            .zip(&mentioned.by_extensions)
            .filter(|(method, mentions)| {
                !methods.contains(method.name())
                    && mentions
                        .get_or_init(|| {
                            is_specializable(&method.as_function())
                                .then(|| Mentions::of(method.def))
                                .flatten()
                        })
                        .as_ref()
                        .is_some_and(|mentions| reaches(mentions, candidates, methods))
            })
            .map(|(method, _)| method.name())
            .collect();
        let more_methods = !found_methods.is_empty();
        methods.extend(found_methods);
        let found: Vec<(&str, &Expr)> = expressions
            .iter()
            .zip(&mentioned.by_expressions)
            .filter_map(|(expression, mentions)| {
                let Expr::DefDecl { name, .. } = expression else {
                    return None;
                };
                (!candidates.contains_key(name.as_str())
                    && mentions
                        .get_or_init(|| {
                            is_specializable(expression)
                                .then(|| Mentions::of(expression))
                                .flatten()
                        })
                        .as_ref()
                        .is_some_and(|mentions| reaches(mentions, candidates, methods)))
                .then_some((name.as_str(), expression))
            })
            .collect();
        if found.is_empty() && !more_methods {
            return;
        }
        candidates.extend(found);
    }
}

/// What a function calls, or passes on, that is not its own.
struct Mentions {
    names: HashSet<String>,
    /// The names in method calls.
    methods: HashSet<String>,
}

impl Mentions {
    fn of(def: &Expr) -> Option<Self> {
        let Expr::DefDecl { body, details, .. } = def else {
            return None;
        };
        let params = &details.params;
        let mut names = HashSet::default();
        let mut methods = HashSet::default();
        let locals: HashSet<String> = params.iter().cloned().collect();
        walk(
            &mut body.as_ref().clone(),
            &locals,
            &mut |site, locals| match site {
                Site::Reference { name, .. } => {
                    if !locals.contains(name.as_str()) && !names.contains(name.as_str()) {
                        names.insert(name.clone());
                    }
                }
                Site::MethodCall { call } => {
                    if let Expr::Call { callee, .. } = call
                        && let Expr::FieldAccess { field, .. } = callee.as_ref()
                        && !methods.contains(field.as_str())
                    {
                        methods.insert(field.clone());
                    }
                }
                Site::Declaration { .. } | Site::Call { .. } => {}
            },
        );
        Some(Self { names, methods })
    }
}

/// The `Mentions` of each function that can have copies, found out when first
/// needed.
struct AllMentions {
    by_expressions: Vec<OnceCell<Option<Mentions>>>,
    by_extensions: Vec<OnceCell<Option<Mentions>>>,
}

impl AllMentions {
    fn new(expressions: &[Expr], extensions: &[ExtensionMethod<'_>]) -> Self {
        Self {
            by_expressions: expressions.iter().map(|_| OnceCell::new()).collect(),
            by_extensions: extensions.iter().map(|_| OnceCell::new()).collect(),
        }
    }
}

/// A top-level `def` worth specializing on its own account: it is generic or
/// leaves a parameter or its result unannotated, and it calls itself or has a
/// `mutable` whose type must be known up front: one a function assigns, or a
/// collection that starts empty and does not say what it will hold. So is one
/// whose result has a type that its arguments do not say.
fn is_candidate(def: &Expr) -> bool {
    let Expr::DefDecl {
        name,
        details,
        body,
        ..
    } = def
    else {
        return false;
    };
    let params = &details.params;
    is_specializable(def)
        && (refers_to(body, name, &params.iter().cloned().collect())
            || !assigned_by_functions(body).is_empty()
            || fills_collection(body)
            || result_is_open(def))
}

/// Whether a type variable of the result is in none of the parameters, as in
/// `def decode(text: String): 'a`. Only the place of a call says what it is.
fn result_is_open(def: &Expr) -> bool {
    let Expr::DefDecl { details, .. } = def else {
        return false;
    };
    let DefDetails {
        type_params,
        param_annotations,
        return_annotation: Some(result),
        ..
    } = &**details
    else {
        return false;
    };
    let words = |text: &str| -> Vec<String> {
        text.split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '\''))
            .filter(|word| word.starts_with('\'') || type_params.iter().any(|p| p == word))
            .map(|word| word.trim_start_matches('\'').to_owned())
            .collect()
    };
    // A parameter without a type can have any variable in it.
    if param_annotations.iter().any(Option::is_none) {
        return false;
    }
    let given: Vec<String> = param_annotations
        .iter()
        .flatten()
        .flat_map(|annotation| words(&annotation.text))
        .collect();
    words(&result.text).iter().any(|word| !given.contains(word))
}

/// Whether `expr` declares a `mutable` that starts as an empty collection.
fn fills_collection(expr: &Expr) -> bool {
    if let Expr::VarDecl {
        mutable: true,
        value,
        ..
    } = expr
    {
        let empty = match value.as_ref() {
            Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
                elements.is_empty()
            }
            Expr::MapLiteral { entries, .. } => entries.is_empty(),
            Expr::Call {
                callee, arguments, ..
            } => {
                arguments.is_empty()
                    && matches!(callee.as_ref(), Expr::Identifier { name, .. }
                        if name == "Map#empty" || name == "Set#empty")
            }
            _ => false,
        };
        if empty {
            return true;
        }
    }
    let mut found = false;
    expr.for_each_child(&mut |child| found = found || fills_collection(child));
    found
}

/// A `def` a copy with concrete annotations can be made of.
fn is_specializable(def: &Expr) -> bool {
    let Expr::DefDecl {
        name,
        details,
        body,
        ..
    } = def
    else {
        return false;
    };
    let DefDetails {
        type_params,
        param_annotations,
        return_annotation,
        ..
    } = &**details;
    if name.contains("__at_") {
        return false;
    }
    let generic = !type_params.is_empty()
        || param_annotations
            .iter()
            .flatten()
            .any(|annotation| has_type_variable(&annotation.text, type_params))
        || return_annotation
            .as_ref()
            .is_some_and(|annotation| has_type_variable(&annotation.text, type_params));
    let unannotated = param_annotations.iter().any(Option::is_none) || return_annotation.is_none();
    // A body that can produce `null` joins it with the other branch's type;
    // the backends infer that nullable shape from the unannotated form, and a
    // concrete scalar result annotation would hide it. One that says so itself
    // hides nothing.
    let says_null = return_annotation
        .as_ref()
        .is_some_and(|annotation| klassic_types::nullable_annotation(&annotation.text).is_some());
    (generic || unannotated) && (says_null || !contains_null(body))
}

/// Whether the types of all parameters are written, without variables.
fn is_concrete(method: &Expr) -> bool {
    let Expr::DefDecl { details, .. } = method else {
        return false;
    };
    let DefDetails {
        type_params,
        param_annotations,
        ..
    } = &**details;
    param_annotations.iter().all(|annotation| {
        annotation
            .as_ref()
            .is_some_and(|annotation| !has_type_variable(&annotation.text, type_params))
    })
}

fn contains_null(expr: &Expr) -> bool {
    match expr {
        Expr::Null { .. } => true,
        Expr::Block { expressions, .. } => expressions.iter().any(contains_null),
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            contains_null(condition)
                || contains_null(then_branch)
                || else_branch.as_deref().is_some_and(contains_null)
        }
        Expr::Match { arms, .. } => arms.iter().any(|arm| contains_null(&arm.body)),
        Expr::Cleanup { body, .. }
        | Expr::ExitTarget { body, .. }
        | Expr::Exit { value: body, .. } => contains_null(body),
        _ => false,
    }
}

/// Whether a use at these concrete types is one the backend cannot already
/// compile: a generic slot, or an unannotated parameter that is not a plain
/// scalar or string (those default correctly without help).
fn use_needs_specialization(def: &Expr, usage: &FunctionUse) -> bool {
    let Expr::DefDecl { details, .. } = def else {
        return false;
    };
    let DefDetails {
        type_params,
        param_annotations,
        return_annotation,
        ..
    } = &**details;
    if usage.params.len() != param_annotations.len() {
        return false;
    }
    let generic = !type_params.is_empty()
        || param_annotations
            .iter()
            .flatten()
            .any(|annotation| has_type_variable(&annotation.text, type_params))
        || return_annotation
            .as_ref()
            .is_some_and(|annotation| has_type_variable(&annotation.text, type_params));
    generic
        || return_annotation.is_none()
        || param_annotations
            .iter()
            .zip(&usage.params)
            .any(|(annotation, concrete)| {
                annotation.is_none() && !matches!(concrete.as_str(), "Int" | "Boolean" | "String")
            })
}

/// The `'a` form anywhere, or a bare declared type parameter name.
fn has_type_variable(text: &str, type_params: &[String]) -> bool {
    text.contains('\'')
        || text
            .split(|c: char| !(c.is_alphanumeric() || c == '_'))
            .any(|word| type_params.iter().any(|param| param == word))
}

/// The result type of a use, unless the checker had to make one up. The
/// backends infer that one from the body.
fn decided_result(usage: &FunctionUse) -> Option<&str> {
    (!usage.result_unknown).then_some(usage.result.as_str())
}

/// `def` copied under `name`, with every parameter and the result, when it is
/// known, annotated at the concrete types, and its recursive calls renamed to
/// the copy.
fn specialize_def(
    def: &Expr,
    name: &str,
    params: &[String],
    result: Option<&str>,
    owner: Option<&String>,
) -> Option<Expr> {
    let Expr::DefDecl {
        name: original,
        details,
        body,
        span,
        ..
    } = def
    else {
        return None;
    };
    let DefDetails {
        params: param_names,
        type_params,
        param_annotations,
        return_annotation,
        ..
    } = &**details;
    let annotation = |text: &str, at: Option<&TypeAnnotation>| TypeAnnotation {
        text: text.to_string(),
        span: at.map_or(*span, |annotation| annotation.span),
    };
    let mut body = body.as_ref().clone();
    let locals: HashSet<String> = param_names.iter().cloned().collect();
    rename_free(&mut body, original, name, &locals);
    let mut instances = WrittenInstances::new(type_params);
    for (written, used) in param_annotations.iter().zip(params) {
        if let Some(written) = written {
            instances.add(&written.text, used);
        }
    }
    if let (Some(written), Some(used)) = (return_annotation, result) {
        instances.add(&written.text, used);
    }
    instantiate_annotations(&mut body, type_params, &instances);
    Some(Expr::DefDecl {
        name: name.to_string(),
        details: Box::new(DefDetails {
            operator: false,
            evidence_owner: owner.cloned(),
            deprecated: None,
            test: false,
            type_params: Vec::new(),
            constraints: Vec::new(),
            params: param_names.clone(),
            param_annotations: params
                .iter()
                .zip(param_annotations)
                .map(|(text, at)| {
                    let whole = at.as_ref().and_then(|at| instances.instantiate(&at.text));
                    Some(annotation(whole.as_deref().unwrap_or(text), at.as_ref()))
                })
                .collect(),
            return_annotation: result.map(|text| annotation(text, return_annotation.as_ref())),
        }),
        body: Box::new(body),
        span: *span,
    })
}

/// Write the types of the copy into the annotations inside its body that name
/// type variables. One that is not known is left to inference.
pub(crate) fn instantiate_annotations(
    expr: &mut Expr,
    type_params: &[String],
    instances: &WrittenInstances,
) {
    // Whether the annotation can stay.
    let instantiate = |written: &mut TypeAnnotation| {
        if has_type_variable(&written.text, type_params) {
            match instances.instantiate(&written.text) {
                Some(text) => written.text = text,
                None => return false,
            }
        }
        true
    };
    match expr {
        Expr::VarDecl { annotation, .. } => {
            annotation.take_if(|written| !instantiate(written));
        }
        Expr::Lambda {
            param_annotations, ..
        } => {
            for annotation in param_annotations.iter_mut() {
                annotation.take_if(|written| !instantiate(written));
            }
        }
        _ => {}
    }
    expr.for_each_child_mut(&mut |child| instantiate_annotations(child, type_params, instances));
}

fn rename_sites(expr: &mut Expr, enclosing: &Option<String>, renames: &mut Renames) {
    // The type variables of an instance or a generic extension may have been
    // taken for some type. The functions that are made out of the methods used
    // have a name and types of their own.
    match expr {
        Expr::InstanceDeclaration { .. } => return,
        Expr::ExtensionDeclaration { .. } => {
            let concrete: Vec<bool> = extension_methods(std::slice::from_ref(expr))
                .iter()
                .map(|method| is_concrete(&method.as_function()))
                .collect();
            if let Expr::ExtensionDeclaration { methods, .. } = expr {
                for (method, concrete) in methods.iter_mut().zip(concrete) {
                    if concrete {
                        rename_sites(method, enclosing, renames);
                    }
                }
            }
            return;
        }
        _ => {}
    }
    let mut renamed = |name: &str, span: Span| renames.next(enclosing, span, name);
    walk(expr, &HashSet::default(), &mut |site, _locals| match site {
        Site::Reference { name, span } => {
            if let Some(new_name) = renamed(name, span)
                && strip_suffix(&new_name) == strip_suffix(name)
            {
                *name = new_name.clone();
            }
        }
        Site::MethodCall { call } => {
            let Expr::Call {
                callee, arguments, ..
            } = call
            else {
                return;
            };
            let Expr::FieldAccess {
                target,
                field,
                span,
            } = callee.as_mut()
            else {
                return;
            };
            if let Some(new_name) = renamed(field, *span)
                && strip_suffix(&new_name) == format!("__method_{field}")
            {
                let span = *span;
                let placeholder = Expr::Unit { span };
                arguments.insert(0, std::mem::replace(target.as_mut(), placeholder));
                **callee = Expr::Identifier {
                    name: new_name.clone(),
                    span,
                };
            }
        }
        Site::Declaration { .. } | Site::Call { .. } => {}
    });
}

fn strip_suffix(name: &str) -> &str {
    name.rsplit_once("__at_").map_or(name, |(base, _)| base)
}

/// Rename free (not locally rebound) references to `from` as `to`.
pub(crate) fn rename_free(expr: &mut Expr, from: &str, to: &str, locals: &HashSet<String>) {
    walk(expr, locals, &mut |site, locals| {
        if let Site::Reference { name, .. } = site
            && name == from
            && !locals.contains(from)
        {
            *name = to.to_string();
        }
    });
}

fn refers_to(expr: &Expr, target: &str, locals: &HashSet<String>) -> bool {
    let mut copy = expr.clone();
    let mut found = false;
    walk(&mut copy, locals, &mut |site, locals| {
        if let Site::Reference { name, .. } = site
            && name == target
            && !locals.contains(target)
        {
            found = true;
        }
    });
    found
}

/// (enclosing top-level def, name, span) of a declaration.
type DeclarationSite = (Option<String>, String, (usize, usize));

/// What `walk` stops at.
pub(crate) enum Site<'a> {
    /// A name being read.
    Reference { name: &'a mut String, span: Span },
    /// Any call, before what it is made of.
    Call { call: &'a mut Expr },
    /// A call of the form `target.method(...)`.
    MethodCall { call: &'a mut Expr },
    /// A `val` or `mutable`.
    Declaration {
        name: &'a str,
        span: Span,
        annotation: &'a mut Option<Box<TypeAnnotation>>,
    },
}

/// Visit every identifier reference and variable declaration in `expr` with
/// the names bound locally at that point.
pub(crate) fn walk(
    expr: &mut Expr,
    locals: &HashSet<String>,
    f: &mut dyn FnMut(Site<'_>, &HashSet<String>),
) {
    if matches!(expr, Expr::Call { .. }) {
        f(Site::Call { call: expr }, locals);
    }
    if let Expr::Call { callee, .. } = expr
        && matches!(callee.as_ref(), Expr::FieldAccess { .. })
    {
        f(Site::MethodCall { call: expr }, locals);
    }
    match expr {
        Expr::Identifier { name, span } => f(Site::Reference { name, span: *span }, locals),
        Expr::Block { expressions, .. } => {
            let mut locals = locals.clone();
            for expression in expressions {
                walk(expression, &locals, f);
                match expression {
                    Expr::VarDecl { name, .. } | Expr::DefDecl { name, .. } => {
                        locals.insert(name.clone());
                    }
                    _ => {}
                }
            }
        }
        Expr::DefDecl { .. } | Expr::Lambda { .. } => {
            let mut inner = locals.clone();
            inner.extend(expr.parameters().iter().cloned());
            let (Expr::DefDecl { body, .. } | Expr::Lambda { body, .. }) = expr else {
                return;
            };
            walk(body, &inner, f);
        }
        Expr::TheoremDeclaration {
            params,
            proposition,
            body,
            ..
        } => {
            let mut inner = locals.clone();
            inner.extend(params.iter().cloned());
            walk(proposition, &inner, f);
            walk(body, &inner, f);
        }
        Expr::AxiomDeclaration {
            params,
            proposition,
            ..
        } => {
            let mut inner = locals.clone();
            inner.extend(params.iter().cloned());
            walk(proposition, &inner, f);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            walk(iterable, locals, f);
            let mut inner = locals.clone();
            inner.insert(binding.clone());
            walk(body, &inner, f);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            walk(scrutinee, locals, f);
            for MatchArm {
                pattern,
                guard,
                body,
                ..
            } in arms
            {
                let mut inner = locals.clone();
                pattern_bindings(pattern, &mut inner);
                if let Some(guard) = guard {
                    walk(guard, &inner, f);
                }
                walk(body, &inner, f);
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            walk(condition, locals, f);
            walk(then_branch, locals, f);
            if let Some(else_branch) = else_branch {
                walk(else_branch, locals, f);
            }
        }
        Expr::While {
            condition, body, ..
        } => {
            walk(condition, locals, f);
            walk(body, locals, f);
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            walk(callee, locals, f);
            for argument in arguments {
                walk(argument, locals, f);
            }
        }
        Expr::VarDecl {
            name,
            value,
            annotation,
            span,
            ..
        } => {
            f(
                Site::Declaration {
                    name,
                    span: *span,
                    annotation,
                },
                locals,
            );
            walk(value, locals, f);
        }
        Expr::Assign { value, .. }
        | Expr::NamedArgument { value, .. }
        | Expr::ExitTarget { body: value, .. }
        | Expr::Exit { value, .. } => walk(value, locals, f),
        Expr::Cleanup { body, cleanup, .. } => {
            walk(body, locals, f);
            walk(cleanup, locals, f);
        }
        Expr::Unary { expr, .. } => walk(expr, locals, f),
        Expr::Binary { lhs, rhs, .. } => {
            walk(lhs, locals, f);
            walk(rhs, locals, f);
        }
        Expr::FieldAccess { target, .. } => walk(target, locals, f),
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
            for element in elements {
                walk(element, locals, f);
            }
        }
        Expr::RecordConstructor { arguments, .. } => {
            for argument in arguments {
                walk(argument, locals, f);
            }
        }
        Expr::MapLiteral { entries, .. } => {
            for (key, value) in entries {
                walk(key, locals, f);
                walk(value, locals, f);
            }
        }
        Expr::RecordLiteral { fields, .. } => {
            for (_, value) in fields {
                walk(value, locals, f);
            }
        }
        Expr::StringInterpolation { parts, .. } => {
            for part in parts {
                if let StringPart::Interpolation(inner) = part {
                    walk(inner, locals, f);
                }
            }
        }
        Expr::ExtensionDeclaration {
            this_name, methods, ..
        } => {
            let mut inner = locals.clone();
            inner.insert((**this_name).clone());
            for method in methods {
                walk(method, &inner, f);
            }
        }
        Expr::InstanceDeclaration { methods, .. } => {
            for method in methods {
                walk(method, locals, f);
            }
        }
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::CompiledBinding { .. }
        | Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::PegRuleBlock { .. } => {}
    }
}

fn pattern_bindings(pattern: &Pattern, out: &mut HashSet<String>) {
    let mut set = HashSet::default();
    crate::collect_pattern_bindings(pattern, &mut set);
    out.extend(set);
}
