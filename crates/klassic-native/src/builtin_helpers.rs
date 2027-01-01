//! Builtins that every native backend compiles by way of Klassic source.
//!
//! Some builtins have no hand-emitted lowering on either backend, but can be
//! written in Klassic on top of builtins that do. [`HELPERS`] holds those
//! definitions; they are prepended to the bundled program and checked with
//! it, and [`lower_builtin_helpers`] rewrites each call of such a builtin to
//! a call of its helper before the backends see the program. Both backends
//! then compile one implementation, so they cannot disagree about it.
//!
//! A helper is written with `while` rather than recursion, and only over
//! values the x86-64 backend keeps at run time (`Int`, `Boolean`, `String`),
//! so it compiles on every target. The names avoid a leading `__`, which a
//! user program cannot spell, by using a `klassicBuiltin` prefix instead.

use klassic_span::Span;
use klassic_syntax::{DefDetails, Expr, MatchArm, Pattern};

use crate::expr_walk::map_children;

/// The helper definitions, prepended to the prelude of every native build.
/// The `klassicNumeric` functions are what `klassic_types::numeric::lower`
/// calls for operations on the types the backends do not know.
/// `klassicBuiltinTake` / `klassicBuiltinLast` are not lowered builtins: the
/// AArch64 backend's own desugaring of `StandardInput#lines` and
/// `FileInput#lines` calls them, and `klassicBuiltinConcat` for `+`
/// between lists, `klassicBuiltinFrom` for `xs[i]`, and `klassicBuiltinPairs`
/// for a `foreach` over a map. It calls `klassicBuiltinReplaceAll` for a
/// `replaceAll` whose pattern is, or may be, the one that is not literal, and
/// `klassicBuiltinSortNames` for `Dir#list`.
///
/// None of them uses a generic one at a type written here: the copy for that type
/// would cost every program two more type checks of all of it.
pub const HELPERS: &str = r#"
def klassicBuiltinTakeOnto(xs, n, acc) = if((n <= 0)) acc else if(isEmpty(xs)) acc else klassicBuiltinTakeOnto(tail(xs), n - 1, cons(head(xs))(acc))

def klassicBuiltinTake(xs, n) = foldLeft(klassicBuiltinTakeOnto(xs, n, []))([])((acc, x) => cons(x)(acc))

def klassicBuiltinConcat(xs, ys) = if(isEmpty(xs)) ys else if(isEmpty(ys)) xs else foldLeft(foldLeft(xs)([])((acc, x) => cons(x)(acc)))(ys)((acc, x) => cons(x)(acc))

def klassicBuiltinPairsOnto(ks, vs, acc) = if(isEmpty(ks)) acc else klassicBuiltinPairsOnto(tail(ks), tail(vs), cons(__Tuple2(head(ks), head(vs)))(acc))

def klassicBuiltinPairs(m) = foldLeft(klassicBuiltinPairsOnto(Map#keys(m), Map#values(m), []))([])((acc, x) => cons(x)(acc))

def klassicBuiltinFrom(xs, i) = if(i < 0) [] else if(i == 0 || isEmpty(xs)) xs else klassicBuiltinFrom(tail(xs), i - 1)

def klassicBuiltinLast(xs) = if(isEmpty(tail(xs))) head(xs) else klassicBuiltinLast(tail(xs))

def klassicBuiltinMergeNames(a: List<String>, b: List<String>): List<String> = {
  mutable left = a
  mutable right = b
  mutable merged: List<String> = []
  while (!isEmpty(left) || !isEmpty(right)) {
    if (isEmpty(right) || (!isEmpty(left) && head(left) <= head(right))) {
      merged = cons(head(left))(merged)
      left = tail(left)
    } else {
      merged = cons(head(right))(merged)
      right = tail(right)
    }
  }
  mutable result: List<String> = []
  foreach (name in merged) {
    result = cons(name)(result)
  }
  result
}

def klassicBuiltinSortNames(names: List<String>, n: Int): List<String> =
  if (n <= 0) [] else if (n == 1) [head(names)] else {
    val half = n / 2
    mutable rest = names
    mutable i = 0
    while (i < half) {
      rest = tail(rest)
      i = i + 1
    }
    klassicBuiltinMergeNames(klassicBuiltinSortNames(names, half), klassicBuiltinSortNames(rest, n - half))
  }

def klassicBuiltinReplaceLiteral(s: String, from: String, to: String): String = s

def klassicBuiltinReplaceDigits(s: String, to: String): String = {
  val parts: Array<String> = Array#empty()
  foreach (c in split(s, "")) {
    val byte = String#byteAt(c, 0)
    parts.push(if (48 <= byte && byte <= 57) to else c)
  }
  join(Array#toList(parts), "")
}

def klassicBuiltinReplaceEmpty(s: String, to: String): String =
  if (s == "") to else to + join(split(s, ""), to) + to

def klassicBuiltinReplaceAll(s: String, pattern: String, to: String): String =
  if (pattern == "[0-9]") klassicBuiltinReplaceDigits(s, to)
  else if (pattern == "") klassicBuiltinReplaceEmpty(s, to)
  else klassicBuiltinReplaceLiteral(s, pattern, to)

def klassicBuiltinPadding(width: Int, used: Int, pad: String): String =
  substring(repeat(pad, (width - used) / length(pad) + 1), 0, width - used)

def klassicBuiltinPadStart(s: String, width: Int, pad: String): String =
  if ((length(s) >= width) || (length(pad) == 0)) s else klassicBuiltinPadding(width, length(s), pad) + s

def klassicBuiltinPadEnd(s: String, width: Int, pad: String): String =
  if ((length(s) >= width) || (length(pad) == 0)) s else s + klassicBuiltinPadding(width, length(s), pad)

def klassicBuiltinParseIntOr(s: String, fallback: Int): Int =
  if (String#isInt(s)) String#parseInt(trim(s)) else fallback

def klassicBuiltinParseDoubleOr(s: String, fallback: Double): Double =
  if (String#isDouble(s)) String#parseDouble(s) else fallback

def klassicBuiltinIsInteger(s: String): Boolean = String#isInt(s)

def klassicBuiltinIsDouble(s: String): Boolean = String#isDouble(s)

def klassicBuiltinFormatNext(t: String, from: Int): Int = {
  val n = String#byteLength(t)
  mutable i = from
  mutable found = n
  while (i + 1 < n) {
    val c = String#byteAt(t, i)
    val d = String#byteAt(t, i + 1)
    if (c == 123 && d == 125) {
      found = i
      i = n
    } else if ((c == 123 || c == 125) && c == d) {
      i = i + 2
    } else {
      i = i + 1
    }
  }
  found
}

def klassicBuiltinFormatText(t: String, from: Int, to: Int): String = {
  mutable out = ""
  mutable copied = from
  mutable i = from
  while (i + 1 < to) {
    val c = String#byteAt(t, i)
    val d = String#byteAt(t, i + 1)
    if (c == 123 && d == 125) {
      out = out + String#byteSlice(t, copied, i)
      i = i + 2
      copied = i
    } else if ((c == 123 || c == 125) && c == d) {
      out = out + String#byteSlice(t, copied, i + 1)
      i = i + 2
      copied = i
    } else {
      i = i + 1
    }
  }
  out + String#byteSlice(t, copied, to)
}

def klassicBuiltinFormat(t: String, args: List<'a>): String = {
  val n = String#byteLength(t)
  mutable out = ""
  mutable pos = 0
  foreach (a in args) {
    val at = klassicBuiltinFormatNext(t, pos)
    if (at < n) {
      out = out + klassicBuiltinFormatText(t, pos, at) + toString(a)
      pos = at + 2
    }
  }
  out + klassicBuiltinFormatText(t, pos, n)
}

def klassicNumericAbs(x: Long): Long = if (x < 0L) 0L - x else x

def klassicNumericUInt64ToString(x: UInt64): String = {
  val tens = x / 10UL
  if (tens == 0UL) toString(int64(x)) else toString(int64(tens)) + toString(int64(x - tens * 10UL))
}

def klassicNumericUInt64ToDouble(x: UInt64): Double =
  if (x <= 9223372036854775807UL) double(int64(x)) else {
    val half = x / 2UL
    val odd = x - half * 2UL
    double(int64(half | odd)) * 2.0
  }

// A word a Double holds that rounds to the same Float32: the bits a Double has
// no room for only matter as "there is something".
def klassicNumericKept(x: Long): Long =
  if (x > -9007199254740992L && x < 9007199254740992L) x else (x | ((x & 2047L) + 2047L)) & -2048L

def klassicNumericInt64ToFloat32(x: Long): Double = double(klassicNumericKept(x))

def klassicNumericUInt64ToFloat32(x: UInt64): Double =
  if (x <= 9223372036854775807UL) double(klassicNumericKept(int64(x))) else {
    val half = x / 2UL
    val odd = x - half * 2UL
    double(klassicNumericKept(int64(half | odd))) * 2.0
  }

def klassicNumericDoubleToUInt64(x: Double): UInt64 =
  if (x < 9223372036854775808.0) uint64(int64(x)) else uint64(int64(x - 9223372036854775808.0)) + 9223372036854775808UL
"#;

/// `sin`, `log`, `pow` and the like, after FreeBSD's msun. Written in Klassic
/// rather than folded with the build machine's own library, so that a program
/// prints the same digits whatever compiled it and whether or not an operand
/// was known while compiling. Prepended only to programs [`uses_math`] says
/// mention one of them.
pub const MATH_HELPERS: &str = include_str!("math_helpers.kl");

/// The builtins [`MATH_HELPERS`] implements.
const MATH: &[(&str, &str)] = &[
    ("sin", "klassicMathSin"),
    ("cos", "klassicMathCos"),
    ("tan", "klassicMathTan"),
    ("asin", "klassicMathAsin"),
    ("acos", "klassicMathAcos"),
    ("atan", "klassicMathAtan"),
    ("atan2", "klassicMathAtan2"),
    ("exp", "klassicMathExp"),
    ("log", "klassicMathLog"),
    ("log2", "klassicMathLog2"),
    ("log10", "klassicMathLog10"),
    ("pow", "klassicMathPow"),
];
/// Placeholders the helpers define for what each backend emits itself, and
/// the names the backends know it by.
const EMITTED: &[(&str, &str)] = &[
    ("klassicMathBits", "__doubleBits"),
    ("klassicMathFromBits", "__doubleFromBits"),
    ("klassicBuiltinReplaceLiteral", "__replaceLiteral"),
];

/// `matches`, which takes the regular expressions of `std.regex`. Prepended
/// only to programs [`uses_matches`] says mention it.
pub const MATCHES_HELPER: &str = "
import std.regex as KlassicBuiltinRegex
def klassicBuiltinMatches(text: String, pattern: String): Boolean =
  KlassicBuiltinRegex.matchesAll(text, pattern)
";

/// Whether one of the words in `text` is what `is_meant` looks for, a name in
/// ASCII. The text can be large, and nearly all of it is ASCII.
fn has_word(text: &str, is_meant: impl Fn(&str) -> bool) -> bool {
    const ENDS: [bool; 256] = {
        let mut ends = [false; 256];
        let mut byte: u8 = 0;
        while byte < 128 {
            ends[byte as usize] = !byte.is_ascii_alphanumeric() && byte != b'_';
            byte += 1;
        }
        ends
    };
    let ends = |byte: &u8| ENDS[usize::from(*byte)];
    let mut rest = text;
    while !rest.is_empty() {
        let end = rest.as_bytes().iter().position(ends).unwrap_or(rest.len());
        let (word, behind) = rest.split_at(end);
        rest = behind.get(1..).unwrap_or_default();
        let found = if word.is_ascii() {
            is_meant(word)
        } else {
            word.split(|c: char| !(c.is_alphanumeric() || c == '_'))
                .any(&is_meant)
        };
        if found {
            return true;
        }
    }
    false
}

/// Whether `text` mentions a builtin that [`MATH_HELPERS`] implements.
pub fn uses_math(text: &str) -> bool {
    // The first letter rules out most words.
    let mut firsts = [false; 256];
    for (name, _) in MATH {
        firsts[usize::from(name.as_bytes()[0])] = true;
    }
    has_word(text, |word| {
        let first = word.bytes().next().unwrap_or_default();
        firsts[usize::from(first)] && MATH.iter().any(|(name, _)| *name == word)
    })
}

/// Whether `text` mentions `matches`.
pub fn uses_matches(text: &str) -> bool {
    text.contains("matches") && has_word(text, |word| word == "matches")
}

/// Builtin name -> helper name, for the builtins [`HELPERS`] implements.
const LOWERED: &[(&str, &str)] = &[
    ("padStart", "klassicBuiltinPadStart"),
    ("padEnd", "klassicBuiltinPadEnd"),
    ("String#parseIntOr", "klassicBuiltinParseIntOr"),
    ("String#parseDoubleOr", "klassicBuiltinParseDoubleOr"),
    // These two exist as methods only.
    ("isInteger", "klassicBuiltinIsInteger"),
    ("isDouble", "klassicBuiltinIsDouble"),
    ("format", "klassicBuiltinFormat"),
    ("matches", "klassicBuiltinMatches"),
];

/// String methods (`"7".padStart(3, "0")`) that are the same builtins called
/// with the receiver first: method name, argument count after the receiver,
/// and the builtin they stand for.
const METHODS: &[(&str, usize, &str)] = &[
    ("padStart", 2, "padStart"),
    ("padEnd", 2, "padEnd"),
    ("parseInt", 0, "String#parseInt"),
    ("parseLong", 0, "__parseInt64"),
    ("parseDouble", 0, "String#parseDouble"),
    ("parseIntOr", 1, "String#parseIntOr"),
    ("parseDoubleOr", 1, "String#parseDoubleOr"),
    ("isInteger", 0, "isInteger"),
    ("isDouble", 0, "isDouble"),
    ("matches", 1, "matches"),
];

/// Rewrite every call of a builtin that [`HELPERS`] implements into a call of
/// its helper. Only helpers the program actually defines are used (a build
/// without the prelude has none), and a user definition of the builtin's own
/// name shadows it in the checker, so that name is left alone.
pub fn lower_builtin_helpers(expr: Expr) -> Expr {
    let mut defined = Vec::new();
    if let Expr::Block { expressions, .. } = &expr {
        for expression in expressions {
            if let Expr::DefDecl { name, .. } = expression {
                defined.push(name.clone());
            }
        }
    }
    let active: Vec<(&str, &str)> = LOWERED
        .iter()
        .chain(MATH)
        .copied()
        .filter(|(builtin, helper)| {
            defined.iter().any(|name| name == helper) && !defined.iter().any(|name| name == builtin)
        })
        .collect();
    if active.is_empty() {
        return expr;
    }
    let mut extension_methods = Vec::new();
    collect_extension_methods(&expr, &mut extension_methods);
    let methods: Vec<(&str, usize, &str)> = METHODS
        .iter()
        .copied()
        .filter(|(method, _, builtin)| {
            !extension_methods.iter().any(|name| name == method)
                && (active.iter().any(|(lowered, _)| lowered == builtin)
                    || !LOWERED.iter().any(|(lowered, _)| lowered == builtin))
        })
        .map(|(method, arity, builtin)| {
            let helper = active
                .iter()
                .find(|(lowered, _)| *lowered == builtin)
                .map(|(_, helper)| *helper)
                .unwrap_or(builtin);
            (method, arity, helper)
        })
        .collect();
    let mut cx = Context {
        active: &active,
        methods: &methods,
        shadowed: Vec::new(),
    };
    rewrite(expr, &mut cx)
}

struct Context<'a> {
    /// Builtin name -> helper name.
    active: &'a [(&'a str, &'a str)],
    /// Method name, argument count, helper name.
    methods: &'a [(&'a str, usize, &'a str)],
    /// The local names in scope, innermost last.
    shadowed: Vec<String>,
}

fn collect_extension_methods(expr: &Expr, out: &mut Vec<String>) {
    if let Expr::Block { expressions, .. } = expr {
        for expression in expressions {
            if let Expr::ExtensionDeclaration { methods, .. } = expression {
                for method in methods {
                    if let Expr::DefDecl { name, .. } = method {
                        out.push(name.clone());
                    }
                }
            }
        }
    }
}

/// The variables a pattern binds.
fn pattern_names(pattern: &Pattern, out: &mut Vec<String>) {
    match pattern {
        Pattern::Variable { name, .. } => out.push(name.clone()),
        Pattern::Constructor { args, .. } => {
            for arg in args {
                pattern_names(arg, out);
            }
        }
        Pattern::Field { value, .. } => pattern_names(value, out),
        _ => {}
    }
}

impl Context<'_> {
    /// Whether `expr` mentions something that `rewrite` may replace.
    fn concerns(&self, expr: &Expr) -> bool {
        let here = match expr {
            Expr::Identifier { name, .. } => self
                .active
                .iter()
                .chain(EMITTED)
                .any(|(old, _)| old == name),
            Expr::FieldAccess { field, .. } => {
                self.methods.iter().any(|(method, ..)| method == field)
            }
            _ => false,
        };
        let mut found = here;
        expr.for_each_child(&mut |child| found = found || self.concerns(child));
        found
    }

    /// What to call instead of the builtin `name`, unless a local variable
    /// has taken the name.
    fn helper(&self, name: &str) -> Option<&str> {
        if self.shadowed.iter().any(|local| local == name) {
            return None;
        }
        self.active
            .iter()
            .find(|(builtin, _)| *builtin == name)
            .map(|(_, helper)| *helper)
    }

    /// `rewrite` where the names in `locals` are variables.
    fn rewrite_under(&mut self, locals: Vec<String>, expr: Expr) -> Expr {
        let outer = self.shadowed.len();
        self.shadowed.extend(locals);
        let expr = rewrite(expr, self);
        self.shadowed.truncate(outer);
        expr
    }
}

fn call(name: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::Identifier {
            name: name.to_string(),
            span,
        }),
        arguments,
        span,
    }
}

fn is_math(name: &str) -> bool {
    MATH.iter().any(|(builtin, _)| *builtin == name)
}

/// A call of one of [`MATH_HELPERS`]. The builtins take an `Int` as well, and
/// the helpers do not.
fn math_call(helper: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    let arguments = arguments
        .into_iter()
        .map(|argument| call("double", vec![argument], span))
        .collect();
    call(helper, arguments, span)
}

fn rewrite(expr: Expr, cx: &mut Context<'_>) -> Expr {
    match expr {
        Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        } => {
            let mut arguments: Vec<Expr> = arguments
                .into_iter()
                .map(|argument| rewrite(argument, cx))
                .collect();
            match *callee {
                Expr::FieldAccess {
                    target,
                    field,
                    span: field_span,
                } => {
                    let helper = cx
                        .methods
                        .iter()
                        .find(|(method, arity, _)| *method == field && *arity == arguments.len())
                        .map(|(_, _, helper)| *helper);
                    let target = rewrite(*target, cx);
                    if let Some(helper) = helper {
                        arguments.insert(0, target);
                        return call(helper, arguments, span);
                    }
                    Expr::Call {
                        type_args,
                        callee: Box::new(Expr::FieldAccess {
                            target: Box::new(target),
                            field,
                            span: field_span,
                        }),
                        arguments,
                        span,
                    }
                }
                Expr::Identifier { name, span: at } => {
                    if let Some((_, conversion)) = EMITTED.iter().find(|(stub, _)| *stub == name) {
                        return call(conversion, arguments, span);
                    }
                    match cx.helper(&name) {
                        Some(helper) if is_math(&name) => math_call(helper, arguments, span),
                        helper => {
                            let name = helper.map_or(name.clone(), str::to_string);
                            Expr::Call {
                                type_args,
                                callee: Box::new(Expr::Identifier { name, span: at }),
                                arguments,
                                span,
                            }
                        }
                    }
                }
                other => Expr::Call {
                    type_args,
                    callee: Box::new(rewrite(other, cx)),
                    arguments,
                    span,
                },
            }
        }
        // `map(xs)(sin)`: a function that calls the helper.
        Expr::Identifier { name, span } => match cx.helper(&name) {
            Some(helper) if is_math(&name) => {
                let arity = if matches!(name.as_str(), "pow" | "atan2") {
                    2
                } else {
                    1
                };
                let params: Vec<String> = (0..arity).map(|i| format!("{helper}{i}")).collect();
                let arguments = params
                    .iter()
                    .map(|param| Expr::Identifier {
                        name: param.clone(),
                        span,
                    })
                    .collect();
                Expr::Lambda {
                    param_annotations: vec![None; arity].into(),
                    params: params.into(),
                    body: Box::new(math_call(helper, arguments, span)),
                    span,
                }
            }
            _ => Expr::Identifier { name, span },
        },
        Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        } => Expr::Lambda {
            body: Box::new(cx.rewrite_under(params.clone().into(), *body)),
            params,
            param_annotations,
            span,
        },
        Expr::DefDecl {
            name,
            details,
            body,
            span,
        } => {
            let DefDetails {
                operator,
                evidence_owner,
                deprecated,
                test,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
            } = *details;
            let body = cx.rewrite_under(params.clone(), *body);
            Expr::DefDecl {
                name,
                details: Box::new(DefDetails {
                    operator,
                    evidence_owner,
                    deprecated,
                    test,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                }),
                body: Box::new(body),
                span,
            }
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        } => Expr::Foreach {
            iterable: Box::new(rewrite(*iterable, cx)),
            body: Box::new(cx.rewrite_under(vec![binding.clone()], *body)),
            binding,
            span,
        },
        Expr::Match {
            scrutinee,
            arms,
            span,
        } => Expr::Match {
            scrutinee: Box::new(rewrite(*scrutinee, cx)),
            arms: arms
                .into_iter()
                .map(|arm| {
                    let mut locals = Vec::new();
                    pattern_names(&arm.pattern, &mut locals);
                    MatchArm {
                        guard: arm
                            .guard
                            .map(|guard| cx.rewrite_under(locals.clone(), guard)),
                        body: cx.rewrite_under(locals, arm.body),
                        pattern: arm.pattern,
                        span: arm.span,
                    }
                })
                .collect(),
            span,
        },
        Expr::Block { expressions, span } => {
            let outer = cx.shadowed.len();
            cx.shadowed
                .extend(expressions.iter().filter_map(|expression| {
                    if let Expr::DefDecl { name, .. } = expression {
                        Some(name.clone())
                    } else {
                        None
                    }
                }));
            let expressions = expressions
                .into_iter()
                .map(|expression| {
                    let bound = match &expression {
                        Expr::VarDecl { name, .. } => Some(name.clone()),
                        _ => None,
                    };
                    let expression = if cx.concerns(&expression) {
                        rewrite(expression, cx)
                    } else {
                        expression
                    };
                    cx.shadowed.extend(bound);
                    expression
                })
                .collect();
            cx.shadowed.truncate(outer);
            Expr::Block { expressions, span }
        }
        mut decl @ (Expr::ExtensionDeclaration { .. } | Expr::InstanceDeclaration { .. }) => {
            if let Expr::ExtensionDeclaration { methods, .. }
            | Expr::InstanceDeclaration { methods, .. } = &mut decl
            {
                let taken = std::mem::take(methods);
                *methods = taken
                    .into_iter()
                    .map(|method| rewrite(method, cx))
                    .collect();
            }
            decl
        }
        other => map_children(other, &mut |child| rewrite(child, cx)),
    }
}
