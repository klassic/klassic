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

use klassic_syntax::Expr;

use crate::map_chain::map_children;

/// The helper definitions, prepended to the prelude of every native build.
/// The `klassicNumeric` functions are what `klassic_types::numeric::lower`
/// calls for operations on the types the backends do not know.
/// `klassicBuiltinTake` / `klassicBuiltinLast` are not lowered builtins: the
/// AArch64 backend's own desugaring of `StandardInput#lines` and
/// `FileInput#lines` calls them.
pub const HELPERS: &str = r#"
def klassicBuiltinTake(xs, n) = if((n <= 0)) [] else if(isEmpty(xs)) [] else cons(head(xs))(klassicBuiltinTake(tail(xs), n - 1))

def klassicBuiltinLast(xs) = if(isEmpty(tail(xs))) head(xs) else klassicBuiltinLast(tail(xs))

def klassicBuiltinPadding(width: Int, used: Int, pad: String): String = {
  val p = length(pad)
  mutable out = ""
  mutable i = 0
  while (used + i < width) {
    val at = i - (i / p) * p
    out = out + substring(pad, at, at + 1)
    i = i + 1
  }
  out
}

def klassicBuiltinPadStart(s: String, width: Int, pad: String): String =
  if ((length(s) >= width) || (length(pad) == 0)) s else klassicBuiltinPadding(width, length(s), pad) + s

def klassicBuiltinPadEnd(s: String, width: Int, pad: String): String =
  if ((length(s) >= width) || (length(pad) == 0)) s else s + klassicBuiltinPadding(width, length(s), pad)

def klassicBuiltinParseIntOr(s: String, fallback: Int): Int =
  if (String#isInt(s)) String#parseInt(trim(s)) else fallback

def klassicBuiltinParseDoubleOr(s: String, fallback: Double): Double =
  if (String#isDouble(s)) String#parseDouble(s) else fallback

def klassicBuiltinFormatNext(t: String, from: Int): Int = {
  val n = length(t)
  mutable i = from
  mutable found = n
  while (i < n) {
    val two = substring(t, i, i + 2)
    if (two == "{}") {
      found = i
      i = n
    } else if ((two == "{{") || (two == "}}")) {
      i = i + 2
    } else {
      i = i + 1
    }
  }
  found
}

def klassicBuiltinFormatText(t: String, from: Int, to: Int): String = {
  mutable out = ""
  mutable i = from
  while (i < to) {
    val two = substring(t, i, i + 2)
    if (two == "{{") {
      out = out + "{"
      i = i + 2
    } else if (two == "}}") {
      out = out + "}"
      i = i + 2
    } else if (two == "{}") {
      i = i + 2
    } else {
      out = out + substring(t, i, i + 1)
      i = i + 1
    }
  }
  out
}

def klassicBuiltinFormat(t: String, args: List<'a>): String = {
  val n = length(t)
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

def klassicNumericDoubleToUInt64(x: Double): UInt64 =
  if (x < 9223372036854775808.0) uint64(int64(x)) else uint64(int64(x - 9223372036854775808.0)) + 9223372036854775808UL
"#;

/// Builtin name -> helper name, for the builtins [`HELPERS`] implements.
const LOWERED: &[(&str, &str)] = &[
    ("padStart", "klassicBuiltinPadStart"),
    ("padEnd", "klassicBuiltinPadEnd"),
    ("String#parseIntOr", "klassicBuiltinParseIntOr"),
    ("String#parseDoubleOr", "klassicBuiltinParseDoubleOr"),
    ("format", "klassicBuiltinFormat"),
];

/// String methods (`"7".padStart(3, "0")`) that are the same builtins called
/// with the receiver first: method name, argument count after the receiver,
/// and the builtin they stand for.
const METHODS: &[(&str, usize, &str)] = &[
    ("padStart", 2, "padStart"),
    ("padEnd", 2, "padEnd"),
    ("parseIntOr", 1, "String#parseIntOr"),
    ("parseDoubleOr", 1, "String#parseDoubleOr"),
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
                && active.iter().any(|(lowered, _)| lowered == builtin)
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
    let cx = Context {
        active: &active,
        methods: &methods,
    };
    rewrite(expr, &cx)
}

struct Context<'a> {
    /// Builtin name -> helper name.
    active: &'a [(&'a str, &'a str)],
    /// Method name, argument count, helper name.
    methods: &'a [(&'a str, usize, &'a str)],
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

fn rewrite(expr: Expr, cx: &Context<'_>) -> Expr {
    match expr {
        Expr::Call {
            callee,
            arguments,
            span,
        } => {
            let mut arguments: Vec<Expr> = arguments
                .into_iter()
                .map(|argument| rewrite(argument, cx))
                .collect();
            if let Expr::FieldAccess {
                target,
                field,
                span: field_span,
            } = *callee
            {
                if let Some((_, _, helper)) = cx
                    .methods
                    .iter()
                    .find(|(method, arity, _)| *method == field && *arity == arguments.len())
                {
                    arguments.insert(0, rewrite(*target, cx));
                    return Expr::Call {
                        callee: Box::new(Expr::Identifier {
                            name: (*helper).to_string(),
                            span: field_span,
                        }),
                        arguments,
                        span,
                    };
                }
                return Expr::Call {
                    callee: Box::new(Expr::FieldAccess {
                        target: Box::new(rewrite(*target, cx)),
                        field,
                        span: field_span,
                    }),
                    arguments,
                    span,
                };
            }
            let callee = match *callee {
                Expr::Identifier { name, span } => {
                    let name = match cx.active.iter().find(|(builtin, _)| *builtin == name) {
                        Some((_, helper)) => (*helper).to_string(),
                        None => name,
                    };
                    Expr::Identifier { name, span }
                }
                other => rewrite(other, cx),
            };
            Expr::Call {
                callee: Box::new(callee),
                arguments,
                span,
            }
        }
        Expr::DefDecl {
            deprecated,
            name,
            type_params,
            constraints,
            params,
            param_annotations,
            return_annotation,
            body,
            span,
        } => Expr::DefDecl {
            deprecated,
            name,
            type_params,
            constraints,
            params,
            param_annotations,
            return_annotation,
            body: Box::new(rewrite(*body, cx)),
            span,
        },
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
