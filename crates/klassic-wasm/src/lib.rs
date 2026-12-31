//! Lower the shared checked program to symbolic WebAssembly functions.
//! The in-process assembler resolves function, global and branch references.
mod aggregate;
mod closures;
mod object;
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{ArithOp, BinaryOp as Op, ExitKind, Expr, NarrowKind, StringPart, UnaryOp};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;

#[derive(Debug, PartialEq, Eq, Clone, Copy, Default)]
pub enum WasmTarget {
    #[default]
    Core,
    Wasi,
    Web,
}

type Code = Result<String, Diagnostic>;
const BLOCKING_SLEEP: &str =
    "blocking sleep is unavailable on the browser main thread, use a timer";
const UNIT: &str = "i64.const 12884901888";

fn bytes(raw: &[u8]) -> String {
    raw.iter().map(|b| format!("\\{b:02x}")).collect()
}
fn symbol(name: &str) -> String {
    let mut s = String::from("$k_");
    for b in name.bytes() {
        if b.is_ascii_alphanumeric() {
            s.push(b as char)
        } else {
            write!(s, "_{b:02x}").unwrap();
        }
    }
    s
}

#[derive(serde::Serialize, serde::Deserialize)]
struct HostRequirement {
    name: String,
    arity: usize,
    foreign: Option<String>,
}

#[derive(Default)]
struct Linker<'a> {
    lambdas: String,
    owner: String,
    relocatable: bool,
    publishing: bool,
    unresolved: Vec<HostRequirement>,
    layouts: BTreeMap<String, (usize, Vec<String>, bool)>,
    owners: BTreeMap<String, String>,
    // The final constructor numbers are assigned only after all modules load.
    layout_ids: BTreeMap<String, usize>,
    field_reads: Vec<(String, String)>,
    target: WasmTarget,
    imports: BTreeMap<String, usize>,
    table: Vec<String>,
    defs: BTreeMap<String, (&'a [String], &'a Expr)>,
    needed: BTreeSet<String>,
    globals: BTreeMap<String, String>,
    data: Vec<u8>,
    functions: String,
    locations: String,
}

#[derive(Default)]
struct Frame<'a> {
    variables: BTreeMap<String, String>,
    locals: String,
    namespace: String,
    sequence: usize,
    receiver: Option<(&'a Expr, String)>,
    function: bool,
    tails: Vec<&'a Expr>,
    exits: Vec<(ExitKind, usize, usize)>,
    cleanups: Vec<Cleanup<'a>>,
}

#[derive(Clone)]
struct Cleanup<'a> {
    body: &'a Expr,
    guard: String,
    variables: BTreeMap<String, String>,
}

impl<'a> Frame<'a> {
    // Tail position is inherited only through value-preserving nodes.
    // Cleanup regions retain their own frame until the cleanup has run.
    fn mark_tail(&mut self, node: &'a Expr) {
        match node {
            Expr::Block { expressions, .. } => {
                if let Some(last) = expressions.last() {
                    self.mark_tail(last)
                }
            }
            Expr::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.mark_tail(then_branch);
                if let Some(other) = else_branch {
                    self.mark_tail(other)
                }
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.mark_tail(&arm.body);
                }
            }
            Expr::ExitTarget {
                kind: ExitKind::Return,
                body,
                ..
            } => self.mark_tail(body),
            Expr::Exit {
                kind: ExitKind::Return,
                value,
                ..
            } => self.mark_tail(value),
            Expr::Call { .. } => self.tails.push(node),
            _ => {}
        }
    }

    fn local(&mut self) -> String {
        self.sequence += 1;
        let id = format!("$v{}{}", self.namespace, self.sequence);
        write!(self.locals, "(local {id} i64)").unwrap();
        id
    }
}

fn text_op(name: &str, arity: usize) -> Option<&'static str> {
    Some(match (name, arity) {
        ("toUpperCase", 1) => "call $upper",
        ("toLowerCase", 1) => "call $lower",
        ("__putText", 2) => "call $put_text",
        ("__textOfBytes", 3) => "call $byte_text",
        ("__doubleBits", 1) => "call $real i64.reinterpret_f64 call $wide",
        ("__doubleFromBits", 1) => "call $word f64.reinterpret_i64 call $float",
        ("__stringOfBytes", 2) => "call $raw_string",
        ("String#parseDouble", 1) => "i32.const 0 call $read_real",
        ("String#isDouble", 1) => "i32.const 1 call $read_real",
        ("String#parseDoubleOr", 2) => "call $double_or",
        ("String#parseIntOr", 2) => "call $int_or",
        ("String#byteSlice", 3) => "call $byte_slice",
        ("String#byteIndexOf", 2) => "i32.const 0 call $byte_find",
        ("String#byteLastIndexOf", 2) => "i32.const 1 call $byte_find",
        ("String#byteAt", 2) => "call $byte_at",
        ("fromCodePoint", 1) => "call $utf8",
        ("codePoint", 1) => "call $code_point",
        ("String#byteLength", 1) => "i32.wrap_i64 i64.load32_u",
        ("isEmptyString", 1) => "i32.wrap_i64 i32.load i32.eqz call $bool",
        ("substring", 3) => "call $substring",
        ("startsWith", 2) => "call $begins",
        ("endsWith", 2) => "call $ends",
        ("trim", 1) => "call $trim",
        ("reverse", 1) => "call $reverse",
        ("contains", 2) => "call $contains",
        ("indexOf", 3) => "call $find_from",
        ("indexOf", 2) => "i32.const 0 call $find",
        ("lastIndexOf", 2) => "i32.const 1 call $find",
        ("split", 2) => "i32.const -1 call $split",
        ("repeat", 2) => "call $repeat",
        ("replace", 3) => "i32.const 1 call $replace",
        ("replaceAll", 3) => "call $replace_all",
        ("__replaceLiteral", 3) => "i32.const -1 call $replace",
        ("__isInt64", 1) => "i32.const 1 i32.const 1 call $read_int",
        ("__parseInt64", 1) => "i32.const 1 i32.const 0 call $read_int",
        _ => return None,
    })
}

fn shape(fields: &[(String, Expr)]) -> String {
    format!("@{:?}", fields.iter().map(|(n, _)| n).collect::<Vec<_>>())
}
fn anonymous_layouts(e: &Expr, link: &mut Linker<'_>) {
    if let Expr::RecordLiteral { fields, .. } = e {
        link.layouts
            .entry(shape(fields))
            .or_insert_with(|| (0, fields.iter().map(|(n, _)| n.clone()).collect(), true));
    }
    e.for_each_child(&mut |c| anonymous_layouts(c, link));
}

// A call in the same function can move when its source module moves.
// Recover its diagnostic location from the current lowered tree.
fn host_location(expr: &Expr, host: &str, arity: usize) -> Option<Span> {
    if let Expr::Call {
        callee, arguments, ..
    } = expr
        && (matches!(&**callee,Expr::Identifier{name,..} if name==host)
            || matches!(&**callee,Expr::FieldAccess{field,..} if host.strip_prefix('.') == Some(field)))
        && arguments.len() == arity
    {
        return Some(expr.span());
    }
    let mut found = None;
    expr.for_each_child(&mut |child| {
        if found.is_none() {
            found = host_location(child, host, arity)
        }
    });
    found
}

// Before specialization, any instance can supply a method in generic code.
// After dispatch is resolved only the selected functions can reach a library
// initializer. In particular, a portable HTTP response must not initialize
// a native socket pool just because a socket implements Disposable.
fn live_library_globals<'a>(top: &'a [Expr], roots: &[String]) -> BTreeSet<&'a str> {
    let mut declarations = BTreeMap::<&str, Vec<&Expr>>::new();
    let mut pending = Vec::new();
    for item in top {
        match item {
            Expr::DefDecl { name, .. } => declarations.entry(name).or_default().push(item),
            Expr::VarDecl { name, .. } if name.starts_with("__mod_std_") => {
                declarations.entry(name).or_default().push(item)
            }
            // These declarations emit no code. Concrete methods have
            // separate definitions after specialization.
            Expr::InstanceDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. } => {}
            // Initializers outside the standard library may have side effects.
            _ => pending.push(item),
        }
    }
    let mut live = BTreeSet::new();
    for root in roots {
        if let Some((key, items)) = declarations.remove_entry(root.as_str()) {
            live.insert(key);
            pending.extend(items);
        }
    }
    while let Some(e) = pending.pop() {
        if let Expr::Identifier { name, .. } | Expr::Assign { name, .. } = e
            && let Some(items) = declarations.remove(name.as_str())
        {
            live.insert(name.as_str());
            pending.extend(items);
        }
        e.for_each_child(&mut |child| pending.push(child));
    }
    live
}

pub fn emit(
    expr: Expr,
    target: WasmTarget,
    place: impl Fn(Span) -> String,
    store: Option<&dyn klassic_syntax::ModuleStore>,
    explain: bool,
    jobs: Option<usize>,
) -> Result<Vec<u8>, Diagnostic> {
    let mut link = Linker {
        target,
        publishing: store.is_some_and(|s| s.publishing().is_some()),
        ..Linker::default()
    };
    let top = match &expr {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        other => std::slice::from_ref(other),
    };
    link.layouts.insert(String::new(), (0, vec![], false));
    anonymous_layouts(&expr, &mut link);
    for item in top {
        match item {
            Expr::RecordDeclaration { name, fields, .. } => {
                link.layouts.insert(
                    name.clone(),
                    (
                        0,
                        fields.iter().map(|field| field.name.clone()).collect(),
                        true,
                    ),
                );
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                for variant in variants.iter() {
                    link.owners.insert(variant.name.clone(), name.clone());
                    link.layouts.insert(
                        variant.name.clone(),
                        (
                            0,
                            variant
                                .params
                                .iter()
                                .map(|(field, _)| field.clone())
                                .collect(),
                            false,
                        ),
                    );
                }
            }
            Expr::DefDecl {
                name,
                details,
                body,
                ..
            } => {
                link.defs.insert(name.clone(), (&details.params, body));
            }
            Expr::VarDecl { name, .. } => {
                let id = format!("$g{}", symbol(name));
                link.globals.insert(name.clone(), id);
            }
            _ => {}
        }
    }
    // The prelude may declare a constructor that is shadowed by the program.
    // Number the final bindings once, after resolving such replacements.
    for (i, (name, (tag, _, _))) in link.layouts.iter_mut().enumerate() {
        *tag = i;
        link.layout_ids.insert(symbol(name), i);
    }
    let roots = store
        .filter(|_| link.publishing)
        .map(|s| s.link_roots())
        .unwrap_or_default();
    let live = live_library_globals(top, &roots);
    let mut root = Frame::default();
    let mut entry = String::new();
    for item in top {
        if let Expr::VarDecl { name, value, .. } = item {
            if name.starts_with("__mod_std_") && !live.contains(name.as_str()) {
                continue;
            }
            let code = if name.starts_with("__mod_") {
                let (object, locals, hit) = link.initializer(name, value, store, explain)?;
                link.check_requirements(&object, value)?;
                if explain {
                    let action = if hit { "reuse" } else { "emit" };
                    klassic_syntax::build_log!("{action} Wasm initializer {name}");
                }
                root.locals.push_str(&locals);
                link.relocate_initializer(object)
            } else {
                link.expr(value, &mut root)?
            };
            writeln!(entry, "{code} global.set {}", link.globals[name]).unwrap();
        } else {
            writeln!(entry, "{} drop", link.expr(item, &mut root)?).unwrap();
        }
        entry.push_str("global.get $roots global.set $sp call $poll\n");
    }
    link.functions.push_str(&link.lambdas);
    link.lambdas.clear();
    if link.publishing {
        let roots: BTreeSet<_> = roots.into_iter().collect();
        // A constrained template still needs the instance evidence supplied
        // by a caller. Publish its checked IR and each concrete specialization.
        // Ordinary calls and initializers still contribute their own edges.
        for item in top {
            if let Expr::DefDecl { name, details, .. } = item
                && details.constraints.is_empty()
                && roots.contains(name)
            {
                link.needed.insert(name.clone());
            }
        }
    }
    let descriptions = link.descriptions();
    let mut done = BTreeSet::new();
    let jobs = jobs.unwrap_or_else(|| {
        std::thread::available_parallelism()
            .map_or(1, usize::from)
            .min(8)
    });
    while !link.needed.is_empty() {
        let names: Vec<_> = std::mem::take(&mut link.needed)
            .into_iter()
            .filter(|n| done.insert(n.clone()))
            .collect();
        for name in &names {
            let (_, body) = link.defs.get(name).ok_or_else(|| {
                Diagnostic::compile(expr.span(), format!("undefined Wasm symbol {name}"))
            })?;
            writeln!(link.locations, "{}\t{}", symbol(name), place(body.span())).unwrap();
        }
        let results = link.wave(&names, store, jobs, explain);
        for (name, result) in names.iter().zip(results) {
            let (object, hit) = result?;
            if explain {
                let action = if hit { "reuse" } else { "emit" };
                klassic_syntax::build_log!("{action} Wasm object {name}");
            }
            link.check_requirements(&object, link.defs[name].1)?;
            link.relocate(object);
        }
    }
    // Library objects are complete before layout, host resolution and
    // executable encoding. Only reachable host imports have to resolve
    // when the application is linked.
    if link.publishing {
        return Ok(Vec::new());
    }
    let host = match target {
        WasmTarget::Wasi => include_str!("wasi.wat"),
        _ => r#"(import "klassic" "write" (func $write (param i32 i32)))"#,
    };
    let arguments =
        if entry.contains("call $arguments") || link.functions.contains("call $arguments") {
            if target == WasmTarget::Wasi {
                include_str!("args.wat")
            } else {
                r#"(import "klassic" "arguments" (func $arguments (result i64)))"#
            }
        } else {
            ""
        };
    let random_error = link.literal("the system has no random bytes");
    let used = |name: &str| {
        entry.contains(name)
            || link.functions.contains(name)
            || link.table.iter().any(|s| s == name)
    };
    let mut platform = String::new();
    let mut bindings = String::new();
    if used("$write_error") && target != WasmTarget::Wasi {
        platform.push_str(r#"(import "klassic" "writeError" (func $write_error (param i32 i32)))"#);
    }
    if used("$zone_offset") && target != WasmTarget::Wasi {
        platform.push_str(
            r#"(import "klassic" "zoneOffset" (func $zone_offset (param i64) (result i64)))"#,
        );
    }
    if used("$sleep") && target == WasmTarget::Web {
        return Err(Diagnostic::compile(expr.span(), BLOCKING_SLEEP));
    }
    if used("$sleep") && target != WasmTarget::Wasi {
        platform.push_str(r#"(import "klassic" "sleep" (func $sleep (param i64)))"#);
    }
    if used("$random_bytes") {
        let error = random_error;
        if target != WasmTarget::Wasi {
            platform.push_str(
                r#"(import "klassic" "random" (func $random_fill (param i32 i32) (result i32)))"#,
            );
        }
        write!(bindings, "(func $random_bytes (param $count i64) (result i64)
            (local $out i64) (local $p i32) (local $i i64)
            local.get $count i64.const 0 i64.le_s if i64.const 0 i64.const 0 call $array_new return end
            local.get $count i64.const 0 call $array_new local.set $out
            local.get $count i32.wrap_i64 call $alloc local.tee $p local.get $count i32.wrap_i64 call $random_fill
            if {error} throw $failure end
            loop
              local.get $out local.get $i local.get $p local.get $i i32.wrap_i64 i32.add i64.load8_u call $array_set
              local.get $i i64.const 1 i64.add local.tee $i local.get $count i64.lt_u br_if 0
            end
            local.get $p i32.const 0 local.get $count i32.wrap_i64 memory.fill local.get $out)").unwrap();
    }
    if used("$nanos") && target != WasmTarget::Wasi {
        platform.push_str(r#"(import "klassic" "nanos" (func $nanos (result i64)))"#);
    }
    if used("$now") {
        if target != WasmTarget::Wasi {
            platform.push_str(r#"(import "klassic" "clock" (func $clock (result i64)))"#);
        }
        bindings.push_str("(func $now (result i64) call $clock call $wide)");
    }
    if used("$exit_process") {
        if target != WasmTarget::Wasi {
            platform.push_str(r#"(import "klassic" "terminate" (func $terminate (param i32)))"#);
        }
        bindings.push_str("(func $exit_process (param i64) (result i64) local.get 0 i32.wrap_i64 call $terminate unreachable)");
    }
    if used("$environment") && target != WasmTarget::Wasi {
        platform.push_str(
            r#"(import "klassic" "environment" (func $environment (param i64) (result i64)))"#,
        );
    }
    let overflow = link.literal("integer overflow");
    let division = link.literal("division by zero");
    let assertion = link.literal("assertion failed");
    let empty_array = link.literal("Array#pop got an empty array");
    let negative_size = link.literal("Array#new got a negative size");
    let index = link.literal("index ");
    let array_size = link.literal(" is out of range for an array of size ");
    let list_size = link.literal(" is out of range for a list of size ");
    let string_size = link.literal(" is out of range for a string of length ");
    let stack_error = link.literal("stack overflow");
    let digits_pattern = link.literal("[0-9]");
    let null_key = link.literal("null cannot be an element of a set or a key of a map");
    let missing = link.literal("the map does not have this key");
    let key_prefix = link.literal("the map does not have the key ");
    let list_range = link.literal("index out of range for the list");
    let string_range = link.literal("index out of range for the string");
    let function = link.literal("<function>");
    let mut labels = String::new();
    for (slot, symbol) in link.table.clone().iter().enumerate() {
        let name = match symbol.as_str() {
            "$abs" => "abs",
            "$cons_head" => "cons",
            "$to_string" => "toString",
            "$upper" => "toUpperCase",
            "$lower" => "toLowerCase",
            "$trim" => "trim",
            "$reverse" => "reverse",
            "$substring" => "substring",
            "$now" => "Time#nowMillis",
            "$exit_process" => "Process#exit",
            _ => continue,
        };
        let label = link.literal(&format!("<builtin:{name}>"));
        write!(
            labels,
            "local.get 0 i32.const {slot} i32.eq if {label} i32.wrap_i64 return end "
        )
        .unwrap();
    }
    let parse_int = link.literal("String#parseInt failed to parse ");
    let parse_long = link.literal("String#parseLong failed to parse ");
    let parse_double = link.literal("String#parseDouble failed to parse ");
    let decimal_integer = link.literal(" as a decimal integer");
    let number = link.literal(" as a number");
    let roots = (2752 + link.data.len()).next_multiple_of(8);
    let heap = roots + 1024 * 1024;
    let mark_globals = link
        .globals
        .values()
        .map(|id| format!("global.get {id} call $mark "))
        .collect::<String>();
    let pages = heap.div_ceil(65536).max(1);
    let globals = link
        .globals
        .values()
        .map(|id| format!("(global {id} (mut i64) (i64.const 0))"))
        .collect::<String>();
    let imports = link
        .imports
        .iter()
        .map(|(name, count)| {
            format!(
                r#"(import "klassic" "{name}" (func $host_{name} {} (result i64)))"#,
                "(param i64)".repeat(*count)
            )
        })
        .collect::<String>();
    let cons_tail = link.table.len();
    link.table.push("$cons_tail".into());
    let count = link.table.len();
    let elements = link.table.join(" ");
    let wat = format!(
        r#"(module
      {imports}
      {platform}
      {host}
      {arguments}
      {bindings}
      (table (export "callbacks") {count} funcref)
      (elem (i32.const 0) func {elements})
      (export "allocate" (func $alloc))
      (memory (export "memory") {pages} 32767)
      (global $heap (mut i32) (i32.const {heap}))
      (global $start i32 (i32.const {heap}))
      (global $roots i32 (i32.const {roots}))
      (global $sp (mut i32) (i32.const {roots}))
      (tag $failure (param i64))
      (global $depth (mut i32) (i32.const 0))
      (func $enter
        global.get $depth i32.const 3200 i32.ge_u if {stack_error} throw $failure end
        global.get $depth i32.const 1 i32.add global.set $depth)
      (func $leave global.get $depth i32.const 1 i32.sub global.set $depth)
      (func $replace_all (param $s i64) (param $pattern i64) (param $new i64) (result i64)
        local.get $pattern {digits_pattern} call $equal if
          local.get $s local.get $new call $replace_digits return end
        local.get $s local.get $pattern local.get $new i32.const -1 call $replace)
      (func $check_key (param i64) (result i64)
        local.get 0 i64.const 17179869184 i64.eq if {null_key} throw $failure end local.get 0)
      (func $cons_head (param i64) (result i64) (local $env i32)
        i32.const {cons_tail} i32.const 2 call $new i32.wrap_i64 local.tee $env local.get 0 i64.store offset=8
        local.get $env i64.const 1 i64.store offset=16
        local.get $env i64.extend_i32_u i64.const 30064771072 i64.or)
      (func $cons_tail (param i64 i64) (result i64)
        local.get 0 i32.wrap_i64 i64.load offset=8 local.get 1 call $cons)
      (func $overflow {overflow} throw $failure)
      (func $nonzero (param i64) (result i64) local.get 0 i64.eqz if {division} throw $failure end local.get 0)
      (func $assertion {assertion} throw $failure)
      (func $empty_array {empty_array} throw $failure)
      (func $negative_size {negative_size} throw $failure)
      (func $bounds (param $i i64) (param $n i64) (param $kind i32)
        local.get $i local.get $n i64.ge_u if
          {index} local.get $i call $add
          {array_size} {string_size} {list_size} local.get $kind i32.const 2 i32.eq select
          local.get $kind i32.const 9 i32.eq select call $add
          local.get $n call $add throw $failure
        end)
      (func $index_value (param $xs i64) (param $key i64) (param $show_key i32) (param $show_size i32) (result i64)
        (local $tag i32) (local $p i32)
        local.get $xs call $tag local.tee $tag i32.const 10 i32.eq if
          local.get $xs local.get $key call $lookup local.tee $p if local.get $p i64.load offset=16 return end
          local.get $show_key if
            local.get $key call $tag i32.const 2 i32.eq if
              {key_prefix} local.get $key call $quoted call $add throw $failure end
            local.get $key call $tag i32.eqz if
              {key_prefix} local.get $key call $add throw $failure end
          end
          {missing} throw $failure
        end
        local.get $xs call $chars local.set $xs
        local.get $show_size i32.eqz local.get $tag i32.const 9 i32.ne i32.and if
          local.get $key local.get $xs call $length i64.ge_u if
            {string_range} {list_range} local.get $tag i32.const 2 i32.eq select throw $failure end
        end
        local.get $xs local.get $key local.get $tag call $checked_item)
      (func $function_label (param i32) (result i32) {labels} {function} i32.wrap_i64)
      (func $parse_error (param $s i64) (param $kind i32)
        {parse_double} {parse_long} {parse_int} local.get $kind select
        local.get $kind i32.const 2 i32.eq select
        local.get $s call $quoted call $add
        {number} {decimal_integer} local.get $kind i32.const 2 i32.eq select call $add throw $failure)
      (func $mark_globals global.get $cursor_text call $mark global.get $last_text call $mark global.get $last_chars call $mark {mark_globals})
      {globals}
      {descriptions}
      (data (i32.const 2752) "{}")
      {}
      {}
      (func $entry (export "_start") {} {entry})
      (@custom "klassic.locations" "{}")
    )"#,
        bytes(&link.data),
        concat!(
            include_str!("gc.wat"),
            include_str!("runtime.wat"),
            include_str!("collections.wat"),
            include_str!("maps.wat"),
            include_str!("numbers.wat"),
            include_str!("decimal.wat"),
            include_str!("read_decimal.wat"),
            include_str!("strings.wat")
        ),
        link.functions,
        root.locals,
        bytes(link.locations.as_bytes())
    );
    wat::parse_str(&wat)
        .map_err(|e| Diagnostic::compile(expr.span(), format!("WebAssembly assembly failed: {e}")))
}

impl<'a> Linker<'a> {
    fn literal(&mut self, s: &str) -> String {
        self.raw_literal(s.as_bytes())
    }

    fn raw_literal(&mut self, s: &[u8]) -> String {
        let address = 2752 + self.data.len();
        self.data.extend((s.len() as u32).to_le_bytes());
        self.data.extend_from_slice(s);
        if self.relocatable {
            format!("i32.const @data{address} call $string")
        } else {
            format!("i32.const {address} call $string")
        }
    }

    fn check_requirements(&self, object: &object::Object, body: &Expr) -> Result<(), Diagnostic> {
        // A library can read an open row whose only concrete layout is
        // declared by its caller. Resolve the field after DCE at final link.
        if !self.publishing {
            for (field, _) in &object.field_reads {
                if !self
                    .layouts
                    .values()
                    .any(|(_, fields, _)| fields.contains(field))
                {
                    fn locate(e: &Expr, field: &str) -> Option<Span> {
                        if let Expr::FieldAccess {
                            target, field: f, ..
                        } = e
                            && f == field
                        {
                            return Some(target.span());
                        }
                        let mut found = None;
                        e.for_each_child(&mut |child| {
                            found = found.or_else(|| locate(child, field))
                        });
                        found
                    }
                    return Err(Diagnostic::compile(
                        locate(body, field).unwrap_or_else(|| body.span()),
                        format!("unknown Wasm field {field}"),
                    ));
                }
            }
        }
        if !self.publishing
            && let Some(HostRequirement {
                name: host,
                arity,
                foreign,
            }) = object.unresolved.first()
        {
            let span = host_location(body, host, *arity).unwrap_or_else(|| body.span());
            if let Some(method) = host.strip_prefix('.') {
                return Err(Diagnostic::compile(
                    span,
                    format!("WebAssembly does not support method {method}"),
                ));
            }
            if let Some(symbol) = foreign {
                return Err(Diagnostic::compile(
                    span,
                    format!("WebAssembly does not support host import {symbol}"),
                ));
            }
            if host == "sleep" && self.target == WasmTarget::Web {
                return Err(Diagnostic::compile(span, BLOCKING_SLEEP));
            }
            return Err(Diagnostic::compile(
                span,
                format!("WebAssembly does not support call to '{host}' with {arity} arguments"),
            ));
        }
        Ok(())
    }

    fn variable(&self, name: &str, span: Span, frame: &Frame, op: &str) -> Code {
        if let Some(id) = frame.variables.get(name) {
            if let Some(local) = id.strip_prefix('!') {
                return Ok(if op == "get" {
                    format!("local.get {local} i32.wrap_i64 i64.load")
                } else {
                    format!("local.get {local} call $set_cell")
                });
            }
            return Ok(format!("local.{op} {id}"));
        }
        if let Some(id) = self.globals.get(name) {
            return Ok(format!("global.{op} {id}"));
        }
        Err(Diagnostic::compile(
            span,
            format!("WebAssembly cannot resolve value '{name}'"),
        ))
    }

    fn expr(&mut self, e: &'a Expr, f: &mut Frame<'a>) -> Code {
        if let Some((target, local)) = &f.receiver
            && std::ptr::eq(*target, e)
        {
            return Ok(format!("local.get {local}"));
        }
        let code = if let Expr::Call {
            callee, arguments, ..
        } = e
            && let Expr::FieldAccess { target, field, .. } = callee.as_ref()
            && let Some(code) = self.dispatch(e, target, field, arguments, f)?
        {
            code
        } else {
            self.value(e, f)?
        };
        if matches!(
            e,
            Expr::Unit { .. } | Expr::Bool { .. } | Expr::String { .. } | Expr::Null { .. }
        ) {
            Ok(code)
        } else {
            Ok(format!("{code} call $keep"))
        }
    }
    fn value(&mut self, e: &'a Expr, f: &mut Frame<'a>) -> Code {
        let err = |what: &str| {
            Diagnostic::compile(e.span(), format!("WebAssembly does not support {what}"))
        };
        let code = match e {
            Expr::Int { value, .. } if i32::try_from(*value).is_ok() => {
                format!("i64.const {value}")
            }
            Expr::Int { value, .. } => format!("i64.const {value} call $wide"),
            Expr::Double { value, .. } => format!(
                "i64.const {} f64.reinterpret_i64 call $float",
                value.to_bits()
            ),
            Expr::Bool { value, .. } => format!("i32.const {} call $bool", *value as u8),
            Expr::String { value, .. } => self.literal(value),
            Expr::StringInterpolation { parts, .. } => {
                let mut code = self.literal("");
                for part in parts {
                    let value = match part {
                        StringPart::Literal(s) => self.literal(s),
                        StringPart::Interpolation(e) => self.expr(e, f)?,
                    };
                    write!(code, " {value} call $add call $keep").unwrap();
                }
                code
            }
            Expr::RecordConstructor {
                name,
                arguments,
                span,
            } => self.construct(name, arguments, f, *span)?,
            Expr::RecordLiteral { fields, .. } => {
                let id = self.layout_operand(&shape(fields));
                let p = f.local();
                let mut code = format!(
                    "i32.const {id} i32.const {} call $new call $keep local.set {p}",
                    fields.len()
                );
                for (i, (_, value)) in fields.iter().enumerate() {
                    write!(
                        code,
                        " local.get {p} i32.wrap_i64 {} i64.store offset={}",
                        self.expr(value, f)?,
                        8 + 8 * i
                    )
                    .unwrap();
                }
                format!("{code} local.get {p}")
            }
            Expr::MapLiteral { entries, .. } => {
                let m = f.local();
                let mut code = format!(
                    "i32.const {} call $map call $keep local.set {m}",
                    entries.len()
                );
                for (key, value) in entries {
                    write!(
                        code,
                        " local.get {m} {} {} call $insert",
                        self.expr(key, f)?,
                        self.expr(value, f)?
                    )
                    .unwrap();
                }
                format!("{code} local.get {m}")
            }
            Expr::SetLiteral { elements, span } => {
                format!("{} call $set", self.construct("", elements, f, *span)?)
            }
            Expr::ListLiteral { elements, span } => self.construct("", elements, f, *span)?,
            Expr::FieldAccess { target, field, .. } => self.field(target, field, f)?,
            Expr::Match {
                scrutinee, arms, ..
            } => self.match_arms(scrutinee, arms, f)?,
            Expr::Identifier { name, span }
                if self
                    .layouts
                    .get(name)
                    .is_some_and(|(_, fields, _)| fields.is_empty()) =>
            {
                self.construct(name, &[], f, *span)?
            }
            Expr::Null { .. } => "i64.const 17179869184".into(),
            Expr::Unit { .. }
            | Expr::DefDecl { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeAlias { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::ModuleHeader { .. }
            | Expr::Import { .. } => UNIT.into(),
            Expr::Identifier { name, .. }
                if matches!(
                    name.as_str(),
                    "substring"
                        | "abs"
                        | "toString"
                        | "cons"
                        | "toUpperCase"
                        | "toLowerCase"
                        | "trim"
                        | "reverse"
                        | "Time#nowMillis"
                        | "Process#exit"
                ) && !self.defs.contains_key(name)
                    && !f.variables.contains_key(name)
                    && !self.globals.contains_key(name) =>
            {
                let id = match name.as_str() {
                    "abs" => "$abs",
                    "cons" => "$cons_head",
                    "toString" => "$to_string",
                    "Process#exit" => "$exit_process",
                    "Time#nowMillis" => "$now",
                    "substring" => "$substring",
                    "toUpperCase" => "$upper",
                    "toLowerCase" => "$lower",
                    "trim" => "$trim",
                    _ => "$reverse",
                };
                let slot = self.table.len();
                self.table.push(id.into());
                if self.relocatable {
                    format!("i64.const @slot{slot}")
                } else {
                    format!("i64.const {}", (5u64 << 32) + slot as u64)
                }
            }
            Expr::Identifier { name, .. }
                if self.defs.contains_key(name)
                    && !f.variables.contains_key(name)
                    && !self.globals.contains_key(name) =>
            {
                self.needed.insert(name.clone());
                let id = symbol(name);
                let index = self.table.iter().position(|s| s == &id).unwrap_or_else(|| {
                    self.table.push(id);
                    self.table.len() - 1
                });
                if self.relocatable {
                    format!("i64.const @slot{index}")
                } else {
                    format!("i64.const {}", (5u64 << 32) + index as u64)
                }
            }
            Expr::Identifier { name, span } => self.variable(name, *span, f, "get")?,
            Expr::Lambda { params, body, .. } => self.lambda(params, body, f)?,
            Expr::VarDecl {
                name,
                value,
                mutable,
                ..
            } => {
                let value = self.expr(value, f)?;
                if *mutable {
                    let local = f.local();
                    f.variables.insert(name.clone(), format!("!{local}"));
                    return Ok(format!(
                        "{value} call $cell call $keep local.set {local} {UNIT}"
                    ));
                }
                let local = f.local();
                f.variables.insert(name.clone(), local.clone());
                format!("{value} local.set {local} {UNIT}")
            }
            Expr::Assign { name, value, span } => format!(
                "{} {} {UNIT}",
                self.expr(value, f)?,
                self.variable(name, *span, f, "set")?
            ),
            Expr::Block { expressions, .. } => {
                let old = f.variables.clone();
                let mut block = String::from(UNIT);
                for child in expressions {
                    write!(block, " drop {}", self.expr(child, f)?).unwrap();
                }
                f.variables = old;
                block
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                // Wasm has no native cipher instruction adapter. Keep the
                // library's portable branch, including its argument checks.
                if matches!(condition.as_ref(), Expr::Identifier { name, .. } if name == "__mod_std_crypto__aesHasInstructions" && !f.variables.contains_key(name))
                {
                    return if let Some(no) = else_branch {
                        self.expr(no, f)
                    } else {
                        Ok(UNIT.into())
                    };
                }
                let test = self.expr(condition, f)?;
                let yes = self.expr(then_branch, f)?;
                let no = if let Some(no) = else_branch {
                    self.expr(no, f)?
                } else {
                    UNIT.into()
                };
                format!("{test} i32.wrap_i64 if (result i64) {yes} else {no} end")
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                ..
            } => {
                let values = f.local();
                let limit = f.local();
                let i = f.local();
                let value = f.local();
                let iter = self.expr(iterable, f)?;
                let saved = f.variables.clone();
                f.variables.insert(binding.clone(), value.clone());
                let code = self.expr(body, f)?;
                f.variables = saved;
                let checkpoint = f.local();
                let pair = self.layout_operand_or_zero("__Tuple2");
                format!("{iter} i32.const {pair} call $iterate call $keep local.tee {values} call $length local.set {limit} i64.const 0 local.set {i}
                        global.get $sp i64.extend_i32_u local.set {checkpoint}
                        block loop local.get {checkpoint} i32.wrap_i64 global.set $sp call $poll local.get {i} local.get {limit} i64.ge_u br_if 1
                        local.get {values} local.get {i} call $item call $keep local.set {value}
                        local.get {i} i64.const 1 i64.add local.set {i} {code} drop br 0 end end {UNIT}")
            }
            Expr::While {
                condition, body, ..
            } => {
                let test = self.expr(condition, f)?;
                let body = self.expr(body, f)?;
                let checkpoint = f.local();
                format!(
                    "global.get $sp i64.extend_i32_u local.set {checkpoint}
                    block loop local.get {checkpoint} i32.wrap_i64 global.set $sp call $poll {test} i32.wrap_i64 i32.eqz br_if 1 {body} drop br 0 end end {UNIT}"
                )
            }
            Expr::ExitTarget { kind, body, .. } => {
                f.sequence += 1;
                let id = f.sequence;
                f.exits.push((*kind, id, f.cleanups.len()));
                let body = self.expr(body, f)?;
                f.exits.pop();
                format!("block $exit{id} (result i64) {body} end")
            }
            Expr::Exit { kind, value, .. } => {
                let (_, id, depth) = *f
                    .exits
                    .iter()
                    .rev()
                    .find(|(k, ..)| k == kind)
                    .ok_or_else(|| err("nonlocal exits"))?;
                if *kind == ExitKind::Return && f.cleanups.is_empty() && f.function {
                    f.mark_tail(value);
                }
                let mut code = self.expr(value, f)?;
                let saved = f.cleanups.clone();
                while f.cleanups.len() > depth {
                    let Cleanup {
                        body: c,
                        guard,
                        variables,
                    } = f.cleanups.pop().unwrap();
                    // Cleanup sees its lexical scope, even on a return
                    // from a nested scope that shadows a resource.
                    let inner = std::mem::replace(&mut f.variables, variables);
                    write!(
                        code,
                        " i64.const 1 local.set {guard} {} drop",
                        self.expr(c, f)?
                    )
                    .unwrap();
                    f.variables = inner;
                }
                f.cleanups = saved;
                format!("{code} br $exit{id}")
            }
            Expr::Cleanup { body, cleanup, .. } => {
                // A cleanup that fails on an early exit must not run twice.
                let guard = f.local();
                let before = f.local();
                f.cleanups.push(Cleanup {
                    body: cleanup,
                    guard: guard.clone(),
                    variables: f.variables.clone(),
                });
                let body = self.expr(body, f)?;
                f.cleanups.pop();
                let depth = f.local();
                let cleanup = self.expr(cleanup, f)?;
                format!("i64.const 0 local.set {guard} global.get $sp i64.extend_i32_u local.set {before}
                    global.get $depth i64.extend_i32_u local.set {depth}
                    block $finally{guard} (result i64)
                      block $caught{guard} (result i64)
                        try_table (catch $failure $caught{guard})
                          {body} br $finally{guard}
                        end unreachable
                      end
                      local.get {depth} i32.wrap_i64 global.set $depth
                      local.get {before} i32.wrap_i64 global.set $sp call $keep
                      local.get {guard} i64.eqz if {cleanup} drop end throw $failure
                    end {cleanup} drop")
            }
            Expr::Unary { op, expr, .. } => {
                let x = self.expr(expr, f)?;
                match op {
                    UnaryOp::Plus | UnaryOp::Present => x,
                    UnaryOp::Minus => format!("{x} call $neg"),
                    UnaryOp::Narrow(NarrowKind::Float32) => {
                        format!("{x} call $real f32.demote_f64 f64.promote_f32 call $float")
                    }
                    UnaryOp::Narrow(NarrowKind::Range { min, max }) => {
                        format!("{x} i64.const {min} i64.const {max} call $narrow")
                    }
                    UnaryOp::Not => format!("{x} i32.wrap_i64 i32.eqz call $bool"),
                }
            }
            Expr::Binary { op, lhs, rhs, .. } => {
                let a = self.expr(lhs, f)?;
                let b = self.expr(rhs, f)?;
                let inst = match op {
                    Op::LogicalAnd => {
                        return Ok(format!(
                            "{a} i32.wrap_i64 if (result i64) {b} else i32.const 0 call $bool end"
                        ));
                    }
                    Op::LogicalOr => {
                        return Ok(format!(
                            "{a} i32.wrap_i64 if (result i64) i32.const 1 call $bool else {b} end"
                        ));
                    }
                    Op::Add => "call $add",
                    Op::Subtract => "call $sub",
                    Op::Multiply => "call $mul",
                    Op::Divide => "call $div",
                    Op::Remainder => "call $nonzero i64.rem_s",
                    Op::BitAnd | Op::BitOr | Op::BitXor => {
                        let instruction = match op {
                            Op::BitAnd => "and",
                            Op::BitOr => "or",
                            _ => "xor",
                        };
                        return Ok(format!(
                            "{a} call $word {b} call $word i64.{instruction} call $wide"
                        ));
                    }
                    Op::Shift(kind) => {
                        return Ok(format!(
                            "{a} {b} i64.const {} i32.const {} i32.const {} call $shift",
                            kind.bits, kind.left as u8, kind.signed as u8
                        ));
                    }
                    Op::Long(kind) | Op::ULong(kind) => {
                        let unsigned = matches!(op, Op::ULong(_));
                        let inst = match (unsigned, kind) {
                            (false, ArithOp::Add) => "call $long_add",
                            (false, ArithOp::Subtract) => "call $long_sub",
                            (false, ArithOp::Multiply) => "call $long_mul",
                            (false, ArithOp::Divide) => "call $nonzero i64.div_s",
                            (false, ArithOp::Remainder) => "call $nonzero i64.rem_s",
                            (true, ArithOp::Add) => "call $ulong_add",
                            (true, ArithOp::Subtract) => "call $ulong_sub",
                            (true, ArithOp::Multiply) => "call $ulong_mul",
                            (true, ArithOp::Divide) => "call $nonzero i64.div_u",
                            (true, ArithOp::Remainder) => "call $nonzero i64.rem_u",
                        };
                        return Ok(format!("{a} call $word {b} call $word {inst} call $wide"));
                    }
                    Op::Less => "call $lt",
                    Op::LessEqual => "call $le",
                    Op::Greater => "call $gt",
                    Op::GreaterEqual => "call $ge",
                    Op::Equal => "call $scalar_equal call $bool",
                    Op::NotEqual => "call $scalar_equal i32.eqz call $bool",
                    Op::ShiftLeft | Op::ShiftRight => {
                        let shift = if *op == Op::ShiftLeft {
                            "i32.shl"
                        } else {
                            "i32.shr_s"
                        };
                        return Ok(format!(
                            "{a} i32.wrap_i64 {b} i32.wrap_i64 {shift} i64.extend_i32_s"
                        ));
                    }
                    _ => return Err(err(&format!("{op:?}"))),
                };
                format!("{a} {b} {inst}")
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                if let Expr::Call {
                    callee: second,
                    arguments: middle,
                    ..
                } = callee.as_ref()
                    && let Expr::Call {
                        callee: first,
                        arguments: items,
                        ..
                    } = second.as_ref()
                    && matches!(first.as_ref(),Expr::Identifier{name,..} if name=="foldLeft")
                    && let ([xs], [init], [fun]) =
                        (items.as_slice(), middle.as_slice(), arguments.as_slice())
                {
                    return Ok(format!(
                        "{} {} {} call $fold",
                        self.expr(xs, f)?,
                        self.expr(init, f)?,
                        self.expr(fun, f)?
                    ));
                }
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref()
                    && field == "toString"
                    && arguments.is_empty()
                {
                    return Ok(format!("{} call $text call $string", self.expr(target, f)?));
                }
                if let Expr::Call {
                    callee: inner,
                    arguments: first,
                    ..
                } = callee.as_ref()
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && let ([a], [b]) = (first.as_slice(), arguments.as_slice())
                    && matches!(
                        name.as_str(),
                        "assertResult"
                            | "cons"
                            | "contains"
                            | "map"
                            | "filter"
                            | "__filtered"
                            | "__mapped"
                    )
                {
                    let x = self.expr(a, f)?;
                    let y = self.expr(b, f)?;
                    if matches!(name.as_str(), "map" | "filter" | "__filtered" | "__mapped") {
                        return Ok(format!(
                            "{x} {y} i32.const {} call $transform",
                            u8::from(name == "filter" || name == "__filtered")
                        ));
                    }
                    return Ok(if name == "contains" {
                        format!("{x} {y} call $contains")
                    } else if name == "cons" {
                        format!("{x} {y} call $cons")
                    } else {
                        format!("{x} {y} call $equal i32.eqz if call $assertion end {UNIT}")
                    });
                }
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref() {
                    if field == "getOrElse" && arguments.len() == 1 {
                        let x = f.local();
                        let y = f.local();
                        let mut code = format!(
                            "{} local.set {x} {} local.set {y} block (result i64)",
                            self.expr(target, f)?,
                            self.expr(&arguments[0], f)?
                        );
                        for name in ["Some", "Ok"] {
                            if self.layouts.contains_key(name) {
                                let id = self.layout_operand(name);
                                write!(code," local.get {x} i32.wrap_i64 i32.load i32.const {id} i32.eq if local.get {x} i64.const 0 call $item br 1 end").unwrap();
                            }
                        }
                        return Ok(format!("{code} local.get {y} end"));
                    }
                    let op = match (field.as_str(), arguments.len()) {
                        ("toInt", 0) => Some("i32.const 0 i32.const 0 call $read_int"),
                        ("add", 1) => Some("call $set_add"),
                        ("put", 2) => Some("call $map_put"),
                        ("get", 1) => Some("call $array_get"),
                        ("at", 1) => Some("call $array_get"),
                        ("length", 0) => Some("call $chars call $length"),
                        ("keys", 0) => Some("i32.const 0 call $map_list"),
                        ("values", 0) => Some("i32.const 8 call $map_list"),
                        ("remove", 1) => Some("call $remove"),
                        ("containsValue", 1) => Some("call $contains_value"),
                        ("tail", 0) => Some("call $tail"),
                        ("head", 0) => Some("i64.const 0 call $item"),
                        (name, n) if text_op(name, n + 1).is_some() => text_op(name, n + 1),
                        ("isEmptySet" | "isEmpty", 0) => {
                            Some("call $vector call $length i64.eqz call $bool")
                        }
                        ("foldLeft", 2) => Some("call $fold"),
                        ("map", 1) => Some("i32.const 0 call $transform"),
                        ("filter", 1) => Some("i32.const 1 call $transform"),
                        ("join" | "mkString", 1) => Some("call $join"),
                        ("containsKey", 1) => Some("call $lookup i32.eqz i32.eqz call $bool"),
                        ("isEmptyMap", 0) => Some("call $length i64.eqz call $bool"),
                        ("getOrElse", 2) => Some("call $get_or"),
                        ("sizeOf", 0) => Some("call $length"),
                        ("size", 0) => Some("call $vector call $length"),
                        ("push", 1) => Some("call $push i64.const 12884901888"),
                        ("pop", 0) => Some("call $pop"),
                        ("toList", 0) => Some("call $vector i32.const 0 call $copy"),
                        _ => None,
                    };
                    if let Some(op) = op {
                        let value = self.expr(target, f)?;
                        // A field such as Lens.get may share a name with a
                        // collection operation. Resolve only on this receiver.
                        let fields = self
                            .layouts
                            .iter()
                            .filter(|(_, (_, names, _))| names.contains(field))
                            .map(|(name, _)| self.layout_operand(name))
                            .collect::<Vec<_>>();
                        let mut args = value;
                        let mut prefix = String::new();
                        if !fields.is_empty() {
                            let local = f.local();
                            let saved = f.receiver.replace((target, local.clone()));
                            let indirect = self.indirect(callee, arguments, f);
                            f.receiver = saved;
                            let indirect = indirect?;
                            prefix = format!(
                                "{args} local.set {local} block (result i64) local.get {local} call $tag i32.const 6 i32.eq if i32.const 0 "
                            );
                            for id in fields {
                                write!(prefix, "local.get {local} i32.wrap_i64 i32.load i32.const {id} i32.eq i32.or ").unwrap();
                            }
                            write!(prefix, "if {indirect} br 2 end end ").unwrap();
                            args = format!("local.get {local}");
                        }
                        for a in arguments {
                            write!(args, " {}", self.expr(a, f)?).unwrap();
                        }
                        return Ok(if prefix.is_empty() {
                            format!("{args} {op}")
                        } else {
                            format!("{prefix}{args} {op} end")
                        });
                    }
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    if let Expr::FieldAccess { field, target, .. } = callee.as_ref()
                        && !self
                            .layouts
                            .values()
                            .any(|(_, names, _)| names.contains(field))
                    {
                        if f.receiver
                            .as_ref()
                            .is_some_and(|(e, _)| std::ptr::eq(*e, target.as_ref()))
                        {
                            let message = self.literal(&format!(
                                "WebAssembly cannot dispatch method {field} on this receiver"
                            ));
                            return Ok(format!("{message} throw $failure"));
                        }
                        // Open method constraints are specialized at the call
                        // site. Record the symbolic call in the generic object.
                        // A live, still unspecialized reference must fail at link.
                        if self.publishing && self.relocatable {
                            let mut args = self.expr(target, f)?;
                            for arg in arguments {
                                write!(args, " {}", self.expr(arg, f)?).unwrap();
                            }
                            self.unresolved.push(HostRequirement {
                                name: format!(".{field}"),
                                arity: arguments.len(),
                                foreign: None,
                            });
                            return Ok(format!("{args} call $method_{}", symbol(field)));
                        }
                        return Err(err(&format!("method {field}")));
                    }
                    return self.indirect(callee, arguments, f);
                };
                if name == "at"
                    && arguments.len() == 2
                    && !f.variables.contains_key(name)
                    && !self.defs.contains_key(name)
                    && self.globals.contains_key("__late_at")
                {
                    return Ok(format!(
                        "{} {} call $array_get",
                        self.expr(&arguments[0], f)?,
                        self.expr(&arguments[1], f)?
                    ));
                }
                if f.variables.contains_key(name) || self.globals.contains_key(name) {
                    return self.indirect(callee, arguments, f);
                }
                if self.layouts.contains_key(name) {
                    return self.construct(name, arguments, f, e.span());
                }
                if name == "__net"
                    && matches!(arguments.as_slice(), [Expr::String {value,..}] if value == "hasCiphers")
                {
                    return Ok("i64.const 0".into());
                }
                if name == "__embedded"
                    && let [Expr::String { value, .. }] = arguments.as_slice()
                {
                    let bytes = value
                        .chars()
                        .map(|c| u8::try_from(c as u32))
                        .collect::<Result<Vec<_>, _>>()
                        .map_err(|_| err("non-byte embedded data"))?;
                    return Ok(self.raw_literal(&bytes));
                }
                if name == "__extern" {
                    let [
                        Expr::String { value: library, .. },
                        Expr::String { value: host, .. },
                        _,
                        params @ ..,
                    ] = arguments.as_slice()
                    else {
                        return Err(err("unrecognized foreign function"));
                    };
                    let expected = match host.as_str() {
                        "button" | "label" | "save" | "load" | "after" => 2,
                        "guiMake" | "guiWrite" | "fetchText" => 3,
                        "guiRead" | "guiClick" | "guiInput" | "guiAction" => 2,
                        "canvas" => 2,
                        "fillRect" => 5,
                        _ => usize::MAX,
                    };
                    if self.target == WasmTarget::Wasi
                        || library != "klassic.web"
                        || params.len() != expected
                    {
                        if !self.publishing || !self.relocatable {
                            return Err(err(&format!("host import {library}.{host}")));
                        }
                        let external = format!("{library}.{host}");
                        self.unresolved.push(HostRequirement {
                            name: name.clone(),
                            arity: arguments.len(),
                            foreign: Some(external.clone()),
                        });
                        let mut code = String::new();
                        for p in params {
                            write!(code, "{} ", self.expr(p, f)?).unwrap();
                        }
                        return Ok(format!("{code}call $foreign_{}", symbol(&external)));
                    }
                    self.imports.insert(host.clone(), expected);
                    let mut code = String::new();
                    for p in params {
                        write!(code, "{} ", self.expr(p, f)?).unwrap();
                    }
                    return Ok(format!("{code}call $host_{host}"));
                }
                // Numeric lowering attaches the native packed element type
                // to array constructors. Wasm stores the tag with each value.
                let arguments = match (name.as_str(), arguments.as_slice()) {
                    ("Array#empty", [Expr::String { .. }])
                    | ("Array#fromList", [_, Expr::String { .. }])
                    | ("Array#new", [_, _, Expr::String { .. }])
                    | ("__fail", [_, _]) => &arguments[..arguments.len() - 1],
                    _ => arguments.as_slice(),
                };
                let mut args = String::new();
                for arg in arguments {
                    write!(args, "{} ", self.expr(arg, f)?).unwrap();
                }
                if !self
                    .defs
                    .get(name)
                    .is_some_and(|(p, _)| p.len() == arguments.len())
                    && let Some(op) = text_op(name, arguments.len())
                {
                    return Ok(format!("{args}{op}"));
                }
                match name.as_str() {
                    "join" | "mkString" if arguments.len() == 2 => format!("{args}call $join"),
                    "map" | "filter" if arguments.len() == 2 => format!(
                        "{args}i32.const {} call $transform",
                        u8::from(name == "filter")
                    ),
                    "Set#toList" if arguments.len() == 1 => format!("{args}i32.const 0 call $copy"),
                    "Set#intersect" if arguments.len() == 2 => {
                        format!("{args}i32.const 1 call $set_filter")
                    }
                    "Set#subtract" if arguments.len() == 2 => {
                        format!("{args}i32.const 0 call $set_filter")
                    }
                    "Set#union" if arguments.len() == 2 => format!("{args}call $concat call $set"),
                    "Set#remove" if arguments.len() == 2 => format!("{args}call $set_remove"),
                    "Set#add" if arguments.len() == 2 => format!("{args}call $set_add"),
                    "Set#empty" if arguments.is_empty() => {
                        "i32.const 0 i32.const 0 call $new call $set".into()
                    }
                    "Set#fromList" if arguments.len() == 1 => format!("{args}call $set"),
                    "Set#contains" if arguments.len() == 2 => {
                        format!("{args}call $member call $bool")
                    }
                    "Set#size" if arguments.len() == 1 => format!("{args}call $length"),
                    "foldLeft" if arguments.len() == 3 => format!("{args}call $fold"),
                    "Map#containsValue" if arguments.len() == 2 => {
                        format!("{args}call $contains_value")
                    }
                    "Set#isEmpty" if arguments.len() == 1 => {
                        format!("{args}call $length i64.eqz call $bool")
                    }
                    "abs" if arguments.len() == 1 => format!("{args}call $abs"),
                    "double" if arguments.len() == 1 => format!("{args}call $real call $float"),
                    "int" if arguments.len() == 1 => {
                        format!("{args}call $real i32.trunc_f64_s i64.extend_i32_s")
                    }
                    "floor" | "ceil" if arguments.len() == 1 => {
                        format!("{args}call $real f64.{name} i32.trunc_f64_s i64.extend_i32_s")
                    }
                    "sqrt" if arguments.len() == 1 => {
                        format!("{args}call $real f64.sqrt call $float")
                    }
                    "__float64ToInt64" if arguments.len() == 1 => {
                        format!("{args}call $real i64.trunc_f64_s call $wide")
                    }
                    "__float32ToString" if arguments.len() == 1 => {
                        format!("{args}call $real i32.const 1 call $decimal call $string")
                    }
                    "klassicNumericUInt64ToString" if arguments.len() == 1 => {
                        format!("{args}call $word i32.const 0 call $integer call $string")
                    }
                    "klassicNumericDoubleToUInt64" if arguments.len() == 1 => {
                        format!("{args}call $real i64.trunc_f64_u call $wide")
                    }
                    "klassicNumericUInt64ToDouble" if arguments.len() == 1 => {
                        format!("{args}call $word f64.convert_i64_u call $float")
                    }
                    "klassicNumericUInt64ToFloat32" if arguments.len() == 1 => {
                        format!("{args}call $word f32.convert_i64_u f64.promote_f32 call $float")
                    }
                    "klassicNumericInt64ToFloat32" if arguments.len() == 1 => {
                        format!("{args}call $word f32.convert_i64_s f64.promote_f32 call $float")
                    }
                    "String#parseInt" | "String#parseLong" | "String#isInt" | "String#isLong"
                        if arguments.len() == 1 =>
                    {
                        format!(
                            "{args}i32.const {} i32.const {} call $read_int",
                            name.ends_with("Long") as u8,
                            name.contains("#is") as u8
                        )
                    }
                    "args" | "CommandLine#args"
                        if arguments.is_empty() && !self.defs.contains_key(name) =>
                    {
                        "call $arguments".into()
                    }
                    "Math#gcd" if arguments.len() == 2 => format!("{args}call $gcd"),
                    "Math#powInt" if arguments.len() == 2 => format!("{args}call $pow"),
                    "Math#sqrtInt" if arguments.len() == 1 => {
                        format!("{args}f64.convert_i64_s f64.sqrt i64.trunc_f64_s")
                    }
                    "Random#nextInt" if arguments.len() == 1 => format!("{args}call $random"),
                    "Random#seed" if arguments.len() == 1 => {
                        format!("{args}global.set $seed {UNIT}")
                    }
                    "Time#nanos" if arguments.is_empty() => "call $nanos call $wide".into(),
                    // Wasm function values already carry the callable and environment.
                    "__handler" if arguments.len() == 1 => args,
                    "Time#nowMillis" if arguments.is_empty() => "call $now".into(),
                    "Process#exit" if arguments.len() == 1 => format!("{args}call $exit_process"),
                    "Environment#exists" if arguments.len() == 1 => {
                        format!("{args}call $environment i64.const 17179869184 i64.ne call $bool")
                    }
                    "Environment#get" if arguments.len() == 1 => format!("{args}call $environment"),
                    "__attempt" if arguments.len() == 1 => format!("{args}call $attempt"),
                    "__fail" if arguments.len() == 1 => format!("{args}throw $failure"),
                    "Map#remove" if arguments.len() == 2 => format!("{args}call $map_remove"),
                    "Map#fromPairs" if arguments.len() == 1 => format!("{args}call $from_pairs"),
                    "Map#fromLists" if arguments.len() == 2 => format!("{args}call $from_lists"),
                    "Map#empty" if arguments.is_empty() => "i32.const 0 call $map".into(),
                    "Map#size" if arguments.len() == 1 => format!("{args}call $length"),
                    "Map#isEmpty" if arguments.len() == 1 => {
                        format!("{args}call $length i64.eqz call $bool")
                    }
                    "Map#containsKey" if arguments.len() == 2 => {
                        format!("{args}call $lookup i32.eqz i32.eqz call $bool")
                    }
                    "Map#get" if arguments.len() == 2 => {
                        format!("{args}i64.const 17179869184 call $get_or")
                    }
                    "Map#getOrElse" if arguments.len() == 3 => format!("{args}call $get_or"),
                    "Map#put" if arguments.len() == 3 => format!("{args}call $map_put"),
                    "Map#keys" if arguments.len() == 1 => {
                        format!("{args}i32.const 0 call $map_list")
                    }
                    "Map#values" if arguments.len() == 1 => {
                        format!("{args}i32.const 8 call $map_list")
                    }
                    "Array#new" if arguments.len() == 2 => format!("{args}call $array_new"),
                    "Array#empty" if arguments.is_empty() => {
                        "i64.const 0 i64.const 0 call $array_new".into()
                    }
                    "Array#fromList" if arguments.len() == 1 => format!("{args}call $array_from"),
                    "Array#size" | "size" if arguments.len() == 1 => {
                        format!("{args}call $vector call $length")
                    }
                    "Array#toList" if arguments.len() == 1 => {
                        format!("{args}call $vector i32.const 0 call $copy")
                    }
                    "Array#get" if arguments.len() == 2 => {
                        let show = klassic_syntax::is_repeatable(&arguments[1]);
                        let size = show && klassic_syntax::is_repeatable(&arguments[0]);
                        format!(
                            "{args}i32.const {} i32.const {} call $index_value",
                            u8::from(show),
                            u8::from(size)
                        )
                    }
                    "Array#set" if arguments.len() == 3 => format!("{args}call $array_set {UNIT}"),
                    "Array#push" if arguments.len() == 2 => format!("{args}call $push {UNIT}"),
                    "Array#pop" if arguments.len() == 1 => format!("{args}call $pop"),
                    "cons" if arguments.len() == 2 => format!("{args}call $cons"),
                    "at" if arguments.len() == 2 => format!("{args}call $array_get"),
                    "length" if arguments.len() == 1 => format!("{args}call $chars call $length"),
                    "assert" if arguments.len() == 1 => {
                        format!("{args}i32.wrap_i64 i32.eqz if call $assertion end {UNIT}")
                    }
                    "assertResult" if arguments.len() == 2 => {
                        format!("{args}call $equal i32.eqz if call $assertion end {UNIT}")
                    }
                    "head" if arguments.len() == 1 => format!("{args}i64.const 0 call $item"),
                    "tail" if arguments.len() == 1 => format!("{args}call $tail"),
                    "isEmpty" if arguments.len() == 1 => {
                        format!("{args}call $vector call $length i64.eqz call $bool")
                    }
                    "printError" | "printlnError" if arguments.len() == 1 => {
                        let ptr = f.local();
                        let newline = if name == "printlnError" {
                            "i32.const 16 i32.const 1 call $write_error"
                        } else {
                            ""
                        };
                        format!(
                            "{args}call $text i64.extend_i32_u local.tee {ptr} i32.wrap_i64 i32.const 4 i32.add local.get {ptr} i32.wrap_i64 i32.load call $write_error {newline} {UNIT}"
                        )
                    }
                    "__zoneOffset" if arguments.len() == 1 => {
                        format!("{args}call $word call $zone_offset call $wide")
                    }
                    "sleep"
                        if self.target == WasmTarget::Web
                            && self.publishing
                            && self.relocatable =>
                    {
                        self.unresolved.push(HostRequirement {
                            name: name.clone(),
                            arity: arguments.len(),
                            foreign: None,
                        });
                        format!("{args}call $word call $sleep {UNIT}")
                    }
                    "sleep" if self.target == WasmTarget::Web => {
                        return Err(Diagnostic::compile(e.span(), BLOCKING_SLEEP));
                    }
                    "sleep" if arguments.len() == 1 => {
                        format!("{args}call $word call $sleep {UNIT}")
                    }
                    "println" if arguments.len() == 1 => {
                        format!("{args}call $print i32.const 16 i32.const 1 call $write {UNIT}")
                    }
                    "print" if arguments.len() == 1 => format!("{args}call $print {UNIT}"),
                    "toString" if arguments.len() == 1 => format!("{args}call $text call $string"),
                    _ if self
                        .defs
                        .get(name)
                        .is_some_and(|(params, _)| params.len() == arguments.len()) =>
                    {
                        self.needed.insert(name.clone());
                        if f.cleanups.is_empty()
                            && f.tails.iter().any(|tail| std::ptr::eq(*tail, e))
                        {
                            format!(
                                "{args}local.get $base global.set $sp call $leave return_call {}",
                                symbol(name)
                            )
                        } else {
                            format!("{args}call {}", symbol(name))
                        }
                    }
                    _ if self.publishing && self.relocatable => {
                        self.unresolved.push(HostRequirement {
                            name: name.clone(),
                            arity: arguments.len(),
                            foreign: None,
                        });
                        format!("{args}call $host_{}", symbol(name))
                    }
                    _ => {
                        return Err(err(&format!(
                            "call to '{name}' with {} arguments",
                            arguments.len()
                        )));
                    }
                }
            }
            _ => {
                return Err(err(&format!(
                    "expression {}",
                    format!("{e:?}").split_whitespace().next().unwrap_or("?")
                )));
            }
        };
        Ok(code)
    }
}
