//! A relocatable object per reachable function. Code uses symbolic function
//! and global identifiers. Byte addresses and table slots are object-relative.
use super::{Frame, Linker, symbol};
use klassic_span::{Diagnostic, with_span_base};
use klassic_syntax::{Expr, ModuleStore, Pattern};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;
use std::mem;

#[derive(Default, serde::Serialize, serde::Deserialize)]
pub(super) struct Object {
    code: String,
    field_reads: Vec<(String, String)>,
    lambdas: String,
    imports: BTreeMap<String, usize>,
    calls: BTreeSet<String>,
    table: Vec<String>,
    data: Vec<u8>,
}

#[derive(Default, serde::Serialize)]
struct Dependencies {
    bindings: BTreeMap<String, (bool, Option<usize>)>,
    constructors: BTreeMap<String, Vec<String>>,
    fields: BTreeSet<String>,
    callable_fields: BTreeSet<(String, String)>,
    methods: BTreeMap<(String, String), String>,
}

impl<'a> Linker<'a> {
    pub(super) fn layout_operand(&self, name: &str) -> String {
        if self.relocatable {
            format!("@layout{}", symbol(name))
        } else {
            self.layouts[name].0.to_string()
        }
    }

    pub(super) fn layout_operand_or_zero(&self, name: &str) -> String {
        if self.layouts.contains_key(name) {
            self.layout_operand(name)
        } else {
            "0".into()
        }
    }

    fn constructor_dependency(&self, name: &str, out: &mut Dependencies) {
        if let Some((_, fields, _)) = self.layouts.get(name) {
            out.constructors
                .entry(name.into())
                .or_insert_with(|| fields.clone());
        }
    }

    fn pattern_dependencies(&self, pattern: &Pattern, out: &mut Dependencies) {
        match pattern {
            Pattern::Constructor { name, args, .. } => {
                self.constructor_dependency(name.strip_prefix('#').unwrap_or(name), out);
                for arg in args {
                    self.pattern_dependencies(arg, out);
                }
            }
            Pattern::Field { value, .. } => self.pattern_dependencies(value, out),
            _ => {}
        }
    }

    // Changes to a referenced symbol's binding kind or arity affect codegen.
    // Inlined bodies and specializations are already part of the lowered tree.
    fn references(&self, e: &Expr, out: &mut Dependencies) {
        match e {
            Expr::Identifier { name, .. } => self.constructor_dependency(name, out),
            Expr::RecordConstructor { name, .. } => self.constructor_dependency(name, out),
            Expr::RecordLiteral { fields, .. } => {
                self.constructor_dependency(&super::shape(fields), out)
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.pattern_dependencies(&arm.pattern, out);
                }
            }
            Expr::Foreach { .. } => self.constructor_dependency("__Tuple2", out),
            _ => {}
        }
        if let Expr::Identifier { name, .. } | Expr::Assign { name, .. } = e {
            out.bindings.entry(name.clone()).or_insert_with(|| {
                (
                    self.globals.contains_key(name),
                    self.defs.get(name).map(|(p, _)| p.len()),
                )
            });
        }
        if matches!(e, Expr::Identifier { name, .. } if name == "at") {
            out.bindings.insert(
                "__late_at".into(),
                (self.globals.contains_key("__late_at"), None),
            );
        }
        if let Expr::FieldAccess { field, .. } = e
            && self
                .layouts
                .values()
                .any(|(_, fields, _)| fields.contains(field))
        {
            out.fields.insert(field.clone());
        }
        if let Expr::Call { callee, .. } = e
            && let Expr::FieldAccess { field, .. } = callee.as_ref()
        {
            if field == "getOrElse" {
                for name in ["Some", "Ok"] {
                    self.constructor_dependency(name, out);
                }
            }
            // Calls can select an extension or a function-valued field.
            // Plain reads use the final linker's field offsets instead.
            for (name, (_, fields, _)) in &self.layouts {
                if fields.contains(field) {
                    out.callable_fields.insert((name.clone(), field.clone()));
                }
                let owner = self.owners.get(name).unwrap_or(name);
                let key = format!("__ext_{owner}_{field}");
                if let Some((params, _)) = self.defs.get(&key) {
                    out.methods
                        .insert((name.clone(), field.clone()), key.clone());
                    out.bindings.insert(key, (false, Some(params.len())));
                }
            }
            for (owner, _) in super::aggregate::BUILTINS {
                let key = format!("__ext_{owner}_{field}");
                let arity = self.defs.get(&key).map(|(p, _)| p.len());
                if arity.is_some() {
                    out.bindings.insert(key, (false, arity));
                }
            }
        }
        e.for_each_child(&mut |child| self.references(child, out));
    }

    fn swap_object(&mut self, obj: &mut Object) {
        mem::swap(&mut self.lambdas, &mut obj.lambdas);
        mem::swap(&mut self.field_reads, &mut obj.field_reads);
        mem::swap(&mut self.needed, &mut obj.calls);
        mem::swap(&mut self.table, &mut obj.table);
        mem::swap(&mut self.imports, &mut obj.imports);
        mem::swap(&mut self.data, &mut obj.data);
        self.relocatable = !self.relocatable;
    }

    // Each worker sees the same definitions. Data, table entries and
    // imports are local to the object until the ordered relocation pass.
    pub(super) fn wave(
        &mut self,
        names: &[String],
        store: Option<&dyn ModuleStore>,
        jobs: usize,
    ) -> Vec<Result<(Object, bool), Diagnostic>> {
        let width = jobs.min(names.len());
        if width < 2 {
            return names
                .iter()
                .map(|n| self.compile_object(n, store))
                .collect();
        }
        std::thread::scope(|scope| {
            let run = |chunk: &[String]| {
                let mut local = Linker {
                    target: self.target,
                    defs: self.defs.clone(),
                    layouts: self.layouts.clone(),
                    owners: self.owners.clone(),
                    globals: self.globals.clone(),
                    ..Default::default()
                };
                chunk
                    .iter()
                    .map(|n| local.compile_object(n, store))
                    .collect::<Vec<_>>()
            };
            let mut chunks = names.chunks(names.len().div_ceil(width));
            let first = chunks.next().unwrap();
            let workers: Vec<_> = chunks
                .map(|chunk| {
                    let worker = std::thread::Builder::new()
                        .stack_size(16 * 1024 * 1024)
                        .spawn_scoped(scope, move || run(chunk));
                    (chunk, worker)
                })
                .collect();
            let mut results = run(first);
            for (chunk, worker) in workers {
                results.extend(match worker {
                    Ok(handle) => handle
                        .join()
                        .unwrap_or_else(|panic| std::panic::resume_unwind(panic)),
                    Err(_) => run(chunk),
                });
            }
            results
        })
    }

    // An additive recursion with a fixed left operand can retain just its
    // pending count. Unwind one addition at a time to preserve overflow and
    // floating-point rounding. No reassociation or source-level rewrite.
    fn counted_recursion(
        &mut self,
        name: &str,
        body: &'a Expr,
        f: &mut Frame<'a>,
    ) -> Result<Option<String>, Diagnostic> {
        let Expr::If {
            condition,
            then_branch,
            else_branch: Some(other),
            ..
        } = body
        else {
            return Ok(None);
        };
        let Expr::Binary {
            op: super::Op::Add,
            lhs,
            rhs,
            ..
        } = other.as_ref()
        else {
            return Ok(None);
        };
        let Expr::Call {
            callee, arguments, ..
        } = rhs.as_ref()
        else {
            return Ok(None);
        };
        if !matches!(lhs.as_ref(), Expr::Int { .. })
            || !matches!(callee.as_ref(), Expr::Identifier {name: n, ..} if n == name)
            || self.defs[name].0.len() != arguments.len()
            || f.variables.contains_key(name)
        {
            return Ok(None);
        }
        let pending = f.local();
        let result = f.local();
        let test = self.expr(condition, f)?;
        let base = self.expr(then_branch, f)?;
        let left = self.expr(lhs, f)?;
        let mut recur = String::new();
        let mut roots = String::new();
        for (i, arg) in arguments.iter().enumerate() {
            write!(recur, "{} ", self.expr(arg, f)?).unwrap();
            write!(roots, "local.get $p{i} call $keep drop ").unwrap();
        }
        for i in (0..arguments.len()).rev() {
            write!(recur, "local.set $p{i} ").unwrap()
        }
        Ok(Some(format!("block (result i64) loop
            {test} i32.wrap_i64 if {base} br 2 end
            {recur} local.get $base global.set $sp {roots}call $poll
            local.get {pending} i64.const 1 i64.add local.set {pending} br 0
            end unreachable end local.set {result}
            block loop local.get {pending} i64.eqz br_if 1
            {left} local.get {result} call $add local.set {result}
            local.get {pending} i64.const 1 i64.sub local.set {pending} br 0 end end local.get {result}")))
    }

    fn compile_object(
        &mut self,
        name: &str,
        store: Option<&dyn ModuleStore>,
    ) -> Result<(Object, bool), Diagnostic> {
        let (params, body) = self.defs[name];
        let kind = if name.starts_with("__mod_std_") {
            "std-wasm-object-2"
        } else {
            "wasm-object-2"
        };
        let key = store.and_then(|_| {
            let mut abi = Dependencies::default();
            self.references(body, &mut abi);
            with_span_base(body.span().start, || {
                postcard::to_allocvec(&(name, params, body, self.target as u8, abi)).ok()
            })
        });
        if let (Some(store), Some(key)) = (store, &key)
            && let Some(bytes) = store.read(kind, key)
            && let Ok(obj) = postcard::from_bytes(&bytes)
        {
            return Ok((obj, true));
        }
        let mut frame = Frame {
            function: true,
            ..Default::default()
        };
        frame.mark_tail(body);
        let mut roots = String::new();
        let mut signature = String::new();
        for (i, p) in params.iter().enumerate() {
            frame.variables.insert(p.clone(), format!("$p{i}"));
            write!(roots, "local.get $p{i} call $keep drop ").unwrap();
            write!(signature, "(param $p{i} i64)").unwrap();
        }
        let mut obj = Object::default();
        self.owner = symbol(name);
        self.swap_object(&mut obj);
        // Lists are packed vectors here. Repeated prefix cons would make the
        // standard library's range construction quadratic.
        let code = if name == "__mod_std_list__rangeOnto" && params.len() == 3 {
            Ok("local.get $p0 local.get $p1 local.get $p2 call $range_onto".to_owned())
        } else if name == "__mod_std_crypto__randomBytes" && params.len() == 1 {
            Ok("local.get $p0 call $random_bytes".to_owned())
        } else if name == "__mod_std_net__netTextOf" && params.len() == 3 {
            Ok("local.get $p0 local.get $p1 local.get $p2 call $byte_slice".to_owned())
        } else if let Some(code) = self.counted_recursion(name, body, &mut frame)? {
            Ok(code)
        } else {
            self.expr(body, &mut frame)
        };
        self.swap_object(&mut obj);
        obj.code = format!(
            "(func {} {signature} (result i64) (local $base i32) {} call $enter global.get $sp local.set $base {roots}call $poll {} local.get $base global.set $sp call $leave )",
            symbol(name),
            frame.locals,
            code?
        );
        if let (Some(store), Some(key)) = (store, key)
            && let Ok(bytes) = postcard::to_allocvec(&obj)
        {
            store.write(kind, &key, &bytes);
        }
        Ok((obj, false))
    }

    pub(super) fn relocate(&mut self, obj: Object) {
        self.needed.extend(obj.calls);
        self.imports.extend(obj.imports);
        for word in obj
            .code
            .split_ascii_whitespace()
            .chain(obj.lambdas.split_ascii_whitespace())
        {
            if let Some(index) = word
                .strip_prefix("@read")
                .and_then(|n| n.parse::<usize>().ok())
            {
                let (field, local) = &obj.field_reads[index];
                self.functions.push_str(&self.field_cases(local, field));
            } else if let Some(layout) = word.strip_prefix("@layout") {
                write!(self.functions, "{}", self.layout_ids[layout]).unwrap();
            } else if let Some(address) = word
                .strip_prefix("@data")
                .and_then(|n| n.parse::<usize>().ok())
            {
                write!(self.functions, "{}", address + self.data.len()).unwrap();
            } else if let Some(slot) = word
                .strip_prefix("@slot")
                .and_then(|n| n.parse::<usize>().ok())
            {
                write!(
                    self.functions,
                    "{}",
                    (5u64 << 32) + (slot + self.table.len()) as u64
                )
                .unwrap();
            } else {
                self.functions.push_str(word);
            }
            self.functions.push(' ');
        }
        self.table.extend(obj.table);
        self.data.extend(obj.data);
    }
}
