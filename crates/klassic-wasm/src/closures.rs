//! Named functions carry a table index. A closure carries an environment
//! whose first word is the table index. Mutable captures share their cell.
use super::{Code, Frame, Linker};
use klassic_syntax::Expr;
use std::fmt::Write;

impl<'a> Linker<'a> {
    pub(super) fn lambda(
        &mut self,
        params: &[String],
        body: &'a Expr,
        outer: &mut Frame<'a>,
    ) -> Code {
        let index = self.table.len();
        let id = format!("$closure_{}_{}", self.owner, index);
        self.table.push(id.clone());
        let mut frame = Frame::default();
        let mut refs = std::collections::BTreeSet::new();
        fn collect(e: &Expr, set: &mut std::collections::BTreeSet<String>) {
            if let Expr::Identifier { name, .. } | Expr::Assign { name, .. } = e {
                set.insert(name.clone());
            }
            e.for_each_child(&mut |e| collect(e, set));
        }
        collect(body, &mut refs);
        let captures: Vec<_> = refs
            .into_iter()
            .filter(|n| outer.variables.contains_key(n) && !params.contains(n))
            .collect();
        let env = outer.local();
        let slot = if self.relocatable {
            format!("@slot{index}")
        } else {
            index.to_string()
        };
        let mut init = format!(
            "i64.const {slot} i32.wrap_i64 i32.const {} call $new i32.wrap_i64 i64.extend_i32_u i64.const 30064771072 i64.or local.set {env}",
            captures.len() + 1
        );
        // The final environment field holds the declared arity, so calling
        // a function field can distinguish a receiver from a plain dictionary.
        write!(
            init,
            " local.get {env} i32.wrap_i64 i64.const {} i64.store offset={}",
            params.len(),
            8 + 8 * captures.len()
        )
        .unwrap();
        let mut load = String::new();
        for (n, name) in captures.iter().enumerate() {
            let local = frame.local();
            let offset = 8 + n * 8;
            let source = &outer.variables[name];
            let raw = source.trim_start_matches('!');
            write!(
                init,
                " local.get {env} i32.wrap_i64 local.get {raw} i64.store offset={offset}"
            )
            .unwrap();
            write!(
                load,
                "local.get $env i32.wrap_i64 i64.load offset={offset} local.set {local} "
            )
            .unwrap();
            let binding = if source.starts_with('!') {
                format!("!{local}")
            } else {
                local
            };
            frame.variables.insert(name.clone(), binding);
        }
        let mut sig = String::from("(param $env i64)");
        for (i, name) in params.iter().enumerate() {
            frame.variables.insert(name.clone(), format!("$p{i}"));
            write!(sig, "(param $p{i} i64)").unwrap();
        }
        let code = self.expr(body, &mut frame)?;
        writeln!(
            self.lambdas,
            "(func {id} {sig} (result i64) (local $base i32) {} call $enter global.get $sp local.set $base local.get $env call $keep drop {load} {code} local.get $base global.set $sp call $leave )",
            frame.locals
        )
        .unwrap();
        Ok(format!("{init} local.get {env}"))
    }

    pub(super) fn indirect(
        &mut self,
        callee: &'a Expr,
        args: &'a [Expr],
        f: &mut Frame<'a>,
    ) -> Code {
        let fun = f.local();
        let mut receiver = None;
        let callee_code = if let Expr::FieldAccess { target, field, .. } = callee {
            let local = f.local();
            let value = self.expr(target, f)?;
            let code = self.load_field(value, &local, field, target.span())?;
            receiver = Some(local);
            code
        } else {
            self.expr(callee, f)?
        };
        let mut init = format!("{callee_code} local.set {fun}");
        let mut push = String::new();
        for arg in args {
            let local = f.local();
            write!(init, " {} local.set {local}", self.expr(arg, f)?).unwrap();
            write!(push, "local.get {local} ").unwrap();
        }
        let signature = "(param i64)".repeat(args.len());
        let closure = format!(
            "local.get {fun} {push}local.get {fun} i32.wrap_i64 i32.load call_indirect (param i64) {signature} (result i64)"
        );
        let closure = if let Some(receiver) = receiver {
            format!("local.get {fun} i32.wrap_i64 local.get {fun} call $length i32.wrap_i64 i32.const 8 i32.mul i32.add i64.load i64.const {} i64.eq if (result i64)
               local.get {fun} local.get {receiver} {push}local.get {fun} i32.wrap_i64 i32.load call_indirect (param i64 i64) {signature} (result i64)
               else {closure} end",args.len()+1)
        } else {
            closure
        };
        Ok(format!(
            "{init} local.get {fun} call $tag i32.const 7 i32.eq if (result i64)
            {closure}
            else {push}local.get {fun} i32.wrap_i64 call_indirect {signature} (result i64) end"
        ))
    }
}
