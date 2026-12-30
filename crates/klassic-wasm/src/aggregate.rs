//! Product/sum layouts. Each value starts with a constructor id and field
//! count. The expression after a constructor check is evaluated lazily.
use super::{Code, Frame, Linker};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, MatchArm, Pattern};
use std::fmt::Write;

pub(super) const BUILTINS: [(&str, i32); 9] = [
    ("String", 2),
    ("List", 6),
    ("Array", 9),
    ("Map", 10),
    ("Set", 13),
    ("Boolean", 1),
    ("Double", 12),
    ("Long", 11),
    ("Int", 0),
];

impl<'a> Linker<'a> {
    // The shared lowering leaves overloaded methods on their receivers.
    // Read the receiver once, then choose the nominal implementation by
    // layout. Builtins and function-valued fields share the fallback.
    pub(super) fn dispatch(
        &mut self,
        call: &'a Expr,
        target: &'a Expr,
        field: &str,
        args: &'a [Expr],
        f: &mut Frame<'a>,
    ) -> Result<Option<String>, Diagnostic> {
        if field == "toString" {
            return Ok(None);
        }
        let mut choices = Vec::new();
        for name in self.layouts.keys() {
            let owner = self.owners.get(name).unwrap_or(name);
            let key = format!("__ext_{owner}_{field}");
            if self
                .defs
                .get(&key)
                .is_some_and(|(params, _)| params.len() == args.len() + 1)
            {
                choices.push((self.layout_operand(name), key));
            }
        }
        let primitives: Vec<_> = BUILTINS
            .into_iter()
            .filter_map(|(name, tag)| {
                let key = format!("__ext_{name}_{field}");
                let (params, _) = self.defs.get(&key)?;
                (params.len() == args.len() + 1).then_some((tag, key))
            })
            .collect();
        if choices.is_empty() && primitives.is_empty() {
            return Ok(None);
        }
        let value = self.expr(target, f)?;
        let local = f.local();
        let mut code = format!(
            "{value} local.set {local} block (result i64) local.get {local} call $tag i32.const 6 i32.eq if "
        );
        let mut arguments = String::new();
        for arg in args {
            write!(arguments, "{} ", self.expr(arg, f)?).unwrap();
        }
        for (tag, key) in choices {
            write!(code, "local.get {local} i32.wrap_i64 i32.load i32.const {tag} i32.eq if local.get {local} {arguments}call {} br 2 end ",super::symbol(&key)).unwrap();
            self.needed.insert(key);
        }
        code.push_str("end ");
        for (tag, key) in primitives {
            write!(
                code,
                "local.get {local} call $tag i32.const {tag} i32.eq if "
            )
            .unwrap();
            if tag == 6 {
                // A list has layout zero. Other aggregates carry a nominal id.
                write!(code, "local.get {local} i32.wrap_i64 i32.load i32.eqz if local.get {local} {arguments}call {} br 2 end end ",super::symbol(&key)).unwrap();
            } else {
                write!(
                    code,
                    "local.get {local} {arguments}call {} br 1 end ",
                    super::symbol(&key)
                )
                .unwrap();
            }
            self.needed.insert(key);
        }
        let saved = f.receiver.replace((target, local));
        let fallback = self.value(call, f);
        f.receiver = saved;
        Ok(Some(format!("{code} {} end", fallback?)))
    }

    pub(super) fn construct(
        &mut self,
        name: &str,
        args: &'a [Expr],
        f: &mut Frame<'a>,
        span: Span,
    ) -> Code {
        let Some((_, fields, _)) = self.layouts.get(name) else {
            return Err(Diagnostic::compile(
                span,
                format!("unknown Wasm constructor {name}"),
            ));
        };
        if !name.is_empty() && fields.len() != args.len() {
            return Err(Diagnostic::compile(
                span,
                format!("Wasm layout mismatch for {name}"),
            ));
        }
        let id = self.layout_operand(name);
        let p = f.local();
        let mut code = format!(
            "i32.const {id} i32.const {} call $new call $keep local.set {p}",
            args.len()
        );
        for (i, arg) in args.iter().enumerate() {
            write!(
                code,
                " local.get {p} i32.wrap_i64 {} i64.store offset={}",
                self.expr(arg, f)?,
                8 + 8 * i
            )
            .unwrap();
        }
        Ok(format!("{code} local.get {p}"))
    }

    pub(super) fn field(&mut self, target: &'a Expr, field: &str, f: &mut Frame<'a>) -> Code {
        let p = f.local();
        let value = self.expr(target, f)?;
        self.load_field(value, &p, field, target.span())
    }

    pub(super) fn load_field(&mut self, value: String, p: &str, field: &str, span: Span) -> Code {
        if !self.relocatable
            && !self
                .layouts
                .values()
                .any(|(_, fields, _)| fields.iter().any(|name| name == field))
        {
            return Err(Diagnostic::compile(
                span,
                format!("unknown Wasm field {field}"),
            ));
        }
        let cases = if self.relocatable {
            let index = self.field_reads.len();
            self.field_reads.push((field.into(), p.into()));
            format!("@read{index}")
        } else {
            self.field_cases(p, field)
        };
        Ok(format!(
            "{value} local.set {p} block (result i64) {cases} unreachable end"
        ))
    }

    pub(super) fn field_cases(&self, p: &str, field: &str) -> String {
        let mut code = String::new();
        for (id, fields, _) in self.layouts.values() {
            if let Some(i) = fields.iter().position(|s| s == field) {
                write!(code," local.get {p} i32.wrap_i64 i32.load i32.const {id} i32.eq if local.get {p} i32.wrap_i64 i64.load offset={} br 1 end",8+8*i).unwrap();
            }
        }
        code
    }

    fn pattern(&mut self, pattern: &Pattern, value: String, f: &mut Frame<'a>) -> Code {
        Ok(match pattern {
            Pattern::Wildcard { .. } => "i32.const 1".into(),
            Pattern::LiteralString { value: s, .. } => {
                format!("{value} {} call $equal", self.literal(s))
            }
            Pattern::LiteralInt { value: n, .. } => format!("{value} i64.const {n} i64.eq"),
            Pattern::LiteralBool { value: b, .. } => {
                format!("{value} i32.const {} call $bool i64.eq", *b as u8)
            }
            Pattern::LiteralNull { .. } => format!("{value} i64.const 17179869184 i64.eq"),
            Pattern::Variable { name, .. } => {
                let local = f.local();
                f.variables.insert(name.clone(), local.clone());
                format!("{value} local.set {local} i32.const 1")
            }
            Pattern::Constructor { name, args, .. } if name == "__Nil" && args.is_empty() => {
                format!(
                    "{value} i32.const 0 call $is_layout if (result i32) {value} call $length i64.eqz else i32.const 0 end"
                )
            }
            Pattern::Constructor { name, args, .. } if name == "__Cons" && args.len() == 2 => {
                let head = self.pattern(&args[0], format!("{value} i64.const 0 call $item"), f)?;
                let tail = self.pattern(&args[1], format!("{value} call $tail call $keep"), f)?;
                format!(
                    "{value} i32.const 0 call $is_layout if (result i32) {value} call $length i64.eqz if (result i32) i32.const 0 else {head} if (result i32) {tail} else i32.const 0 end end else i32.const 0 end"
                )
            }
            Pattern::Constructor { name, args, span } => {
                let name = name.strip_prefix('#').unwrap_or(name);
                let Some((_, fields, _)) = self.layouts.get(name) else {
                    return Err(Diagnostic::compile(
                        *span,
                        format!("unknown Wasm pattern {name}"),
                    ));
                };
                let id = self.layout_operand(name);
                let mut test = format!("{value} i32.const {id} call $is_layout");
                let fields = fields.clone();
                for (i, arg) in args.iter().enumerate() {
                    let (index, inner) = match arg {
                        Pattern::Field { name, value, span } => {
                            let pos = fields.iter().position(|s| s == name).ok_or_else(|| {
                                Diagnostic::compile(*span, "missing Wasm pattern field")
                            })?;
                            (pos, value.as_ref())
                        }
                        _ => (i, arg),
                    };
                    let child = self.pattern(
                        inner,
                        format!("{value} i32.wrap_i64 i64.load offset={}", 8 + index * 8),
                        f,
                    )?;
                    write!(test, " if (result i32) {child} else i32.const 0 end").unwrap();
                }
                test
            }
            Pattern::Field { span, .. } => {
                return Err(Diagnostic::compile(*span, "misplaced Wasm pattern field"));
            }
        })
    }

    pub(super) fn match_arms(
        &mut self,
        subject: &'a Expr,
        arms: &'a [MatchArm],
        f: &mut Frame<'a>,
    ) -> Code {
        let local = f.local();
        let mut code = format!(
            "{} local.set {local} block (result i64)",
            self.expr(subject, f)?
        );
        for arm in arms {
            let saved = f.variables.clone();
            let mut test = self.pattern(&arm.pattern, format!("local.get {local}"), f)?;
            if let Some(guard) = &arm.guard {
                write!(
                    test,
                    " if (result i32) {} i32.wrap_i64 else i32.const 0 end",
                    self.expr(guard, f)?
                )
                .unwrap();
            }
            write!(code, " {test} if {} br 1 end", self.expr(&arm.body, f)?).unwrap();
            f.variables = saved;
        }
        Ok(format!("{code} unreachable end"))
    }

    pub(super) fn descriptions(&mut self) -> String {
        let mut code = String::from(
            "(func $describe (param $p i32) (result i32) (local $id i32) local.get $p i32.load local.set $id ",
        );
        for (name, (id, fields, record)) in self.layouts.clone() {
            if name.is_empty() {
                continue;
            }
            let owner = self.owners.get(&name).unwrap_or(&name);
            let custom = format!("__ext_{owner}_toString");
            if self
                .defs
                .get(&custom)
                .is_some_and(|(args, _)| args.len() == 1)
            {
                self.needed.insert(custom.clone());
                write!(code,"local.get $id i32.const {id} i32.eq if local.get $p i64.extend_i32_u i64.const 25769803776 i64.or call {} i32.wrap_i64 return end ",super::symbol(&custom)).unwrap();
                continue;
            }
            let tuple = klassic_syntax::is_tuple_name(&name);
            let record = record && !tuple;
            let anonymous = name.starts_with('@');
            let mut prefix = if tuple {
                String::new()
            } else if name.starts_with('@') {
                "record".into()
            } else {
                // Keep the qualified layout for dispatch, but display the
                // constructor as written in the defining module.
                klassic_syntax::written_name(&name).to_owned()
            };
            if record {
                prefix.push_str(if fields.is_empty() { " {" } else { " { " })
            } else if !fields.is_empty() {
                prefix.push('(')
            }
            write!(
                code,
                "local.get $id i32.const {id} i32.eq if {} ",
                self.literal(&prefix)
            )
            .unwrap();
            for (i, field) in fields.iter().enumerate() {
                if i > 0 {
                    write!(
                        code,
                        "{} call $add ",
                        self.literal(if record { "; " } else { ", " })
                    )
                    .unwrap();
                }
                if record {
                    write!(
                        code,
                        "{} call $add ",
                        self.literal(&format!("{field}{}", if anonymous { ": " } else { " = " }))
                    )
                    .unwrap();
                }
                write!(
                    code,
                    "local.get $p i64.load offset={} call $add ",
                    8 + 8 * i
                )
                .unwrap();
            }
            if record || !fields.is_empty() {
                write!(
                    code,
                    "{} call $add ",
                    self.literal(if record && fields.is_empty() {
                        "}"
                    } else if record {
                        " }"
                    } else {
                        ")"
                    })
                )
                .unwrap();
            }
            code.push_str("i32.wrap_i64 return end ");
        }
        code.push_str("local.get $p call $list_text)");
        code
    }
}
