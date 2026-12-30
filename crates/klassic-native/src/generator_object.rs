//! Persist native text only when its full environment is known. A scalar
//! activation with no captures or calls depends on its frame and arithmetic
//! ABI. Overflow exits are linked to new source-specific reports on each run.
use super::generator_debug::{ObjectNotes, Surroundings};
use super::{BinaryOp, Diagnostic, Emitter, Expr, Label, LateReport, Machine, Span, ValueType};
use crate::machine::ObjectCode;
use crate::{BuildSession, NativeCompilerConfig};
use klassic_span::with_span_base;

#[derive(serde::Serialize, serde::Deserialize)]
struct Body {
    text: ObjectCode,
    debug: ObjectNotes,
    frame: u32,
    reports: Vec<(usize, Span, Vec<usize>)>,
}

pub const NATIVE_LAYOUT: &str = "native-layout-2";

#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Unit<T = Vec<u8>> {
    path: String,
    start: usize,
    end: usize,
    code: usize,
    object: T,
}

fn closed<'a>(node: &'a Expr, names: &mut Vec<&'a str>) -> bool {
    match node {
        Expr::Identifier { name, .. } => names.contains(&name.as_str()),
        Expr::Int { .. } => true,
        Expr::Block { expressions, .. } => {
            let depth = names.len();
            let ok = expressions.iter().all(|e| closed(e, names));
            names.truncate(depth);
            ok
        }
        Expr::VarDecl {
            name,
            value,
            annotation: None,
            ..
        } => {
            if !closed(value, names) {
                return false;
            }
            names.push(name);
            true
        }
        Expr::Assign { name, value, .. } => names.contains(&name.as_str()) && closed(value, names),
        Expr::Binary {
            op:
                BinaryOp::Add
                | BinaryOp::Subtract
                | BinaryOp::Multiply
                | BinaryOp::BitAnd
                | BinaryOp::BitOr
                | BinaryOp::BitXor,
            lhs,
            rhs,
            ..
        } => closed(lhs, names) && closed(rhs, names),
        _ => false,
    }
}

impl<M: Machine> Emitter<M> {
    fn note_body(&mut self, body: &Expr, code: usize, object: &[u8]) {
        if !self.is_draft
            && super::generator_inline::size(body) > super::generator_inline::LARGEST
            && let Some(view) = self.source.user_view.as_ref()
            && let Some((file, start)) = view.origin(body.span().start)
        {
            self.link_units.push(Unit {
                path: file.name().to_owned(),
                start,
                end: start + (body.span().end - body.span().start),
                code,
                object: object.to_vec(),
            });
        }
    }

    pub(super) fn compile_body(
        &mut self,
        index: usize,
        body: &Expr,
        session: BuildSession<'_>,
        config: NativeCompilerConfig,
    ) -> Result<ValueType, Diagnostic> {
        let Some(store) = session.store else {
            return self.expression(body);
        };
        let (name, info) = &self.functions[index];
        let mut names: Vec<_> = info.params.iter().map(|(s, _)| s.as_str()).collect();
        if self.profile.is_some()
            || self.expansion.is_some()
            || !self.inlined_at.is_empty()
            || self.retreat.is_some()
            || !self.homes.is_empty()
            || !info.lambda_params.is_empty()
            || !info.dict_params.is_empty()
            || !info.capture_params.is_empty()
            || info.global_params.as_ref().is_some_and(|p| !p.is_empty())
            || info.ret != ValueType::Int
            || info.params.iter().any(|(_, ty)| *ty != ValueType::Int)
            || !closed(body, &mut names)
        {
            return self.expression(body);
        }
        let base = body.span().start;
        let key = with_span_base(base, || {
            postcard::to_allocvec(&(
                name,
                &names,
                body,
                format!("{config:?}"),
                self.is_draft,
                self.asm.flow().on,
                self.next_local_offset,
                self.scopes.len(),
            ))
        });
        let Ok(key) = key else {
            return self.expression(body);
        };
        let kind = if name.starts_with("__mod_std_") {
            "std-native-text-1"
        } else {
            "native-text-1"
        };
        let name = name.clone();
        self.asm.extend_branches();
        self.debug_line(Some(body.span()));
        let at = self.asm.object_position();
        let notes = self.debug.position(at.code);
        let first_report = self.late_reports.len();
        if let Some(bytes) = store.read(kind, &key)
            && let Ok(object) = with_span_base(base, || postcard::from_bytes::<Body>(&bytes))
        {
            self.note_body(body, at.code, &bytes);
            self.asm.append_object(&object.text, at);
            self.debug.insert(notes, at.code, object.debug);
            self.max_local_offset = self.max_local_offset.max(object.frame);
            for (local, span, indices) in object.reports {
                self.late_reports.push(LateReport {
                    message: "integer overflow",
                    function: self.traced_function(),
                    site: self.error_site_at(span),
                    label: Label((at.symbols + local) as u32),
                    surroundings: Surroundings::at(indices, notes),
                });
            }
            if session.explain {
                eprintln!("reuse native object {name}");
            }
            return Ok(ValueType::Int);
        }
        let ty = self.expression(body)?;
        let capture = || {
            let text = self.asm.object_code(at)?;
            let debug = self.debug.extract(notes, at.code)?;
            let mut reports = vec![];
            for r in &self.late_reports[first_report..] {
                if r.message != "integer overflow"
                    || !r.site.inlined_at.is_empty()
                    || !r.site.call.is_empty()
                {
                    return None;
                }
                reports.push((
                    r.label.place().checked_sub(at.symbols)?,
                    r.site.span,
                    r.surroundings.relative(notes)?,
                ));
            }
            if text.labels.iter().filter(|o| o.is_none()).count() != reports.len() {
                return None;
            }
            let object = Body {
                text,
                debug,
                frame: self.max_local_offset,
                reports,
            };
            postcard::to_allocvec(&object).ok()
        };
        if ty == ValueType::Int
            && let Some(bytes) = with_span_base(base, capture)
        {
            if session.explain {
                eprintln!("emit native object {name}");
            }
            self.note_body(body, at.code, &bytes);
            store.write(kind, &key, &bytes);
        }
        Ok(ty)
    }
}

// A function body that changes neither its environment nor its layout can
// be linked into the previous layout. Compile that body through the same
// frontend and machine as usual. Any new name, type, capture, diagnostic,
// line boundary, changed branch or frame requires normal graph compilation.
#[derive(Default)]
struct Capture(std::sync::Mutex<Vec<u8>>);
impl crate::ModuleStore for Capture {
    fn read(&self, _: &str, _: &[u8]) -> Option<Vec<u8>> {
        None
    }
    fn write(&self, kind: &str, _: &[u8], bytes: &[u8]) {
        if kind == NATIVE_LAYOUT {
            *self.0.lock().unwrap() = bytes.to_vec();
        }
    }
}

fn shape(mut expr: Expr) -> Expr {
    match &mut expr {
        Expr::Int { value, .. } => *value = 0,
        Expr::Binary {
            op: op @ (BinaryOp::Add | BinaryOp::Subtract),
            ..
        } => {
            *op = BinaryOp::Add;
        }
        _ => {}
    }
    crate::expr_walk::map_children(expr, &mut shape)
}

fn replacement(path: &str, source: &str, unit: &Unit<&[u8]>) -> Option<(Expr, String)> {
    let file = klassic_span::SourceFile::new(path, source);
    let tree = klassic_syntax::parse_source(&file).ok()?;
    let Expr::Block { expressions, .. } = tree else {
        return None;
    };
    for item in expressions {
        let Expr::DefDecl { body, details, .. } = item else {
            continue;
        };
        if body.span() != Span::new(unit.start, unit.end) {
            continue;
        }
        if !details.type_params.is_empty()
            || !details.constraints.is_empty()
            || details.params.len() != details.param_annotations.len()
            || details
                .param_annotations
                .iter()
                .chain([&details.return_annotation])
                .any(|t| t.as_ref().is_none_or(|a| a.text != "Int"))
            || !closed(
                &body,
                &mut details.params.iter().map(String::as_str).collect(),
            )
        {
            return None;
        }
        let params = details
            .params
            .iter()
            .map(|p| format!("{p}: Int"))
            .collect::<Vec<_>>()
            .join(", ");
        let args = vec!["0"; details.params.len()].join(", ");
        let text = source.get(unit.start..unit.end)?;
        let program =
            format!("def isolatedBody({params}): Int = {text}\nprintln(isolatedBody({args}))\n");
        return Some((shape(*body), program));
    }
    None
}

pub struct NativePatch {
    code: usize,
    expected: Vec<u8>,
    bytes: Vec<u8>,
    relocations: Vec<usize>,
    target: crate::NativeTarget,
}

pub fn prepare_relink(
    layout: &[u8],
    config: NativeCompilerConfig,
    path: &str,
    old: &str,
    new: &str,
) -> Option<NativePatch> {
    if old.len() != new.len() || old == new || config.wasm.is_some() {
        return None;
    }
    let at = old.bytes().zip(new.bytes()).position(|(a, b)| a != b)?;
    // Postcard encodes a byte vector as a length and raw bytes. Borrow
    // those bytes from the archive. Only the changed body needs decoding.
    let units: Vec<Unit<&[u8]>> = postcard::from_bytes(layout).ok()?;
    let mut matches = units
        .iter()
        .filter(|u| u.path == path && u.start <= at && at < u.end);
    let unit = matches.next()?;
    if matches.next().is_some() || old.get(unit.end..)? != new.get(unit.end..)? {
        return None;
    }
    let (original, _) = replacement(path, old, unit)?;
    let (next, program) = replacement(path, new, unit)?;
    if original != next || old.lines().map(str::len).ne(new.lines().map(str::len)) {
        return None;
    }
    let capture = Capture::default();
    let (result, diagnostics) = crate::compile_program_in(
        "<unit>",
        "",
        &program,
        &[],
        config,
        BuildSession {
            store: Some(&capture),
            objects_only: true,
            ..Default::default()
        },
    );
    result.ok()?;
    if !diagnostics.is_empty() {
        return None;
    }
    let objects: Vec<Unit> = postcard::from_bytes(&capture.0.into_inner().ok()?).ok()?;
    let [updated] = objects.as_slice() else {
        return None;
    };
    let mut before: Body = postcard::from_bytes(unit.object).ok()?;
    let mut after: Body = postcard::from_bytes(&updated.object).ok()?;
    let expected = std::mem::take(&mut before.text.bytes);
    let bytes = std::mem::take(&mut after.text.bytes);
    if expected.len() != bytes.len()
        || postcard::to_allocvec(&before).ok()? != postcard::to_allocvec(&after).ok()?
    {
        return None;
    }
    Some(NativePatch {
        code: unit.code,
        expected,
        bytes,
        relocations: before
            .text
            .relocations
            .into_iter()
            .map(|(offset, _, _)| offset)
            .collect(),
        target: config.target,
    })
}

impl NativePatch {
    pub fn apply(self, image: &mut [u8]) -> Option<()> {
        use crate::NativeTarget::*;
        let Self {
            code,
            mut expected,
            mut bytes,
            relocations,
            target,
        } = self;
        let text = match target {
            WindowsX86_64 => crate::pe::text_start(image)?,
            LinuxX86_64 | LinuxAarch64 => crate::elf::text_start(image)?,
            MacosAarch64 => crate::macho::text_start(image)?,
        };
        let pos = text.checked_add(code)?;
        let destination = image.get_mut(pos..pos.checked_add(bytes.len())?)?;
        // The operands of these branches are resolved by the original link.
        // Offsets, target symbols, branch kinds and report sites matched above.
        for offset in relocations {
            let range = offset..offset.checked_add(4)?;
            let linked = destination.get(range.clone())?;
            expected.get_mut(range.clone())?.copy_from_slice(linked);
            bytes.get_mut(range)?.copy_from_slice(linked);
        }
        if expected != destination {
            return None;
        }
        destination.copy_from_slice(&bytes);
        if target == MacosAarch64 {
            crate::macho::resign(image)?;
        }
        Some(())
    }
}
