//! Functions as run-time values.
//!
//! A lambda bound to a name or handed to a function is compiled where it is
//! called and never exists at run time. One that ends up in a list, a record,
//! a variable that changes or the result of an `if` does: it becomes an object
//! `[id (boxed only in legacy mode)][captured values...]`, and its type, `ValueType::Closure`, is the
//! set of lambdas the value can be. A call compares the id and calls the
//! lambda's body, compiled as an ordinary function whose first argument is the
//! object. So no signature is needed, and a body is specialised per argument
//! types like any other generic function.
//!
//! A captured `mutable` is shared through a box. Whether one is captured this
//! way is only known once the lambda is compiled, so the program is compiled
//! again with the names in `must_box` when it was not boxed the first time.

use klassic_span::collections::{HashMap, HashSet};
use std::rc::Rc;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, IntLiteralKind};

use super::generator_calls::{global_key, global_name};
use super::{
    Emitter, FunctionInfo, GenericFunction, ListElem, ValueType, is_boxed_scalar, is_heap_pointer,
    unsupported,
};
use crate::indexed::Keyed;
use crate::machine::{BranchKind, Cond, Label, Machine, Reg};

const FUNCTION_PREFIX: &str = "$closure";
const OPEN_PREFIX: &str = "$open";
const SELF: &str = "$self";
/// How a function without a name of its own prints.
const FUNCTION_TEXT: &str = "<function>";
const IS: &str = "__closure_is";
const CLOSURE_ID: &str = "__closure_id";
const CAPTURE: &str = "__closure_capture";

/// The lambdas a value can be, in increasing order, or the one number of an
/// `OpenFunctions`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) struct ClosureSet(pub(super) u32);

/// Numbers from here on count `OpenFunctions`, downwards from the last one.
const FIRST_OPEN: u32 = u32::MAX / 2;

/// Any function of a written type, whichever lambda it is: what an array of
/// functions holds, since more can be put into it anywhere. Calling one goes
/// through a dispatcher that jumps by the lambda's number to a function made
/// for each member, so the types of parameters and result are fixed.
pub(super) struct OpenFunctions {
    params: Vec<ValueType>,
    result: ValueType,
    /// The lambdas such a value has been made from, with what calls each.
    members: Vec<(u32, Label)>,
    dispatcher: Label,
}

pub(super) fn is_open(id: u32) -> bool {
    id >= FIRST_OPEN
}

fn open_index(id: u32) -> usize {
    (u32::MAX - id) as usize
}

/// The parameter types and the result type that `(A, B) => C` names.
pub(crate) fn function_type_parts(text: &str) -> Option<(Vec<&str>, &str)> {
    let inner = text.trim().strip_prefix('(')?;
    let mut depth = 0usize;
    let mut start = 0;
    let mut params = Vec::new();
    let mut before = ' ';
    for (at, ch) in inner.char_indices() {
        match ch {
            ')' if depth == 0 => {
                if !inner[start..at].trim().is_empty() {
                    params.push(inner[start..at].trim());
                }
                let result = inner[at + 1..].trim_start().strip_prefix("=>")?;
                return Some((params, result.trim()));
            }
            '(' | '<' | '{' => depth += 1,
            '>' if before == '=' => {}
            ')' | '>' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                params.push(inner[start..at].trim());
                start = at + 1;
            }
            _ => {}
        }
        before = ch;
    }
    None
}

/// Whether a function with these parameters jumps to the function that a value
/// stands for. Its body is not in its `FunctionInfo`.
pub(super) fn is_dispatcher(params: &[(String, ValueType)]) -> bool {
    params.first().is_some_and(|(name, _)| name == SELF)
}

/// The only call in the adaptor installed by add_open_member. Its
/// ordinal follows the current dispatch table, including after pruning.
pub(super) fn member_target(name: &str) -> Option<String> {
    member_id(name).map(closure_name)
}

pub(super) fn member_id(name: &str) -> Option<u32> {
    name.strip_prefix(OPEN_PREFIX)?
        .split_once('_')?
        .1
        .parse()
        .ok()
}

/// Whether `name` is the function a closure's body was compiled as. It takes
/// everything it reads from the closure.
pub(super) fn closure_name(id: u32) -> String {
    format!("{FUNCTION_PREFIX}{id}")
}

pub(super) fn is_closure_function(name: &str) -> bool {
    name.starts_with(FUNCTION_PREFIX)
}

#[derive(Clone, Debug)]
pub(super) struct ClosureDef {
    pub(super) params: Vec<String>,
    pub(super) body: Expr,
    pub(super) captures: Vec<(String, ValueType)>,
    /// How the value prints.
    pub(super) text: String,
}

impl Keyed for ClosureDef {
    type Key = Span;
    fn key(&self) -> Span {
        self.body.span()
    }
}

enum Source {
    Slot(u32),
    /// A function that so far exists only at compile time.
    Function(Box<Expr>),
}

struct Capture {
    name: String,
    ty: ValueType,
    source: Source,
}

fn int(value: u32, span: Span) -> Expr {
    Expr::Int {
        value: i64::from(value),
        kind: IntLiteralKind::Int,
        span,
    }
}

impl<M: Machine> Emitter<M> {
    pub(super) fn fresh_name(&mut self) -> String {
        self.fresh_names += 1;
        format!("$v{}", self.fresh_names)
    }

    /// What a closure of this lambda holds, seen from the current scope.
    /// `locals` are the bindings of an inference in progress.
    fn closure_captures(
        &mut self,
        params: &[String],
        body: &Expr,
        locals: &[(String, ValueType)],
        depth: u32,
    ) -> Option<Vec<Capture>> {
        let mut names: Vec<String> = crate::expr_walk::free_names(body)
            .into_iter()
            .filter(|name| !params.contains(name))
            .collect();
        // What the functions it calls read of the program's own bindings. What
        // it reads itself is among its free names, which may have been renamed.
        names.extend(
            self.global_uses
                .reached_through_calls(params, body)
                .iter()
                .map(|name| global_key(name)),
        );
        names.sort();
        let mut captures = Vec::new();
        for name in names {
            if let Some((_, ty)) = locals.iter().rev().find(|(local, _)| *local == name) {
                captures.push(Capture {
                    ty: *ty,
                    name,
                    source: Source::Slot(0),
                });
                continue;
            }
            let function = match (self.lookup_lambda(&name), self.lookup_alias(&name)) {
                // The program's own functions are in scope everywhere.
                (Some(index), _) if self.lambda_bindings[0].get(&name) == Some(&index) => continue,
                (Some(_), _) => true,
                (None, Some(target)) if self.alias_bindings[0].get(&name) == Some(&target) => {
                    continue;
                }
                (None, Some(_)) => self.lookup(&name).is_none(),
                // A record of functions that is known while compiling.
                (None, None) => match self.lookup_dict(&name) {
                    Some(fields) if self.dict_bindings[0].get(&name) == Some(&fields) => continue,
                    fields => fields.is_some(),
                },
            };
            if function {
                let value = crate::en_ident(&name, body.span());
                captures.push(Capture {
                    ty: self.static_type_under(
                        &value,
                        &mut super::carried_locals(locals),
                        depth + 1,
                    )?,
                    name,
                    source: Source::Function(Box::new(value)),
                });
            } else if let Some((slot, ty)) = self.lookup_shared(&name) {
                captures.push(Capture {
                    name,
                    ty,
                    source: Source::Slot(slot),
                });
            }
        }
        Some(captures)
    }

    fn lookup_shared(&self, name: &str) -> Option<(u32, ValueType)> {
        match name.strip_prefix("$global$") {
            Some(global) => self.lookup_global(global),
            None => self.lookup(name),
        }
    }

    pub(super) fn closure_id(
        &mut self,
        params: &[String],
        body: &Expr,
        captures: Vec<(String, ValueType)>,
        text: &str,
    ) -> u32 {
        let mut known = self.closures.places(&body.span());
        if let Some(id) = known.find(|place| {
            let known = &self.closures[*place];
            known.captures == captures && known.params == params && known.body == *body
        }) {
            return id as u32;
        }
        let id = self.closures.len() as u32;
        let span = body.span();
        let mut expressions: Vec<Expr> = captures
            .iter()
            .enumerate()
            .map(|(at, (name, _))| {
                let arguments = vec![
                    crate::en_ident(SELF, span),
                    int(id, span),
                    int(at as u32, span),
                ];
                crate::en_vardecl(name, crate::en_call(CAPTURE, arguments, span), span)
            })
            .collect();
        expressions.push(body.clone());
        let mut all = vec![SELF.to_owned()];
        all.extend(params.iter().cloned());
        self.generic_functions.push(GenericFunction {
            name: format!("{FUNCTION_PREFIX}{id}"),
            param_annotations: vec![None; all.len()],
            params: all,
            body: Rc::new(crate::en_block(expressions, span)),
            declared_return: None,
            return_annotation: None,
        });
        self.object_closures.push((id, None));
        self.closures.push(ClosureDef {
            params: params.to_vec(),
            body: body.clone(),
            captures,
            text: text.to_owned(),
        });
        id
    }

    fn closure_type(
        &mut self,
        params: &[String],
        body: &Expr,
        text: &str,
        locals: &[(String, ValueType)],
        depth: u32,
    ) -> Option<ValueType> {
        let mut captures: Vec<(String, ValueType)> = self
            .closure_captures(params, body, locals, depth)?
            .into_iter()
            .map(|capture| (capture.name, capture.ty))
            .collect();
        // A carried local, `m#7`, has its own name where the function is built.
        let mut body = body.clone();
        let mut names = HashMap::default();
        for (name, _) in &captures {
            if let Some((own, _)) = name.split_once('#')
                && !params.iter().any(|param| param == own)
                && !captures.iter().any(|(other, _)| other == own)
            {
                names.insert(name.clone(), own.to_owned());
            }
        }
        if !names.is_empty() {
            crate::expr_walk::make_names_unique(&mut body, &names, &mut HashSet::default());
            for (name, _) in &mut captures {
                if let Some(own) = names.get(name) {
                    name.clone_from(own);
                }
            }
            captures.sort_by(|left, right| left.0.cmp(&right.0));
        }
        let id = self.closure_id(params, &body, captures, text);
        Some(ValueType::Closure(self.types.closure_set(vec![id])))
    }

    /// Run `f` where lambda `index` was written: with what it closed over in
    /// scope. `None` when that is in a frame that is gone.
    fn in_lambda_scope<T>(&mut self, index: usize, f: impl FnOnce(&mut Self) -> T) -> Option<T> {
        let frame = self.lambda_envs[index].frame;
        if self
            .lambda_captures_used(index)
            .iter()
            .any(|(name, _)| self.captured_slot(index, name, frame).is_none())
        {
            return None;
        }
        self.push_binding_scopes();
        self.install_captured_env(index);
        let result = f(self);
        self.pop_binding_scopes();
        Some(result)
    }

    /// The text of a function mentioned by name.
    fn function_text(&self, name: &str) -> String {
        let target = self.lookup_alias(name).unwrap_or_else(|| name.to_owned());
        if self.lookup_lambda(name).is_none()
            && !self.functions.has(&target)
            && !self.generic_functions.has(&target)
        {
            format!("<builtin:{target}>")
        } else {
            FUNCTION_TEXT.to_owned()
        }
    }

    /// The type of a lambda, or of a name that stands for a function, as a
    /// value. `None` for anything else.
    pub(super) fn function_value_type(
        &mut self,
        expr: &Expr,
        locals: &[(String, ValueType)],
        depth: u32,
    ) -> Option<ValueType> {
        match expr {
            Expr::Lambda { params, body, .. } => {
                self.closure_type(params, body, FUNCTION_TEXT, locals, depth)
            }
            Expr::Identifier { name, span } => {
                if let Some(record) = self.dictionary_as_record(name, *span) {
                    return self.static_type_under(&record, &mut locals.to_vec(), depth + 1);
                }
                if let Some(index) = self.lookup_lambda(name) {
                    let (params, body) = self.lambdas[index].clone();
                    let carried = super::carried_locals(locals);
                    return self.in_lambda_scope(index, |emitter| {
                        emitter.closure_type(&params, &body, FUNCTION_TEXT, &carried, depth)
                    })?;
                }
                let (params, body) = self.lambda_argument(expr)?;
                let text = self.function_text(name);
                self.closure_type(&params, &body, &text, &[], depth)
            }
            _ => None,
        }
    }

    /// The record that a name stands for whose lambdas are known while
    /// compiling (`dict_value_of`), where it is needed as a value.
    fn dictionary_as_record(&mut self, name: &str, span: Span) -> Option<Expr> {
        let mut fields = Vec::new();
        for (field, lambda) in self.lookup_dict(name)? {
            let bound = format!("{name}.{field}");
            let scope = self.lambda_bindings.last_mut().expect("a lambda scope");
            scope.insert(bound.clone(), lambda);
            fields.push((field, crate::en_ident(&bound, span)));
        }
        Some(Expr::RecordLiteral { fields, span })
    }

    /// `dict.f(x)` as a call of the lambda that `dict` has for `f`, when `dict`
    /// stands for such a record.
    pub(super) fn dictionary_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        locals: &[(String, ValueType)],
    ) -> Option<Expr> {
        let Expr::FieldAccess {
            target,
            field,
            span,
        } = callee
        else {
            return None;
        };
        let Expr::Identifier { name, .. } = target.as_ref() else {
            return None;
        };
        if locals.iter().any(|(local, _)| local == name) {
            return None;
        }
        let fields = self.lookup_dict(name)?;
        let (_, lambda) = fields.into_iter().find(|(known, _)| known == field)?;
        let mut passed = arguments.to_vec();
        if self.lambdas[lambda].0.len() == arguments.len() + 1 {
            passed.insert(0, target.as_ref().clone());
        }
        let bound = format!("{name}.{field}");
        let scope = self.lambda_bindings.last_mut().expect("a lambda scope");
        scope.insert(bound.clone(), lambda);
        Some(crate::en_call(&bound, passed, *span))
    }

    /// Build the value of a lambda, or of a name that stands for a function.
    pub(super) fn emit_function_value(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        let span = expr.span();
        match expr {
            Expr::Lambda { params, body, .. } => {
                self.emit_closure(params, body, FUNCTION_TEXT, span)
            }
            Expr::Identifier { name, .. } => {
                if let Some(record) = self.dictionary_as_record(name, span) {
                    return self.expression(&record);
                }
                if let Some(index) = self.lookup_lambda(name) {
                    let (params, body) = self.lambdas[index].clone();
                    return self
                        .in_lambda_scope(index, |emitter| {
                            emitter.emit_closure(&params, &body, FUNCTION_TEXT, span)
                        })
                        .unwrap_or_else(|| {
                            Err(unsupported(span, "this function outside where it was made"))
                        });
                }
                let Some((params, body)) = self.lambda_argument(expr) else {
                    return Err(unsupported(span, &format!("identifier `{name}`")));
                };
                let text = self.function_text(name);
                self.emit_closure(&params, &body, &text, span)
            }
            _ => Err(unsupported(span, "this expression")),
        }
    }

    fn emit_closure(
        &mut self,
        params: &[String],
        body: &Expr,
        text: &str,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let Some(captures) = self.closure_captures(params, body, &[], 0) else {
            return Err(unsupported(span, "a value this function captures"));
        };
        let types = captures
            .iter()
            .map(|capture| (capture.name.clone(), capture.ty))
            .collect();
        let id = self.closure_id(params, body, types, text);
        self.object_closures.push((id, Some(self.asm.code_end())));
        self.asm.mov_closure_id(id);
        if captures.is_empty() && self.gc_gen.is_some() {
            // Relocate the ID as usual when reusing a compiled function.
            // The final ID indexes an immutable, word-aligned singleton.
            let table = self.shared_cell(crate::machine::SharedCell::ClosureTable);
            self.asm.lsl_imm(Reg::X0, Reg::X0, 3);
            self.load_cell_address(Reg::X1, table);
            self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
            self.asm.add_reg(Reg::X0, Reg::X1, Reg::X0);
            return Ok(ValueType::Closure(self.types.closure_set(vec![id])));
        }
        let mut parts = vec![self.push_part(ValueType::Int)];
        for Capture { name, ty, source } in captures {
            // What the slot of the object holds: a number, or a reference.
            let mut kept = ValueType::Ptr;
            match source {
                Source::Function(value) => {
                    self.emit_function_value(&value)?;
                    // The body looks into a box here as well.
                    if self.is_shared_capture(&name) {
                        self.emit_box_binding(ty);
                    }
                }
                Source::Slot(slot) => {
                    self.load_binding(slot);
                    if self.is_shared_capture(&name) {
                        if !self.boxed_mutable_slots.contains(&slot) {
                            if self.mutable_slots.contains(&slot) {
                                self.object_boxes.push(plain_name(&name).to_owned());
                                self.wants_box.insert(plain_name(&name).to_owned());
                            }
                            self.emit_box_binding(ty);
                        }
                    } else if !is_heap_pointer(ty) {
                        kept = if is_boxed_scalar(ty) {
                            ty
                        } else {
                            ValueType::Int
                        };
                    }
                }
            }
            parts.push(self.push_part(kept));
        }
        self.emit_header(&parts);
        Ok(ValueType::Closure(self.types.closure_set(vec![id])))
    }

    /// Whether a closure holds a box for this name. Decided by the name alone,
    /// because the body can be compiled before the closure is.
    pub(super) fn is_shared_capture(&self, name: &str) -> bool {
        if let Some(global) = global_name(name) {
            return self.global_uses.is_mutable_global(global);
        }
        self.is_ever_assigned(name)
    }

    /// Whether the program assigns a variable of this name, be it a scope entry
    /// made by `global_key`.
    pub(super) fn is_ever_assigned(&self, name: &str) -> bool {
        let name = plain_name(name);
        self.builtin_mutables
            .iter()
            .any(|scope| scope.contains(name))
            || self.binding_query(super::generator_object::BindingFact::Assigned, name)
    }

    /// Compile `val name = __closure_capture($self, id, at)`.
    pub(super) fn emit_closure_capture(
        &mut self,
        name: &str,
        value: &Expr,
    ) -> Result<bool, Diagnostic> {
        let Some((id, at)) = closure_capture(value) else {
            return Ok(false);
        };
        let ty = self.closures[id].captures[at].1;
        self.expression(&crate::en_ident(SELF, value.span()))?;
        let boxed = self.is_shared_capture(name);
        let heap = is_heap_pointer(ty);
        let kept = if boxed || heap {
            ValueType::Ptr
        } else if is_boxed_scalar(ty) {
            ty
        } else {
            ValueType::Int
        };
        self.emit_load_field(Reg::X0, 8 * (at as u32 + 1), kept);
        let slot = self.store_scoped_value(boxed || heap);
        self.bind_local(name, ty, slot);
        if boxed {
            self.boxed_mutable_slots.insert(slot);
            self.borrowed_slots.insert(slot);
        }
        Ok(true)
    }

    /// The number of the open functions of this type; `None` when its types
    /// cannot be named.
    pub(super) fn open_functions_type(&mut self, text: &str, span: Span) -> Option<ValueType> {
        let (params, result) = function_type_parts(text)?;
        let params: Vec<ValueType> = params
            .into_iter()
            .map(|param| self.annotation_type(param, span).ok())
            .collect::<Option<_>>()?;
        let result = self.annotation_type(result, span).ok()?;
        // The value itself and its number take a register each.
        (params.len() + 2 <= super::ARG_REGS.len()).then(|| self.open_functions(params, result))
    }

    pub(super) fn existing_dispatcher(
        &self,
        params: &[ValueType],
        result: ValueType,
    ) -> Option<ValueType> {
        let index = self
            .open_functions
            .iter()
            .position(|open| open.params == params && open.result == result)?;
        Some(ValueType::Closure(
            self.types.closure_set(vec![u32::MAX - index as u32]),
        ))
    }

    pub(super) fn open_functions(
        &mut self,
        params: Vec<ValueType>,
        result: ValueType,
    ) -> ValueType {
        let known = self
            .open_functions
            .iter()
            .position(|open| open.params == params && open.result == result);
        let index = known.unwrap_or_else(|| {
            let index = self.open_functions.len();
            let id = u32::MAX - index as u32;
            let dispatcher = self.asm.new_label();
            let ty = ValueType::Closure(self.types.closure_set(vec![id]));
            self.functions.push((
                format!("{OPEN_PREFIX}{index}"),
                open_function_info(
                    dispatcher,
                    ty,
                    &params,
                    result,
                    Expr::Unit {
                        span: Span::new(0, 0),
                    },
                ),
            ));
            self.open_functions.push(OpenFunctions {
                params,
                result,
                members: Vec::new(),
                dispatcher,
            });
            index
        });
        ValueType::Closure(self.types.closure_set(vec![u32::MAX - index as u32]))
    }

    /// The type of a generic record some of whose fields hold functions:
    /// `#Parser((s) => ...)`. What the functions answer with says what the
    /// record is applied to, and with that its fields can be typed from the
    /// declaration, to hold any function of their type. Two parsers of an
    /// `Int` then are of one type, and one can be made of another.
    pub(super) fn record_of_functions(
        &mut self,
        name: &str,
        fields: &[(String, ValueType)],
        span: Span,
    ) -> Option<u32> {
        fields
            .iter()
            .find_map(|(_, ty)| self.types.functions_of(*ty))?;
        let declaration = self
            .generic_records
            .with(name)
            .find(|record| record.fields.len() == fields.len())?
            .clone();
        let params = declaration.params;
        if params.is_empty() {
            return None;
        }
        let mut solved: Vec<Option<String>> = vec![None; params.len()];
        for ((_, ty), (_, annotation)) in fields.iter().zip(&declaration.fields) {
            if function_type_parts(annotation).is_none()
                && let Some(actual) = self.annotation_of(*ty, span)
            {
                solve_arguments(annotation, &actual, &params, &mut solved);
            }
        }
        for ((_, ty), (_, annotation)) in fields.iter().zip(&declaration.fields) {
            if solved.iter().all(Option::is_some) {
                break;
            }
            let Some((taken, result)) = function_type_parts(annotation) else {
                continue;
            };
            let set = self.types.functions_of(*ty)?;
            let known: Vec<String> = params
                .iter()
                .zip(&solved)
                .map(|(param, argument)| argument.clone().unwrap_or_else(|| param.clone()))
                .collect();
            let mut arguments = Vec::with_capacity(taken.len());
            for param in taken {
                let text = super::substitute_type_params(param, &params, &known);
                arguments.push(self.held_type(&text, span)?);
            }
            let answer = self.function_result(*ty, set, &arguments, span)?;
            let actual = self.annotation_of(answer, span)?;
            solve_arguments(result, &actual, &params, &mut solved);
        }
        let arguments: Vec<String> = solved.into_iter().collect::<Option<_>>()?;
        let text = format!("{name}<{}>", arguments.join(", "));
        let ValueType::Record(index) = self.held_type(&text, span)? else {
            return None;
        };
        let kept = self.records[index as usize].fields.clone();
        fields
            .iter()
            .zip(&kept)
            .all(|((_, given), (_, kept))| {
                self.types.functions_of(*given).is_some()
                    == self.types.functions_of(*kept).is_some()
                    && (self.types.functions_of(*given).is_some() || self.fits(*given, *kept))
            })
            .then_some(index)
    }

    /// What a function of type `ty`, one of `set`, answers with when given
    /// arguments of these types.
    fn function_result(
        &mut self,
        ty: ValueType,
        set: ClosureSet,
        arguments: &[ValueType],
        span: Span,
    ) -> Option<ValueType> {
        let mut locals = vec![(SELF.to_string(), ty)];
        let mut passed = Vec::with_capacity(arguments.len());
        for (at, ty) in arguments.iter().enumerate() {
            locals.push((open_param(at), *ty));
            passed.push(crate::en_ident(&open_param(at), span));
        }
        let call = self.dispatch(SELF, set, &passed, span);
        self.static_type_under(&call, &mut locals, 1)
    }

    /// The type of a value `__handler` answers with: any function that takes
    /// nothing and answers nothing.
    pub(super) fn handler_type(&mut self) -> ValueType {
        self.open_functions(Vec::new(), ValueType::Unit)
    }

    /// Where a function that can be one of `left` meets one of `right` and
    /// one of the two is open: let that one have the other's members.
    pub(super) fn open_to(&mut self, left: ClosureSet, right: ClosureSet) {
        for (open, others) in [(left, right), (right, left)] {
            if let [open] = self.types.members(open).as_ref()
                && is_open(*open)
            {
                for id in self.types.members(others).iter() {
                    self.add_open_member(*open, *id);
                }
            }
        }
    }

    // Registering a closure for the first time also creates a callable
    // adapter. Record only membership of closures reachable by the ABI.
    // Unrelated additions to the dispatcher must leave the key unchanged.
    pub(super) fn dispatch_membership(
        &self,
        layouts: &[ValueType],
        supplied: &[usize],
    ) -> Vec<Vec<bool>> {
        let mut membership = Vec::new();
        for ty in layouts {
            if let Some(open) = &self.types.single(*ty)
                && is_open(*open)
            {
                let members = &self.open_functions[open_index(*open)].members;
                let registered = |id| members.iter().any(|(member, _)| *member == id);
                membership.push(
                    layouts
                        .iter()
                        .filter_map(|ty| match &self.types.single(*ty) {
                            Some(id) if !is_open(*id) => Some(registered(*id)),
                            _ => None,
                        })
                        .collect(),
                );
                // A generic can take the lambda as compile-time evidence.
                // Such a parameter has no value slot in the machine ABI.
                // Distinguish a new closure from a predicted closure and
                // one which already has its adapter, by parameter position.
                for &slot in supplied {
                    let (params, body) = &self.lambdas[slot];
                    membership.push(
                        self.closures
                            .places(&body.span())
                            .filter_map(|i| {
                                let c = &self.closures[i];
                                (c.params == *params && c.body == **body)
                                    .then(|| registered(i as u32))
                            })
                            .collect(),
                    );
                }
            }
        }
        membership
    }

    /// Give lambda `id` a function that calls it, for the dispatcher of the
    /// open functions `open`.
    fn add_open_member(&mut self, open: u32, id: u32) {
        let index = open_index(open);
        let OpenFunctions {
            params,
            result,
            members,
            ..
        } = &self.open_functions[index];
        if is_open(id) || members.iter().any(|(known, _)| *known == id) {
            return;
        }
        let (params, result) = (params.clone(), *result);
        let span = self.closures[id as usize].body.span();
        let mut arguments = vec![crate::en_ident(SELF, span)];
        arguments.extend((0..params.len()).map(|at| crate::en_ident(&open_param(at), span)));
        let call = crate::en_call(&format!("{FUNCTION_PREFIX}{id}"), arguments, span);
        let body = if result == ValueType::Unit {
            crate::en_block(vec![call, Expr::Unit { span }], span)
        } else {
            call
        };
        let label = self.asm.new_label();
        self.open_functions[index].members.push((id, label));
        let ty = ValueType::Closure(self.types.closure_set(vec![open]));
        self.functions.push((
            format!("{OPEN_PREFIX}{index}_{id}"),
            open_function_info(label, ty, &params, result, body),
        ));
        self.object_members.push((self.functions.len() - 1, id, ty));
        self.pending.push(self.functions.len() - 1);
    }

    /// Return the member entry and whether it was created by this import.
    pub(super) fn import_member(&mut self, ty: ValueType, id: u32) -> (usize, usize) {
        let Some(open) = &self.types.single(ty) else {
            unreachable!()
        };
        let first = self.pending.len();
        self.add_open_member(*open, id);
        if first < self.pending.len() {
            return (self.pending.pop().unwrap(), 1);
        }
        let (_, label) = self.open_functions[open_index(*open)]
            .members
            .iter()
            .find(|(known, _)| *known == id)
            .unwrap();
        let entry = self
            .functions
            .iter()
            .position(|(_, info)| info.label == *label)
            .unwrap();
        (entry, 0)
    }

    /// `__handler(f)`: `f` as a value that no longer says which lambda it is.
    pub(super) fn emit_handler(&mut self, value: &Expr) -> Result<ValueType, Diagnostic> {
        let span = value.span();
        let is_lambda = matches!(value, Expr::Lambda { .. })
            || matches!(value, Expr::Identifier { name, .. } if self.lookup(name).is_none());
        let ty = if is_lambda {
            self.emit_function_value(value)?
        } else {
            self.expression(value)?
        };
        let handler = self.handler_type();
        let (Some(set), Some(open)) = (
            self.types.functions_of(ty),
            self.types.functions_of(handler),
        ) else {
            return Err(unsupported(span, "this value as an event handler"));
        };
        self.open_to(open, set);
        Ok(handler)
    }

    /// An open dispatcher has a stable signature. Its set of members
    /// is populated by the final program, after linking all callers.
    pub(super) fn dispatcher_layout(
        &self,
        set: ClosureSet,
    ) -> Option<(&[ValueType], ValueType, Label)> {
        let members = self.types.members(set);
        let [id] = members.as_ref() else { return None };
        if !is_open(*id) {
            return None;
        }
        let d = self.open_functions.get(open_index(*id))?;
        Some((&d.params, d.result, d.dispatcher))
    }

    pub(super) fn is_open_dispatcher(&self, function: usize) -> bool {
        let label = self.functions[function].1.label;
        self.open_functions
            .iter()
            .any(|open| open.dispatcher == label)
    }

    /// The dispatchers, once every member is known: x0 = the function value,
    /// x1 = its lambda's number, then the arguments.
    pub(super) fn emit_open_dispatchers(&mut self) {
        let open_functions = std::mem::take(&mut self.open_functions);
        for open in &open_functions {
            self.asm.bind(open.dispatcher);
            for &(id, label) in &open.members {
                self.asm.mov_imm64(Reg::X12, u64::from(id));
                self.asm.cmp_reg(Reg::X1, Reg::X12);
                self.asm.branch(label, BranchKind::Conditional(Cond::Eq));
            }
            // Every function that gets here has been made a member.
            self.emit_runtime_error("internal error: a function the compiler lost track of");
        }
        self.open_functions = open_functions;
    }

    /// The text of the lambda whose number is in x0, in the image: any of
    /// them can be the one an open function is.
    pub(super) fn emit_function_text_routine(&mut self) {
        let Some(entry) = self.function_text_label else {
            return;
        };
        self.asm.bind(entry);
        for (id, closure) in self.closures.iter().enumerate() {
            if closure.text == FUNCTION_TEXT {
                continue;
            }
            let next = self.asm.new_label();
            self.asm.mov_imm64(Reg::X1, id as u64);
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            let text = self.asm.intern_string_object(&closure.text);
            self.asm.load_rodata_address(Reg::X0, text);
            self.asm.ret();
            self.asm.bind(next);
        }
        let text = self.asm.intern_string_object(FUNCTION_TEXT);
        self.asm.load_rodata_address(Reg::X0, text);
        self.asm.ret();
    }

    /// The type of a call to one of this module's primitives.
    pub(super) fn closure_primitive_type(&mut self, call: &Expr) -> Option<ValueType> {
        if let Expr::Call { callee, .. } = call
            && let Expr::Identifier { name, .. } = callee.as_ref()
        {
            match name.as_str() {
                CLOSURE_ID => return Some(ValueType::Int),
                "__handler" => return Some(self.handler_type()),
                _ => {}
            }
        }
        if let Some((id, at)) = closure_capture(call) {
            return Some(self.closures[id].captures[at].1);
        }
        matches!(call, Expr::Call { callee, .. }
            if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == IS))
        .then_some(ValueType::Bool)
    }

    /// Compile `__closure_is(value, id)`.
    pub(super) fn emit_closure_primitive(
        &mut self,
        name: &str,
        arguments: &[Expr],
    ) -> Result<Option<ValueType>, Diagnostic> {
        match (name, arguments) {
            ("__handler", [value]) => return self.emit_handler(value).map(Some),
            (CLOSURE_ID, [value]) => {
                self.expression(value)?;
                self.emit_header_word();
                return Ok(Some(ValueType::Int));
            }
            _ => {}
        }
        let (IS, [value, Expr::Int { value: id, .. }]) = (name, arguments) else {
            return Ok(None);
        };
        self.expression(value)?;
        self.emit_header_word();
        // Dispatch tests refer to the same link-local symbol as the
        // constructor. Both operands use the backend's fixed-width fixup.
        self.asm.mov_reg(Reg::X1, Reg::X0);
        let id = *id as u32;
        self.object_closures.push((id, Some(self.asm.code_end())));
        self.asm.mov_closure_id(id);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.cset(Reg::X0, Cond::Eq);
        Ok(Some(ValueType::Bool))
    }

    /// `callee(arguments)` rewritten to calls of the functions `callee` can be,
    /// when `callee` is a function value.
    pub(super) fn closure_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<Expr> {
        let span = callee.span();
        match callee {
            Expr::Identifier { name, .. } => {
                let local = locals.iter().rev().find(|(local, _)| local == name);
                let ty = match local {
                    Some((_, ty)) => *ty,
                    None if self.lookup_lambda(name).is_some() => return None,
                    None => self.lookup(name)?.1,
                };
                let set = self.types.functions_of(ty)?;
                Some(self.dispatch(name, set, arguments, span))
            }
            // A function kept in a record's field. One declared with a
            // receiver gets the record itself.
            Expr::FieldAccess { target, field, .. } => {
                let ValueType::Record(record) =
                    self.static_type_under(target, locals, depth + 1)?
                else {
                    return None;
                };
                let set = self.records[record as usize]
                    .fields
                    .iter()
                    .find(|(known, _)| known == field)
                    .and_then(|(_, ty)| self.types.functions_of(*ty))?;
                let receiver = self.fresh_name();
                let function = self.fresh_name();
                let mut all = arguments.to_vec();
                if self.closure_arity(self.types.members(set)[0]) == arguments.len() + 1 {
                    all.insert(0, crate::en_ident(&receiver, span));
                }
                let read = Expr::FieldAccess {
                    target: Box::new(crate::en_ident(&receiver, span)),
                    field: field.clone(),
                    span,
                };
                let call = self.dispatch(&function, set, &all, span);
                Some(crate::en_block(
                    vec![
                        crate::en_vardecl(&receiver, target.as_ref().clone(), span),
                        crate::en_vardecl(&function, read, span),
                        call,
                    ],
                    span,
                ))
            }
            _ => {
                let set = self
                    .static_type_under(callee, locals, depth + 1)
                    .and_then(|ty| self.types.functions_of(ty))?;
                let function = self.fresh_name();
                let call = self.dispatch(&function, set, arguments, span);
                Some(crate::en_block(
                    vec![crate::en_vardecl(&function, callee.clone(), span), call],
                    span,
                ))
            }
        }
    }

    /// Call the function value bound to `function`, evaluating the arguments
    /// once.
    fn dispatch(
        &mut self,
        function: &str,
        set: ClosureSet,
        arguments: &[Expr],
        span: Span,
    ) -> Expr {
        let set = self.types.members(set);
        if let Some(open) = set.iter().find(|id| is_open(**id)) {
            let value = crate::en_ident(function, span);
            let number = crate::en_call(CLOSURE_ID, vec![value.clone()], span);
            let mut passed = vec![value, number];
            passed.extend(arguments.iter().cloned());
            let name = format!("{OPEN_PREFIX}{}", open_index(*open));
            return crate::en_call(&name, passed, span);
        }
        let mut expressions = Vec::new();
        let mut passed = vec![crate::en_ident(function, span)];
        for argument in arguments {
            if set.len() == 1
                || matches!(
                    argument,
                    Expr::Int { .. }
                        | Expr::Bool { .. }
                        | Expr::Double { .. }
                        | Expr::Lambda { .. }
                )
            {
                passed.push(argument.clone());
                continue;
            }
            let name = self.fresh_name();
            expressions.push(crate::en_vardecl(&name, argument.clone(), argument.span()));
            passed.push(crate::en_ident(&name, argument.span()));
        }
        let call =
            |id: u32| crate::en_call(&format!("{FUNCTION_PREFIX}{id}"), passed.clone(), span);
        let (last, others) = set.split_last().expect("a closure is some lambda");
        let applied = others.iter().rev().fold(call(*last), |rest, id| {
            let test = vec![crate::en_ident(function, span), int(*id, span)];
            crate::en_if(crate::en_call(IS, test, span), call(*id), rest, span)
        });
        if expressions.is_empty() {
            return applied;
        }
        expressions.push(applied);
        crate::en_block(expressions, span)
    }

    /// How many arguments a function-valued expression takes.
    pub(super) fn function_arity(
        &mut self,
        expr: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<usize> {
        let set = self
            .static_type_under(expr, locals, depth + 1)
            .and_then(|ty| self.types.functions_of(ty))?;
        Some(self.closure_arity(self.types.members(set)[0]))
    }

    fn closure_arity(&self, id: u32) -> usize {
        if is_open(id) {
            self.open_functions[open_index(id)].params.len()
        } else {
            self.closures[id as usize].params.len()
        }
    }

    /// The function value `name` holds, as the lambda that calls it.
    pub(super) fn closure_as_lambda(
        &self,
        name: &str,
        ty: ValueType,
        span: Span,
    ) -> Option<(Vec<String>, Expr)> {
        let set = self.types.functions_of(ty)?;
        let params: Vec<String> = (0..self.closure_arity(self.types.members(set)[0]))
            .map(|at| format!("__arg{at}"))
            .collect();
        let arguments = params
            .iter()
            .map(|param| crate::en_ident(param, span))
            .collect();
        Some((params, crate::en_call(name, arguments, span)))
    }

    /// Bind the function arguments of a builtin that inlines them to names,
    /// when they are computed: `xs.map(if (up) inc else dec)`.
    pub(super) fn bind_function_arguments(&mut self, call: &Expr) -> Option<Expr> {
        let Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } = call
        else {
            return None;
        };
        let computed = |argument: &Expr| {
            matches!(
                super::peel_block(argument),
                Expr::If { .. }
                    | Expr::Match { .. }
                    | Expr::Block { .. }
                    | Expr::Call { .. }
                    | Expr::FieldAccess { .. }
            )
        };
        if !arguments.iter().any(computed) || !takes_function(callee) {
            return None;
        }
        let at = arguments.iter().position(|argument| {
            computed(argument)
                && matches!(
                    self.static_type_under(argument, &mut Vec::new(), 0),
                    Some(ValueType::Closure(_))
                )
        })?;
        let name = self.fresh_name();
        let mut arguments = arguments.clone();
        let function = std::mem::replace(&mut arguments[at], crate::en_ident(&name, *span));
        let applied = Expr::Call {
            type_args: Default::default(),
            callee: callee.clone(),
            arguments,
            span: *span,
        };
        Some(crate::en_block(
            vec![crate::en_vardecl(&name, function, *span), applied],
            *span,
        ))
    }

    /// The text of the function value in x0, as a string.
    pub(super) fn emit_closure_to_str(&mut self, set: ClosureSet) {
        let set = self.types.members(set);
        if set.iter().any(|id| is_open(*id)) {
            let entry = match self.function_text_label {
                Some(entry) => entry,
                None => *self.function_text_label.insert(self.asm.new_label()),
            };
            self.emit_header_word();
            self.asm.branch(entry, BranchKind::Link);
            self.emit_heap_string_copy();
            return;
        }
        let texts: Vec<(u32, String)> = set
            .iter()
            .map(|id| (*id, self.closures[*id as usize].text.clone()))
            .collect();
        let first = texts[0].1.clone();
        if texts.iter().all(|(_, text)| *text == first) {
            self.emit_interned_string(&first);
            return;
        }
        self.emit_header_word();
        let end = self.asm.new_label();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        for (id, text) in texts {
            let next = self.asm.new_label();
            self.object_closures.push((id, Some(self.asm.code_end())));
            self.asm.mov_closure_id(id);
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_interned_string(&text);
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
    }

    /// The type of an element that is one of the two. `null` takes the same
    /// one word in a cell as anything else.
    pub(super) fn merge_elements(&mut self, left: ListElem, right: ListElem) -> Option<ListElem> {
        if left == right {
            return Some(left);
        }
        let merged = match (
            self.types.elem_value_type(left),
            self.types.elem_value_type(right),
        ) {
            (ValueType::Null, _) => self.types.nullable(right),
            (_, ValueType::Null) => self.types.nullable(left),
            (left, right) => self.merge_types(left, right)?,
        };
        let alike = self
            .types
            .is_kept_alike(self.types.elem_value_type(left), merged)
            && self
                .types
                .is_kept_alike(self.types.elem_value_type(right), merged);
        self.types.list_elem_of(merged).filter(|_| alike)
    }

    /// Merge what two lists, sets or maps hold. Both keep their elements
    /// boxed, so the wider type describes either.
    pub(super) fn merge_element_types(
        &mut self,
        left: ValueType,
        right: ValueType,
    ) -> Option<ValueType> {
        let mut merge = |left, right| self.merge_elements(left, right);
        Some(match (left, right) {
            (ValueType::List(left), ValueType::List(right)) => ValueType::List(merge(left, right)?),
            (ValueType::Set(left), ValueType::Set(right)) => ValueType::Set(merge(left, right)?),
            (ValueType::Map(key, value), ValueType::Map(other_key, other_value)) => {
                ValueType::Map(merge(key, other_key)?, merge(value, other_value)?)
            }
            _ => return None,
        })
    }
}

/// Match the type `actual` with `annotation`, which names some of `params`, and
/// note what they stand for.
fn solve_arguments(
    annotation: &str,
    actual: &str,
    params: &[String],
    solved: &mut [Option<String>],
) {
    let annotation = annotation.trim().trim_start_matches('#');
    if let Some(at) = params.iter().position(|param| param == annotation) {
        solved[at].get_or_insert_with(|| actual.to_string());
        return;
    }
    let (Some((head, wanted)), Some((actual_head, given))) = (
        super::split_type_arguments(annotation),
        super::split_type_arguments(actual),
    ) else {
        return;
    };
    if head == actual_head && wanted.len() == given.len() {
        for (wanted, given) in wanted.iter().zip(&given) {
            solve_arguments(wanted, given, params, solved);
        }
    }
}

fn open_param(at: usize) -> String {
    format!("$open_arg{at}")
}

/// What is known of a dispatcher or of a function it jumps to.
fn open_function_info(
    label: Label,
    function: ValueType,
    params: &[ValueType],
    result: ValueType,
    body: Expr,
) -> FunctionInfo {
    let mut all = vec![
        (SELF.to_owned(), function),
        ("$number".to_owned(), ValueType::Int),
    ];
    all.extend(
        params
            .iter()
            .enumerate()
            .map(|(at, ty)| (open_param(at), *ty)),
    );
    FunctionInfo {
        label,
        params: all,
        lambda_params: Vec::new(),
        dict_params: Vec::new(),
        capture_params: Vec::new(),
        global_params: Some(Vec::new()),
        ret: result,
        body: Rc::new(body),
    }
}

pub(super) fn plain_name(name: &str) -> &str {
    name.strip_prefix("$global$").unwrap_or(name)
}

pub(super) fn closure_capture(call: &Expr) -> Option<(usize, usize)> {
    let Expr::Call {
        callee, arguments, ..
    } = call
    else {
        return None;
    };
    match (callee.as_ref(), arguments.as_slice()) {
        (
            Expr::Identifier { name, .. },
            [_, Expr::Int { value: id, .. }, Expr::Int { value: at, .. }],
        ) if name == CAPTURE => Some((*id as usize, *at as usize)),
        _ => None,
    }
}

/// Whether the last argument of this call can be a function the builtin
/// compiles in place.
fn takes_function(callee: &Expr) -> bool {
    match callee {
        Expr::Identifier { name, .. } | Expr::FieldAccess { field: name, .. } => matches!(
            name.as_str(),
            "map"
                | "__mapped"
                | "__filtered"
                | "foldLeft"
                | "FileInput#open"
                | "thread"
                | "stopwatch"
                | "__attempt"
        ),
        Expr::Call { callee, .. } => takes_function(callee),
        _ => false,
    }
}
