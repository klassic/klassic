//! Functions as run-time values.
//!
//! A lambda bound to a name or handed to a function is compiled where it is
//! called and never exists at run time. One that ends up in a list, a record,
//! a variable that changes or the result of an `if` does: it becomes an object
//! `[boxed id][captured values...]`, and its type, `ValueType::Closure`, is the
//! set of lambdas the value can be. A call compares the id and calls the
//! lambda's body, compiled as an ordinary function whose first argument is the
//! object. So no signature is needed, and a body is specialised per argument
//! types like any other generic function.
//!
//! A captured `mutable` is shared through a box. Whether one is captured this
//! way is only known once the lambda is compiled, so the program is compiled
//! again with the names in `must_box` when it was not boxed the first time.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, IntLiteralKind};

use super::generator_calls::global_key;
use super::{
    Emitter, FunctionInfo, GenericFunction, ListElem, ValueType, is_heap_pointer, list_elem_of,
    unsupported,
};
use crate::machine::{BranchKind, Cond, Machine, Reg};

const FUNCTION_PREFIX: &str = "$closure";
const SELF: &str = "$self";
const IS: &str = "__closure_is";
const CLOSURE_ID: &str = "__closure_id";
const CALL_HANDLER: &str = "__closure_call_handler";
/// The set of a value `__handler` made: a function that takes nothing and
/// answers nothing, whichever it is. Every lambda passed to `__handler` can be
/// behind it, so values of this one type go into one array, map or field.
const ANY_HANDLER: u32 = u32::MAX;
const CAPTURE: &str = "__closure_capture";

/// The lambdas a value can be, in increasing order.
pub(super) type ClosureSet = &'static [u32];

/// The types are `Copy`, so a set lives as long as the compiler does.
fn closure_set(mut ids: Vec<u32>) -> ClosureSet {
    ids.sort_unstable();
    ids.dedup();
    Box::leak(ids.into_boxed_slice())
}

pub(super) fn merge_closure_sets(left: ClosureSet, right: ClosureSet) -> ClosureSet {
    if right.iter().all(|id| left.contains(id)) {
        return left;
    }
    closure_set(left.iter().chain(right).copied().collect())
}

/// Whether `name` is the function a closure's body was compiled as. It takes
/// everything it reads from the closure.
pub(super) fn is_closure_function(name: &str) -> bool {
    name.starts_with(FUNCTION_PREFIX)
}

#[derive(Clone, Debug)]
pub(super) struct ClosureDef {
    params: Vec<String>,
    body: Expr,
    captures: Vec<(String, ValueType)>,
    /// How the value prints.
    text: String,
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
    fn fresh_name(&mut self) -> String {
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
        // What the functions it calls read of the program's own bindings.
        names.extend(
            self.global_uses
                .reached_from(params, body)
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
                (None, None) => false,
            };
            if function {
                let value = crate::en_ident(&name, body.span());
                captures.push(Capture {
                    ty: self.static_type_under(&value, &mut Vec::new(), depth + 1)?,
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

    fn closure_id(
        &mut self,
        params: &[String],
        body: &Expr,
        captures: Vec<(String, ValueType)>,
        text: &str,
    ) -> u32 {
        if let Some(id) = self.closures.iter().position(|known| {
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
            body: crate::en_block(expressions, span),
            declared_return: None,
            return_annotation: None,
        });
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
        let captures = self
            .closure_captures(params, body, locals, depth)?
            .into_iter()
            .map(|capture| (capture.name, capture.ty))
            .collect();
        let id = self.closure_id(params, body, captures, text);
        Some(ValueType::Closure(closure_set(vec![id])))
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
            && !self.functions.iter().any(|(known, _)| *known == target)
            && !self
                .generic_functions
                .iter()
                .any(|known| known.name == target)
        {
            format!("<builtin:{target}>")
        } else {
            "<function>".to_owned()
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
                self.closure_type(params, body, "<function>", locals, depth)
            }
            Expr::Identifier { name, .. } => {
                if let Some(index) = self.lookup_lambda(name) {
                    let (params, body) = self.lambdas[index].clone();
                    return self.in_lambda_scope(index, |emitter| {
                        emitter.closure_type(&params, &body, "<function>", &[], depth)
                    })?;
                }
                let (params, body) = self.lambda_argument(expr)?;
                let text = self.function_text(name);
                self.closure_type(&params, &body, &text, &[], depth)
            }
            _ => None,
        }
    }

    /// Build the value of a lambda, or of a name that stands for a function.
    pub(super) fn emit_function_value(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        let span = expr.span();
        match expr {
            Expr::Lambda { params, body, .. } => {
                self.emit_closure(params, body, "<function>", span)
            }
            Expr::Identifier { name, .. } => {
                if let Some(index) = self.lookup_lambda(name) {
                    let (params, body) = self.lambdas[index].clone();
                    return self
                        .in_lambda_scope(index, |emitter| {
                            emitter.emit_closure(&params, &body, "<function>", span)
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
        let fields = captures.len() + 1;
        self.asm.mov_imm64(Reg::X0, u64::from(id));
        self.emit_box_scalar();
        self.push_rooted(Reg::X0);
        for Capture { name, ty, source } in captures {
            match source {
                Source::Function(value) => {
                    self.emit_function_value(&value)?;
                }
                Source::Slot(slot) => {
                    self.load_binding(slot);
                    if self.is_shared_capture(&name) {
                        if !self.boxed_mutable_slots.contains(&slot) {
                            if self.mutable_slots.contains(&slot) {
                                self.wants_box.insert(plain_name(&name).to_owned());
                            }
                            self.emit_box_binding(ty);
                        }
                    } else if !is_heap_pointer(ty) {
                        self.emit_box_scalar();
                    }
                }
            }
            self.push_rooted(Reg::X0);
        }
        self.emit_record_object(fields);
        Ok(ValueType::Closure(closure_set(vec![id])))
    }

    /// Whether a closure holds a box for this name. Decided by the name alone,
    /// because the body can be compiled before the closure is.
    fn is_shared_capture(&self, name: &str) -> bool {
        self.mutable_names.contains(plain_name(name))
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
        self.emit_gc_load_ptr(Reg::X0, 8 * (at as u32 + 1));
        let boxed = self.is_shared_capture(name);
        let heap = is_heap_pointer(ty);
        if !boxed && !heap {
            self.emit_unbox_scalar();
        }
        let slot = self.store_scoped_value(boxed || heap);
        self.bind_local(name, ty, slot);
        if boxed {
            self.boxed_mutable_slots.insert(slot);
            self.borrowed_slots.insert(slot);
        }
        Ok(true)
    }

    /// The type of a value `__handler` answers with.
    pub(super) fn handler_type() -> ValueType {
        ValueType::Closure(closure_set(vec![ANY_HANDLER]))
    }

    /// `__handler(f)`: `f` as a value that no longer says which lambda it is.
    /// Each lambda it can be gets a function that calls it, which the shared
    /// dispatcher jumps to by the lambda's number.
    pub(super) fn emit_handler(&mut self, value: &Expr) -> Result<ValueType, Diagnostic> {
        let span = value.span();
        let is_lambda = matches!(value, Expr::Lambda { .. })
            || matches!(value, Expr::Identifier { name, .. } if self.lookup(name).is_none());
        let ty = if is_lambda {
            self.emit_function_value(value)?
        } else {
            self.expression(value)?
        };
        let Some(set) = functions_of(ty) else {
            return Err(unsupported(span, "this value as an event handler"));
        };
        for &id in set {
            if id == ANY_HANDLER || self.handlers.iter().any(|(known, _)| *known == id) {
                continue;
            }
            let call = crate::en_call(
                &format!("{FUNCTION_PREFIX}{id}"),
                vec![crate::en_ident(SELF, span)],
                span,
            );
            let body = crate::en_block(vec![call, Expr::Unit { span }], span);
            let label = self.asm.new_label();
            self.handlers.push((id, label));
            self.functions.push((
                format!("$handler{id}"),
                FunctionInfo {
                    label,
                    params: vec![(SELF.to_owned(), Self::handler_type())],
                    lambda_params: Vec::new(),
                    dict_params: Vec::new(),
                    capture_params: Vec::new(),
                    global_params: Some(Vec::new()),
                    ret: ValueType::Unit,
                    body,
                },
            ));
            self.pending.push(self.functions.len() - 1);
        }
        Ok(Self::handler_type())
    }

    /// `__closure_call_handler(function, number)`.
    fn emit_call_handler(&mut self, function: &Expr, number: &Expr) -> Result<(), Diagnostic> {
        let mut rooted = Vec::with_capacity(2);
        self.expression(function)?;
        self.push_argument(true, &mut rooted);
        self.expression(number)?;
        self.push_argument(false, &mut rooted);
        let dispatcher = match self.handler_dispatcher {
            Some(label) => label,
            None => *self.handler_dispatcher.insert(self.asm.new_label()),
        };
        self.emit_call_with_pushed(dispatcher, &rooted);
        Ok(())
    }

    /// The dispatcher, once every handler is known: x0 = the function value,
    /// x1 = its lambda's number.
    pub(super) fn emit_handler_dispatcher(&mut self) {
        let Some(dispatcher) = self.handler_dispatcher else {
            return;
        };
        self.asm.bind(dispatcher);
        for &(id, label) in &self.handlers {
            self.asm.mov_imm64(Reg::X2, u64::from(id));
            self.asm.cmp_reg(Reg::X1, Reg::X2);
            self.asm.branch(label, BranchKind::Conditional(Cond::Eq));
        }
        self.asm.ret();
    }

    /// The type of a call to one of this module's primitives.
    pub(super) fn closure_primitive_type(&self, call: &Expr) -> Option<ValueType> {
        if let Expr::Call { callee, .. } = call
            && let Expr::Identifier { name, .. } = callee.as_ref()
        {
            match name.as_str() {
                CLOSURE_ID => return Some(ValueType::Int),
                CALL_HANDLER => return Some(ValueType::Unit),
                "__handler" => return Some(Self::handler_type()),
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
            (CALL_HANDLER, [function, number]) => {
                self.emit_call_handler(function, number)?;
                return Ok(Some(ValueType::Unit));
            }
            (CLOSURE_ID, [value]) => {
                self.expression(value)?;
                self.emit_gc_load_ptr(Reg::X0, 0);
                self.emit_unbox_scalar();
                return Ok(Some(ValueType::Int));
            }
            _ => {}
        }
        let (IS, [value, Expr::Int { value: id, .. }]) = (name, arguments) else {
            return Ok(None);
        };
        self.expression(value)?;
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.emit_unbox_scalar();
        self.asm.mov_imm64(Reg::X1, *id as u64);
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
                let set = functions_of(ty)?;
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
                    .and_then(|(_, ty)| functions_of(*ty))?;
                let receiver = self.fresh_name();
                let function = self.fresh_name();
                let mut all = arguments.to_vec();
                if self.closure_arity(set[0]) == arguments.len() + 1 {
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
                let set = functions_of(self.static_type_under(callee, locals, depth + 1)?)?;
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
        if set.contains(&ANY_HANDLER) {
            let value = crate::en_ident(function, span);
            let number = crate::en_call(CLOSURE_ID, vec![value.clone()], span);
            return crate::en_call(CALL_HANDLER, vec![value, number], span);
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
        let set = functions_of(self.static_type_under(expr, locals, depth + 1)?)?;
        Some(self.closure_arity(set[0]))
    }

    fn closure_arity(&self, id: u32) -> usize {
        match id {
            ANY_HANDLER => 0,
            _ => self.closures[id as usize].params.len(),
        }
    }

    /// The function value `name` holds, as the lambda that calls it.
    pub(super) fn closure_as_lambda(
        &self,
        name: &str,
        ty: ValueType,
        span: Span,
    ) -> Option<(Vec<String>, Expr)> {
        let set = functions_of(ty)?;
        let params: Vec<String> = (0..self.closure_arity(set[0]))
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
                Expr::If { .. } | Expr::Block { .. } | Expr::Call { .. } | Expr::FieldAccess { .. }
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
        let texts: Vec<(u32, String)> = set
            .iter()
            .map(|id| {
                let text = match self.closures.get(*id as usize) {
                    Some(closure) => closure.text.clone(),
                    None => "<function>".to_owned(),
                };
                (*id, text)
            })
            .collect();
        let first = texts[0].1.clone();
        if texts.iter().all(|(_, text)| *text == first) {
            self.emit_interned_string(&first);
            return;
        }
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.emit_unbox_scalar();
        let end = self.asm.new_label();
        for (id, text) in texts {
            let next = self.asm.new_label();
            self.asm.mov_imm64(Reg::X1, u64::from(id));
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
        let merged = match (super::elem_value_type(left), super::elem_value_type(right)) {
            (ValueType::Null, _) => super::nullable(right),
            (_, ValueType::Null) => super::nullable(left),
            (left, right) => self.merge_types(left, right)?,
        };
        list_elem_of(merged)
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

/// The functions a value can be, also when it may be null.
fn functions_of(ty: ValueType) -> Option<ClosureSet> {
    match ty {
        ValueType::Closure(set) => Some(set),
        ValueType::Nullable(elem) => functions_of(super::elem_value_type(elem)),
        _ => None,
    }
}

pub(super) fn plain_name(name: &str) -> &str {
    name.strip_prefix("$global$").unwrap_or(name)
}

fn closure_capture(call: &Expr) -> Option<(usize, usize)> {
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
            "map" | "foldLeft" | "FileInput#open" | "thread" | "stopwatch" | "__attempt"
        ),
        Expr::Call { callee, .. } => takes_function(callee),
        _ => false,
    }
}
