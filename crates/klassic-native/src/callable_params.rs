//! Functions as arguments of recursive functions.
//!
//! This backend knows every function value while compiling, and expands a
//! call of one in place. A recursive function is compiled once, out of line,
//! so its function-typed parameters cannot be left to the call site. Instead
//! the function is a template: each distinct function argument gives an
//! instance of its own, in which the parameter is bound to that lambda. The
//! variables the lambda captured travel as extra parameters of the instance.
//!
//! The recursive call inside an instance passes the parameter along, which
//! describes the same lambda with the same captures, so it finds the
//! instance it is in.

use super::*;

/// How many instances one function may have. A function that wraps its own
/// argument in a new lambda on every recursive call would need one per level.
const MAX_INSTANCES: usize = 64;

/// A function argument without anything tied to the frame it came from, so
/// two equal ones can share an instance.
#[derive(Clone, Debug, PartialEq)]
pub(super) enum LiftedCallable {
    Builtin(String),
    Lambda {
        params: Vec<String>,
        body: Box<Expr>,
        captures: Vec<(String, LiftedCapture)>,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub(super) enum LiftedCapture {
    /// Passed in the instance's parameter of this name.
    Argument {
        param: String,
        value: NativeValue,
        shape: Option<ConcreteEnumShape>,
    },
    Static(StaticValue),
    Constant(NativeValue),
    Callable(LiftedCallable),
}

pub(super) struct CallableInstance {
    template: String,
    callables: Vec<(String, LiftedCallable)>,
    name: String,
}

/// The arguments an instance takes for captured variables.
#[derive(Clone)]
pub(super) struct LiftedArgument {
    pub(super) param: String,
    pub(super) slot: VarSlot,
    shape: Option<ConcreteEnumShape>,
}

/// The captures of the functions being lifted, copied out of their frames.
#[derive(Default)]
pub(super) struct LiftedArguments {
    pub(super) list: Vec<LiftedArgument>,
    /// The function is kept rather than called right away, so a variable
    /// that can still be assigned must not be copied.
    pub(super) outlives_call: bool,
}

pub(super) fn is_function_annotation(annotation: Option<&TypeAnnotation>) -> bool {
    annotation.is_some_and(|annotation| {
        let mut depth = 0usize;
        let mut previous = ' ';
        for ch in annotation.text.chars() {
            match ch {
                '<' | '(' => depth += 1,
                '>' if previous == '=' && depth == 0 => return true,
                '>' if previous == '=' => {}
                '>' | ')' => depth = depth.saturating_sub(1),
                _ => {}
            }
            previous = ch;
        }
        false
    })
}

impl NativeCodeGenerator {
    /// Call the template `name`: pick or create the instance for the
    /// function arguments, then call it with the remaining ones.
    pub(super) fn compile_callable_template_call(
        &mut self,
        name: &str,
        function: &NativeFunction,
        callable_params: &[usize],
        arguments: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        if arguments.len() != function.params.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "{name} expects {} arguments but got {}",
                    function.params.len(),
                    arguments.len()
                ),
            ));
        }
        self.push_scope();
        let mut lifted_arguments = LiftedArguments::default();
        let mut callables = Vec::with_capacity(callable_params.len());
        for &index in callable_params {
            let value = self.compile_expr(&arguments[index])?;
            let callable =
                self.lift_callable(value, &mut lifted_arguments, arguments[index].span())?;
            callables.push((function.params[index].clone(), callable));
        }
        let lifted_arguments = lifted_arguments.list;
        let instance =
            self.callable_instance(name, function, callables, &lifted_arguments, span)?;
        let mut call_arguments = Vec::with_capacity(arguments.len());
        for (index, argument) in arguments.iter().enumerate() {
            if !callable_params.contains(&index) {
                call_arguments.push(argument.clone());
            }
        }
        for lifted in &lifted_arguments {
            call_arguments.push(en_ident(&lifted.param, span));
        }
        let value = self.compile_function_call_by_name(&instance, &call_arguments, span)?;
        self.pop_scope_unless_captured();
        Ok(value)
    }

    /// The function names `body` can reach, and the top-level values those
    /// read: a function expanded in place finds them in the scope of the
    /// place it is expanded in.
    fn names_read_through_functions(&self, body: &Expr) -> HashSet<String> {
        let mut names = HashSet::new();
        let mut seen = HashSet::new();
        let mut pending = vec![body];
        while let Some(expr) = pending.pop() {
            for (name, function) in &self.functions {
                if !seen.contains(name)
                    && expr_references_any_name(expr, &HashSet::from([name.clone()]))
                {
                    seen.insert(name.clone());
                    names.extend(function.captured_top_level_names.iter().cloned());
                    pending.push(&function.body);
                }
            }
        }
        names
    }

    pub(super) fn lift_callable(
        &mut self,
        value: NativeValue,
        arguments: &mut LiftedArguments,
        span: Span,
    ) -> Result<LiftedCallable, Diagnostic> {
        let label = match value {
            NativeValue::StaticLambda { label } => label,
            NativeValue::BuiltinFunction { label } => {
                return Ok(LiftedCallable::Builtin(
                    self.builtin_aliases[label.0].clone(),
                ));
            }
            _ => {
                return Err(unsupported(
                    span,
                    "passing this function value to a recursive function",
                ));
            }
        };
        let lambda = self.static_lambdas[label.0].clone();
        if lambda.contains_thread_call {
            return Err(unsupported(
                span,
                "passing a function that starts a thread to a recursive function",
            ));
        }
        let params = lambda.params.iter().cloned().collect::<HashSet<_>>();
        let through_functions = self.names_read_through_functions(&lambda.body);
        let mut names = lambda
            .runtime_captures
            .keys()
            .chain(lambda.captures.keys())
            .filter(|name| {
                through_functions.contains(*name)
                    || expr_references_any_name_with_shadowing(
                        &lambda.body,
                        &HashSet::from([(*name).clone()]),
                        &params,
                    )
            })
            .cloned()
            .collect::<Vec<_>>();
        names.sort();
        names.dedup();
        let assigned = assigned_names_in_expr(&lambda.body);
        let mut captures = Vec::with_capacity(names.len());
        for name in names {
            if assigned.contains(&name) {
                return Err(unsupported(
                    span,
                    &format!("passing a function that assigns `{name}` to a recursive function"),
                ));
            }
            let capture = match lambda.runtime_captures.get(&name) {
                Some(slot) => self.lift_captured_slot(*slot, arguments, span)?,
                None => self.lift_static(lambda.captures[&name].clone(), arguments, span)?,
            };
            captures.push((name, capture));
        }
        Ok(LiftedCallable::Lambda {
            params: lambda.params,
            body: Box::new(lambda.body),
            captures,
        })
    }

    fn lift_static(
        &mut self,
        value: StaticValue,
        arguments: &mut LiftedArguments,
        span: Span,
    ) -> Result<LiftedCapture, Diagnostic> {
        if let StaticValue::StaticLambda { label } = value {
            let value = NativeValue::StaticLambda { label };
            return self
                .lift_callable(value, arguments, span)
                .map(LiftedCapture::Callable);
        }
        Ok(LiftedCapture::Static(value))
    }

    /// A captured variable as an argument of the instance. One that lives in
    /// a fixed buffer is copied to the heap: the buffer belongs to the frame
    /// the lambda was written in, which the instance may re-enter.
    fn lift_captured_slot(
        &mut self,
        slot: VarSlot,
        arguments: &mut LiftedArguments,
        span: Span,
    ) -> Result<LiftedCapture, Diagnostic> {
        if arguments.outlives_call && self.mutable_slot_ids.contains(&slot.id) {
            return Err(unsupported(
                span,
                "keeping a function that captures a `mutable` variable in a run-time list",
            ));
        }
        let value = match slot.value {
            NativeValue::StaticLambda { .. } | NativeValue::BuiltinFunction { .. } => {
                return self
                    .lift_callable(slot.value, arguments, span)
                    .map(LiftedCapture::Callable);
            }
            value if heap_values::value_lives_in_rax(value) => {
                self.load_var_slot(Reg::Rax, slot);
                if value == NativeValue::HeapPointer {
                    self.pending_enum_shape = self.enum_shapes.get(&slot.id).cloned();
                }
                value
            }
            NativeValue::RuntimeString { .. } => {
                self.emit_heap_string_concat_fragment(
                    slot.value,
                    span,
                    "a captured string",
                    false,
                )?;
                NativeValue::HeapString
            }
            NativeValue::RuntimeLinesList { .. }
            | NativeValue::RuntimeList { .. }
            | NativeValue::RuntimeRecord { .. } => {
                let ty = self.emit_to_heap(slot.value, span)?;
                NativeValue::Heap { ty }
            }
            NativeValue::RuntimeMapCallableDispatch(_) => {
                return Err(unsupported(
                    span,
                    "passing a function that captures a map lookup to a recursive function",
                ));
            }
            value => return Ok(LiftedCapture::Constant(value)),
        };
        let param = format!("__captured{}", arguments.list.len());
        let shape = (value == NativeValue::HeapPointer)
            .then(|| self.pending_enum_shape.clone())
            .flatten();
        let slot = self.allocate_slot(param.clone(), value);
        self.store_var_slot(slot, Reg::Rax);
        arguments.list.push(LiftedArgument {
            param: param.clone(),
            slot,
            shape: shape.clone(),
        });
        Ok(LiftedCapture::Argument {
            param,
            value,
            shape,
        })
    }

    fn callable_instance(
        &mut self,
        template: &str,
        function: &NativeFunction,
        callables: Vec<(String, LiftedCallable)>,
        arguments: &[LiftedArgument],
        span: Span,
    ) -> Result<String, Diagnostic> {
        let mut existing = 0;
        for instance in &self.callable_instances {
            if instance.template == template {
                if instance.callables == callables {
                    return Ok(instance.name.clone());
                }
                existing += 1;
            }
        }
        if existing == MAX_INSTANCES {
            return Err(unsupported(
                span,
                &format!("a recursive `{template}` that passes itself a new function every time"),
            ));
        }
        let name = format!("{template}__with_{}", self.callable_instances.len());
        let keep = function
            .params
            .iter()
            .map(|param| callables.iter().all(|(callable, _)| callable != param))
            .collect::<Vec<_>>();
        fn kept<T: Clone>(values: &[T], keep: &[bool]) -> Vec<T> {
            values
                .iter()
                .zip(keep)
                .filter(|(_, keep)| **keep)
                .map(|(value, _)| value.clone())
                .collect()
        }
        let mut instance = NativeFunction {
            label: self.asm.create_text_label(),
            params: kept(&function.params, &keep),
            param_values: kept(&function.param_values, &keep),
            flexible_params: kept(&function.flexible_params, &keep),
            param_unannotated: kept(&function.param_unannotated, &keep),
            param_enum_shapes: kept(&function.param_enum_shapes, &keep),
            param_annotation_texts: kept(&function.param_annotation_texts, &keep),
            ..function.clone()
        };
        for argument in arguments {
            instance.params.push(argument.param.clone());
            instance.param_values.push(argument.slot.value);
            instance.flexible_params.push(false);
            instance.param_unannotated.push(false);
            instance.param_enum_shapes.push(argument.shape.clone());
            instance.param_annotation_texts.push(None);
        }
        self.functions.insert(name.clone(), instance);
        self.function_order.push(name.clone());
        self.recursive_function_names.insert(name.clone());
        self.callable_instances.push(CallableInstance {
            template: template.to_string(),
            callables,
            name: name.clone(),
        });
        Ok(name)
    }

    /// In the prologue of an instance: bind each function parameter to its
    /// lambda, whose captures are now this frame's own parameters.
    pub(super) fn bind_callable_instance_params(&mut self, name: &str) {
        let Some(callables) = self
            .callable_instances
            .iter()
            .find(|instance| instance.name == name)
            .map(|instance| instance.callables.clone())
        else {
            return;
        };
        for (param, callable) in callables {
            let value = self.rebuild_callable(&callable);
            self.bind_constant(param, value);
        }
    }

    pub(super) fn rebuild_callable(&mut self, callable: &LiftedCallable) -> NativeValue {
        let (params, body, captures) = match callable {
            LiftedCallable::Builtin(name) => {
                let label = self.intern_builtin_alias(name.clone());
                return NativeValue::BuiltinFunction { label };
            }
            LiftedCallable::Lambda {
                params,
                body,
                captures,
            } => (params, body, captures),
        };
        let mut statics = HashMap::new();
        let mut slots = HashMap::new();
        for (name, capture) in captures {
            let value = match capture {
                LiftedCapture::Static(value) => {
                    statics.insert(name.clone(), value.clone());
                    continue;
                }
                LiftedCapture::Argument { param, .. } => {
                    let slot = self
                        .lookup_var(param)
                        .expect("an instance declares its captured parameters");
                    slots.insert(name.clone(), slot);
                    continue;
                }
                LiftedCapture::Constant(value) => *value,
                LiftedCapture::Callable(callable) => self.rebuild_callable(callable),
            };
            let slot = VarSlot {
                id: self.fresh_var_slot_id(),
                offset: 0,
                value,
            };
            slots.insert(name.clone(), slot);
        }
        let label = self.intern_static_lambda(
            params.clone(),
            body.as_ref().clone(),
            statics,
            slots,
            None,
            false,
        );
        NativeValue::StaticLambda { label }
    }
}
