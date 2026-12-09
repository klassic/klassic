//! LLVM mutator lowering for the shared offset-reference ABI. Every heap
//! operand is a stable RootCell pointer. Raw managed addresses never enter IR.
use super::*;

impl Emitter {
    pub(super) fn gen_promote_numeric(&mut self, value: Value, promoted: LType) -> Value {
        if value.ty == promoted {
            return value;
        }
        let operation = if value.ty == LType::I64 {
            "sitofp"
        } else {
            "fpext"
        };
        let operand = self.fresh();
        self.emit(&format!(
            "{operand} = {operation} {} {} to {}",
            value.ty.llvm(),
            value.operand,
            promoted.llvm()
        ));
        Value {
            operand,
            ty: promoted,
        }
    }
    pub(super) fn gen_error_prefix(&mut self, span: Span) -> (String, usize) {
        let prefix = self
            .gen_source
            .as_ref()
            .expect("canonical source context")
            .prefix(span, self.gen_current_function.clone());
        let name = format!("@kg_error_{}", self.gen_next_error);
        self.gen_next_error += 1;
        let bytes = prefix
            .as_bytes()
            .iter()
            .copied()
            .chain(std::iter::once(0))
            .map(|b| format!("\\{b:02X}"))
            .collect::<String>();
        self.gen_string_globals.push_str(&format!(
            "{name} = private unnamed_addr constant [{} x i8] c\"{bytes}\"\n",
            prefix.len() + 1
        ));
        (name, prefix.len())
    }
    pub(super) fn gen_snapshot(&mut self, value: Value) -> Value {
        let root = self.gen_root();
        self.emit(&format!(
            "call void @kg_root_copy(ptr {root}, ptr {})",
            value.operand
        ));
        Value {
            operand: root,
            ty: value.ty,
        }
    }
    pub(super) fn gen_string(&mut self, value: &str) -> Value {
        let name = format!("@kg_literal_{}", self.gen_next_string);
        self.gen_next_string += 1;
        let bytes = value
            .as_bytes()
            .iter()
            .map(|b| format!("\\{b:02X}"))
            .collect::<String>();
        self.gen_string_globals.push_str(&format!(
            "{name} = private unnamed_addr constant [{} x i8] c\"{bytes}\"\n",
            value.len()
        ));
        let root = self.gen_root();
        self.emit(&format!(
            "call void @kg_string_from_utf8(ptr {name}, i64 {}, ptr {root})",
            value.len()
        ));
        Value {
            operand: root,
            ty: LType::String,
        }
    }
    pub(super) fn gen_string_binary(
        &mut self,
        left: Value,
        op: BinaryOp,
        right: Value,
        span: Span,
    ) -> Result<Value, Diagnostic> {
        if op == BinaryOp::Add {
            let root = self.gen_root();
            self.emit(&format!(
                "call void @kg_string_concat(ptr {}, ptr {}, ptr {root})",
                left.operand, right.operand
            ));
            return Ok(Value {
                operand: root,
                ty: LType::String,
            });
        }
        let predicate = match op {
            BinaryOp::Equal => "eq",
            BinaryOp::NotEqual => "ne",
            BinaryOp::Less => "slt",
            BinaryOp::LessEqual => "sle",
            BinaryOp::Greater => "sgt",
            BinaryOp::GreaterEqual => "sge",
            _ => return Err(unsupported(span, "this String operator")),
        };
        let cmp = self.fresh();
        self.emit(&format!(
            "{cmp} = call i64 @kg_string_compare(ptr {}, ptr {})",
            left.operand, right.operand
        ));
        let out = self.fresh();
        self.emit(&format!("{out} = icmp {predicate} i64 {cmp}, 0"));
        Ok(Value {
            operand: out,
            ty: LType::I1,
        })
    }
    pub(super) fn gen_logical(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
        span: Span,
    ) -> Result<Value, Diagnostic> {
        let left = self.expr(lhs)?;
        if left.ty != LType::I1 {
            return Err(unsupported(span, "a non-Boolean logical operand"));
        }
        let before = self.current_block.clone();
        let next = self.fresh_label("logicrhs");
        let merge = self.fresh_label("logicmerge");
        let (yes, no, skipped) = if op == BinaryOp::LogicalAnd {
            (&next, &merge, "false")
        } else {
            (&merge, &next, "true")
        };
        self.emit(&format!(
            "br i1 {}, label %{yes}, label %{no}",
            left.operand
        ));
        self.bind(&next);
        let right = self.expr(rhs)?;
        if right.ty != LType::I1 {
            return Err(unsupported(span, "a non-Boolean logical operand"));
        }
        let after = self.current_block.clone();
        self.emit(&format!("br label %{merge}"));
        self.bind(&merge);
        let operand = self.fresh();
        self.emit(&format!(
            "{operand} = phi i1 [ {skipped}, %{before} ], [ {}, %{after} ]",
            right.operand
        ));
        Ok(Value {
            operand,
            ty: LType::I1,
        })
    }
    /// Annotation types, with canonical enums and Float.
    pub(super) fn gen_type(&self, text: &str, span: Span) -> Result<LType, Diagnostic> {
        let text = text.trim();
        if let Some(id) = self.gen_enums.iter().position(|e| e.name == text) {
            return Ok(LType::Enum(id));
        }
        if text == "Float" {
            return Ok(LType::F32);
        }
        ltype_from_annotation(text, span)
    }
    /// The enum and tag of a constructor not shadowed by a function.
    fn gen_variant(&self, name: &str) -> Option<(usize, usize)> {
        if self.functions.iter().any(|f| f.name == name) {
            return None;
        }
        self.gen_enums.iter().enumerate().find_map(|(id, e)| {
            e.variants
                .iter()
                .position(|(v, _)| v == name)
                .map(|tag| (id, tag))
        })
    }
    /// Scalar bits as stored in a leaf or cell.
    fn gen_pack(&mut self, value: &Value) -> String {
        match value.ty {
            LType::I64 => value.operand.clone(),
            LType::F32 => {
                let narrow = self.fresh();
                self.emit(&format!(
                    "{narrow} = bitcast float {} to i32",
                    value.operand
                ));
                let bits = self.fresh();
                self.emit(&format!("{bits} = zext i32 {narrow} to i64"));
                bits
            }
            LType::F64 => {
                let bits = self.fresh();
                self.emit(&format!("{bits} = bitcast double {} to i64", value.operand));
                bits
            }
            _ => {
                let bits = self.fresh();
                self.emit(&format!("{bits} = zext i1 {} to i64", value.operand));
                bits
            }
        }
    }
    fn gen_unpack(&mut self, bits: String, ty: LType) -> String {
        match ty {
            LType::F32 => {
                let narrow = self.fresh();
                self.emit(&format!("{narrow} = trunc i64 {bits} to i32"));
                let result = self.fresh();
                self.emit(&format!("{result} = bitcast i32 {narrow} to float"));
                result
            }
            LType::F64 => {
                let result = self.fresh();
                self.emit(&format!("{result} = bitcast i64 {bits} to double"));
                result
            }
            LType::I1 => {
                let result = self.fresh();
                self.emit(&format!("{result} = trunc i64 {bits} to i1"));
                result
            }
            _ => bits,
        }
    }
    /// Allocate a reference-only object; scalar slots become leaves.
    fn gen_object(&mut self, slots: Vec<Value>, span: Span) -> Result<String, Diagnostic> {
        let object = self.gen_root();
        self.emit(&format!("call void @kg_root_clear(ptr {object})"));
        let mut leaves = Vec::new();
        for value in slots {
            if value.ty == LType::Unit {
                return Err(unsupported(span, "a unit object field"));
            }
            let leaf = if value.ty.is_heap() {
                self.gen_snapshot(value).operand
            } else {
                let bits = self.gen_pack(&value);
                let leaf = self.gen_root();
                self.emit(&format!(
                    "call void @kg_alloc_into(i64 8, i64 1, ptr {leaf})"
                ));
                self.emit(&format!(
                    "call void @kg_store_i64(ptr {leaf}, i64 0, i64 {bits})"
                ));
                leaf
            };
            leaves.push(leaf);
        }
        self.emit(&format!(
            "call void @kg_alloc_into(i64 {}, i64 2, ptr {object})",
            leaves.len() * 8
        ));
        for (index, leaf) in leaves.into_iter().enumerate() {
            self.emit(&format!(
                "call void @kg_store_ref(ptr {object}, i64 {}, ptr {leaf})",
                index * 8
            ));
            self.emit(&format!("call void @kg_root_clear(ptr {leaf})"));
        }
        Ok(object)
    }
    /// Read object slot `index`, unpacking a scalar leaf.
    fn gen_slot(&mut self, base: &str, index: usize, ty: LType) -> Value {
        let leaf = self.gen_root();
        self.emit(&format!(
            "call void @kg_load_ref_into(ptr {base}, i64 {}, ptr {leaf})",
            index * 8
        ));
        if ty.is_heap() {
            return Value { operand: leaf, ty };
        }
        let bits = self.fresh();
        self.emit(&format!(
            "{bits} = call i64 @kg_load_i64(ptr {leaf}, i64 0)"
        ));
        self.emit(&format!("call void @kg_root_clear(ptr {leaf})"));
        let operand = self.gen_unpack(bits, ty);
        Value { operand, ty }
    }
    fn gen_construct(
        &mut self,
        id: usize,
        tag: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Value, Diagnostic> {
        let fields = self.gen_enums[id].variants[tag].1.clone();
        if arguments.len() != fields.len() {
            return Err(unsupported(span, "a constructor arity mismatch"));
        }
        let mut slots = vec![Value {
            operand: tag.to_string(),
            ty: LType::I64,
        }];
        for (argument, expected) in arguments.iter().zip(fields) {
            let mut value = self.expr(argument)?;
            if value.ty != expected {
                return Err(unsupported(argument.span(), "a constructor argument type"));
            }
            if value.ty.is_heap() {
                value = self.gen_snapshot(value);
            }
            slots.push(value);
        }
        let operand = self.gen_object(slots, span)?;
        Ok(Value {
            operand,
            ty: LType::Enum(id),
        })
    }
    pub(super) fn gen_identifier(&mut self, name: &str, span: Span) -> Result<Value, Diagnostic> {
        let Some((ptr, ty)) = self.lookup(name) else {
            if let Some((id, tag)) = self.gen_variant(name) {
                return self.gen_construct(id, tag, &[], span);
            }
            return Err(unsupported(span, &format!("identifier `{name}`")));
        };
        let temp = self.fresh();
        if !self.gen_cells.contains(&ptr) {
            self.emit(&format!("{temp} = load {}, ptr {ptr}", ty.llvm()));
            return Ok(Value { operand: temp, ty });
        }
        self.emit(&format!("{temp} = load ptr, ptr {ptr}"));
        if ty.is_heap() {
            let out = self.gen_root();
            self.emit(&format!(
                "call void @kg_load_ref_into(ptr {temp}, i64 0, ptr {out})"
            ));
            return Ok(Value { operand: out, ty });
        }
        let bits = self.fresh();
        self.emit(&format!(
            "{bits} = call i64 @kg_load_i64(ptr {temp}, i64 0)"
        ));
        let operand = self.gen_unpack(bits, ty);
        Ok(Value { operand, ty })
    }
    /// Box a binding that a thread body captures; its local holds the cell.
    pub(super) fn gen_declare_cell(&mut self, name: &str, value: Value) {
        let cell = self.gen_root();
        if value.ty.is_heap() {
            self.emit(&format!(
                "call void @kg_alloc_into(i64 8, i64 2, ptr {cell})"
            ));
            self.emit(&format!(
                "call void @kg_store_ref(ptr {cell}, i64 0, ptr {})",
                value.operand
            ));
        } else {
            let bits = self.gen_pack(&value);
            self.emit(&format!(
                "call void @kg_alloc_into(i64 8, i64 1, ptr {cell})"
            ));
            self.emit(&format!(
                "call void @kg_store_i64(ptr {cell}, i64 0, i64 {bits})"
            ));
        }
        self.gen_bind_cell(name, value.ty, &cell);
    }
    fn gen_bind_cell(&mut self, name: &str, ty: LType, cell: &str) {
        let ptr = format!("%c{}", self.next_temp);
        self.next_temp += 1;
        self.allocas.push_str(&format!("  {ptr} = alloca ptr\n"));
        self.emit(&format!("store ptr {cell}, ptr {ptr}"));
        self.scopes
            .last_mut()
            .expect("a scope is open")
            .push((name.to_owned(), ptr.clone(), ty));
        self.gen_cells.insert(ptr);
    }
    pub(super) fn gen_store_cell(&mut self, ptr: &str, value: Value) {
        let cell = self.fresh();
        self.emit(&format!("{cell} = load ptr, ptr {ptr}"));
        if value.ty.is_heap() {
            self.emit(&format!(
                "call void @kg_store_ref(ptr {cell}, i64 0, ptr {})",
                value.operand
            ));
        } else {
            let bits = self.gen_pack(&value);
            self.emit(&format!(
                "call void @kg_store_i64(ptr {cell}, i64 0, i64 {bits})"
            ));
        }
    }
    /// Lower a block's last expression or a function body, which may be a
    /// statement form of type Unit.
    pub(super) fn gen_value_or_statement(&mut self, expr: &Expr) -> Result<Value, Diagnostic> {
        if matches!(
            expr,
            Expr::VarDecl { .. } | Expr::Assign { .. } | Expr::While { .. }
        ) {
            self.statement(expr)?;
            return Ok(Value {
                operand: String::new(),
                ty: LType::Unit,
            });
        }
        self.expr(expr)
    }
    /// Builtins without a user definition: constructors, thread, sleep,
    /// assert and `size(CommandLine#args())`.
    pub(super) fn gen_builtin(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<Value>, Diagnostic> {
        if let Some((id, tag)) = self.gen_variant(name) {
            return self.gen_construct(id, tag, arguments, span).map(Some);
        }
        if self.functions.iter().any(|f| f.name == name) {
            return Ok(None);
        }
        let unit = Value {
            operand: String::new(),
            ty: LType::Unit,
        };
        match (name, arguments) {
            ("thread", _) => {
                self.gen_spawn(arguments, span)?;
                Ok(Some(unit))
            }
            ("sleep" | "assert", [argument]) => {
                let value = self.expr(argument)?;
                let (helper, expected) = if name == "sleep" {
                    ("kg_lang_sleep_ms", LType::I64)
                } else {
                    ("kg_lang_assert", LType::I1)
                };
                if value.ty != expected {
                    return Err(unsupported(argument.span(), "a builtin argument type"));
                }
                let bits = self.gen_pack(&value);
                let (prefix, length) = self.gen_error_prefix(span);
                self.emit(&format!(
                    "call void @{helper}(i64 {bits}, ptr {prefix}, i64 {length})"
                ));
                Ok(Some(unit))
            }
            (
                "size",
                [
                    Expr::Call {
                        callee,
                        arguments: inner,
                        ..
                    },
                ],
            ) if inner.is_empty()
                && matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "CommandLine#args") =>
            {
                self.gen_uses_args = true;
                let out = self.fresh();
                self.emit(&format!("{out} = call i64 @kg_lang_arg_count()"));
                Ok(Some(Value {
                    operand: out,
                    ty: LType::I64,
                }))
            }
            ("size", _) => Err(unsupported(span, "size of this value in canonical mode")),
            _ => Ok(None),
        }
    }
    /// Lift a zero-parameter thread lambda into `i64 (ptr, ptr)` and launch it
    /// with an environment object holding the captured cells.
    fn gen_spawn(&mut self, arguments: &[Expr], span: Span) -> Result<(), Diagnostic> {
        let [Expr::Lambda { params, body, .. }] = arguments else {
            return Err(unsupported(
                span,
                "a thread argument other than a lambda literal",
            ));
        };
        if !params.is_empty() {
            return Err(unsupported(span, "a thread lambda with parameters"));
        }
        let mut used = std::collections::HashSet::new();
        crate::cbackend::generational_names(body, &mut used);
        let mut captures: Vec<(String, String, LType)> = Vec::new();
        for scope in self.scopes.iter().rev() {
            for (name, ptr, ty) in scope.iter().rev() {
                if used.contains(name) && !captures.iter().any(|(n, _, _)| n == name) {
                    if !self.gen_cells.contains(ptr) {
                        return Err(unsupported(span, "a thread capture outside a shared cell"));
                    }
                    captures.push((name.clone(), ptr.clone(), *ty));
                }
            }
        }
        let id = self.gen_threads.len();
        self.gen_threads.push(String::new());
        let saved = (
            std::mem::take(&mut self.allocas),
            std::mem::take(&mut self.body),
            std::mem::take(&mut self.current_block),
            std::mem::take(&mut self.scopes),
            std::mem::take(&mut self.scope_roots),
            std::mem::take(&mut self.gen_prologue),
            std::mem::take(&mut self.gen_all_roots),
            std::mem::take(&mut self.gen_scope_roots),
        );
        self.current_block = "entry".to_owned();
        self.open_scope();
        for (index, (name, _, ty)) in captures.iter().enumerate() {
            let cell = self.gen_root();
            self.emit(&format!(
                "call void @kg_load_ref_into(ptr %kg_env, i64 {}, ptr {cell})",
                index * 8
            ));
            self.gen_bind_cell(name, *ty, &cell);
        }
        self.emit_poll();
        let lowered = self.gen_value_or_statement(body);
        let text = lowered.map(|_| {
            self.close_scope();
            self.gen_release_frame();
            format!(
                "define internal i64 @kg_thread_{id}(ptr %kg_env, ptr %kg_userdata) {{\nentry:\n{}{}{}  ret i64 0\n}}\n\n",
                self.allocas, self.gen_prologue, self.body
            )
        });
        (
            self.allocas,
            self.body,
            self.current_block,
            self.scopes,
            self.scope_roots,
            self.gen_prologue,
            self.gen_all_roots,
            self.gen_scope_roots,
        ) = saved;
        self.gen_threads[id] = text?;
        if captures.is_empty() {
            self.emit(&format!(
                "call void @kg_lang_spawn(ptr @kg_thread_{id}, ptr null)"
            ));
            return Ok(());
        }
        let mut slots = Vec::new();
        for (_, ptr, _) in &captures {
            let cell = self.fresh();
            self.emit(&format!("{cell} = load ptr, ptr {ptr}"));
            slots.push(Value {
                operand: cell,
                ty: LType::Cell,
            });
        }
        let env = self.gen_object(slots, span)?;
        self.emit(&format!(
            "call void @kg_lang_spawn(ptr @kg_thread_{id}, ptr {env})"
        ));
        self.emit(&format!("call void @kg_root_clear(ptr {env})"));
        Ok(())
    }
    /// Lower `scrutinee match { ... }` with a tag `switch`. The checker proves
    /// exhaustiveness, so the default edge goes to the irrefutable or last arm.
    pub(super) fn gen_match(
        &mut self,
        scrutinee: &Expr,
        arms: &[MatchArm],
        span: Span,
    ) -> Result<Value, Diagnostic> {
        let value = self.expr(scrutinee)?;
        let LType::Enum(id) = value.ty else {
            return Err(unsupported(span, "a match on a non-enum value"));
        };
        let subject = self.gen_snapshot(value).operand;
        let tag = self.gen_slot(&subject, 0, LType::I64).operand;
        let labels: Vec<String> = arms.iter().map(|_| self.fresh_label("arm")).collect();
        let merge = self.fresh_label("matchend");
        let mut cases = Vec::new();
        let mut default = None;
        for (index, arm) in arms.iter().enumerate() {
            if let Some(guard) = &arm.guard {
                return Err(unsupported(guard.span(), "a match guard in canonical mode"));
            }
            if default.is_some() {
                return Err(unsupported(arm.span, "an arm after an irrefutable pattern"));
            }
            match &arm.pattern {
                Pattern::Constructor { name, span, .. } => {
                    let Some((owner, tag_value)) = self.gen_variant(name).filter(|(e, _)| *e == id)
                    else {
                        return Err(unsupported(*span, "an unknown constructor pattern"));
                    };
                    let _ = owner;
                    cases.push(format!("i64 {tag_value}, label %{}", labels[index]));
                }
                Pattern::Variable { .. } | Pattern::Wildcard { .. } => {
                    default = Some(labels[index].clone())
                }
                other => return Err(unsupported(other.span(), "this pattern on an enum")),
            }
        }
        let default = default.unwrap_or_else(|| labels.last().cloned().unwrap_or(merge.clone()));
        self.emit(&format!(
            "switch i64 {tag}, label %{default} [ {} ]",
            cases.join(" ")
        ));
        let mut result: Option<(LType, String)> = None;
        for (arm, label) in arms.iter().zip(&labels) {
            self.bind(label);
            self.open_scope();
            match &arm.pattern {
                Pattern::Variable { name, .. } => {
                    let ptr = self.declare_local(name, LType::Enum(id));
                    self.emit(&format!("store ptr {subject}, ptr {ptr}"));
                }
                Pattern::Constructor { name, args, span } => {
                    let (_, tag_value) = self.gen_variant(name).unwrap();
                    let fields = self.gen_enums[id].variants[tag_value].1.clone();
                    if args.len() != fields.len() {
                        return Err(unsupported(*span, "a pattern arity mismatch"));
                    }
                    for (index, (arg, ty)) in args.iter().zip(fields).enumerate() {
                        match arg {
                            Pattern::Wildcard { .. } => {}
                            Pattern::Variable { name, .. } => {
                                let bound = self.gen_slot(&subject, index + 1, ty);
                                let ptr = self.declare_local(name, ty);
                                self.emit(&format!(
                                    "store {} {}, ptr {ptr}",
                                    ty.llvm(),
                                    bound.operand
                                ));
                            }
                            other => {
                                return Err(unsupported(
                                    other.span(),
                                    "a nested pattern in canonical mode",
                                ));
                            }
                        }
                    }
                }
                _ => {}
            }
            let value = self.gen_value_or_statement(&arm.body)?;
            match &result {
                Some((ty, _)) if *ty != value.ty => {
                    return Err(unsupported(arm.span, "incompatible match arm types"));
                }
                Some(_) => {}
                None => {
                    let destination = if value.ty == LType::Unit {
                        String::new()
                    } else if value.ty.is_heap() {
                        // Created inside the arm's scope; move it outward.
                        let root = self.gen_root();
                        self.gen_scope_roots.last_mut().unwrap().pop();
                        let parent = self.gen_scope_roots.len() - 2;
                        self.gen_scope_roots[parent].push(root.clone());
                        root
                    } else {
                        let slot = format!("%m{}", self.next_temp);
                        self.next_temp += 1;
                        self.allocas
                            .push_str(&format!("  {slot} = alloca {}\n", value.ty.llvm()));
                        slot
                    };
                    result = Some((value.ty, destination));
                }
            }
            let (ty, destination) = result.clone().unwrap();
            if ty.is_heap() {
                self.emit(&format!(
                    "call void @kg_root_copy(ptr {destination}, ptr {})",
                    value.operand
                ));
            } else if ty != LType::Unit {
                self.emit(&format!(
                    "store {} {}, ptr {destination}",
                    ty.llvm(),
                    value.operand
                ));
            }
            self.close_scope();
            self.emit(&format!("br label %{merge}"));
        }
        self.bind(&merge);
        match result {
            Some((ty, destination)) if ty.is_heap() => Ok(Value {
                operand: destination,
                ty,
            }),
            Some((ty, destination)) if ty != LType::Unit => {
                let out = self.fresh();
                self.emit(&format!("{out} = load {}, ptr {destination}", ty.llvm()));
                Ok(Value { operand: out, ty })
            }
            _ => Ok(Value {
                operand: String::new(),
                ty: LType::Unit,
            }),
        }
    }
    pub(super) fn gen_reset(&mut self) {
        self.gen_current_function = None;
        self.gen_prologue.clear();
        self.gen_all_roots.clear();
        self.gen_scope_roots.clear();
    }
    /// Reserve a static root site at function entry. Loop executions reuse it;
    /// branch-only roots still dominate joins and start as empty cells.
    pub(super) fn gen_root(&mut self) -> String {
        let root = self.fresh();
        self.gen_prologue
            .push_str(&format!("  {root} = call ptr @kg_root_new()\n"));
        self.gen_all_roots.push(root.clone());
        self.gen_scope_roots
            .last_mut()
            .expect("root scope")
            .push(root.clone());
        root
    }
    pub(super) fn gen_escape(&mut self, value: Value) -> Value {
        let root = self.gen_root();
        self.gen_scope_roots.last_mut().unwrap().pop();
        let parent = self.gen_scope_roots.len() - 2;
        self.gen_scope_roots[parent].push(root.clone());
        self.emit(&format!(
            "call void @kg_root_copy(ptr {root}, ptr {})",
            value.operand
        ));
        Value {
            operand: root,
            ty: value.ty,
        }
    }
    pub(super) fn gen_release_frame(&mut self) {
        if !self.generational {
            return;
        }
        for root in self.gen_all_roots.clone().into_iter().rev() {
            self.emit(&format!("call void @kg_root_release(ptr {root})"));
        }
    }
    pub(super) fn gen_record_literal(
        &mut self,
        fields: &[(String, Expr)],
        span: Span,
    ) -> Result<Value, Diagnostic> {
        if fields.is_empty() {
            return Err(unsupported(span, "an empty record"));
        }
        let record = self.gen_root();
        self.emit(&format!("call void @kg_root_clear(ptr {record})"));
        let mut leaves = Vec::new();
        let mut shape = Vec::new();
        for (name, expression) in fields {
            let value = self.expr(expression)?;
            let leaf = if value.ty.is_heap() {
                self.gen_snapshot(Value {
                    operand: value.operand,
                    ty: value.ty,
                })
                .operand
            } else {
                let bits = match value.ty {
                    LType::I64 => value.operand,
                    LType::F32 => {
                        let narrow = self.fresh();
                        self.emit(&format!(
                            "{narrow} = bitcast float {} to i32",
                            value.operand
                        ));
                        let bits = self.fresh();
                        self.emit(&format!("{bits} = zext i32 {narrow} to i64"));
                        bits
                    }
                    LType::F64 => {
                        let bits = self.fresh();
                        self.emit(&format!("{bits} = bitcast double {} to i64", value.operand));
                        bits
                    }
                    LType::I1 => {
                        let bits = self.fresh();
                        self.emit(&format!("{bits} = zext i1 {} to i64", value.operand));
                        bits
                    }
                    LType::Unit => {
                        return Err(unsupported(expression.span(), "a unit record field"));
                    }
                    _ => unreachable!("managed fields handled above"),
                };
                let leaf = self.gen_root();
                self.emit(&format!(
                    "call void @kg_alloc_into(i64 8, i64 1, ptr {leaf})"
                ));
                self.emit(&format!(
                    "call void @kg_store_i64(ptr {leaf}, i64 0, i64 {bits})"
                ));
                leaf
            };
            leaves.push(leaf);
            shape.push((name.clone(), value.ty));
        }
        self.emit(&format!(
            "call void @kg_alloc_into(i64 {}, i64 2, ptr {record})",
            fields.len() * 8
        ));
        for (index, leaf) in leaves.into_iter().enumerate() {
            self.emit(&format!(
                "call void @kg_store_ref(ptr {record}, i64 {}, ptr {leaf})",
                index * 8
            ));
            self.emit(&format!("call void @kg_root_clear(ptr {leaf})"));
        }
        let shape_id = self.intern_shape(shape);
        Ok(Value {
            operand: record,
            ty: LType::Record(shape_id),
        })
    }
    pub(super) fn gen_field_access(
        &mut self,
        target: &Expr,
        field: &str,
        span: Span,
    ) -> Result<Value, Diagnostic> {
        let value = self.expr(target)?;
        let LType::Record(shape_id) = value.ty else {
            return Err(unsupported(span, "a field access on a non-record value"));
        };
        let Some((index, (_, ty))) = self.shapes[shape_id]
            .iter()
            .enumerate()
            .find(|(_, (name, _))| name == field)
        else {
            return Err(unsupported(
                span,
                &format!("no field `{field}` on this record"),
            ));
        };
        let ty = *ty;
        let leaf = self.gen_root();
        self.emit(&format!(
            "call void @kg_load_ref_into(ptr {}, i64 {}, ptr {leaf})",
            value.operand,
            index * 8
        ));
        if ty.is_heap() {
            return Ok(Value { operand: leaf, ty });
        }
        let bits = self.fresh();
        self.emit(&format!(
            "{bits} = call i64 @kg_load_i64(ptr {leaf}, i64 0)"
        ));
        self.emit(&format!("call void @kg_root_clear(ptr {leaf})"));
        let operand = match ty {
            LType::I64 => bits,
            LType::F32 => {
                let narrow = self.fresh();
                self.emit(&format!("{narrow} = trunc i64 {bits} to i32"));
                let result = self.fresh();
                self.emit(&format!("{result} = bitcast i32 {narrow} to float"));
                result
            }
            LType::F64 => {
                let result = self.fresh();
                self.emit(&format!("{result} = bitcast i64 {bits} to double"));
                result
            }
            LType::I1 => {
                let result = self.fresh();
                self.emit(&format!("{result} = trunc i64 {bits} to i1"));
                result
            }
            _ => return Err(unsupported(span, "a field of an unsupported type")),
        };
        Ok(Value { operand, ty })
    }
}

pub(crate) fn emit_llvm_generational_program(
    expr: &Expr,
    config: crate::GenerationalBackendConfig,
    source: &crate::generational_modules::Sources,
    function_names: &std::collections::HashMap<String, String>,
) -> Result<String, Diagnostic> {
    if config.flags & !15 != 0 {
        return Err(unsupported(
            expr.span(),
            "unknown canonical GC configuration flags",
        ));
    }
    let mut emitter = Emitter {
        generational: true,
        gen_config: config,
        gen_source: Some(source.clone()),
        gen_function_names: function_names.clone(),
        ..Emitter::default()
    };
    collect_enums(expr, &mut emitter)?;
    crate::cbackend::generational_captured(expr, &mut emitter.gen_captured);
    collect_functions(expr, &mut emitter)?;
    let code = emit_functions_and_main(&mut emitter, expr)?;
    let mut out = String::from(
        "; generated by klassic: canonical generational RootCell ABI\ntarget triple = \"x86_64-pc-linux-gnu\"\n",
    );
    out.push_str("declare void @klassic_rt_println_i64(i64)\ndeclare void @klassic_rt_println_f64(double)\ndeclare void @klassic_rt_println_f32(float)\ndeclare void @klassic_rt_println_bool(i64)\n");
    out.push_str("declare void @kg_configure(i64, i64, i64, i64)\ndeclare void @kg_configure_uncommit_delay(i64)\ndeclare void @kg_init()\ndeclare void @kg_shutdown()\ndeclare void @kg_poll()\ndeclare void @kg_native_enter()\ndeclare void @kg_native_exit()\ndeclare ptr @kg_root_new()\ndeclare void @kg_root_copy(ptr, ptr)\ndeclare void @kg_root_clear(ptr)\ndeclare void @kg_root_release(ptr)\ndeclare void @kg_alloc_into(i64, i64, ptr)\ndeclare void @kg_store_ref(ptr, i64, ptr)\ndeclare void @kg_load_ref_into(ptr, i64, ptr)\ndeclare void @kg_store_i64(ptr, i64, i64)\ndeclare i64 @kg_load_i64(ptr, i64)\n\n");
    out.push_str("declare void @kg_string_from_utf8(ptr, i64, ptr)\ndeclare void @kg_string_concat(ptr, ptr, ptr)\ndeclare i64 @kg_string_length(ptr)\ndeclare i64 @kg_string_compare(ptr, ptr)\ndeclare void @kg_string_println(ptr)\n");
    out.push_str("declare i64 @kg_i64_add(i64, i64)\ndeclare i64 @kg_i64_sub(i64, i64)\ndeclare i64 @kg_i64_mul(i64, i64)\ndeclare i64 @kg_i64_div(i64, i64)\ndeclare i64 @kg_i64_neg(i64)\n");
    out.push_str("declare i64 @kg_i64_add_at(i64, i64, ptr, i64)\ndeclare i64 @kg_i64_sub_at(i64, i64, ptr, i64)\ndeclare i64 @kg_i64_mul_at(i64, i64, ptr, i64)\ndeclare i64 @kg_i64_div_at(i64, i64, ptr, i64)\ndeclare i64 @kg_i64_neg_at(i64, ptr, i64)\n");
    out.push_str("declare void @kg_lang_set_args(i32)\ndeclare i64 @kg_lang_arg_count()\ndeclare void @kg_lang_spawn(ptr, ptr)\ndeclare void @kg_lang_join_threads()\ndeclare void @kg_lang_sleep_ms(i64, ptr, i64)\ndeclare void @kg_lang_assert(i64, ptr, i64)\n");
    out.push_str(&emitter.gen_string_globals);
    out.push('\n');
    out.push_str(&emitter.gen_threads.concat());
    out.push_str(&code);
    Ok(out)
}

/// Register enum names first so a variant may refer to its own enum.
fn collect_enums(expr: &Expr, emitter: &mut Emitter) -> Result<(), Diagnostic> {
    let statements: Vec<&Expr> = match expr {
        Expr::Block { expressions, .. } => expressions.iter().collect(),
        other => vec![other],
    };
    for statement in &statements {
        if let Expr::EnumDeclaration {
            name,
            type_params,
            span,
            ..
        } = statement
        {
            if !type_params.is_empty() {
                return Err(unsupported(*span, "a generic enum in canonical mode"));
            }
            emitter.gen_enums.push(GenEnum {
                name: name.clone(),
                variants: Vec::new(),
            });
        }
    }
    for statement in &statements {
        if let Expr::EnumDeclaration { name, variants, .. } = statement {
            let mut lowered = Vec::new();
            for variant in variants {
                let mut fields = Vec::new();
                for (_, annotation) in &variant.params {
                    let ty = emitter.gen_type(&annotation.text, variant.span)?;
                    if ty == LType::Unit {
                        return Err(unsupported(variant.span, "a Unit enum field"));
                    }
                    fields.push(ty);
                }
                lowered.push((variant.name.clone(), fields));
            }
            let id = emitter
                .gen_enums
                .iter()
                .position(|e| &e.name == name)
                .unwrap();
            emitter.gen_enums[id].variants = lowered;
        }
    }
    Ok(())
}
