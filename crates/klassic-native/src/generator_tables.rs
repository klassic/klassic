//! Maps and sets.
//!
//! The data structure is written in Klassic, in `tables.kl`. This module
//! compiles it into the program, provides the `__` operations it is written
//! on, and compares values that contain tables: two equal tables may differ in
//! structure, so the structural `gc_deep_equal` cannot compare them.

use klassic_span::{Diagnostic, SourceFile, Span};
use klassic_syntax::{ArithOp, BinaryOp, Expr, ShiftKind, parse_source};

use super::{
    Emitter, GenericFunction, ListElem, ValueType, elem_value_type, is_boxed_scalar,
    is_heap_pointer, list_elem_of, never_equal, unsupported,
};
use crate::gc_shape::BuiltinShape;
use crate::machine::{Address, BranchKind, Cond, Label, Machine, NetCall, Reg};
use crate::portable_asm::{self, PortableAsm};

const SOURCES: [(&str, &str); 2] = [
    ("tables.kl", include_str!("tables.kl")),
    ("arrays.kl", include_str!("arrays.kl")),
];

/// The fields of a tree node.
const NODE_FIELDS: usize = 8;

/// `klassicTableList`'s `field` for the items themselves.
pub(super) const ITEMS: i64 = -1;
pub(super) const KEYS: i64 = 0;
pub(super) const VALUES: i64 = 1;

/// The functions of `tables.kl` and `arrays.kl`. Their integers are 64 bits wide.
fn parse_functions() -> Vec<GenericFunction> {
    fn widen(expr: &mut Expr) {
        if let Expr::Binary { op, .. } = expr {
            *op = match *op {
                BinaryOp::Add => BinaryOp::Long(ArithOp::Add),
                BinaryOp::Subtract => BinaryOp::Long(ArithOp::Subtract),
                BinaryOp::Multiply => BinaryOp::Long(ArithOp::Multiply),
                op @ (BinaryOp::ShiftLeft | BinaryOp::ShiftRight) => BinaryOp::Shift(ShiftKind {
                    left: op == BinaryOp::ShiftLeft,
                    bits: 64,
                    signed: true,
                }),
                op => op,
            };
        }
        expr.for_each_child_mut(&mut widen);
    }
    SOURCES
        .into_iter()
        .flat_map(|(file, source)| {
            match parse_source(&SourceFile::new(file, source)).expect("it parses") {
                Expr::Block { expressions, .. } => expressions,
                _ => panic!("{file} is a list of definitions"),
            }
        })
        .map(|definition| {
            let Expr::DefDecl {
                name,
                params,
                return_annotation,
                mut body,
                ..
            } = definition
            else {
                panic!("only definitions belong here");
            };
            widen(&mut body);
            let declared_return =
                return_annotation.map(|annotation| match annotation.text.trim() {
                    "Ref" => ValueType::Ptr,
                    "Int" => ValueType::Int,
                    "Boolean" => ValueType::Bool,
                    other => panic!("result type {other}"),
                });
            GenericFunction {
                name,
                param_annotations: vec![None; params.len()],
                params,
                body: *body,
                declared_return,
                return_annotation: None,
            }
        })
        .collect()
}

impl<M: Machine> Emitter<M> {
    /// Call a function of `tables.kl` on the values in these frame slots. The
    /// result is in x0.
    pub(super) fn call_table_function(
        &mut self,
        name: &str,
        arguments: &[(u32, ValueType)],
        span: Span,
    ) -> Result<(), Diagnostic> {
        if !self.table_functions {
            self.table_functions = true;
            self.generic_functions.extend(parse_functions());
        }
        let function = self
            .generic_functions
            .iter()
            .position(|function| function.name == name)
            .expect("a function of tables.kl or arrays.kl");
        self.push_binding_scopes();
        let names: Vec<Expr> = arguments
            .iter()
            .enumerate()
            .map(|(at, (slot, ty))| {
                let name = format!("$table{at}");
                self.bind_local(&name, *ty, *slot);
                crate::en_ident(&name, span)
            })
            .collect();
        let result = self.emit_generic_function_call(function, &names, span);
        self.pop_binding_scopes();
        result.map(|_| ())
    }

    /// x0 = the list of what the table in x0 holds.
    pub(super) fn emit_table_list(&mut self, field: i64, span: Span) -> Result<(), Diagnostic> {
        let table = self.reserve_locals(16);
        self.store_slot(Reg::X0, table);
        self.asm.mov_imm64(Reg::X0, field as u64);
        self.store_slot(Reg::X0, table + 8);
        self.call_table_function(
            "klassicTableList",
            &[(table, ValueType::Ptr), (table + 8, ValueType::Int)],
            span,
        )
    }

    /// x0 = how many items the table in x0 holds.
    pub(super) fn emit_table_size(&mut self, span: Span) -> Result<(), Diagnostic> {
        let table = self.reserve_locals(8);
        self.store_slot(Reg::X0, table);
        self.call_table_function("klassicTableLive", &[(table, ValueType::Ptr)], span)
    }

    /// x0 = the item of `key` in the table in slot `table`, or null.
    fn emit_table_find(
        &mut self,
        table: u32,
        key: (u32, ValueType),
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.call_table_function("klassicTableFind", &[(table, ValueType::Ptr), key], span)
    }

    /// What a table of `held` keys holds once one of type `key` is among them,
    /// which is also the type to look `key` up with: `[]` is a key of a map
    /// from lists, and `None` of one from `Some(1)`. `None` when no table has
    /// both.
    pub(super) fn merge_key(&mut self, held: Option<ListElem>, key: ValueType) -> Option<ListElem> {
        let key = list_elem_of(key)?;
        match held {
            Some(held) if held != key => self
                .merge_elements(held, key)
                // A key that may be null is kept in another way than one that
                // is not.
                .filter(|merged| !matches!(elem_value_type(*merged), ValueType::Nullable(_))),
            _ => Some(key),
        }
    }

    /// x0 = the entry for `key` in the map pushed as a root, or null. Keys of
    /// another type than the map's equal none of them.
    pub(super) fn emit_map_entry(
        &mut self,
        key: &Expr,
        key_elem: ListElem,
    ) -> Result<(), Diagnostic> {
        let key_ty = self.present_expression(key)?;
        let Some(merged) = self.merge_key(Some(key_elem), key_ty) else {
            if !never_equal(key_ty, elem_value_type(key_elem)) {
                return Err(unsupported(
                    key.span(),
                    "a key of a different type than the map's keys",
                ));
            }
            self.pop_rooted(Reg::X0);
            self.asm.mov_imm64(Reg::X0, 0);
            return Ok(());
        };
        let key_ty = elem_value_type(merged);
        let table = self.reserve_locals(16);
        self.store_slot(Reg::X0, table + 8);
        self.pop_rooted(Reg::X0);
        self.store_slot(Reg::X0, table);
        self.emit_table_find(table, (table + 8, key_ty), key.span())
    }

    /// Put the entry of these slots into the map in slot `map`, a root. The
    /// value is a reference: a scalar's box.
    pub(super) fn emit_map_put(
        &mut self,
        map: u32,
        key: (u32, ValueType),
        value: u32,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.call_table_function(
            "klassicMapPut",
            &[(map, ValueType::Ptr), key, (value, ValueType::Ptr)],
            span,
        )?;
        self.store_slot(Reg::X0, map);
        Ok(())
    }

    /// Add the element in x0 to the set in slot `set`, a root.
    pub(super) fn emit_set_add(
        &mut self,
        set: u32,
        ty: ValueType,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let element = self.reserve_locals(8);
        self.store_slot(Reg::X0, element);
        self.call_table_function(
            "klassicSetAdd",
            &[(set, ValueType::Ptr), (element, ty)],
            span,
        )?;
        self.store_slot(Reg::X0, set);
        Ok(())
    }

    /// x0 = whether the set of `elem` in x0 holds the candidate in x1.
    pub(super) fn emit_set_contains(
        &mut self,
        elem: ListElem,
        candidate: ValueType,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let absent = self.asm.new_label();
        let done = self.asm.new_label();
        let mut wanted = candidate;
        if let ValueType::Nullable(inner) = candidate
            && elem_value_type(elem) != candidate
        {
            wanted = elem_value_type(inner);
            self.asm.branch(absent, BranchKind::CompareZero(Reg::X1));
            if super::is_boxed_if_nullable(wanted) {
                self.emit_unbox_operand(Reg::X1, wanted);
            }
        }
        let table = self.reserve_locals(16);
        self.store_slot(Reg::X0, table);
        self.store_slot(Reg::X1, table + 8);
        self.emit_table_find(table, (table + 8, wanted), span)?;
        self.asm.cmp_imm(Reg::X0, 0);
        self.asm.cset(Reg::X0, Cond::Ne);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(absent);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        Ok(())
    }

    /// `Map#remove` and `Set#remove`, but for the empty table.
    pub(super) fn emit_table_remove(
        &mut self,
        table: &Expr,
        key: &Expr,
        what: &str,
    ) -> Result<ValueType, Diagnostic> {
        let table_ty = self.present_expression(table)?;
        let held = match table_ty {
            ValueType::Map(held, _) | ValueType::Set(held) => Some(held),
            ValueType::EmptyMap | ValueType::EmptySet => None,
            _ => return Err(unsupported(table.span(), "removing from this value")),
        };
        self.push_rooted(Reg::X0);
        let key_ty = self.present_expression(key)?;
        if list_elem_of(key_ty).is_none() {
            return Err(unsupported(key.span(), what));
        }
        let slots = self.reserve_locals(16);
        self.store_slot(Reg::X0, slots + 8);
        self.pop_rooted(Reg::X0);
        let merged = held.and_then(|held| self.merge_key(Some(held), key_ty));
        match (merged, held) {
            (Some(merged), _) => {
                self.store_slot(Reg::X0, slots);
                self.call_table_function(
                    "klassicTableRemove",
                    &[
                        (slots, ValueType::Ptr),
                        (slots + 8, elem_value_type(merged)),
                    ],
                    key.span(),
                )?;
            }
            // Nothing the table holds can equal it.
            (None, Some(held)) if !never_equal(key_ty, elem_value_type(held)) => {
                return Err(unsupported(key.span(), "a key of another type"));
            }
            _ => {}
        }
        Ok(table_ty)
    }

    /// The operations `tables.kl` is written on.
    pub(super) fn table_operation(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        Ok(Some(match (name, arguments) {
            ("__none", []) => {
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Ptr
            }
            ("__absent", [reference]) => {
                self.expression(reference)?;
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Eq);
                ValueType::Bool
            }
            ("__ref", [value]) => {
                let ty = self.expression(value)?;
                if is_boxed_scalar(ty) {
                    self.emit_box_scalar();
                }
                ValueType::Ptr
            }
            ("__int", [boxed]) => {
                self.expression(boxed)?;
                self.emit_unbox_scalar();
                ValueType::Int
            }
            // An object of these fields, each a reference or a scalar's box.
            ("__object", fields) => {
                for field in fields {
                    let ty = self.expression(field)?;
                    if is_boxed_scalar(ty) {
                        self.emit_box_scalar();
                    }
                    self.push_rooted(Reg::X0);
                }
                self.emit_record_object(fields.len());
                ValueType::Ptr
            }
            ("__field", [object, Expr::Int { value, .. }]) => {
                self.expression(object)?;
                self.emit_gc_load_ptr(Reg::X0, *value as u32 * 8);
                ValueType::Ptr
            }
            ("__field", [object, at]) => {
                self.expression(object)?;
                self.push_rooted(Reg::X0);
                self.expression(at)?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.asm.lsl_imm(Reg::X1, Reg::X1, 3);
                self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
                self.emit_gc_load_ptr(Reg::X0, 0);
                ValueType::Ptr
            }
            // A copy of a tree node, or of an empty one for null, in which
            // field `at` is `value`.
            ("__withField", [node, at, value]) => {
                self.expression(node)?;
                self.push_rooted(Reg::X0);
                self.expression(at)?;
                let at = self.reserve_locals(8);
                self.store_slot(Reg::X0, at);
                self.expression(value)?;
                self.push_rooted(Reg::X0);
                self.emit_gc_alloc_object(NODE_FIELDS, BuiltinShape::PointerRecord);
                self.asm.mov_reg(Reg::X3, Reg::X0);
                self.pop_rooted(Reg::X2);
                self.pop_rooted(Reg::X1);
                self.load_slot(Reg::X4, at);
                for field in 0..NODE_FIELDS as u32 {
                    let kept = self.asm.new_label();
                    let ready = self.asm.new_label();
                    self.asm.cmp_imm(Reg::X4, field);
                    self.asm.branch(kept, BranchKind::Conditional(Cond::Ne));
                    self.asm.mov_reg(Reg::X0, Reg::X2);
                    self.asm.branch(ready, BranchKind::Unconditional);
                    self.asm.bind(kept);
                    self.asm.mov_imm64(Reg::X0, 0);
                    self.asm.branch(ready, BranchKind::CompareZero(Reg::X1));
                    self.emit_gc_load_ptr(Reg::X1, field * 8);
                    self.asm.bind(ready);
                    self.emit_gc_init_field(Reg::X3, field * 8, Reg::X0);
                }
                self.asm.mov_reg(Reg::X0, Reg::X3);
                ValueType::Ptr
            }
            ("__hash", [key]) => {
                let ty = self.expression(key)?;
                self.emit_hash(ty, span)?;
                ValueType::Int
            }
            // Whether a value equals the one a reference holds.
            ("__same", [value, reference]) => {
                let ty = self.expression(value)?;
                let rooted = is_heap_pointer(ty);
                self.push_value(rooted);
                self.expression(reference)?;
                if is_boxed_scalar(ty) {
                    self.emit_unbox_scalar();
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_value(rooted, Reg::X0);
                self.emit_values_same(ty, span)?;
                ValueType::Bool
            }
            ("__samePart", [left, right]) => {
                let ty = self.expression(left)?;
                self.push_rooted(Reg::X0);
                self.expression(right)?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_parts_same(ty, span)?;
                ValueType::Bool
            }
            _ => return Ok(None),
        }))
    }

    /// Keep the value in x0 on the machine stack, as a root if it is one.
    pub(super) fn push_value(&mut self, rooted: bool) {
        if rooted {
            self.push_rooted(Reg::X0);
        } else {
            self.asm.push(Reg::X0);
        }
    }

    pub(super) fn pop_value(&mut self, rooted: bool, reg: Reg) {
        if rooted {
            self.pop_rooted(reg);
        } else {
            self.asm.pop(reg);
        }
    }

    /// x0 = a hash of 30 bits of the value in x0. Values that `emit_values_same`
    /// calls the same have the same hash.
    fn emit_hash(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        if !is_boxed_scalar(ty) {
            // Equal values have equal texts.
            if ty != ValueType::Str {
                self.emit_value_to_str(ty, "hashing", span)?;
            }
            let label = *self
                .string_hash_label
                .get_or_insert_with(|| self.asm.new_label());
            self.asm.branch(label, BranchKind::Link);
        }
        // The upper bits of a product with a random number are hard to foresee.
        let secret = self.hash_secret();
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V1, secret);
        self.asm.ldr_imm(Reg::X1, Reg::X1, 16);
        self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.lsr_imm(Reg::X0, Reg::X0, 34);
        Ok(())
    }

    /// The secret of this run of the program: two words for the hash of strings,
    /// and an odd number.
    ///
    /// Whoever knows how keys are hashed can send a server many that all end up
    /// in one place, and searching those one by one keeps it busy.
    fn hash_secret(&mut self) -> Address<M> {
        match self.hash_secret {
            Some(cells) => cells,
            None => *self.hash_secret.insert(self.asm.reserve_cells(3)),
        }
    }

    /// Choose the secret, then go to `ready`, which stands behind `jump` at the
    /// start of the program. Does nothing for a program that hashes nothing.
    pub(super) fn emit_choose_hash_secret(&mut self, jump: usize, ready: Label) {
        let Some(secret) = self.hash_secret else {
            return;
        };
        let entry = self.asm.new_label();
        self.asm.patch_jump(jump, entry);
        self.asm.bind(entry);
        // Should the system have no random numbers, where the stack is has to do.
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V1, secret);
        self.asm.add_reg_sp_imm(Reg::X0, 0);
        for (word, factor) in [
            0x9e37_79b9_7f4a_7c15,
            0xff51_afd7_ed55_8ccd,
            0xc4ce_b9fe_1a85_ec53,
        ]
        .into_iter()
        .enumerate()
        {
            self.asm.mov_imm64(Reg::X2, factor);
            self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X2);
            self.asm.str_imm(Reg::X0, Reg::X1, 8 * word as u32);
        }
        self.asm.save_link();
        self.asm.push(Reg::X1);
        self.asm.mov_imm64(Reg::X0, 24);
        self.asm.push(Reg::X0);
        self.emit_net_call(NetCall::Random, 2);
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V1, secret);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 16);
        self.asm.mov_imm64(Reg::X2, 1);
        self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X2);
        self.asm.str_imm(Reg::X0, Reg::X1, 16);
        self.asm.branch(ready, BranchKind::Unconditional);
    }

    /// `bl`-called: x0 = a hash of the string in x0 (SipHash-1-3, with the last
    /// bytes in the opposite order), 0 for null.
    pub(super) fn emit_string_hash_routine(&mut self, label: Label) {
        const STATE: [Reg; 4] = [Reg::X4, Reg::X5, Reg::X6, Reg::X7];
        const AT: Reg = Reg::X1;
        const LEFT: Reg = Reg::X2;
        const WORD: Reg = Reg::X3;
        const SCRATCH: Reg = Reg::X8;
        let [v0, v1, v2, v3] = STATE;
        let secret = self.hash_secret();
        let next = self.asm.new_label();
        let bytes = self.asm.new_label();
        let byte = self.asm.new_label();
        let last = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(label);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V1, secret);
        for (reg, key, constant) in [
            (v0, 0, 0x736f_6d65_7073_6575),
            (v1, 8, 0x646f_7261_6e64_6f6d),
            (v2, 0, 0x6c79_6765_6e65_7261),
            (v3, 8, 0x7465_6462_7974_6573),
        ] {
            self.asm.ldr_imm(reg, Reg::X1, key);
            self.asm.mov_imm64(SCRATCH, constant);
            self.asm.eor_reg(reg, reg, SCRATCH);
        }
        self.asm.ldr_imm(LEFT, Reg::X0, 0); // the length
        self.asm.add_reg_imm(AT, Reg::X0, 8);
        self.asm.lsl_imm(Reg::X0, LEFT, 56);

        self.asm.bind(next);
        self.asm.mov_imm64(SCRATCH, 8);
        self.asm.cmp_reg(LEFT, SCRATCH);
        self.asm.branch(bytes, BranchKind::Conditional(Cond::Cc));
        self.asm.ldr_post_increment(WORD, AT);
        self.asm.eor_reg(v3, v3, WORD);
        self.emit_sip_round(STATE);
        self.asm.eor_reg(v0, v0, WORD);
        self.asm.sub_reg_imm(LEFT, LEFT, 8);
        self.asm.branch(next, BranchKind::Unconditional);

        // The rest and the low byte of the length in one word.
        self.asm.bind(bytes);
        self.asm.mov_imm64(WORD, 0);
        self.asm.bind(byte);
        self.asm.branch(last, BranchKind::CompareZero(LEFT));
        self.asm.ldrb_post_increment(SCRATCH, AT);
        self.asm.lsl_imm(WORD, WORD, 8);
        self.asm.orr_reg(WORD, WORD, SCRATCH);
        self.asm.sub_reg_imm(LEFT, LEFT, 1);
        self.asm.branch(byte, BranchKind::Unconditional);
        self.asm.bind(last);
        self.asm.orr_reg(WORD, WORD, Reg::X0);
        self.asm.eor_reg(v3, v3, WORD);
        self.emit_sip_round(STATE);
        self.asm.eor_reg(v0, v0, WORD);

        self.asm.mov_imm64(SCRATCH, 0xff);
        self.asm.eor_reg(v2, v2, SCRATCH);
        for _ in 0..3 {
            self.emit_sip_round(STATE);
        }
        self.asm.eor_reg(Reg::X0, v0, v1);
        self.asm.eor_reg(Reg::X0, Reg::X0, v2);
        self.asm.eor_reg(Reg::X0, Reg::X0, v3);
        self.asm.bind(done);
        self.asm.ret();
    }

    fn emit_sip_round(&mut self, [v0, v1, v2, v3]: [Reg; 4]) {
        for (sum, by, turn, half) in [
            (v0, v1, 13, Some(v0)),
            (v2, v3, 16, None),
            (v0, v3, 21, None),
            (v2, v1, 17, Some(v2)),
        ] {
            self.asm.add_reg(sum, sum, by);
            self.asm.rotate_left(by, turn);
            self.asm.eor_reg(by, by, sum);
            if let Some(half) = half {
                self.asm.rotate_left(half, 32);
            }
        }
    }

    /// Whether a value of this type may have a map or a set inside.
    pub(super) fn holds_table(&self, ty: ValueType) -> bool {
        self.holds_table_within(ty, &mut Vec::new())
    }

    fn holds_table_within(&self, ty: ValueType, seen: &mut Vec<ValueType>) -> bool {
        if seen.contains(&ty) {
            return false;
        }
        match ty {
            ValueType::Map(..) | ValueType::Set(_) => true,
            ValueType::List(elem) | ValueType::Nullable(elem) => {
                self.holds_table_within(elem_value_type(elem), seen)
            }
            ValueType::Record(index) => {
                seen.push(ty);
                self.records[index as usize]
                    .fields
                    .iter()
                    .any(|(_, field)| self.holds_table_within(*field, seen))
            }
            ValueType::Enum(_) if self.array_element(ty).is_some() => true,
            ValueType::Enum(shape) => {
                seen.push(ty);
                self.enum_shapes[shape as usize]
                    .1
                    .iter()
                    .flatten()
                    .any(|field| self.holds_table_within(*field, seen))
            }
            _ => false,
        }
    }

    /// x0 = whether x0 and x1, both of type `ty`, are the same value. Doubles
    /// compare by their bits, so that a NaN can be found again.
    pub(super) fn emit_values_same(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        if ty == ValueType::Str {
            self.emit_nullable_str_eq();
        } else if self.holds_table(ty) {
            let slots = self.reserve_locals(16);
            self.store_slot(Reg::X0, slots);
            self.store_slot(Reg::X1, slots + 8);
            self.call_table_function("klassicValuesSame", &[(slots, ty), (slots + 8, ty)], span)?;
        } else if is_heap_pointer(ty) && !matches!(ty, ValueType::Closure(_)) {
            let deep_equal = self.gc_deep_equal_label();
            self.asm.mov_reg(Reg::X5, Reg::X0);
            self.asm.mov_reg(Reg::X4, Reg::X1);
            self.asm.branch(deep_equal, BranchKind::Link);
        } else {
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.cset(Reg::X0, Cond::Eq);
        }
        Ok(())
    }

    /// The same for a type that holds tables, by comparing its parts.
    fn emit_parts_same(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let left = self.reserve_locals(16);
        let right = left + 8;
        self.store_slot(Reg::X0, left);
        self.emit_root_frame_slot(left);
        self.store_slot(Reg::X1, right);
        self.emit_root_frame_slot(right);
        let different = self.asm.new_label();
        let same = self.asm.new_label();
        let done = self.asm.new_label();
        // Null is the empty list, map or set, or an absent value.
        let present = self.asm.new_label();
        self.load_slot(Reg::X0, left);
        self.load_slot(Reg::X1, right);
        self.asm
            .branch(present, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(same, BranchKind::CompareZero(Reg::X1));
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(present);
        self.asm.branch(different, BranchKind::CompareZero(Reg::X1));
        match ty {
            ValueType::Set(elem) => {
                self.emit_items_same(left, KEYS, elem, span)?;
                self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
            }
            ValueType::Map(key, value) => {
                for (field, elem) in [(KEYS, key), (VALUES, value)] {
                    self.emit_items_same(left, field, elem, span)?;
                    self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
                }
            }
            ValueType::List(_) => {
                self.call_table_function("klassicListsSame", &[(left, ty), (right, ty)], span)?;
                self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
            }
            ValueType::Nullable(elem) => {
                let present = elem_value_type(elem);
                if super::is_collection(present) {
                    self.emit_unbox_operand(Reg::X0, present);
                    self.emit_unbox_operand(Reg::X1, present);
                }
                self.emit_values_same(present, span)?;
                self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
            }
            ValueType::Record(index) => {
                let fields: Vec<ValueType> = self.records[index as usize]
                    .fields
                    .iter()
                    .map(|(_, ty)| *ty)
                    .collect();
                self.emit_fields_same(left, 0, &fields, different, span)?;
            }
            ValueType::Enum(_) if self.array_element(ty).is_some() => {
                let element = self.array_element(ty).expect("an array");
                self.emit_array_list(element, ty, span)?;
                self.store_slot(Reg::X0, left);
                self.load_slot(Reg::X0, right);
                let list = self.emit_array_list(element, ty, span)?;
                self.store_slot(Reg::X0, right);
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.load_slot(Reg::X0, left);
                if let ValueType::List(_) = list {
                    self.emit_values_same(list, span)?;
                    self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
                }
            }
            ValueType::Enum(shape) => {
                let variants = self.enum_shapes[shape as usize].1.clone();
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm
                    .branch(different, BranchKind::Conditional(Cond::Ne));
                for (tag, fields) in variants.iter().enumerate() {
                    if fields.contains(&ValueType::Never) {
                        continue;
                    }
                    let next = self.asm.new_label();
                    self.load_slot(Reg::X0, left);
                    self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                    self.asm.cmp_imm(Reg::X0, tag as u32);
                    self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
                    self.emit_fields_same(left, 1, fields, different, span)?;
                    self.asm.branch(same, BranchKind::Unconditional);
                    self.asm.bind(next);
                }
            }
            _ => unreachable!("a value that holds a table"),
        }
        self.asm.bind(same);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(different);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// x0 = whether the tables in slot `left` and the one behind it have the
    /// same keys or values, in order.
    fn emit_items_same(
        &mut self,
        left: u32,
        field: i64,
        elem: ListElem,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.load_slot(Reg::X0, left);
        self.emit_table_list(field, span)?;
        self.push_rooted(Reg::X0);
        self.load_slot(Reg::X0, left + 8);
        self.emit_table_list(field, span)?;
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.pop_rooted(Reg::X0);
        self.emit_values_same(ValueType::List(elem), span)
    }

    /// Compare fields of the objects in slot `left` and the one behind it.
    fn emit_fields_same(
        &mut self,
        left: u32,
        first: u32,
        fields: &[ValueType],
        different: Label,
        span: Span,
    ) -> Result<(), Diagnostic> {
        for (at, ty) in fields.iter().enumerate() {
            let offset = (first + at as u32) * 8;
            // The second read leaves x1 to x7 alone.
            self.load_slot(Reg::X0, left);
            self.emit_gc_load_ptr(Reg::X0, offset);
            self.asm.mov_reg(Reg::X2, Reg::X0);
            self.load_slot(Reg::X0, left + 8);
            self.emit_gc_load_ptr(Reg::X0, offset);
            self.asm.mov_reg(Reg::X1, Reg::X0);
            self.asm.mov_reg(Reg::X0, Reg::X2);
            if is_boxed_scalar(*ty) {
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
            }
            self.emit_values_same(*ty, span)?;
            self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
        }
        Ok(())
    }
}
