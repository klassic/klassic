//! Maps and sets on the managed heap, for the x86-64 generator.
//!
//! A map is the same chain a heap list is, whose elements are `[key][value]`
//! records; a set is a list without repeated elements. Both keep insertion
//! order, which is what they print in and compare by. Operations walk the
//! chain and never change one that exists: `put` and friends build a new
//! chain around the entries they keep.
//!
//! What a lookup yields when the key is missing is `HeapType::Nullable`: the
//! value's reference or null. It is read as the value where one is needed
//! (`emit_unwrap_nullable`), which stops the program when it is null.

use super::*;
use crate::heap_values::{HeapType, HeapTypeId};

/// Map and set builtins by name, with how many operands they take.
const COLLECTION_BUILTINS: &[(&str, usize)] = &[
    ("Map#empty", 0),
    ("Map#put", 3),
    ("Map#get", 2),
    ("Map#getOrElse", 3),
    ("Map#containsKey", 2),
    ("Map#containsValue", 2),
    ("Map#remove", 2),
    ("Map#keys", 1),
    ("Map#values", 1),
    ("Map#size", 1),
    ("Map#isEmpty", 1),
    ("Map#fromPairs", 1),
    ("Set#empty", 0),
    ("Set#add", 2),
    ("Set#remove", 2),
    ("Set#contains", 2),
    ("Set#toList", 1),
    ("Set#fromList", 1),
    ("Set#size", 1),
    ("Set#isEmpty", 1),
    ("Set#union", 2),
    ("Set#intersect", 2),
    ("Set#subtract", 2),
];

fn collection_builtin(name: &str, operands: usize) -> Option<&'static str> {
    COLLECTION_BUILTINS
        .iter()
        .find(|(known, arity)| *known == name && *arity == operands)
        .map(|(known, _)| *known)
}

/// Whether some map or set has a method `field` taking `arguments`.
fn is_collection_method(field: &str, arguments: usize) -> bool {
    ["Map#", "Set#"]
        .iter()
        .any(|kind| collection_builtin(&format!("{kind}{field}"), arguments + 1).is_some())
}

/// A call of a map or set builtin, whichever way it was spelled.
pub(super) struct CollectionCall<'a> {
    /// The builtin, unless it is a method whose receiver has to say.
    builtin: Option<&'static str>,
    method: &'a str,
    operands: Vec<&'a Expr>,
}

impl NativeCodeGenerator {
    pub(super) fn heap_map_of(&self, key: HeapTypeId, value: HeapTypeId) -> HeapTypeId {
        self.intern_heap_type(HeapType::Map(key, value))
    }

    pub(super) fn heap_set_of(&self, element: HeapTypeId) -> HeapTypeId {
        self.intern_heap_type(HeapType::Set(element))
    }

    fn heap_type_named(&self, ty: HeapType) -> HeapTypeId {
        self.intern_heap_type(ty)
    }

    /// The entry records a map's chain is made of.
    pub(super) fn heap_map_entry(&self, key: HeapTypeId, value: HeapTypeId) -> HeapTypeId {
        self.intern_heap_type(HeapType::Record {
            name: String::new(),
            fields: vec![("key".to_string(), key), ("value".to_string(), value)],
        })
    }

    /// The type of a map's value or null. A string already has a null.
    fn nullable_heap_type(&self, ty: HeapTypeId) -> HeapTypeId {
        match self.heap_type(ty) {
            HeapType::Str | HeapType::Nullable(_) => ty,
            _ => self.intern_heap_type(HeapType::Nullable(ty)),
        }
    }

    /// Whether null is a value of `ty` other than "nothing there": the empty
    /// list, map and set are the null reference.
    fn heap_type_is_chain(&self, ty: HeapTypeId) -> bool {
        matches!(
            self.heap_type(ty),
            HeapType::List(_) | HeapType::Map(..) | HeapType::Set(_)
        )
    }

    /// Whether a value of type `actual` can hold a null in a place where
    /// `expected` leaves no room for one.
    pub(super) fn heap_type_loses_null(
        &self,
        expected: HeapTypeId,
        actual: HeapTypeId,
        depth: usize,
    ) -> bool {
        if expected == actual || depth > 8 {
            return false;
        }
        match (self.heap_type(expected), self.heap_type(actual)) {
            (HeapType::Nullable(expected), HeapType::Nullable(actual))
            | (HeapType::List(expected), HeapType::List(actual))
            | (HeapType::Set(expected), HeapType::Set(actual)) => {
                self.heap_type_loses_null(expected, actual, depth + 1)
            }
            (HeapType::Unknown, _) => false,
            (_, HeapType::Nullable(_)) => true,
            (HeapType::Map(key, value), HeapType::Map(actual_key, actual_value)) => {
                self.heap_type_loses_null(key, actual_key, depth + 1)
                    || self.heap_type_loses_null(value, actual_value, depth + 1)
            }
            _ => {
                match (
                    self.heap_record_fields(expected),
                    self.heap_record_fields(actual),
                ) {
                    (Some((_, expected)), Some((_, actual))) => expected
                        .into_iter()
                        .zip(actual)
                        .any(|((_, expected), (_, actual))| {
                            self.heap_type_loses_null(expected, actual, depth + 1)
                        }),
                    _ => false,
                }
            }
        }
    }

    /// The value just compiled, with a nullable one read as what it holds.
    /// Stops the program when it is null.
    pub(super) fn emit_unwrap_nullable(
        &mut self,
        value: NativeValue,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let NativeValue::Heap { ty } = value else {
            return Ok(value);
        };
        let HeapType::Nullable(inner) = self.heap_type(ty) else {
            return Ok(value);
        };
        let present = self.asm.create_text_label();
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, present);
        self.emit_runtime_error(span, "null was used where a value is needed");
        self.asm.bind_text_label(present);
        if matches!(self.heap_type(inner), HeapType::Unknown) {
            // Nothing is ever put where this was read, so it is always null
            // and what follows never runs.
            return Ok(NativeValue::Int);
        }
        self.emit_from_heap(inner, span)
    }

    /// Whether `expr` is known to yield a scalar or null, which an operator
    /// takes as the scalar.
    pub(super) fn heap_yields_nullable(&self, expr: &Expr) -> bool {
        self.heap_yield(expr)
            .is_some_and(|ty| matches!(self.heap_type(ty), HeapType::Nullable(_)))
    }

    // ----- walking a chain -----

    /// Run `body` for each element reference of the chain in `source`, which
    /// is consumed. `body` may jump to the label it is given to stop.
    fn emit_chain_walk(
        &mut self,
        source: VarSlot,
        body: impl FnOnce(&mut Self, VarSlot, TextLabel),
    ) {
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.push_scope();
        let item = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.asm.bind_text_label(again);
        self.emit_mutator_poll();
        self.load_var_slot(Reg::Rax, source);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(0);
        self.store_var_slot(item, Reg::Rax);
        self.load_var_slot(Reg::Rax, source);
        self.emit_load_heap_field(8);
        self.store_var_slot(source, Reg::Rax);
        body(self, item, done);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.pop_scope();
    }

    fn copy_heap_slot(&mut self, slot: VarSlot) -> VarSlot {
        let copy = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.load_var_slot(Reg::Rax, slot);
        self.store_var_slot(copy, Reg::Rax);
        copy
    }

    /// `into` = the reference in `object`'s slot at `offset`.
    fn emit_read_heap_slot(&mut self, object: VarSlot, offset: i32, into: VarSlot) {
        self.load_var_slot(Reg::Rax, object);
        self.emit_load_heap_field(offset);
        self.store_var_slot(into, Reg::Rax);
    }

    fn emit_flag(&mut self, value: u64) -> VarSlot {
        let flag = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, value);
        self.store_var_slot(flag, Reg::Rax);
        flag
    }

    fn emit_set_flag(&mut self, flag: VarSlot) {
        self.asm.mov_imm64(Reg::Rax, 1);
        self.store_var_slot(flag, Reg::Rax);
    }

    /// Rax = `source` with the entry for `key` holding `value`: in its place
    /// when there is one, at the end otherwise. `source` is consumed.
    fn emit_map_put(&mut self, source: VarSlot, key: VarSlot, value: VarSlot, key_ty: HeapTypeId) {
        self.push_scope();
        self.emit_heap_record_from_slots(&[key, value]);
        let entry = self.spill_heap_reference();
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let known = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let replaced = self.emit_flag(0);
        self.emit_chain_walk(source, |this, item, _| {
            let keep = this.asm.create_text_label();
            let next = this.asm.create_text_label();
            this.emit_read_heap_slot(item, 0, known);
            this.emit_heap_equal(key_ty, known, key, 0);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, keep);
            this.emit_set_flag(replaced);
            this.load_var_slot(Reg::Rax, entry);
            this.asm.jmp_label(next);
            this.asm.bind_text_label(keep);
            this.load_var_slot(Reg::Rax, item);
            this.asm.bind_text_label(next);
            this.emit_push_back(first, last);
        });
        let done = self.asm.create_text_label();
        self.load_var_slot(Reg::Rax, replaced);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, done);
        self.load_var_slot(Reg::Rax, entry);
        self.emit_push_back(first, last);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, first);
        self.pop_scope();
    }

    /// Rax = whether an element of `source` equals `needle`; of an entry, the
    /// half at `half` is what is compared. `found` takes the element.
    fn emit_chain_find(
        &mut self,
        source: VarSlot,
        needle: VarSlot,
        ty: HeapTypeId,
        half: Option<i32>,
        found: Option<VarSlot>,
    ) {
        self.push_scope();
        let source = self.copy_heap_slot(source);
        let compared = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let flag = self.emit_flag(0);
        self.emit_chain_walk(source, |this, item, done| {
            let next = this.asm.create_text_label();
            match half {
                Some(offset) => this.emit_read_heap_slot(item, offset, compared),
                None => {
                    this.load_var_slot(Reg::Rax, item);
                    this.store_var_slot(compared, Reg::Rax);
                }
            }
            this.emit_heap_equal(ty, compared, needle, 0);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, next);
            if let Some(found) = found {
                this.load_var_slot(Reg::Rax, item);
                this.store_var_slot(found, Reg::Rax);
            }
            this.emit_set_flag(flag);
            this.asm.jmp_label(done);
            this.asm.bind_text_label(next);
        });
        self.load_var_slot(Reg::Rax, flag);
        self.pop_scope();
    }

    /// Rax = `set` with `element` at its end unless it is in there.
    fn emit_set_add(&mut self, set: VarSlot, element: VarSlot, ty: HeapTypeId) {
        self.push_scope();
        let done = self.asm.create_text_label();
        let result = self.copy_heap_slot(set);
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_chain_find(set, element, ty, None, None);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, done);
        self.emit_chain_walk(result, |this, item, _| {
            this.load_var_slot(Reg::Rax, item);
            this.emit_push_back(first, last);
        });
        self.load_var_slot(Reg::Rax, element);
        self.emit_push_back(first, last);
        self.load_var_slot(Reg::Rax, first);
        self.store_var_slot(result, Reg::Rax);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, result);
        self.pop_scope();
    }

    /// Rax = the elements of `source` for which `keep` leaves Rax non-zero.
    fn emit_chain_filter(&mut self, source: VarSlot, keep: impl FnOnce(&mut Self, VarSlot)) {
        self.push_scope();
        let source = self.copy_heap_slot(source);
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_chain_walk(source, |this, item, _| {
            let drop = this.asm.create_text_label();
            keep(this, item);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, drop);
            this.load_var_slot(Reg::Rax, item);
            this.emit_push_back(first, last);
            this.asm.bind_text_label(drop);
        });
        self.load_var_slot(Reg::Rax, first);
        self.pop_scope();
    }

    /// Rax = whether Rax is zero.
    fn emit_negate_flag(&mut self) {
        self.emit_test_rax_zero();
        self.asm.setcc_al(Condition::Equal);
        self.asm.movzx_rax_al();
    }

    /// Append the elements of the list in `source` that `first`..`last` does
    /// not have yet.
    fn emit_append_distinct(
        &mut self,
        source: VarSlot,
        first: VarSlot,
        last: VarSlot,
        ty: HeapTypeId,
    ) {
        self.emit_chain_walk(source, |this, item, _| {
            let known = this.asm.create_text_label();
            this.emit_chain_find(first, item, ty, None, None);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::NotEqual, known);
            this.load_var_slot(Reg::Rax, item);
            this.emit_push_back(first, last);
            this.asm.bind_text_label(known);
        });
    }

    /// Rax = a list reference; replace it with the set of its elements.
    pub(super) fn emit_heap_list_to_set(&mut self, element: HeapTypeId) {
        self.push_scope();
        let source = self.spill_heap_reference();
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_append_distinct(source, first, last, element);
        self.load_var_slot(Reg::Rax, first);
        self.pop_scope();
    }

    // ----- operations -----

    /// Compile an operand into a rooted slot; its type.
    fn compile_heap_operand(
        &mut self,
        operand: &Expr,
        span: Span,
    ) -> Result<(VarSlot, HeapTypeId), Diagnostic> {
        let value = self.compile_expr(operand)?;
        let ty = self.emit_to_heap(value, span)?;
        Ok((self.spill_heap_reference(), ty))
    }

    fn compile_map_operand(
        &mut self,
        operand: &Expr,
        span: Span,
    ) -> Result<(VarSlot, HeapTypeId, HeapTypeId), Diagnostic> {
        let (slot, ty) = self.compile_heap_operand(operand, span)?;
        match self.heap_type(ty) {
            HeapType::Map(key, value) => Ok((slot, key, value)),
            _ => Err(unsupported(span, "a map operation on this value")),
        }
    }

    fn compile_set_operand(
        &mut self,
        operand: &Expr,
        span: Span,
    ) -> Result<(VarSlot, HeapTypeId), Diagnostic> {
        let (slot, ty) = self.compile_heap_operand(operand, span)?;
        match self.heap_type(ty) {
            HeapType::Set(element) => Ok((slot, element)),
            _ => Err(unsupported(span, "a set operation on this value")),
        }
    }

    pub(super) fn compile_heap_map_literal(
        &mut self,
        entries: &[(Expr, Expr)],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        const MIXED: &str = "a run-time map whose entries are laid out differently";
        self.push_scope();
        let map = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let mut key_ty = self.heap_type_named(HeapType::Unknown);
        let mut value_ty = key_ty;
        for (key, value) in entries {
            self.push_scope();
            let (key, ty) = self.compile_heap_operand(key, span)?;
            key_ty = self.unify_heap_types_or(key_ty, ty, span, MIXED)?;
            let (value, ty) = self.compile_heap_operand(value, span)?;
            value_ty = self.unify_heap_types_or(value_ty, ty, span, MIXED)?;
            self.emit_map_put(map, key, value, key_ty);
            self.pop_scope();
            self.store_var_slot(map, Reg::Rax);
        }
        self.load_var_slot(Reg::Rax, map);
        self.pop_scope();
        let ty = self.heap_map_of(key_ty, value_ty);
        Ok(NativeValue::Heap { ty })
    }

    pub(super) fn compile_heap_set_literal(
        &mut self,
        elements: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let NativeValue::Heap { ty } = self.compile_heap_list_literal(elements, span)? else {
            return Err(unsupported(span, "a set literal of these elements"));
        };
        let element = self
            .heap_list_element(ty)
            .ok_or_else(|| unsupported(span, "a set literal of these elements"))?;
        self.emit_heap_list_to_set(element);
        let ty = self.heap_set_of(element);
        Ok(NativeValue::Heap { ty })
    }

    fn compile_collection_builtin(
        &mut self,
        builtin: &'static str,
        operands: &[&Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let value = self.compile_collection_builtin_in_scope(builtin, operands, span)?;
        // Every result is in Rax, which closing the scope leaves alone.
        self.pop_scope();
        Ok(value)
    }

    fn compile_collection_builtin_in_scope(
        &mut self,
        builtin: &'static str,
        operands: &[&Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        const OTHER_KEY: &str = "a map key laid out differently from the map's keys";
        const OTHER_VALUE: &str = "a map value laid out differently from the map's values";
        const OTHER_ELEMENT: &str = "a set element laid out differently from the set's elements";
        let unknown = self.heap_type_named(HeapType::Unknown);
        let ty = match builtin {
            "Map#empty" | "Set#empty" => {
                self.asm.mov_imm64(Reg::Rax, 0);
                if builtin == "Map#empty" {
                    self.heap_map_of(unknown, unknown)
                } else {
                    self.heap_set_of(unknown)
                }
            }
            "Map#put" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (key, ty) = self.compile_heap_operand(operands[1], span)?;
                let key_ty = self.unify_heap_types_or(key_ty, ty, span, OTHER_KEY)?;
                let (value, ty) = self.compile_heap_operand(operands[2], span)?;
                let value_ty = self.unify_heap_types_or(value_ty, ty, span, OTHER_VALUE)?;
                self.emit_map_put(map, key, value, key_ty);
                self.heap_map_of(key_ty, value_ty)
            }
            "Map#get" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (key, ty) = self.compile_heap_operand(operands[1], span)?;
                let key_ty = self.unify_heap_types_or(key_ty, ty, span, OTHER_KEY)?;
                let entry = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.emit_chain_find(map, key, key_ty, Some(0), Some(entry));
                let found = self.asm.create_text_label();
                let done = self.asm.create_text_label();
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::NotEqual, found);
                let chain = self.heap_type_is_chain(value_ty);
                if chain {
                    // Null is the empty chain here, so it cannot say this.
                    self.emit_runtime_error(span, "Map#get: the map has no such key");
                } else {
                    self.asm.jmp_label(done);
                }
                self.asm.bind_text_label(found);
                self.load_var_slot(Reg::Rax, entry);
                self.emit_load_heap_field(8);
                self.asm.bind_text_label(done);
                if chain {
                    value_ty
                } else {
                    self.nullable_heap_type(value_ty)
                }
            }
            "Map#getOrElse" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (key, ty) = self.compile_heap_operand(operands[1], span)?;
                let key_ty = self.unify_heap_types_or(key_ty, ty, span, OTHER_KEY)?;
                let (result, ty) = self.compile_heap_operand(operands[2], span)?;
                let ty = self.unify_heap_types_or(value_ty, ty, span, OTHER_VALUE)?;
                let entry = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.emit_chain_find(map, key, key_ty, Some(0), Some(entry));
                let missing = self.asm.create_text_label();
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::Equal, missing);
                self.emit_read_heap_slot(entry, 8, result);
                self.asm.bind_text_label(missing);
                self.load_var_slot(Reg::Rax, result);
                ty
            }
            "Map#containsKey" | "Map#containsValue" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (needle, ty) = self.compile_heap_operand(operands[1], span)?;
                let (known, half, other) = if builtin == "Map#containsKey" {
                    (key_ty, 0, OTHER_KEY)
                } else {
                    (value_ty, 8, OTHER_VALUE)
                };
                let ty = self.unify_heap_types_or(known, ty, span, other)?;
                self.emit_chain_find(map, needle, ty, Some(half), None);
                return Ok(NativeValue::Bool);
            }
            "Map#remove" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (key, ty) = self.compile_heap_operand(operands[1], span)?;
                let key_ty = self.unify_heap_types_or(key_ty, ty, span, OTHER_KEY)?;
                self.emit_chain_filter(map, |this, item| {
                    this.push_scope();
                    let known = this.allocate_anonymous_slot(NativeValue::HeapPointer);
                    this.emit_read_heap_slot(item, 0, known);
                    this.emit_heap_equal(key_ty, known, key, 0);
                    this.emit_negate_flag();
                    this.pop_scope();
                });
                self.heap_map_of(key_ty, value_ty)
            }
            "Map#keys" | "Map#values" => {
                let (map, key_ty, value_ty) = self.compile_map_operand(operands[0], span)?;
                let (half, ty) = if builtin == "Map#keys" {
                    (0, key_ty)
                } else {
                    (8, value_ty)
                };
                let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.emit_chain_walk(map, |this, item, _| {
                    this.load_var_slot(Reg::Rax, item);
                    this.emit_load_heap_field(half);
                    this.emit_push_back(first, last);
                });
                self.load_var_slot(Reg::Rax, first);
                self.heap_list_of(ty)
            }
            "Map#size" | "Set#size" => return self.compile_heap_size(operands[0], span),
            "Map#isEmpty" | "Set#isEmpty" => return self.compile_heap_is_empty(operands[0], span),
            "Map#fromPairs" => self.compile_heap_map_from_pairs(operands[0], span)?,
            "Set#add" | "Set#remove" | "Set#contains" => {
                let (set, element) = self.compile_set_operand(operands[0], span)?;
                let (value, ty) = self.compile_heap_operand(operands[1], span)?;
                let ty = self.unify_heap_types_or(element, ty, span, OTHER_ELEMENT)?;
                match builtin {
                    "Set#add" => self.emit_set_add(set, value, ty),
                    "Set#remove" => self.emit_chain_filter(set, |this, item| {
                        this.emit_heap_equal(ty, item, value, 0);
                        this.emit_negate_flag();
                    }),
                    _ => {
                        self.emit_chain_find(set, value, ty, None, None);
                        return Ok(NativeValue::Bool);
                    }
                }
                self.heap_set_of(ty)
            }
            "Set#toList" => {
                let (set, element) = self.compile_set_operand(operands[0], span)?;
                self.load_var_slot(Reg::Rax, set);
                self.heap_list_of(element)
            }
            "Set#fromList" => {
                let (list, ty) = self.compile_heap_operand(operands[0], span)?;
                let element = self
                    .heap_list_element(ty)
                    .ok_or_else(|| unsupported(span, "Set#fromList of this value"))?;
                self.load_var_slot(Reg::Rax, list);
                self.emit_heap_list_to_set(element);
                self.heap_set_of(element)
            }
            "Set#union" | "Set#intersect" | "Set#subtract" => {
                let (left, left_ty) = self.compile_set_operand(operands[0], span)?;
                let (right, right_ty) = self.compile_set_operand(operands[1], span)?;
                let ty = self.unify_heap_types_or(left_ty, right_ty, span, OTHER_ELEMENT)?;
                if builtin == "Set#union" {
                    let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                    let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                    for side in [left, right] {
                        self.emit_append_distinct(side, first, last, ty);
                    }
                    self.load_var_slot(Reg::Rax, first);
                } else {
                    self.emit_chain_filter(left, |this, item| {
                        this.emit_chain_find(right, item, ty, None, None);
                        if builtin == "Set#subtract" {
                            this.emit_negate_flag();
                        }
                    });
                }
                self.heap_set_of(ty)
            }
            _ => return Err(unsupported(span, "this map or set operation")),
        };
        // An element read out becomes the value it stands for.
        match self.heap_type(ty) {
            HeapType::List(_) | HeapType::Map(..) | HeapType::Set(_) | HeapType::Nullable(_) => {
                Ok(NativeValue::Heap { ty })
            }
            _ => self.emit_from_heap(ty, span),
        }
    }

    /// `Map#fromPairs` over a list of two-element lists. Rax = the map; its
    /// type.
    fn compile_heap_map_from_pairs(
        &mut self,
        pairs: &Expr,
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        let (pairs, ty) = self.compile_heap_operand(pairs, span)?;
        let pair = self
            .heap_list_element(ty)
            .ok_or_else(|| unsupported(span, "Map#fromPairs of this value"))?;
        let element = match self.heap_type(pair) {
            HeapType::List(element) => element,
            HeapType::Unknown => pair,
            _ => return Err(unsupported(span, "Map#fromPairs of this value")),
        };
        let map = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let key = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let value = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_chain_walk(pairs, |this, item, _| {
            let wrong = this.asm.create_text_label();
            let right = this.asm.create_text_label();
            this.load_var_slot(Reg::Rax, item);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, wrong);
            this.emit_read_heap_slot(item, 0, key);
            this.emit_read_heap_slot(item, 8, rest);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, wrong);
            this.emit_read_heap_slot(rest, 0, value);
            this.emit_read_heap_slot(rest, 8, rest);
            this.emit_test_rax_zero();
            this.asm.jcc_label(Condition::Equal, right);
            this.asm.bind_text_label(wrong);
            this.emit_runtime_error(span, "Map#fromPairs expects pairs of two elements");
            this.asm.bind_text_label(right);
            this.emit_map_put(map, key, value, element);
            this.store_var_slot(map, Reg::Rax);
        });
        self.load_var_slot(Reg::Rax, map);
        Ok(self.heap_map_of(element, element))
    }

    // ----- routing -----

    /// `callee(arguments)` as a map or set builtin: the function, curried
    /// and method spellings.
    pub(super) fn collection_call<'a>(
        &self,
        callee: &'a Expr,
        arguments: &'a [Expr],
    ) -> Option<CollectionCall<'a>> {
        match callee {
            Expr::Identifier { name, .. } => {
                let builtin = collection_builtin(&self.heap_builtin_name(name)?, arguments.len())?;
                Some(CollectionCall {
                    builtin: Some(builtin),
                    method: name,
                    operands: arguments.iter().collect(),
                })
            }
            Expr::FieldAccess { target, field, .. }
                if is_collection_method(field, arguments.len()) =>
            {
                Some(CollectionCall {
                    builtin: None,
                    method: field,
                    operands: std::iter::once(target.as_ref()).chain(arguments).collect(),
                })
            }
            Expr::Call {
                callee: inner,
                arguments: first,
                ..
            } => {
                let Expr::Identifier { name, .. } = inner.as_ref() else {
                    return None;
                };
                let builtin = collection_builtin(
                    &self.heap_builtin_name(name)?,
                    first.len() + arguments.len(),
                )
                .filter(|_| !first.is_empty() && !arguments.is_empty())?;
                Some(CollectionCall {
                    builtin: Some(builtin),
                    method: name,
                    operands: first.iter().chain(arguments).collect(),
                })
            }
            _ => None,
        }
    }

    /// The builtin a call means when its receiver has type `receiver`.
    fn resolve_collection_call(
        &self,
        call: &CollectionCall<'_>,
        receiver: HeapTypeId,
    ) -> Option<&'static str> {
        if call.builtin.is_some() {
            return call.builtin;
        }
        let kind = match self.heap_type(receiver) {
            HeapType::Map(..) => "Map#",
            HeapType::Set(_) => "Set#",
            _ => return None,
        };
        collection_builtin(&format!("{kind}{}", call.method), call.operands.len())
    }

    /// The builtin and operand types of a call one of whose operands is
    /// known to be on the heap.
    fn collection_call_on_heap(
        &self,
        call: &CollectionCall<'_>,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<(&'static str, HeapTypeId)> {
        let receiver = self.heap_yield_in(call.operands.first()?, locals, depth);
        let builtin = match receiver {
            Some(receiver) => self.resolve_collection_call(call, receiver)?,
            None => call.builtin?,
        };
        let receiver = match receiver {
            Some(receiver) => receiver,
            None => {
                // `Set#union(%(1), s)` runs on the heap when `s` is there.
                let other = matches!(builtin, "Set#union" | "Set#intersect" | "Set#subtract");
                other
                    .then(|| self.heap_yield_in(call.operands[1], locals, depth))
                    .flatten()?
            }
        };
        Some((builtin, receiver))
    }

    /// Compile a map or set builtin whose operand is known to be on the
    /// heap; `None` when it is not.
    pub(super) fn compile_known_collection_call(
        &mut self,
        call: &CollectionCall<'_>,
        span: Span,
    ) -> Result<Option<NativeValue>, Diagnostic> {
        self.reset_heap_yield_fuel();
        match self.collection_call_on_heap(call, &HashMap::new(), 0) {
            Some((builtin, _)) => self
                .compile_collection_builtin(builtin, &call.operands, span)
                .map(Some),
            None => Ok(None),
        }
    }

    /// Compile a map or set builtin on the heap whatever its operands are.
    pub(super) fn compile_collection_call_on_heap(
        &mut self,
        call: &CollectionCall<'_>,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        if let Some(builtin) = call.builtin {
            return self.compile_collection_builtin(builtin, &call.operands, span);
        }
        // The receiver says which builtin a method is.
        let value = self.compile_expr(call.operands[0])?;
        let ty = self.emit_to_heap(value, span)?;
        let builtin = self
            .resolve_collection_call(call, ty)
            .ok_or_else(|| unsupported(span, "native method call"))?;
        self.with_heap_temp(NativeValue::Heap { ty }, span, |this, receiver| {
            let mut operands = call.operands.clone();
            operands[0] = receiver;
            this.compile_collection_builtin(builtin, &operands, span)
        })
    }

    /// The type of a map or set builtin's result, when it runs on the heap.
    pub(super) fn heap_collection_type(
        &self,
        callee: &Expr,
        arguments: &[Expr],
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        let call = self.collection_call(callee, arguments)?;
        let (builtin, receiver) = self.collection_call_on_heap(&call, locals, depth)?;
        let operand = |index: usize| {
            self.heap_value_type(call.operands[index], locals, depth)
                .unwrap_or_else(|| self.heap_type_named(HeapType::Unknown))
        };
        let joined = |known: HeapTypeId, index: usize| {
            self.unify_heap_types(known, operand(index))
                .unwrap_or(known)
        };
        Some(match (builtin, self.heap_type(receiver)) {
            ("Map#put", HeapType::Map(key, value)) => {
                self.heap_map_of(joined(key, 1), joined(value, 2))
            }
            ("Map#get", HeapType::Map(_, value)) if self.heap_type_is_chain(value) => value,
            ("Map#get", HeapType::Map(_, value)) => self.nullable_heap_type(value),
            ("Map#getOrElse", HeapType::Map(_, value)) => joined(value, 2),
            ("Map#remove", HeapType::Map(..)) => receiver,
            ("Map#keys", HeapType::Map(key, _)) => self.heap_list_of(key),
            ("Map#values", HeapType::Map(_, value)) => self.heap_list_of(value),
            ("Map#fromPairs", HeapType::List(pair)) => {
                let element = self
                    .heap_list_element(pair)
                    .unwrap_or_else(|| self.heap_type_named(HeapType::Unknown));
                self.heap_map_of(element, element)
            }
            ("Set#fromList", HeapType::List(element)) => self.heap_set_of(element),
            ("Set#toList", HeapType::Set(element)) => self.heap_list_of(element),
            ("Set#add", HeapType::Set(element)) => self.heap_set_of(joined(element, 1)),
            ("Set#remove" | "Set#union" | "Set#intersect" | "Set#subtract", HeapType::Set(_)) => {
                receiver
            }
            ("Map#size" | "Set#size", _) => self.heap_type_named(HeapType::Int),
            (
                "Map#isEmpty" | "Set#isEmpty" | "Map#containsKey" | "Map#containsValue"
                | "Set#contains",
                _,
            ) => self.heap_type_named(HeapType::Bool),
            _ => return None,
        })
    }

    // ----- display -----

    /// Rax = a map; replace it with `%[key: value, ...]` as a heap string.
    pub(super) fn emit_heap_map_display(
        &mut self,
        key: HeapTypeId,
        value: HeapTypeId,
        span: Span,
        depth: usize,
    ) -> Result<(), Diagnostic> {
        self.push_scope();
        let source = self.spill_heap_reference();
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_static_text_to_heap_string(": ");
        let colon = self.spill_heap_reference();
        let mut result = Ok(());
        self.emit_chain_walk(source, |this, item, _| {
            result = (|| {
                this.push_scope();
                this.load_var_slot(Reg::Rax, item);
                this.emit_load_heap_field(0);
                this.emit_heap_display_at(key, span, depth + 1)?;
                let text = this.spill_heap_reference();
                this.emit_heap_string_concat_from_slots(text, colon, span, "map display");
                this.store_var_slot(text, Reg::Rax);
                this.load_var_slot(Reg::Rax, item);
                this.emit_load_heap_field(8);
                this.emit_heap_display_at(value, span, depth + 1)?;
                let value = this.spill_heap_reference();
                this.emit_heap_string_concat_from_slots(text, value, span, "map display");
                this.pop_scope();
                this.emit_push_back(first, last);
                Ok(())
            })();
        });
        result?;
        self.emit_joined_with_brackets(first, "%[", "]", span);
        self.pop_scope();
        Ok(())
    }
}
