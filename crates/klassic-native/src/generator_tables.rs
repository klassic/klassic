//! Maps and sets.
//!
//! The data structure is written in Klassic, in `tables.kl`. This module
//! compiles it into the program, provides the `__` operations it is written
//! on, and compares values of all types (`emit_values_same`).

use std::rc::Rc;

use klassic_span::{Diagnostic, SourceFile, Span};
use klassic_syntax::{ArithOp, BinaryOp, DefDetails, Expr, ShiftKind, parse_source_at};

use super::{
    Emitter, GenericFunction, ListElem, ValueType, is_boxed_scalar, is_heap_pointer, never_equal,
    unsupported,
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
/// What an item of a map has: the key and the value. The owner is behind them.
const ITEM_FIELDS: usize = 2;

/// `klassicTableList`'s `field` for the items themselves.
pub(super) const ITEMS: i64 = -1;
pub(super) const KEYS: i64 = 0;
pub(super) const VALUES: i64 = 1;

/// Where these functions are said to be written: behind every program, so that
/// no list of calls names a place of the program for them.
const FIRST_PLACE: usize = 1 << 28;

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
        .zip([FIRST_PLACE, 2 * FIRST_PLACE])
        .flat_map(|((file, source), base)| {
            match parse_source_at(&SourceFile::new(file, source), base).expect("it parses") {
                Expr::Block { expressions, .. } => expressions,
                _ => panic!("{file} is a list of definitions"),
            }
        })
        .map(|definition| {
            let Expr::DefDecl {
                name,
                details,
                mut body,
                ..
            } = definition
            else {
                panic!("only definitions belong here");
            };
            let DefDetails {
                params,
                return_annotation,
                ..
            } = *details;
            widen(&mut body);
            let declared_return =
                return_annotation.map(|annotation| match annotation.text.trim() {
                    "Ref" => ValueType::Ptr,
                    "Int" => ValueType::Int,
                    "Boolean" => ValueType::Bool,
                    "String" => ValueType::Str,
                    other => panic!("result type {other}"),
                });
            GenericFunction {
                name,
                param_annotations: vec![None; params.len()],
                params,
                body: Rc::from(body),
                declared_return,
                return_annotation: None,
            }
        })
        .collect()
}

/// A lookup inside an update of the same map for the same key.
#[derive(Clone, Copy)]
pub(super) struct NotedFind {
    /// The slots of the two variables.
    map: u32,
    key: u32,
    /// A slot with 1 once the program came to the lookup, before that 0.
    looked: u32,
    /// The slot, a root, for the item of the key: null if there is none.
    item: u32,
}

/// Whether some call in `expr` has both variables among what it is given.
fn mentions_both(expr: &Expr, map: &str, key: &str) -> bool {
    let is =
        |expr: &Expr, wanted: &str| matches!(expr, Expr::Identifier { name, .. } if name == wanted);
    let here = match expr {
        Expr::Call {
            callee, arguments, ..
        } => {
            let receiver = match callee.as_ref() {
                Expr::FieldAccess { target, .. } => is(target, map),
                _ => false,
            };
            (receiver || arguments.iter().any(|argument| is(argument, map)))
                && arguments.iter().any(|argument| is(argument, key))
        }
        _ => false,
    };
    here || crate::expr_walk::children(expr).any(|child| mentions_both(child, map, key))
}

impl<M: Machine> Emitter<M> {
    pub(super) fn ensure_tables(&mut self) {
        if self.table_functions.is_none() {
            let first = self.generic_functions.len();
            self.generic_functions.extend(parse_functions());
            self.table_functions = Some(first..self.generic_functions.len());
        }
    }

    /// Call a function of `tables.kl` on the values in these frame slots. The
    /// result is in x0.
    pub(super) fn call_table_function(
        &mut self,
        name: &str,
        arguments: &[(u32, ValueType)],
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.ensure_tables();
        let function = self
            .generic_functions
            .places(name)
            .next()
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
        let key = self.types.list_elem_of(key)?;
        match held {
            Some(held) if held != key => self
                .merge_elements(held, key)
                // A key that may be null is kept in another way than one that
                // is not.
                .filter(|merged| {
                    !matches!(self.types.elem_value_type(*merged), ValueType::Nullable(_))
                }),
            _ => Some(key),
        }
    }

    /// x0 = the entry for `key` in the map pushed as a root, or null. Keys of
    /// another type than the map's equal none of them.
    pub(super) fn emit_map_entry(
        &mut self,
        map: &Expr,
        key: &Expr,
        key_elem: ListElem,
    ) -> Result<(), Diagnostic> {
        let key_ty = self.present_expression(key)?;
        let Some(merged) = self.merge_key(Some(key_elem), key_ty) else {
            if !never_equal(key_ty, self.types.elem_value_type(key_elem)) {
                return Err(unsupported(
                    key.span(),
                    "a key of a different type than the map's keys",
                ));
            }
            self.pop_rooted(Reg::X0);
            self.asm.mov_imm64(Reg::X0, 0);
            return Ok(());
        };
        let key_ty = self.types.elem_value_type(merged);
        let table = self.reserve_locals(16);
        self.store_slot(Reg::X0, table + 8);
        self.pop_rooted(Reg::X0);
        self.store_slot(Reg::X0, table);
        let noted = self.noted_find.filter(|noted| {
            self.slot_of(map) == Some(noted.map) && self.slot_of(key) == Some(noted.key)
        });
        let Some(noted) = noted else {
            return self.emit_table_find(table, (table + 8, key_ty), key.span());
        };
        self.emit_table_find(table, (table + 8, key_ty), key.span())?;
        self.store_slot(Reg::X0, noted.item);
        self.asm.mov_imm64(Reg::X0, 1);
        self.store_slot(Reg::X0, noted.looked);
        self.load_slot(Reg::X0, noted.item);
        Ok(())
    }

    /// The frame slot of the variable that `expr` is, if it is one.
    fn slot_of(&self, expr: &Expr) -> Option<u32> {
        let Expr::Identifier { name, .. } = expr else {
            return None;
        };
        self.lookup(name).map(|(slot, _)| slot)
    }

    /// `call` is `m.put(k, .. m.getOrElse(k, 0) ..)`, assigned to `m`: have the
    /// lookup in `value` leave the item of the key for the update. Only a
    /// variable with an owner qualifies, since nothing in `value` can change its
    /// map, and a key that is a variable which never changes.
    pub(super) fn note_find(
        &mut self,
        map: &str,
        key: &Expr,
        value: &Expr,
        call: Span,
    ) -> Option<NotedFind> {
        let Expr::Identifier { name: key_name, .. } = key else {
            return None;
        };
        if self.gc_gen.is_none()
            || !self.owners.contains_key(&call)
            || self.is_ever_assigned(key_name)
            || !mentions_both(value, map, key_name)
        {
            return None;
        }
        let (map, _) = self.lookup(map)?;
        let key = self.slot_of(key)?;
        if self.boxed_mutable_slots.contains(&map) {
            return None;
        }
        let looked = self.reserve_locals(8);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, looked);
        let item = self.open_table();
        Some(NotedFind {
            map,
            key,
            looked,
            item,
        })
    }

    /// The builtin that `call` comes to, if it is a method of `std.map` that only
    /// passes its arguments on, and looks up what the update around it wants to
    /// know. In a function of its own it could not tell.
    pub(super) fn noted_lookup(&self, call: &Expr) -> Option<Expr> {
        let noted = self.noted_find?;
        let Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } = call
        else {
            return None;
        };
        let (name, arguments) = match callee.as_ref() {
            Expr::Identifier { name, .. } => (name.clone(), arguments.clone()),
            Expr::FieldAccess { target, field, .. } => {
                let receiver = std::iter::once(target.as_ref()).chain(arguments);
                (format!("__ext_Map_{field}"), receiver.cloned().collect())
            }
            _ => return None,
        };
        // The fallback of the builtin is only evaluated when it is needed.
        let is_plain = |argument: &Expr| {
            matches!(
                argument,
                Expr::Identifier { .. }
                    | Expr::Int { .. }
                    | Expr::Double { .. }
                    | Expr::Bool { .. }
                    | Expr::String { .. }
            )
        };
        if arguments.len() < 2
            || self.slot_of(&arguments[0]) != Some(noted.map)
            || self.slot_of(&arguments[1]) != Some(noted.key)
            || !arguments.iter().all(is_plain)
        {
            return None;
        }
        let method = self.generic_functions.with(&name).next()?;
        let Expr::Call {
            callee,
            arguments: passed,
            ..
        } = &*method.body
        else {
            return None;
        };
        let Expr::Identifier { name: builtin, .. } = callee.as_ref() else {
            return None;
        };
        let passes_on = passed.len() == arguments.len()
            && passed.len() == method.params.len()
            && passed.iter().zip(&method.params).all(
                |(argument, param)| matches!(argument, Expr::Identifier { name, .. } if name == param),
            );
        (passes_on && matches!(builtin.as_str(), "Map#get" | "Map#getOrElse")).then(|| Expr::Call {
            type_args: Default::default(),
            callee: Box::new(crate::en_ident(builtin, *span)),
            arguments,
            span: *span,
        })
    }

    /// Put the entry of these slots into the map in slot `map`, a root. The
    /// value is a reference: a scalar's box. `noted` has what a lookup
    /// of the key found just before, if there was one (`note_find`).
    pub(super) fn emit_map_put(
        &mut self,
        map: u32,
        key: (u32, ValueType),
        value: u32,
        noted: Option<NotedFind>,
        call: Option<Span>,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let owner = self.emit_owner(call);
        let mut arguments = vec![
            (map, ValueType::Ptr),
            key,
            (value, ValueType::Ptr),
            (owner, ValueType::Int),
        ];
        let function = match noted {
            Some(noted) => {
                arguments.push((noted.looked, ValueType::Int));
                arguments.push((noted.item, ValueType::Ptr));
                "klassicMapPutAt"
            }
            None => "klassicMapPut",
        };
        self.call_table_function(function, &arguments, span)?;
        self.store_slot(Reg::X0, map);
        Ok(())
    }

    /// The slot with the owner for the table that this call makes, whose
    /// arguments have been evaluated: 0 unless a variable owns the table.
    fn emit_owner(&mut self, call: Option<Span>) -> u32 {
        let slot = self.reserve_locals(8);
        let variable = call
            .filter(|_| self.gc_gen.is_some())
            .and_then(|call| self.owners.get(&call).cloned())
            .and_then(|name| self.lookup(&name))
            .map(|(variable, _)| variable)
            .filter(|variable| !self.boxed_mutable_slots.contains(variable));
        let Some(variable) = variable else {
            self.asm.mov_imm64(Reg::X0, 0);
            self.store_slot(Reg::X0, slot);
            return slot;
        };
        let known = self.asm.new_label();
        let retry = self.asm.new_label();
        self.load_slot(Reg::X0, variable);
        self.asm.branch(known, BranchKind::CompareNonZero(Reg::X0));
        // The next number, which no other thread gets.
        let last = self.shared_cell(crate::machine::SharedCell::TableOwner);
        self.load_cell_address(Reg::X1, last);
        self.asm.bind(retry);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.asm.add_reg_imm(Reg::X2, Reg::X0, 1);
        self.asm
            .shared()
            .atomic_compare_exchange(portable_asm::Reg::V1, portable_asm::Reg::V2);
        self.asm.cmp_reg(Reg::X0, Reg::X3);
        self.asm.branch(retry, BranchKind::Conditional(Cond::Ne));
        self.asm.mov_reg(Reg::X0, Reg::X2);
        self.store_slot(Reg::X0, variable);
        self.asm.bind(known);
        self.store_slot(Reg::X0, slot);
        slot
    }

    /// `reg`, an owner, as a node has it in its last field. The empty field of a
    /// node without one is different from what this makes of 0.
    fn emit_owner_word(&mut self, reg: Reg) {
        self.asm.lsl_imm(reg, reg, 1);
        self.asm.mov_imm64(Reg::X8, (1 << 63) | 1);
        self.asm.orr_reg(reg, reg, Reg::X8);
    }

    /// Evaluate a reference into x0 and an integer into x1.
    fn reference_and_number(&mut self, reference: &Expr, number: &Expr) -> Result<(), Diagnostic> {
        self.expression(reference)?;
        if self.plain_operand(number).is_some() {
            self.load_plain_operand(Reg::X1, number);
            return Ok(());
        }
        self.push_rooted(Reg::X0);
        self.expression(number)?;
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.pop_rooted(Reg::X0);
        Ok(())
    }

    /// Add the element in x0 to the set in slot `set`, a root.
    pub(super) fn emit_set_add(
        &mut self,
        set: u32,
        ty: ValueType,
        call: Option<Span>,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let element = self.reserve_locals(8);
        self.store_slot(Reg::X0, element);
        let owner = self.emit_owner(call);
        self.call_table_function(
            "klassicSetAdd",
            &[
                (set, ValueType::Ptr),
                (element, ty),
                (owner, ValueType::Int),
            ],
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
            && self.types.elem_value_type(elem) != candidate
        {
            wanted = self.types.elem_value_type(inner);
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
        call: Span,
    ) -> Result<ValueType, Diagnostic> {
        let table_ty = self.present_expression(table)?;
        let held = match table_ty {
            ValueType::Map(held, _) | ValueType::Set(held) => Some(held),
            ValueType::EmptyMap | ValueType::EmptySet => None,
            _ => return Err(unsupported(table.span(), "removing from this value")),
        };
        self.push_rooted(Reg::X0);
        let key_ty = self.present_expression(key)?;
        if self.types.list_elem_of(key_ty).is_none() {
            return Err(unsupported(key.span(), what));
        }
        let slots = self.reserve_locals(16);
        self.store_slot(Reg::X0, slots + 8);
        self.pop_rooted(Reg::X0);
        let merged = held.and_then(|held| self.merge_key(Some(held), key_ty));
        match (merged, held) {
            (Some(merged), _) => {
                self.store_slot(Reg::X0, slots);
                let owner = self.emit_owner(Some(call));
                self.call_table_function(
                    "klassicTableRemove",
                    &[
                        (slots, ValueType::Ptr),
                        (slots + 8, self.types.elem_value_type(merged)),
                        (owner, ValueType::Int),
                    ],
                    key.span(),
                )?;
            }
            // Nothing the table holds can equal it.
            (None, Some(held)) if !never_equal(key_ty, self.types.elem_value_type(held)) => {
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
                    self.emit_box_scalar(ty);
                }
                ValueType::Ptr
            }
            ("__counts", [table]) => {
                self.expression(table)?;
                self.emit_header_word();
                ValueType::Int
            }
            ("__int", [boxed]) => {
                self.expression(boxed)?;
                self.emit_unbox_scalar(ValueType::Int);
                ValueType::Int
            }
            // An object of these fields, each a reference or a scalar's box.
            ("__object" | "__header", fields) => {
                let mut parts = Vec::with_capacity(fields.len());
                for field in fields {
                    let ty = self.expression(field)?;
                    parts.push(self.push_part(ty));
                }
                if name == "__header" {
                    self.emit_header(&parts);
                } else {
                    self.emit_object_of(&parts);
                }
                ValueType::Ptr
            }
            // Whether `__ref` keeps a number of 62 bits in place.
            ("__inPlace", []) => {
                let in_place = u64::from(self.gc_gen.is_some());
                self.asm.mov_imm64(Reg::X0, in_place);
                ValueType::Bool
            }
            // The parts of what `klassicEntry` made.
            ("__entryValue", [entry]) => {
                self.expression(entry)?;
                if self.gc_gen.is_some() {
                    let indirect = self.asm.new_label();
                    let ready = self.asm.new_label();
                    self.asm.lsr_imm(Reg::X8, Reg::X0, 62);
                    self.asm.branch(indirect, BranchKind::CompareZero(Reg::X8));
                    self.emit_unbox_scalar(ValueType::Int);
                    self.asm.branch(ready, BranchKind::Unconditional);
                    self.asm.bind(indirect);
                    self.emit_header_word();
                    self.asm.bind(ready);
                } else {
                    self.emit_header_word();
                }
                ValueType::Int
            }
            ("__entryNext", [entry]) => {
                self.expression(entry)?;
                let last = self.asm.new_label();
                let ready = self.asm.new_label();
                if self.gc_gen.is_some() {
                    self.asm.lsr_imm(Reg::X8, Reg::X0, 62);
                    self.asm.branch(last, BranchKind::CompareNonZero(Reg::X8));
                }
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.asm.branch(ready, BranchKind::Unconditional);
                self.asm.bind(last);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(ready);
                ValueType::Ptr
            }
            ("__field", [object, Expr::Int { value, .. }]) => {
                self.expression(object)?;
                self.emit_gc_load_ptr(Reg::X0, *value as u32 * 8);
                ValueType::Ptr
            }
            ("__field", [object, at]) => {
                self.reference_and_number(object, at)?;
                self.asm.lsl_imm(Reg::X1, Reg::X1, 3);
                self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
                self.emit_gc_load_ptr(Reg::X0, 0);
                ValueType::Ptr
            }
            ("__treeGet", [node, depth, at]) => {
                if self.plain_operand(depth).is_some() && self.plain_operand(at).is_some() {
                    self.expression(node)?;
                    self.load_plain_operand(Reg::X1, depth);
                    self.load_plain_operand(Reg::X2, at);
                } else {
                    self.expression(node)?;
                    self.push_rooted(Reg::X0);
                    self.expression(depth)?;
                    let slot = self.reserve_locals(8);
                    self.store_slot(Reg::X0, slot);
                    self.expression(at)?;
                    self.asm.mov_reg(Reg::X2, Reg::X0);
                    self.load_slot(Reg::X1, slot);
                    self.pop_rooted(Reg::X0);
                }
                let label = *self
                    .tree_get_label
                    .get_or_insert_with(|| self.asm.new_label());
                self.asm.branch(label, BranchKind::Link);
                ValueType::Ptr
            }
            // What a map has for a key, and the owner of that. `__object` with
            // an owner behind the fields.
            ("__item", [key, value, owner]) => {
                let mut parts = Vec::with_capacity(ITEM_FIELDS);
                for field in [key, value] {
                    let ty = self.expression(field)?;
                    parts.push(self.push_part(ty));
                }
                self.emit_gc_alloc_object(ITEM_FIELDS + 1, BuiltinShape::PointerRecord);
                self.emit_fill_object(0, &parts);
                let nobody = self.asm.new_label();
                self.asm.mov_reg(Reg::X3, Reg::X0);
                self.expression(owner)?;
                self.asm.branch(nobody, BranchKind::CompareZero(Reg::X0));
                self.emit_owner_word(Reg::X0);
                self.asm.str_imm(Reg::X0, Reg::X3, ITEM_FIELDS as u32 * 8);
                self.asm.publish_stores();
                self.asm.bind(nobody);
                self.asm.mov_reg(Reg::X0, Reg::X3);
                ValueType::Ptr
            }
            // Whether a tree node, or a map's item, is that owner's.
            ("__ownedBy" | "__itemOwnedBy", [node, owner]) => {
                let fields = if name == "__ownedBy" {
                    NODE_FIELDS
                } else {
                    ITEM_FIELDS
                };
                self.reference_and_number(node, owner)?;
                self.emit_owner_word(Reg::X1);
                self.asm.ldr_imm(Reg::X0, Reg::X0, fields as u32 * 8);
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.cset(Reg::X0, Cond::Eq);
                ValueType::Bool
            }
            // A copy of a tree node, or of an empty one for null, in which
            // field `at` is `value`, for `owner`.
            ("__withField", [node, at, value, owner]) => {
                self.expression(node)?;
                self.push_rooted(Reg::X0);
                self.expression(at)?;
                let at = self.reserve_locals(8);
                self.store_slot(Reg::X0, at);
                self.expression(value)?;
                self.push_rooted(Reg::X0);
                self.expression(owner)?;
                let owner = self.reserve_locals(8);
                self.store_slot(Reg::X0, owner);
                self.emit_gc_alloc_object(NODE_FIELDS + 1, BuiltinShape::PointerRecord);
                self.asm.mov_reg(Reg::X3, Reg::X0);
                let nobody = self.asm.new_label();
                self.load_slot(Reg::X1, owner);
                self.asm.branch(nobody, BranchKind::CompareZero(Reg::X1));
                self.emit_owner_word(Reg::X1);
                self.asm.str_imm(Reg::X1, Reg::X3, NODE_FIELDS as u32 * 8);
                self.asm.publish_stores();
                self.asm.bind(nobody);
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
            // Whether one can tell equal values of this type apart, as 0.0 and
            // -0.0. The key given last is the one a map has.
            ("__equalsMayDiffer", [value]) => {
                let ty = self.static_type_of(value);
                let same = matches!(ty, Some(ValueType::Int | ValueType::Bool | ValueType::Str));
                self.asm.mov_imm64(Reg::X0, u64::from(!same));
                ValueType::Bool
            }
            // Store into a field of a node in place. The answer is null.
            ("__setField", [node, at, value]) => {
                self.expression(node)?;
                self.push_rooted(Reg::X0);
                self.expression(at)?;
                let at = self.reserve_locals(8);
                self.store_slot(Reg::X0, at);
                self.expression(value)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.pop_rooted(Reg::X1);
                self.load_slot(Reg::X0, at);
                self.asm.lsl_imm(Reg::X0, Reg::X0, 3);
                self.asm.add_reg(Reg::X1, Reg::X1, Reg::X0);
                self.emit_gc_store_field(Reg::X1, 0, Reg::X2);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Ptr
            }
            ("__hash", [key]) => {
                let ty = self.expression(key)?;
                self.emit_hash(ty, span)?;
                ValueType::Int
            }
            // The hash of what a reference holds, which has the type of `key`.
            ("__hashLike", [key, reference]) => {
                let ty = self.expression(key)?;
                self.expression(reference)?;
                if is_boxed_scalar(ty) {
                    self.emit_unbox_scalar(ty);
                }
                self.emit_hash(ty, span)?;
                ValueType::Int
            }
            ("__hashParts", [value, sum]) => {
                let (ty, slots) = self.value_and_sum(value, sum)?;
                self.emit_hash_parts(ty, slots, span)?;
                ValueType::Int
            }
            // A value that comes after others with the hash `sum`.
            ("__hashInto", [value, sum]) => {
                let (ty, slots) = self.value_and_sum(value, sum)?;
                self.emit_hash_into(ty, slots, span)?;
                ValueType::Int
            }
            // Whether a value equals the one a reference holds.
            ("__same", [value, reference]) => {
                let ty = self.expression(value)?;
                let rooted = is_heap_pointer(ty);
                self.push_value(rooted);
                self.expression(reference)?;
                if is_boxed_scalar(ty) {
                    self.emit_unbox_scalar(ty);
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
        if has_parts(ty) {
            let value = self.reserve_locals(16);
            self.store_slot(Reg::X0, value);
            self.asm.mov_imm64(Reg::X0, 0);
            self.store_slot(Reg::X0, value + 8);
            self.emit_hash_into(ty, (value, value + 8), span)?;
        } else if !is_boxed_scalar(ty) {
            if ty != ValueType::Str {
                self.emit_value_to_str(ty, "hashing", span)?;
            }
            let label = *self
                .string_hash_label
                .get_or_insert_with(|| self.asm.new_label());
            self.asm.branch(label, BranchKind::Link);
        } else if ty == ValueType::Double {
            // 0.0 and -0.0 are one key.
            let ready = self.asm.new_label();
            self.asm.lsl_imm(Reg::X1, Reg::X0, 1);
            self.asm.branch(ready, BranchKind::CompareNonZero(Reg::X1));
            self.asm.mov_imm64(Reg::X0, 0);
            self.asm.bind(ready);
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

    /// The type of `value`, and slots that hold it and `sum`.
    fn value_and_sum(
        &mut self,
        value: &Expr,
        sum: &Expr,
    ) -> Result<(ValueType, (u32, u32)), Diagnostic> {
        let ty = self.expression(value)?;
        let rooted = is_heap_pointer(ty);
        self.push_value(rooted);
        self.expression(sum)?;
        let slots = self.reserve_locals(16);
        self.store_slot(Reg::X0, slots + 8);
        self.pop_value(rooted, Reg::X0);
        self.store_slot(Reg::X0, slots);
        Ok((ty, (slots, slots + 8)))
    }

    /// x0 = the hash of the value in slot `value` after others with the hash in
    /// slot `sum`.
    fn emit_hash_into(
        &mut self,
        ty: ValueType,
        (value, sum): (u32, u32),
        span: Span,
    ) -> Result<(), Diagnostic> {
        if has_parts(ty) {
            let arguments = [(value, ty), (sum, ValueType::Int)];
            return self.call_table_function("klassicHashParts", &arguments, span);
        }
        self.load_slot(Reg::X0, value);
        self.emit_hash(ty, span)?;
        self.store_slot(Reg::X0, value);
        self.emit_hash_next(sum, value, span)
    }

    fn emit_hash_next(&mut self, sum: u32, hash: u32, span: Span) -> Result<(), Diagnostic> {
        let arguments = [(sum, ValueType::Int), (hash, ValueType::Int)];
        self.call_table_function("klassicHashNext", &arguments, span)
    }

    /// The same for a type with parts. An absent value and the empty list, map
    /// or set count as 0.
    fn emit_hash_parts(
        &mut self,
        ty: ValueType,
        (from, sum): (u32, u32),
        span: Span,
    ) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let value = self.reserve_locals(24);
        let [second, part] = [value + 8, value + 16];
        self.load_slot(Reg::X0, from);
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, second);
        self.emit_root_frame_slot(second);
        let absent = self.asm.new_label();
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        let again = self.asm.new_label();
        self.asm.bind(again);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, part);
        self.load_slot(Reg::X0, value);
        self.asm.branch(absent, BranchKind::CompareZero(Reg::X0));
        match ty {
            // Those have no other values.
            ValueType::Null | ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => {}
            ValueType::Set(elem) => {
                self.emit_table_list(KEYS, span)?;
                self.store_slot(Reg::X0, value);
                let arguments = [(value, ValueType::List(elem)), (part, ValueType::Int)];
                self.call_table_function("klassicHashElements", &arguments, span)?;
                self.asm.branch(next, BranchKind::Unconditional);
            }
            ValueType::Map(key, held) => {
                self.emit_table_list(VALUES, span)?;
                self.store_slot(Reg::X0, second);
                self.load_slot(Reg::X0, value);
                self.emit_table_list(KEYS, span)?;
                self.store_slot(Reg::X0, value);
                let arguments = [
                    (value, ValueType::List(key)),
                    (second, ValueType::List(held)),
                    (part, ValueType::Int),
                ];
                self.call_table_function("klassicHashItems", &arguments, span)?;
                self.asm.branch(next, BranchKind::Unconditional);
            }
            ValueType::List(_) => {
                let arguments = [(value, ty), (sum, ValueType::Int)];
                self.call_table_function("klassicHashList", &arguments, span)?;
                self.asm.branch(done, BranchKind::Unconditional);
            }
            ValueType::Nullable(elem) => {
                let present = self.types.elem_value_type(elem);
                if super::is_boxed_if_nullable(present) {
                    self.emit_unbox_operand(Reg::X0, present);
                }
                let inner = self.reserve_locals(8);
                self.store_slot(Reg::X0, inner);
                self.emit_hash_into(present, (inner, sum), span)?;
                self.asm.branch(done, BranchKind::Unconditional);
            }
            ValueType::Record(index) => {
                let fields: Vec<ValueType> = self.records[index as usize]
                    .fields
                    .iter()
                    .map(|(_, ty)| *ty)
                    .collect();
                self.emit_hash_fields(ty, (value, sum), None, &fields, (again, done), span)?;
            }
            ValueType::Enum(_) if self.array_element(ty).is_some() => {
                let element = self.array_element(ty).expect("an array");
                let list = self.emit_array_list(element, ty, span)?;
                self.store_slot(Reg::X0, value);
                self.emit_hash_into(list, (value, sum), span)?;
                self.asm.branch(done, BranchKind::Unconditional);
            }
            ValueType::Enum(shape) => {
                let variants = self.enum_shapes[shape as usize].1.clone();
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.store_slot(Reg::X0, part);
                self.emit_hash_next(sum, part, span)?;
                self.store_slot(Reg::X0, sum);
                for (tag, fields) in variants.iter().enumerate() {
                    if fields.contains(&ValueType::Never) {
                        continue;
                    }
                    let other = self.asm.new_label();
                    self.load_slot(Reg::X0, value);
                    self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                    self.asm.cmp_imm(Reg::X0, tag as u32);
                    self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
                    self.emit_hash_fields(
                        ty,
                        (value, sum),
                        Some(tag),
                        fields,
                        (again, done),
                        span,
                    )?;
                    self.asm.bind(other);
                }
            }
            _ => unreachable!("a value that has parts"),
        }
        self.asm.bind(absent);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(next);
        self.store_slot(Reg::X0, part);
        self.emit_hash_next(sum, part, span)?;
        self.asm.bind(done);
        self.close_temp_roots(mark);
        Ok(())
    }

    fn field_layout(
        &self,
        owner: ValueType,
        tag: Option<usize>,
        fields: &[ValueType],
    ) -> (u32, bool) {
        match (owner, tag) {
            (ValueType::Record(index), None) => (0, self.raw_record(index)),
            (ValueType::Enum(shape), Some(tag)) => (
                1,
                self.raw_variant(self.enum_shapes[shape as usize].0, tag, fields),
            ),
            _ => unreachable!("record or enum fields"),
        }
    }

    /// Take fields of the object of type `owner` in slot `value` into the hash
    /// in slot `sum`, and go to `done` with that in x0. For a last field that
    /// holds an `owner` again go to `again` instead, with it in the slot: a
    /// chain of any length needs no more stack than one of its links.
    fn emit_hash_fields(
        &mut self,
        owner: ValueType,
        (value, sum): (u32, u32),
        tag: Option<usize>,
        fields: &[ValueType],
        (again, done): (Label, Label),
        span: Span,
    ) -> Result<(), Diagnostic> {
        let field = self.reserve_locals(8);
        let (first, raw) = self.field_layout(owner, tag, fields);
        for (at, ty) in fields.iter().enumerate() {
            self.load_slot(Reg::X0, value);
            self.emit_product_field(raw, (first + at as u32) * 8, *ty);
            if at + 1 == fields.len() && *ty == owner {
                self.store_slot(Reg::X0, value);
                self.asm.branch(again, BranchKind::Unconditional);
                return Ok(());
            }
            self.store_slot(Reg::X0, field);
            self.emit_hash_into(*ty, (field, sum), span)?;
            self.store_slot(Reg::X0, sum);
        }
        self.load_slot(Reg::X0, sum);
        self.asm.branch(done, BranchKind::Unconditional);
        Ok(())
    }

    /// x0 = a node, x1 = the levels below it, x2 = a number: go down to what the
    /// tree has for it, into x0. Each level takes three bits, the uppermost
    /// first. Nothing in here lets the collector stop the program, so the nodes
    /// need no roots.
    pub(super) fn emit_tree_get_routine(&mut self, label: Label) {
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(label);
        // Move the bits of the first level to the top.
        self.asm.mov_reg(Reg::X3, Reg::X1);
        self.asm.lsl_imm(Reg::X1, Reg::X3, 1);
        self.asm.add_reg(Reg::X1, Reg::X1, Reg::X3);
        self.asm.mov_imm64(Reg::X4, 64);
        self.asm.sub_reg(Reg::X1, Reg::X4, Reg::X1);
        self.asm.shared().shl_reg_count(portable_asm::Reg::V2);
        self.asm.bind(next);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X3));
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.lsr_imm(Reg::X1, Reg::X2, 61);
        self.asm.lsl_imm(Reg::X1, Reg::X1, 3);
        self.asm.lsl_imm(Reg::X2, Reg::X2, 3);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.asm.branch(next, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.ret();
    }

    /// The secret of this run of the program: two words for the hash of strings,
    /// and an odd number.
    ///
    /// Whoever knows how keys are hashed can send a server many that all end up
    /// in one place, and searching those one by one keeps it busy.
    fn hash_secret(&mut self) -> Address<M> {
        self.shared_cell(crate::machine::SharedCell::TableSeed)
    }

    /// What has to happen before the program begins, as far as it turned out
    /// to need any of it; then go to `ready`, which stands behind `jump` at the
    /// start of the program.
    pub(super) fn emit_prepare_program(&mut self, jump: usize, ready: Label) {
        if self.hash_secret.is_none() && self.closure_table.is_none() && !self.remembers_a_place() {
            return;
        }
        let entry = self.asm.new_label();
        self.asm.patch_jump(jump, entry);
        self.asm.bind(entry);
        if let Some(table) = self.closure_table {
            // IDs are final now. Initialize once before any user code or thread.
            let data = self.asm.rodata();
            let start = data.len().next_multiple_of(8);
            data.resize(start, 0);
            for id in 0..self.closures.len() {
                data.extend_from_slice(&(id as u64).to_le_bytes());
            }
            self.asm.load_rodata_address(Reg::X0, start);
            self.load_cell_address(Reg::X1, table);
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
        }
        self.emit_choose_hash_secret();
        self.emit_prepare_text_place();
        self.asm.branch(ready, BranchKind::Unconditional);
    }

    fn emit_choose_hash_secret(&mut self) {
        let Some(secret) = self.hash_secret else {
            return;
        };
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

    /// x0 = whether x0 and x1, both of type `ty`, are the same value: what
    /// `==` answers for everything but two Doubles, where a NaN differs from
    /// itself. Here it does not, so that a key can be found again and a value
    /// equals itself. 0.0 and -0.0 are the same in both.
    pub(super) fn emit_values_same(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        match ty {
            ValueType::Str => self.emit_nullable_str_eq(),
            ValueType::Double => {
                // Without its sign a zero has no bit set.
                self.asm.orr_reg(Reg::X2, Reg::X0, Reg::X1);
                self.asm.lsl_imm(Reg::X2, Reg::X2, 1);
                self.asm.eor_reg(Reg::X0, Reg::X0, Reg::X1);
                let zeros = self.asm.new_label();
                self.asm.branch(zeros, BranchKind::CompareNonZero(Reg::X2));
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(zeros);
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Eq);
            }
            ValueType::List(elem) if is_compared_in_place(self.types.elem_value_type(elem)) => {
                self.emit_list_eq(elem, span)?;
            }
            ValueType::List(_)
            | ValueType::Set(_)
            | ValueType::Map(..)
            | ValueType::Record(_)
            | ValueType::Enum(_)
            | ValueType::Nullable(_) => {
                // Most comparisons end here, without a call.
                let same = self.asm.new_label();
                let different = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.branch(same, BranchKind::Conditional(Cond::Eq));
                self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
                self.asm.branch(different, BranchKind::CompareZero(Reg::X1));
                if matches!(ty, ValueType::Enum(_)) && self.array_element(ty).is_none() {
                    self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
                    self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
                    self.asm.cmp_reg(Reg::X2, Reg::X3);
                    self.asm
                        .branch(different, BranchKind::Conditional(Cond::Ne));
                }
                let slots = self.reserve_locals(16);
                self.store_slot(Reg::X0, slots);
                self.store_slot(Reg::X1, slots + 8);
                self.call_table_function(
                    "klassicValuesSame",
                    &[(slots, ty), (slots + 8, ty)],
                    span,
                )?;
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(same);
                self.asm.mov_imm64(Reg::X0, 1);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(different);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(done);
            }
            _ => {
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.cset(Reg::X0, Cond::Eq);
            }
        }
        Ok(())
    }

    /// The same for a type with parts, by comparing those.
    fn emit_parts_same(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let left = self.reserve_locals(16);
        let right = left + 8;
        self.store_slot(Reg::X0, left);
        self.store_slot(Reg::X1, right);
        // Comparing in place calls nothing, so no object moves meanwhile.
        if !self.has_simple_parts(ty) {
            self.emit_root_frame_slot(left);
            self.emit_root_frame_slot(right);
        }
        let different = self.asm.new_label();
        let same = self.asm.new_label();
        let done = self.asm.new_label();
        // Null is the empty list, map or set, or an absent value.
        let present = self.asm.new_label();
        let again = self.asm.new_label();
        self.asm.bind(again);
        self.load_slot(Reg::X0, left);
        self.load_slot(Reg::X1, right);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.branch(same, BranchKind::Conditional(Cond::Eq));
        self.asm
            .branch(present, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(present);
        self.asm.branch(different, BranchKind::CompareZero(Reg::X1));
        match ty {
            ValueType::Set(_) | ValueType::Map(..) => {
                self.emit_tables_same(ty, left, different, span)?;
            }
            ValueType::List(_) => {
                self.call_table_function("klassicListsSame", &[(left, ty), (right, ty)], span)?;
                self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
            }
            ValueType::Nullable(elem) => {
                let present = self.types.elem_value_type(elem);
                if super::is_boxed_if_nullable(present) {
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
                self.emit_fields_same(ty, left, None, &fields, (again, different), span)?;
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
                    self.emit_fields_same(ty, left, Some(tag), fields, (again, different), span)?;
                    self.asm.branch(same, BranchKind::Unconditional);
                    self.asm.bind(next);
                }
            }
            _ => unreachable!("a value that has parts"),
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

    /// Whether all fields of a record or an enum are compared in place.
    fn has_simple_parts(&self, ty: ValueType) -> bool {
        let simple = |fields: &mut dyn Iterator<Item = ValueType>| {
            fields.filter(|field| !is_compared_in_place(*field)).count() == 0
        };
        match ty {
            ValueType::Record(index) => simple(
                &mut self.records[index as usize]
                    .fields
                    .iter()
                    .map(|(_, field)| *field),
            ),
            ValueType::Enum(shape) if self.array_element(ty).is_none() => self.enum_shapes
                [shape as usize]
                .1
                .iter()
                .all(|fields| simple(&mut fields.iter().copied())),
            _ => false,
        }
    }

    /// Go to `different` unless the tables in slot `left` and the one behind it
    /// hold the same. The order of their items does not count.
    fn emit_tables_same(
        &mut self,
        ty: ValueType,
        left: u32,
        different: Label,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let right = left + 8;
        let size = self.reserve_locals(8);
        self.load_slot(Reg::X0, left);
        self.emit_table_size(span)?;
        self.store_slot(Reg::X0, size);
        self.load_slot(Reg::X0, right);
        self.emit_table_size(span)?;
        self.load_slot(Reg::X1, size);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm
            .branch(different, BranchKind::Conditional(Cond::Ne));
        let (name, fields) = match ty {
            ValueType::Set(elem) => ("klassicKeysSame", vec![(KEYS, elem)]),
            ValueType::Map(key, value) => ("klassicItemsSame", vec![(KEYS, key), (VALUES, value)]),
            _ => unreachable!("a map or a set"),
        };
        // `different` is reached with the roots of the caller only.
        let mark = self.open_temp_roots();
        let mut arguments = Vec::new();
        for table in [left, right] {
            for (field, elem) in &fields {
                self.load_slot(Reg::X0, table);
                self.emit_table_list(*field, span)?;
                let list = self.reserve_locals(8);
                self.store_slot(Reg::X0, list);
                self.emit_root_frame_slot(list);
                arguments.push((list, ValueType::List(*elem)));
            }
        }
        arguments.push((right, ValueType::Ptr));
        self.call_table_function(name, &arguments, span)?;
        self.close_temp_roots(mark);
        self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
        Ok(())
    }

    /// Compare fields of the objects of type `owner` in slot `left` and the one
    /// behind it, and go to `different` if a pair is.
    ///
    /// Of the fields that hold an `owner` again, the last is not compared by a
    /// call: its values go into the slots, and then control to `again`. So a
    /// chain of any length needs no more stack than one of its links.
    fn emit_fields_same(
        &mut self,
        owner: ValueType,
        left: u32,
        tag: Option<usize>,
        fields: &[ValueType],
        (again, different): (Label, Label),
        span: Span,
    ) -> Result<(), Diagnostic> {
        let rest = fields.iter().rposition(|field| match field {
            ValueType::Nullable(elem) => self.types.elem_value_type(*elem) == owner,
            field => *field == owner,
        });
        let (first, raw) = self.field_layout(owner, tag, fields);
        for (at, ty) in fields.iter().enumerate() {
            if Some(at) == rest {
                continue;
            }
            self.emit_load_field_pair(left, first + at as u32, raw, fields[at]);
            self.emit_values_same(*ty, span)?;
            self.asm.branch(different, BranchKind::CompareZero(Reg::X0));
        }
        if let Some(at) = rest {
            self.emit_load_field_pair(left, first + at as u32, raw, fields[at]);
            self.store_slot(Reg::X0, left);
            self.store_slot(Reg::X1, left + 8);
            self.asm.branch(again, BranchKind::Unconditional);
        }
        Ok(())
    }

    /// x0, x1 = a field of the object in slot `left` and of the one behind it.
    fn emit_load_field_pair(&mut self, left: u32, field: u32, raw: bool, ty: ValueType) {
        // The second read leaves x1 to x7 alone.
        self.load_slot(Reg::X0, left);
        self.emit_product_field(raw, field * 8, ty);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.load_slot(Reg::X0, left + 8);
        self.emit_product_field(raw, field * 8, ty);
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.asm.mov_reg(Reg::X0, Reg::X2);
    }
}

/// Whether a value of this type is hashed by its parts.
fn has_parts(ty: ValueType) -> bool {
    matches!(
        ty,
        ValueType::List(_)
            | ValueType::Set(_)
            | ValueType::Map(..)
            | ValueType::Record(_)
            | ValueType::Enum(_)
            | ValueType::Nullable(_)
            | ValueType::Null
            | ValueType::EmptyList
            | ValueType::EmptySet
            | ValueType::EmptyMap
    )
}

/// Whether `emit_list_eq` compares elements of this type.
pub(super) fn is_compared_in_place(ty: ValueType) -> bool {
    is_boxed_scalar(ty) || matches!(ty, ValueType::Str | ValueType::Closure(_))
}
