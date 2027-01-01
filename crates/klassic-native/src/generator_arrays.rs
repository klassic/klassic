//! Mutable arrays.
//!
//! The prelude declares `enum Array<a>`, which gives arrays a type everywhere
//! types are handled: an array is a `ValueType::Enum` whose only payload is the
//! element type. The value is not laid out like an enum's:
//!
//!   array    [revision:32, size:32 | storage]
//!   storage  [capacity | element 0 | element 1 | ...], or null if it never
//!            held anything
//!
//! `size` and `capacity` are plain numbers. Numbers and Booleans take as many
//! bytes as their type has, in an object the collector does not look into: a
//! `Byte` one, an `Int` four. The type of the array says which it is
//! (`stored_element`). Other elements are references. An access checks both the size and the capacity: with two
//! threads changing an array at once, the two can disagree.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::{
    Emitter, Packed, ValueType, elem_value_type, is_boxed_scalar, is_heap_pointer, list_elem_of,
    unpacked, unsupported,
};
use crate::gc_shape::BuiltinShape;
use crate::machine::{BranchKind, Cond, Label, Machine, Reg, Width};

const ARRAY: &str = "Array";
pub(super) const SIZE: u32 = 0;
pub(super) const STORAGE: u32 = 8;
/// Where the elements begin in the storage, behind the capacity.
pub(super) const ELEMENTS: u32 = 8;

/// The object that holds elements of this type.
fn storage_shape(element: ValueType) -> BuiltinShape {
    if is_boxed_scalar(element) {
        BuiltinShape::RawBytes
    } else {
        BuiltinShape::PointerList
    }
}

/// How an array that a call makes keeps elements of type `ty`: the lowering of
/// the numeric types adds an argument that says it where the type does not.
fn kept_as(ty: ValueType, kept: &[Expr]) -> ValueType {
    match kept {
        [Expr::String { value, .. }] if value == klassic_types::numeric::MAY_BE_NULL => {
            super::nullable_elem(ty).map_or(ty, super::nullable)
        }
        [Expr::String { value, .. }] => Packed::named(value).map_or(ty, ValueType::Packed),
        _ => ty,
    }
}

/// The memory that an element takes, unless it is a reference.
pub(super) fn width(element: ValueType) -> Option<Width> {
    let (shift, signed) = match element {
        ValueType::Bool | ValueType::Packed(Packed::UInt8) => (0, false),
        ValueType::Packed(Packed::Int8) => (0, true),
        ValueType::Packed(Packed::UInt16) => (1, false),
        ValueType::Packed(Packed::Int16) => (1, true),
        ValueType::Packed(Packed::UInt32 | Packed::Float32) => (2, false),
        ValueType::Int => (2, true),
        _ if is_boxed_scalar(element) => return Some(Width::WORD),
        _ => return None,
    };
    Some(Width { shift, signed })
}

use klassic_syntax::is_repeatable;

/// These operations have the same result for every element layout,
/// including array elements that are themselves functions.
pub(super) fn fixed_result(name: &str) -> Option<ValueType> {
    match name {
        "Array#size" | "Array#revision" => Some(ValueType::Int),
        "Array#set" | "Array#push" => Some(ValueType::Unit),
        _ => None,
    }
}

impl<M: Machine> Emitter<M> {
    /// The type of an array's elements, `Never` if nothing says what they are.
    pub(super) fn array_element(&self, ty: ValueType) -> Option<ValueType> {
        self.stored_element(ty).map(unpacked)
    }

    /// The same, as the array keeps them.
    pub(super) fn stored_element(&self, ty: ValueType) -> Option<ValueType> {
        let ValueType::Enum(shape) = ty else {
            return None;
        };
        let (index, payloads) = &self.enum_shapes[shape as usize];
        self.is_array_enum(*index).then(|| payloads[0][0])
    }

    pub(super) fn is_array_enum(&self, index: usize) -> bool {
        self.generic_enums[index].0 == ARRAY
    }

    fn array_of(&mut self, element: ValueType, span: Span) -> Option<ValueType> {
        let index = self.generic_enums.places(ARRAY).next()?;
        let shape = match self.canonical_applied_enum_shape(index, 0, &[element], span) {
            Some(shape) => shape,
            None => self.intern_enum_shape(index, 0, vec![element]),
        };
        Some(ValueType::Enum(shape))
    }

    /// Whether arrays of these elements are stored in the same way.
    pub(super) fn same_storage(left: ValueType, right: ValueType) -> bool {
        left == ValueType::Never
            || right == ValueType::Never
            || (width(left) == width(right) && super::is_kept_alike(left, right))
    }

    /// Replace the array in x0 by a list of its elements, and give its type.
    pub(super) fn emit_array_list(
        &mut self,
        element: ValueType,
        array: ValueType,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let Some(elem) = list_elem_of(element) else {
            // Of `Never`, so without elements.
            self.asm.mov_imm64(Reg::X0, 0);
            return Ok(ValueType::EmptyList);
        };
        let slots = self.reserve_locals(24);
        self.store_slot(Reg::X0, slots);
        self.load_array_size(Reg::X0, Reg::X0);
        self.store_slot(Reg::X0, slots + 8);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, slots + 16);
        self.call_table_function(
            "klassicArrayList",
            &[
                (slots, array),
                (slots + 8, ValueType::Int),
                (slots + 16, ValueType::Ptr),
            ],
            span,
        )?;
        Ok(ValueType::List(elem))
    }

    /// Whether computing `expr` leaves the collector alone, so that a
    /// reference can wait for it without being a root.
    pub(super) fn is_quiet(&mut self, expr: &Expr) -> bool {
        let quiet = match expr {
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } => return true,
            Expr::Identifier { .. } => true,
            Expr::Binary { lhs, rhs, .. } => self.is_quiet(lhs) && self.is_quiet(rhs),
            Expr::Call {
                callee, arguments, ..
            } => {
                matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "Array#get")
                    && matches!(arguments.as_slice(), [Expr::Identifier { .. }, at] if self.is_quiet(at))
            }
            _ => false,
        };
        quiet
            && self
                .static_type_under(expr, &mut Vec::new(), 0)
                .is_some_and(is_boxed_scalar)
    }

    /// Evaluate an array and keep it on the stack, as a root unless what
    /// follows is quiet. Answers its type and how it keeps its elements.
    fn push_array(
        &mut self,
        array: &Expr,
        quiet: bool,
    ) -> Result<(ValueType, ValueType), Diagnostic> {
        let types = self.array(array)?;
        self.push_value(!quiet);
        Ok(types)
    }

    /// Evaluate an array into x0. Answers its type and how it keeps its
    /// elements.
    pub(super) fn array(&mut self, array: &Expr) -> Result<(ValueType, ValueType), Diagnostic> {
        let ty = self.present_expression(array)?;
        let Some(element) = self.stored_element(ty) else {
            return Err(unsupported(
                array.span(),
                "an array operation on this value",
            ));
        };
        Ok((ty, element))
    }

    /// The same for an array that keeps each element in one byte.
    fn byte_array(&mut self, array: &Expr) -> Result<(), Diagnostic> {
        let (_, element) = self.array(array)?;
        match width(element) {
            Some(Width { shift: 0, .. }) => Ok(()),
            _ => Err(unsupported(array.span(), "the bytes of this array")),
        }
    }

    /// x0 = the storage of the array in x3. Fails if it has less than x1 bytes, or
    /// none at all. Changes x3 and x8 besides.
    fn emit_byte_storage(&mut self) {
        self.emit_gc_load_ptr(Reg::X3, STORAGE);
        self.asm.cmp_imm(Reg::X0, 0);
        self.emit_call_error_unless(Cond::Ne, "got an array with less bytes");
        self.asm.ldr_imm(Reg::X3, Reg::X0, 0);
        self.asm.cmp_reg(Reg::X1, Reg::X3);
        self.emit_call_error_unless(Cond::Ls, "got an array with less bytes");
    }

    pub(super) fn array_index(&mut self, at: &Expr) -> Result<(), Diagnostic> {
        if self.present_expression(at)? != ValueType::Int {
            return Err(unsupported(at.span(), "an array index of this type"));
        }
        Ok(())
    }

    /// Evaluate `value` into x0, represented as an element of type `element`.
    pub(super) fn array_value(
        &mut self,
        value: &Expr,
        element: ValueType,
    ) -> Result<(), Diagnostic> {
        let element = unpacked(element);
        let ty = self.expression(value)?;
        let ty = self.unbox_nullable_for(ty, element);
        let ty = self.narrow_record(ty, element);
        if ty == ValueType::Never || self.fits(ty, element) && Self::same_storage(ty, element) {
            return Ok(());
        }
        Err(unsupported(
            value.span(),
            "an array element of another type",
        ))
    }

    /// x0 = the storage of the array in x3. Fails if x4 is not the index of an
    /// element. Keeps x2 to x4.
    fn emit_array_access(&mut self, span: Span) -> Result<(), Diagnostic> {
        let bad = self.asm.new_label();
        let good = self.asm.new_label();
        self.load_array_size(Reg::X1, Reg::X3);
        self.asm.cmp_reg(Reg::X4, Reg::X1);
        self.asm.branch(bad, BranchKind::Conditional(Cond::Hs));
        self.emit_gc_load_ptr(Reg::X3, STORAGE);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
        self.asm.cmp_reg(Reg::X4, Reg::X1);
        self.asm.branch(good, BranchKind::Conditional(Cond::Cc));
        self.asm.bind(bad);
        self.emit_array_range_error(span)?;
        self.asm.bind(good);
        Ok(())
    }

    /// Fail because index x4 is not below x1.
    pub(super) fn emit_array_range_error(&mut self, span: Span) -> Result<(), Diagnostic> {
        let slots = self.reserve_locals(16);
        self.store_slot(Reg::X4, slots);
        self.store_slot(Reg::X1, slots + 8);
        self.call_table_function(
            "klassicArrayRange",
            &[(slots, ValueType::Int), (slots + 8, ValueType::Int)],
            span,
        )?;
        self.emit_fail(self.error_site.span);
        Ok(())
    }

    /// Report that the text or list `indexed` has nothing at `at`. What costs no
    /// more than reading it is read once more, so that only the failure pays for
    /// the message.
    pub(super) fn emit_index_error(
        &mut self,
        indexed: &Expr,
        at: &Expr,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let is_text = self
            .static_type_under(indexed, &mut Vec::new(), 0)
            .map(super::without_null)
            == Some(ValueType::Str);
        let (message, size, general) = match is_text {
            true => (
                "klassicStringRange",
                "length",
                "index out of range for the string",
            ),
            false => (
                "klassicListRange",
                "size",
                "index out of range for the list",
            ),
        };
        if self.retreat.is_some() || !is_repeatable(indexed) || !is_repeatable(at) {
            self.emit_late_error(general);
            return Ok(());
        }
        let slots = self.reserve_locals(16);
        self.expression(at)?;
        self.store_slot(Reg::X0, slots);
        self.expression(&crate::en_call(size, vec![indexed.clone()], span))?;
        self.store_slot(Reg::X0, slots + 8);
        let arguments = [(slots, ValueType::Int), (slots + 8, ValueType::Int)];
        self.call_table_function(message, &arguments, span)?;
        self.emit_fail(self.error_site.span);
        Ok(())
    }

    /// Report that a map does not have `key`.
    pub(super) fn emit_key_error(&mut self, key: &Expr, span: Span) -> Result<(), Diagnostic> {
        let ty = self.static_type_under(key, &mut Vec::new(), 0);
        let message = match ty {
            Some(ValueType::Str) => "klassicNoText",
            Some(ValueType::Int) => "klassicNoNumber",
            _ => "",
        };
        let (Some(ty), false, None, true) =
            (ty, message.is_empty(), self.retreat, is_repeatable(key))
        else {
            self.emit_late_error(super::NO_SUCH_KEY);
            return Ok(());
        };
        let mark = self.open_temp_roots();
        let slot = self.reserve_locals(8);
        self.expression(key)?;
        self.store_slot(Reg::X0, slot);
        if ty == ValueType::Str {
            self.emit_root_frame_slot(slot);
        }
        self.call_table_function(message, &[(slot, ty)], span)?;
        self.emit_fail(self.error_site.span);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// Compile an `Array#` builtin or an operation of `arrays.kl`.
    pub(super) fn array_operation(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        Ok(Some(match (name, arguments) {
            ("Array#empty", kept) => {
                self.emit_empty_array();
                self.array_of(kept_as(ValueType::Never, kept), span)
                    .ok_or_else(|| unsupported(span, "an array without the prelude"))?
            }
            ("Array#new", [size, value, kept @ ..]) => {
                self.array_index(size)?;
                let slots = self.reserve_locals(16);
                self.store_slot(Reg::X0, slots);
                self.asm.cmp_imm(Reg::X0, 0);
                self.emit_call_error_unless(Cond::Ge, "got a negative size");
                let given = self.expression(value)?;
                let element = kept_as(given, kept);
                if element != given && matches!(element, ValueType::Nullable(_)) {
                    self.emit_box_nullable(given);
                }
                self.store_slot(Reg::X0, slots + 8);
                self.call_table_function(
                    "klassicArrayNew",
                    &[(slots, ValueType::Int), (slots + 8, element)],
                    span,
                )?;
                self.array_of(element, span)
                    .ok_or_else(|| unsupported(span, "an array without the prelude"))?
            }
            ("Array#fromList", [list, kept @ ..]) => {
                let list_ty = self.present_expression(list)?;
                let element = match list_ty {
                    ValueType::List(elem) => elem_value_type(elem),
                    ValueType::EmptyList => ValueType::Never,
                    _ => return Err(unsupported(list.span(), "an array of this value")),
                };
                let is_empty = element == ValueType::Never;
                let element = kept_as(element, kept);
                let array = self
                    .array_of(element, span)
                    .ok_or_else(|| unsupported(span, "an array without the prelude"))?;
                self.push_rooted(Reg::X0);
                self.emit_empty_array();
                let slots = self.reserve_locals(16);
                self.store_slot(Reg::X0, slots);
                self.pop_rooted(Reg::X0);
                self.store_slot(Reg::X0, slots + 8);
                if is_empty {
                    self.load_slot(Reg::X0, slots);
                } else {
                    self.call_table_function(
                        "klassicArrayPushAll",
                        &[(slots, array), (slots + 8, list_ty)],
                        span,
                    )?;
                }
                array
            }
            ("Array#toList", [array]) => {
                let ty = self.present_expression(array)?;
                let Some(element) = self.array_element(ty) else {
                    return Err(unsupported(array.span(), "a list of this value"));
                };
                self.emit_array_list(element, ty, span)?
            }
            ("Array#revision", [array]) => {
                self.array(array)?;
                self.asm.ldr_imm(Reg::X0, Reg::X0, SIZE);
                self.asm.lsr_imm(Reg::X0, Reg::X0, 32);
                ValueType::Int
            }
            ("Array#size", [array]) => {
                if let Some(known) = self.loop_array(array) {
                    self.load_slot(Reg::X0, known.length);
                    return Ok(Some(ValueType::Int));
                }
                let ty = self.present_expression(array)?;
                if self.array_element(ty).is_none() {
                    return Err(unsupported(array.span(), "the array size of this value"));
                }
                self.load_array_size(Reg::X0, Reg::X0);
                ValueType::Int
            }
            ("Array#get", [indexed, at]) if self.is_indexed_otherwise(indexed) => {
                return self.indexed(indexed, at, span).map(Some);
            }
            ("Array#get", [array, at]) => {
                if let Some(element) = self.loop_array_get(array, at, span)? {
                    return Ok(Some(element));
                }
                let element = if self.plain_operand(at) == Some(ValueType::Int) {
                    let (_, element) = self.array(array)?;
                    self.asm.mov_reg(Reg::X3, Reg::X0);
                    self.load_plain_operand(Reg::X4, at);
                    element
                } else {
                    let quiet = self.is_quiet(at);
                    let (_, element) = self.push_array(array, quiet)?;
                    self.array_index(at)?;
                    self.asm.mov_reg(Reg::X4, Reg::X0);
                    self.pop_value(!quiet, Reg::X3);
                    element
                };
                self.emit_array_access(span)?;
                self.emit_load_element(element, Reg::X0, Reg::X4);
                unpacked(element)
            }
            ("Array#set", [array, at, value]) => {
                if self.loop_array_set(array, at, value, span)? {
                    return Ok(Some(ValueType::Unit));
                }
                let quiet_value = self.is_quiet(value);
                let quiet = quiet_value && self.is_quiet(at);
                let (_, element) = self.push_array(array, quiet)?;
                // Assigning to a variable in between must not move the index.
                let plain = quiet_value && self.plain_operand(at) == Some(ValueType::Int);
                if !plain {
                    self.array_index(at)?;
                    self.asm.push(Reg::X0);
                }
                self.array_value(value, element)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                if plain {
                    self.load_plain_operand(Reg::X4, at);
                } else {
                    self.asm.pop(Reg::X4);
                }
                self.pop_value(!quiet, Reg::X3);
                self.emit_array_access(span)?;
                self.emit_store_element(element, Reg::X0, Reg::X4);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("Array#push", [array, value]) => {
                let (ty, element) = self.push_array(array, false)?;
                if element == ValueType::Never {
                    return Err(unsupported(
                        array.span(),
                        "adding to an array whose element type is not known here",
                    ));
                }
                self.array_value(value, element)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.pop_rooted(Reg::X3);
                let full = self.asm.new_label();
                let done = self.asm.new_label();
                self.load_array_size(Reg::X4, Reg::X3);
                self.emit_gc_load_ptr(Reg::X3, STORAGE);
                self.asm.branch(full, BranchKind::CompareZero(Reg::X0));
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.asm.cmp_reg(Reg::X4, Reg::X1);
                self.asm.branch(full, BranchKind::Conditional(Cond::Hs));
                self.emit_append(element);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(full);
                let slots = self.reserve_locals(16);
                self.store_slot(Reg::X3, slots);
                self.store_slot(Reg::X2, slots + 8);
                self.call_table_function(
                    "klassicArrayPush",
                    &[(slots, ty), (slots + 8, unpacked(element))],
                    span,
                )?;
                self.asm.bind(done);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("Array#pop", [array]) => {
                let ty = self.present_expression(array)?;
                let Some(element) = self.stored_element(ty) else {
                    return Err(unsupported(array.span(), "`pop` on this value"));
                };
                self.asm.mov_reg(Reg::X3, Reg::X0);
                self.load_array_size(Reg::X4, Reg::X3);
                self.asm.cmp_imm(Reg::X4, 0);
                self.emit_call_error_unless(Cond::Ne, "got an empty array");
                self.asm.sub_reg_imm(Reg::X4, Reg::X4, 1);
                self.asm.push(Reg::X4);
                self.asm.push(Reg::X3);
                self.emit_array_access(span)?;
                if is_boxed_scalar(element) {
                    self.emit_load_element(element, Reg::X0, Reg::X4);
                    self.asm.mov_reg(Reg::X6, Reg::X0);
                } else {
                    self.asm.mov_reg(Reg::X3, Reg::X0);
                    self.asm.push(Reg::X4);
                    self.asm.push(Reg::X3);
                    self.emit_load_element(element, Reg::X0, Reg::X4);
                    self.asm.mov_reg(Reg::X6, Reg::X0);
                    self.asm.pop(Reg::X3);
                    self.asm.pop(Reg::X4);
                    // Let go of the element, then make the array shorter.
                    self.asm.push(Reg::X6);
                    self.asm.mov_imm64(Reg::X2, 0);
                    self.emit_store_element(element, Reg::X3, Reg::X4);
                    self.asm.pop(Reg::X6);
                }
                self.asm.pop(Reg::X3);
                self.asm.pop(Reg::X4);
                self.publish_array_size();
                self.asm.mov_reg(Reg::X0, Reg::X6);
                unpacked(element)
            }
            // A string of `count` bytes of an array of them, from `start` on.
            ("__textOfBytes", [array, start, count]) => {
                self.byte_array(array)?;
                self.push_rooted(Reg::X0);
                self.array_index(start)?;
                self.asm.push(Reg::X0);
                self.array_index(count)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.emit_alloc_raw_string(Reg::X2); // x5 = the string
                self.asm.str_imm(Reg::X2, Reg::X5, 0);
                self.asm.pop(Reg::X4);
                self.pop_rooted(Reg::X3);
                self.asm.push(Reg::X5);
                self.asm.add_reg(Reg::X1, Reg::X4, Reg::X2);
                self.emit_byte_storage();
                self.asm.pop(Reg::X5);
                self.asm.add_reg_imm(Reg::X6, Reg::X0, ELEMENTS);
                self.asm.add_reg(Reg::X6, Reg::X6, Reg::X4);
                self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
                self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
                self.asm.mov_reg(Reg::X0, Reg::X5);
                ValueType::Str
            }
            // Fill the destination directly from a byte range. Root both
            // arrays until all arguments have been evaluated. No allocation
            // is allowed between loading the storage and the last store.
            ("__copyBytes", [dest, source, start]) => {
                self.byte_array(dest)?;
                self.push_rooted(Reg::X0);
                self.byte_array(source)?;
                self.push_rooted(Reg::X0);
                self.array_index(start)?;
                self.asm.mov_reg(Reg::X4, Reg::X0);
                self.pop_rooted(Reg::X3);
                self.pop_rooted(Reg::X5);
                self.load_array_size(Reg::X2, Reg::X5);
                self.load_array_size(Reg::X1, Reg::X3);
                self.asm.cmp_reg(Reg::X4, Reg::X1);
                self.emit_call_error_unless(Cond::Ls, "invalid byte offset");
                self.asm.add_reg(Reg::X1, Reg::X4, Reg::X2);
                self.load_array_size(Reg::X6, Reg::X3);
                self.asm.cmp_reg(Reg::X1, Reg::X6);
                self.emit_call_error_unless(Cond::Ls, "invalid byte range");
                let done = self.asm.new_label();
                self.asm.branch(done, BranchKind::CompareZero(Reg::X2));
                self.emit_byte_storage();
                self.asm.add_reg_imm(Reg::X6, Reg::X0, ELEMENTS);
                self.asm.add_reg(Reg::X6, Reg::X6, Reg::X4);
                self.asm.mov_reg(Reg::X3, Reg::X5);
                self.asm.mov_reg(Reg::X1, Reg::X2);
                self.emit_byte_storage();
                self.asm.add_reg_imm(Reg::X7, Reg::X0, ELEMENTS);
                self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
                self.asm.bind(done);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            // Put the bytes of a string into an array of at least as many.
            ("__putText", [array, text]) => {
                self.byte_array(array)?;
                self.push_rooted(Reg::X0);
                if self.present_expression(text)? != ValueType::Str {
                    return Err(unsupported(text.span(), "the bytes of this value"));
                }
                self.asm.mov_reg(Reg::X4, Reg::X0);
                self.pop_rooted(Reg::X3);
                self.asm.ldr_imm(Reg::X2, Reg::X4, 0);
                self.asm.mov_reg(Reg::X1, Reg::X2);
                self.emit_byte_storage();
                self.asm.add_reg_imm(Reg::X6, Reg::X4, 8);
                self.asm.add_reg_imm(Reg::X7, Reg::X0, ELEMENTS);
                self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__arrayNew", [size, value]) => {
                let element = self.new_array(size, value)?;
                debug_assert_ne!(element, ValueType::Never);
                ValueType::Ptr
            }
            ("__arrayIsFull", [array]) => {
                self.expression(array)?;
                self.load_array_size(Reg::X1, Reg::X0);
                self.emit_gc_load_ptr(Reg::X0, STORAGE);
                let none = self.asm.new_label();
                self.asm.branch(none, BranchKind::CompareZero(Reg::X0));
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.asm.bind(none);
                self.asm.cmp_reg(Reg::X1, Reg::X0);
                self.asm.cset(Reg::X0, Cond::Hs);
                ValueType::Bool
            }
            ("__arrayGrow", [array]) => {
                self.grow_array(array)?;
                ValueType::Ptr
            }
            // Put an element behind the last one, where there is room.
            ("__arrayAppend", [array, value]) => {
                let (_, element) = self.array(array)?;
                self.asm.push(Reg::X0);
                self.expression(value)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X3);
                self.load_array_size(Reg::X4, Reg::X3);
                self.emit_gc_load_ptr(Reg::X3, STORAGE);
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.asm.cmp_reg(Reg::X4, Reg::X1);
                // Another thread may have filled it.
                self.emit_report_unless(Cond::Cc, "an array was changed by two threads at once");
                self.emit_append(element);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Ptr
            }
            _ => return Ok(None),
        }))
    }

    /// Put x2 behind the x4 elements of the array x3, whose storage x0 has
    /// room for it.
    fn emit_append(&mut self, element: ValueType) {
        if is_boxed_scalar(element) {
            self.emit_store_element(element, Reg::X0, Reg::X4);
        } else {
            self.asm.push(Reg::X3);
            self.asm.push(Reg::X4);
            self.emit_store_element(element, Reg::X0, Reg::X4);
            self.asm.pop(Reg::X4);
            self.asm.pop(Reg::X3);
        }
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 1);
        self.publish_array_size();
    }

    // The first word is the only non-pointer word of a GC pointer list.
    // Array lengths are nonnegative Ints. Keep a revision in the upper
    // half without changing storage offsets or adding a traced scalar.
    pub(super) fn load_array_size(&mut self, dst: Reg, base: Reg) {
        self.asm.ldr_imm(dst, base, SIZE);
        self.asm.lsl_imm(dst, dst, 32);
        self.asm.lsr_imm(dst, dst, 32);
    }

    // x3 = array, x4 = new size. An old view must never become valid
    // again, even after a push and pop restore the same length.
    fn publish_array_size(&mut self) {
        self.asm.ldr_imm(Reg::X5, Reg::X3, SIZE);
        self.asm.lsr_imm(Reg::X5, Reg::X5, 32);
        self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.lsl_imm(Reg::X5, Reg::X5, 32);
        self.asm.cmp_imm(Reg::X5, 0);
        self.emit_call_error_unless(Cond::Ne, "array revision exhausted");
        self.asm.add_reg(Reg::X4, Reg::X5, Reg::X4);
        self.asm.str_imm(Reg::X4, Reg::X3, SIZE);
    }

    /// The builtin that a method of the prelude's arrays only passes its
    /// arguments to. `function` is what the method is called as a function.
    pub(super) fn array_builtin_behind(
        &mut self,
        function: &str,
        arguments: &[Expr],
    ) -> Option<&'static str> {
        let method = function
            .strip_prefix("__ext_Array_")
            .or_else(|| function.strip_prefix("klassicSizedExtArray__"))?;
        let method = method.rsplit_once("__at_").map_or(method, |(name, _)| name);
        let method = method
            .rsplit_once("__for_")
            .map_or(method, |(name, _)| name);
        let builtin = match (method, arguments) {
            ("push", [_, _]) => "Array#push",
            ("pop", [_]) => "Array#pop",
            ("size", [_]) => "Array#size",
            _ => return None,
        };
        let array = self.static_type_under(&arguments[0], &mut Vec::new(), 0)?;
        let element = self.array_element(array)?;
        // A value that has to be converted on the way is left to the call.
        let as_it_is = element != ValueType::Never
            && arguments[1..]
                .iter()
                .all(|value| {
                    // A lambda stored in a declared callback array has
                    // the same representation. array_value registers it
                    // with the array's dispatcher while checking the store.
                    (matches!(value, Expr::Lambda { .. })
                        && matches!(element,ValueType::Closure(set) if self.dispatcher_layout(set).is_some()))
                        || self.static_type_under(value, &mut Vec::new(), 0) == Some(element)
                });
        as_it_is.then_some(builtin)
    }

    /// `dst` = the bytes that `count` elements take.
    fn emit_scale(&mut self, dst: Reg, count: Reg, element: ValueType) {
        match width(element).unwrap_or(Width::WORD).shift {
            0 if dst == count => {}
            0 => self.asm.mov_reg(dst, count),
            shift => self.asm.lsl_imm(dst, count, shift),
        }
    }

    /// x0 = element `index` of the storage that `storage` points to. Changes x4
    /// if the element is a reference.
    pub(super) fn emit_load_element(&mut self, element: ValueType, storage: Reg, index: Reg) {
        let Some(width) = width(element) else {
            self.asm.lsl_imm(Reg::X4, index, 3);
            self.asm.add_reg(Reg::X0, storage, Reg::X4);
            self.emit_gc_load_ptr(Reg::X0, ELEMENTS);
            return;
        };
        let start = self.asm.code_end();
        self.asm.load_item(Reg::X0, storage, index, ELEMENTS, width);
        if element == ValueType::Double {
            self.last_double = Some((start, self.asm.code_end(), storage, index));
        }
        if element == ValueType::Packed(Packed::Float32) {
            self.asm.fmov_d_from_x(0, Reg::X0);
            self.asm.fcvt_d_from_s(0, 0);
            self.asm.fmov_x_from_d(Reg::X0, 0);
        }
    }

    /// Store x2 as element `index` of the storage that `storage` points to.
    /// Changes x2, and x0 and x4 if the element is a reference.
    pub(super) fn emit_store_element(&mut self, element: ValueType, storage: Reg, index: Reg) {
        let Some(width) = width(element) else {
            self.asm.lsl_imm(Reg::X4, index, 3);
            self.asm.add_reg(Reg::X0, storage, Reg::X4);
            self.emit_gc_store_field(Reg::X0, ELEMENTS, Reg::X2);
            return;
        };
        self.emit_pack(element, Reg::X2);
        self.asm
            .store_item(Reg::X2, storage, index, ELEMENTS, width);
    }

    /// Turn a value into what an array keeps of it, the lowest bytes of the
    /// register.
    fn emit_pack(&mut self, element: ValueType, value: Reg) {
        if element == ValueType::Packed(Packed::Float32) {
            self.asm.fmov_d_from_x(0, value);
            self.asm.fcvt_s_from_d(0, 0);
            self.asm.fmov_x_from_d(value, 0);
        }
    }

    /// x0 = a new array without storage.
    fn emit_empty_array(&mut self) {
        self.emit_gc_alloc_object(2, BuiltinShape::PointerList);
        self.asm.mov_imm64(Reg::X1, 0);
        self.asm.str_imm(Reg::X1, Reg::X0, SIZE);
        self.asm.str_imm(Reg::X1, Reg::X0, STORAGE);
    }

    /// x0 = new storage for as many elements as slot `capacity` says.
    fn emit_array_storage(&mut self, capacity: u32, element: ValueType) {
        self.load_slot(Reg::X5, capacity);
        self.emit_scale(Reg::X5, Reg::X5, element);
        self.asm.add_reg_imm(Reg::X5, Reg::X5, ELEMENTS + 7);
        self.asm.lsr_imm(Reg::X5, Reg::X5, 3);
        self.asm.lsl_imm(Reg::X5, Reg::X5, 3);
        self.emit_gc_alloc_call(storage_shape(element));
        self.load_slot(Reg::X1, capacity);
        self.asm.str_imm(Reg::X1, Reg::X0, 0);
    }

    /// `size` times `value`; both are names of parameters.
    fn new_array(&mut self, size: &Expr, value: &Expr) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let slots = self.reserve_locals(24);
        let (count, filler, storage) = (slots, slots + 8, slots + 16);
        self.expression(size)?;
        self.store_slot(Reg::X0, count);
        let element = self.expression(value)?;
        self.store_slot(Reg::X0, filler);
        if is_heap_pointer(element) {
            self.emit_root_frame_slot(filler);
        }
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, storage);
        self.emit_root_frame_slot(storage);
        let next = self.asm.new_label();
        let filled = self.asm.new_label();
        self.load_slot(Reg::X0, count);
        self.asm.branch(filled, BranchKind::CompareZero(Reg::X0));
        self.emit_array_storage(count, element);
        self.store_slot(Reg::X0, storage);
        self.load_slot(Reg::X2, filler);
        self.load_slot(Reg::X3, count);
        self.load_slot(Reg::X0, storage);
        let shift = width(element).unwrap_or(Width::WORD).shift;
        if shift < 3 {
            // A word at a time; the storage is a number of whole words.
            self.emit_pack(element, Reg::X2);
            let unused = 64 - (8 << shift);
            self.asm.lsl_imm(Reg::X2, Reg::X2, unused);
            self.asm.lsr_imm(Reg::X2, Reg::X2, unused);
            let ones = [0x0101_0101_0101_0101, 0x0001_0001_0001_0001, 0x1_0000_0001];
            self.asm.mov_imm64(Reg::X1, ones[shift as usize]);
            self.asm.mul_reg(Reg::X2, Reg::X2, Reg::X1);
            let per_word = 1 << (3 - shift);
            self.asm.add_reg_imm(Reg::X3, Reg::X3, per_word - 1);
            self.asm.lsr_imm(Reg::X3, Reg::X3, 3 - shift);
        }
        self.asm.bind(next);
        if is_boxed_scalar(element) {
            self.asm.str_imm(Reg::X2, Reg::X0, ELEMENTS);
        } else {
            self.emit_gc_store_field(Reg::X0, ELEMENTS, Reg::X2);
        }
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(next, BranchKind::CompareNonZero(Reg::X3));
        self.asm.bind(filled);
        self.emit_empty_array();
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.load_slot(Reg::X1, storage);
        self.emit_gc_init_field(Reg::X3, STORAGE, Reg::X1);
        self.load_slot(Reg::X1, count);
        self.asm.str_imm(Reg::X1, Reg::X3, SIZE);
        self.asm.mov_reg(Reg::X0, Reg::X3);
        self.close_temp_roots(mark);
        Ok(element)
    }

    /// Give a full array storage of more than twice the size.
    fn grow_array(&mut self, array: &Expr) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let capacity = self.reserve_locals(16);
        let grown = capacity + 8;
        let (_, element) = self.array(array)?;
        self.load_array_size(Reg::X1, Reg::X0);
        self.asm.lsl_imm(Reg::X1, Reg::X1, 1);
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 6);
        self.store_slot(Reg::X1, capacity);
        self.emit_array_storage(capacity, element);
        self.store_slot(Reg::X0, grown);
        // Nothing allocates from here on.
        self.expression(array)?;
        self.load_array_size(Reg::X3, Reg::X0);
        self.emit_gc_load_ptr(Reg::X0, STORAGE);
        let copied = self.asm.new_label();
        self.asm.branch(copied, BranchKind::CompareZero(Reg::X0));
        // The old storage is full; its capacity says how much there is.
        self.asm.ldr_imm(Reg::X3, Reg::X0, 0);
        self.load_slot(Reg::X1, capacity);
        self.emit_copy_elements(element, grown, copied);
        self.asm.bind(copied);
        self.expression(array)?;
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.load_slot(Reg::X2, grown);
        self.emit_gc_store_field(Reg::X3, STORAGE, Reg::X2);
        self.asm.mov_imm64(Reg::X0, 0);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// Copy x3 elements, but at most x1, from storage x0 to that in slot
    /// `to`, and go to `none` if that makes none. Allocates nothing.
    fn emit_copy_elements(&mut self, element: ValueType, to: u32, none: Label) {
        let next = self.asm.new_label();
        let bounded = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X1);
        self.asm.branch(bounded, BranchKind::Conditional(Cond::Cc));
        self.asm.mov_reg(Reg::X3, Reg::X1);
        self.asm.bind(bounded);
        self.asm.branch(none, BranchKind::CompareZero(Reg::X3));
        self.asm.mov_reg(Reg::X4, Reg::X0);
        self.load_slot(Reg::X6, to);
        if is_boxed_scalar(element) {
            self.emit_scale(Reg::X3, Reg::X3, element);
            self.asm.add_reg_imm(Reg::X4, Reg::X4, ELEMENTS);
            self.asm.add_reg_imm(Reg::X6, Reg::X6, ELEMENTS);
            self.emit_copy_bytes(Reg::X3, Reg::X4, Reg::X6, Reg::X0);
            return;
        }
        self.asm.bind(next);
        self.asm.mov_reg(Reg::X0, Reg::X4);
        self.emit_gc_load_ptr(Reg::X0, ELEMENTS);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.mov_reg(Reg::X0, Reg::X6);
        self.emit_gc_store_field(Reg::X0, ELEMENTS, Reg::X2);
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 8);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(next, BranchKind::CompareNonZero(Reg::X3));
    }

    /// `foreach(binding in array) body` for the array in x0. The loop walks
    /// over the elements that are there when it starts, whatever the body does
    /// to the array: it has storage of its own.
    pub(super) fn emit_array_loop(
        &mut self,
        element: ValueType,
        binding: &str,
        body: &Expr,
    ) -> Result<(), Diagnostic> {
        let slots = self.reserve_locals(40);
        let (array, storage) = (slots, slots + 8);
        let (count, at, current) = (slots + 16, slots + 24, slots + 32);
        self.store_slot(Reg::X0, array);
        self.emit_root_frame_slot(array);
        self.load_array_size(Reg::X1, Reg::X0);
        self.store_slot(Reg::X1, count);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, storage);
        self.emit_root_frame_slot(storage);
        self.store_slot(Reg::X0, at);
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
        self.emit_array_storage(count, element);
        self.store_slot(Reg::X0, storage);
        // Another thread may have taken elements away since.
        self.load_slot(Reg::X0, array);
        self.load_array_size(Reg::X3, Reg::X0);
        self.emit_gc_load_ptr(Reg::X0, STORAGE);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.load_slot(Reg::X1, count);
        self.asm.cmp_reg(Reg::X3, Reg::X1);
        let enough = self.asm.new_label();
        self.asm.branch(enough, BranchKind::Conditional(Cond::Hs));
        self.store_slot(Reg::X3, count);
        self.asm.bind(enough);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
        self.load_slot(Reg::X3, count);
        self.emit_copy_elements(element, storage, done);
        self.asm.bind(next);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X1, at);
        self.load_slot(Reg::X2, count);
        self.asm.cmp_reg(Reg::X1, Reg::X2);
        self.asm.branch(done, BranchKind::Conditional(Cond::Hs));
        self.load_slot(Reg::X0, storage);
        self.asm.mov_reg(Reg::X4, Reg::X1);
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 1);
        self.store_slot(Reg::X1, at);
        self.emit_load_element(element, Reg::X0, Reg::X4);
        self.store_slot(Reg::X0, current);
        self.loop_turn(binding, current, unpacked(element), body)?;
        self.asm.branch(next, BranchKind::Unconditional);
        self.asm.bind(done);
        Ok(())
    }

    /// Whether `x[i]` reads from something other than an array.
    fn is_indexed_otherwise(&mut self, indexed: &Expr) -> bool {
        self.static_type_under(indexed, &mut Vec::new(), 0)
            .map(super::without_null)
            .is_some_and(|ty| {
                matches!(
                    ty,
                    ValueType::List(_)
                        | ValueType::EmptyList
                        | ValueType::Map(..)
                        | ValueType::EmptyMap
                        | ValueType::Str
                )
            })
    }

    /// `x[i]` of a list, a map or a string.
    fn indexed(&mut self, indexed: &Expr, at: &Expr, span: Span) -> Result<ValueType, Diagnostic> {
        let ty = self
            .static_type_under(indexed, &mut Vec::new(), 0)
            .map(super::without_null);
        let read = |name| crate::en_call(name, vec![indexed.clone(), at.clone()], span);
        match ty {
            Some(ValueType::Str) => self.expression(&read("at")),
            Some(ValueType::Map(..) | ValueType::EmptyMap) => {
                self.expression(&read("klassicMapAt"))
            }
            _ => {
                let rest = self.present_expression(&read("klassicBuiltinFrom"))?;
                let found = self.asm.new_label();
                self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
                self.emit_index_error(indexed, at, span)?;
                self.asm.bind(found);
                let elem = match rest {
                    ValueType::List(elem) => elem,
                    ValueType::EmptyList | ValueType::Never => return Ok(ValueType::Never),
                    _ => return Err(unsupported(span, "reading an element of this value")),
                };
                let element = elem_value_type(elem);
                self.emit_load_field(Reg::X0, 0, element);
                Ok(element)
            }
        }
    }

    /// The type of an `Array#` builtin's result.
    pub(super) fn array_builtin_type(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        let first = arguments
            .first()
            .and_then(|argument| self.static_type_under(argument, locals, depth + 1))
            .map(super::without_null);
        let element = first.and_then(|ty| self.array_element(ty));
        if name == "Array#get" {
            match first {
                Some(ValueType::List(elem)) => return Some(elem_value_type(elem)),
                Some(ValueType::EmptyList) => return Some(ValueType::Never),
                Some(ValueType::Str) => return Some(ValueType::Str),
                Some(ValueType::Map(..) | ValueType::EmptyMap) => {
                    let found = crate::en_call("klassicMapAt", arguments.to_vec(), span);
                    return self.static_type_under(&found, locals, depth + 1);
                }
                _ => {}
            }
        }
        if let Some(result) = fixed_result(name) {
            return Some(result);
        }
        match name {
            "Array#get" | "Array#pop" => element,
            "Array#toList" => match element? {
                ValueType::Never => Some(ValueType::EmptyList),
                element => list_elem_of(element).map(ValueType::List),
            },
            "Array#empty" => self.array_of(kept_as(ValueType::Never, arguments), span),
            "Array#new" => {
                let value = self.static_type_under(arguments.get(1)?, locals, depth + 1)?;
                self.array_of(kept_as(value, arguments.get(2..)?), span)
            }
            "Array#fromList" => {
                let element = match first? {
                    ValueType::List(elem) => elem_value_type(elem),
                    ValueType::EmptyList => ValueType::Never,
                    _ => return None,
                };
                self.array_of(kept_as(element, arguments.get(1..)?), span)
            }
            _ => None,
        }
    }
}
