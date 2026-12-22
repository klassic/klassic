//! Lists and records on the managed heap.
//!
//! The rest of this backend resolves a list while compiling: each expression
//! that builds one owns a fixed set of cells or a fixed buffer. That cannot
//! describe a list whose length depends on how deep a recursive function
//! went, because every activation would share the one buffer. The values here
//! are ordinary managed objects instead:
//!
//! - a list is a chain of two-slot pointer records `[element][rest]`, and the
//!   empty list is the null reference;
//! - a record is a pointer record with one slot per field;
//! - a scalar inside either is boxed, since every slot of a pointer record
//!   must hold a reference the collector can follow.
//!
//! `NativeValue::Heap` carries the element type as an interned `HeapType`, so
//! reading an element gives back an ordinary `Int`, `HeapString` and so on.
//! Any other representation of a list or record converts to this one
//! (`emit_to_heap`), which is what lets the two meet at a call, a `cons`, or
//! the join of an `if`.

use super::*;
use crate::callable_params::{LiftedArguments, LiftedCallable};
use crate::double_format::Precision;
use crate::gc_shape::BuiltinShape;

/// An index into `NativeCodeGenerator::heap_types`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) struct HeapTypeId(usize);

impl HeapTypeId {
    /// The number an `Expr` built by a lowering carries the type as.
    pub(super) fn index(self) -> usize {
        self.0
    }
}

/// What one heap slot refers to.
#[derive(Clone, Debug, PartialEq)]
pub(super) enum HeapType {
    /// The element type of an empty list nothing else has fixed yet.
    Unknown,
    /// Values laid out in different ways meet here. Nothing can be read out
    /// of such a place, so any use of it is refused.
    Mixed,
    Int,
    Bool,
    Double,
    Str,
    /// A lowered enum value, with its shape when that is known.
    Enum(Option<ConcreteEnumShape>),
    List(HeapTypeId),
    /// A list of `[key][value]` records, one per key (`heap_collections.rs`).
    Map(HeapTypeId, HeapTypeId),
    /// A list without repeated elements.
    Set(HeapTypeId),
    /// The reference of a value of this type, or null. Never a string, which
    /// has a null of its own, nor a list, whose null is the empty one.
    Nullable(HeapTypeId),
    /// A record whose fields were read off a value.
    Record {
        name: String,
        fields: Vec<(String, HeapTypeId)>,
    },
    /// A declared record; the fields come from its schema, so a record that
    /// contains itself through a list is representable.
    Named(String),
    /// A function, stored as a record of the variables it captured. Which
    /// function it is belongs to the type, so one list holds copies of one
    /// lambda.
    Closure {
        callable: LiftedCallable,
        captures: Vec<(String, HeapTypeId)>,
    },
}

/// How deep display and equality follow nested records while compiling. A
/// record type that contains itself would otherwise expand forever.
const MAX_RECORD_NESTING: usize = 6;

/// How many expressions one `heap_yield` question may look at.
const HEAP_YIELD_FUEL: usize = 4096;

impl NativeCodeGenerator {
    pub(super) fn intern_heap_type(&self, ty: HeapType) -> HeapTypeId {
        let mut types = self.heap_types.borrow_mut();
        if let Some(index) = types.iter().position(|known| *known == ty) {
            return HeapTypeId(index);
        }
        types.push(ty);
        HeapTypeId(types.len() - 1)
    }

    pub(super) fn heap_type(&self, id: HeapTypeId) -> HeapType {
        self.heap_types.borrow()[id.0].clone()
    }

    pub(super) fn heap_list_of(&self, element: HeapTypeId) -> HeapTypeId {
        self.intern_heap_type(HeapType::List(element))
    }

    pub(super) fn heap_list_element(&self, id: HeapTypeId) -> Option<HeapTypeId> {
        match self.heap_type(id) {
            HeapType::List(element) => Some(element),
            _ => None,
        }
    }

    /// What the cells of a list, map or set refer to.
    fn heap_chain_element(&self, id: HeapTypeId) -> Option<HeapTypeId> {
        match self.heap_type(id) {
            HeapType::List(element) | HeapType::Set(element) => Some(element),
            HeapType::Map(key, value) => Some(self.heap_map_entry(key, value)),
            _ => None,
        }
    }

    pub(super) fn heap_type_is_collection(&self, id: HeapTypeId) -> bool {
        self.heap_chain_element(id).is_some()
    }

    /// The type name an extension of a list, map or set is declared on.
    pub(super) fn heap_collection_kind(&self, id: HeapTypeId) -> Option<&'static str> {
        match self.heap_type(id) {
            HeapType::List(_) => Some("List"),
            HeapType::Map(..) => Some("Map"),
            HeapType::Set(_) => Some("Set"),
            _ => None,
        }
    }

    /// The type a source annotation names, when every part of it has a heap
    /// representation.
    pub(super) fn heap_type_from_annotation(&self, text: &str) -> Option<HeapTypeId> {
        let trimmed = text.trim();
        let trimmed = trimmed.strip_prefix('#').unwrap_or(trimmed);
        let ty = match trimmed {
            "Int" | "Long" | "Short" | "Byte" => HeapType::Int,
            "Bool" | "Boolean" => HeapType::Bool,
            "Double" => HeapType::Double,
            "String" => HeapType::Str,
            name if self.lowered_enum_names.contains(name) => {
                HeapType::Enum(self.mono_enum_shapes.get(name).cloned())
            }
            name if self.record_schemas.contains_key(name) => {
                self.named_record_is_representable(name).then_some(())?;
                HeapType::Named(name.to_string())
            }
            record if record.starts_with('{') => HeapType::Record {
                name: String::new(),
                fields: record_annotation_fields(record)?
                    .into_iter()
                    .map(|(field, text)| {
                        Some((field.to_string(), self.heap_type_from_annotation(text)?))
                    })
                    .collect::<Option<Vec<_>>>()?,
            },
            applied => {
                if let Some(shape) = self.generic_enum_annotation_shape(applied) {
                    HeapType::Enum(Some(shape))
                } else {
                    let (head, arguments) = parse_applied_annotation(applied)?;
                    match (head, arguments.as_slice()) {
                        ("List", [element]) => {
                            HeapType::List(self.heap_type_from_annotation(element)?)
                        }
                        ("Set", [element]) => {
                            HeapType::Set(self.heap_type_from_annotation(element)?)
                        }
                        ("Map", [key, value]) => HeapType::Map(
                            self.heap_type_from_annotation(key)?,
                            self.heap_type_from_annotation(value)?,
                        ),
                        _ => return None,
                    }
                }
            }
        };
        Some(self.intern_heap_type(ty))
    }

    /// `heap_type_from_annotation` for a list, map or set.
    pub(super) fn heap_collection_type_from_annotation(&self, text: &str) -> Option<HeapTypeId> {
        let ty = self.heap_type_from_annotation(text)?;
        self.heap_chain_element(ty).map(|_| ty)
    }

    fn named_record_is_representable(&self, name: &str) -> bool {
        if self
            .heap_records_in_progress
            .borrow()
            .iter()
            .any(|open| open == name)
        {
            return true;
        }
        let Some(schema) = self.record_schemas.get(name).cloned() else {
            return false;
        };
        self.heap_records_in_progress
            .borrow_mut()
            .push(name.to_string());
        let representable = schema.iter().all(|field| {
            field
                .annotation
                .as_deref()
                .is_some_and(|annotation| self.heap_type_from_annotation(annotation).is_some())
        });
        self.heap_records_in_progress.borrow_mut().pop();
        representable
    }

    /// The display name and fields of a record type.
    pub(super) fn heap_record_fields(
        &self,
        id: HeapTypeId,
    ) -> Option<(String, Vec<(String, HeapTypeId)>)> {
        match self.heap_type(id) {
            HeapType::Record { name, fields } => Some((name, fields)),
            HeapType::Named(name) => {
                let schema = self.record_schemas.get(&name)?.clone();
                let fields = schema
                    .into_iter()
                    .map(|field| {
                        let ty = self.heap_type_from_annotation(field.annotation.as_deref()?)?;
                        Some((field.name, ty))
                    })
                    .collect::<Option<Vec<_>>>()?;
                Some((name, fields))
            }
            _ => None,
        }
    }

    /// The type both sides share, or `None` when they are laid out
    /// differently. An unknown element takes the other side's.
    pub(super) fn unify_heap_types(&self, a: HeapTypeId, b: HeapTypeId) -> Option<HeapTypeId> {
        if a == b {
            return Some(a);
        }
        let ty = match (self.heap_type(a), self.heap_type(b)) {
            (HeapType::Unknown, _) => return Some(b),
            (_, HeapType::Unknown) => return Some(a),
            (HeapType::List(a), HeapType::List(b)) => HeapType::List(self.unify_heap_types(a, b)?),
            (HeapType::Set(a), HeapType::Set(b)) => HeapType::Set(self.unify_heap_types(a, b)?),
            (HeapType::Map(a_key, a_value), HeapType::Map(b_key, b_value)) => HeapType::Map(
                self.unify_heap_types(a_key, b_key)?,
                self.unify_heap_types(a_value, b_value)?,
            ),
            (HeapType::Nullable(a), HeapType::Nullable(b)) => {
                HeapType::Nullable(self.unify_heap_types(a, b)?)
            }
            (HeapType::Nullable(inner), other) | (other, HeapType::Nullable(inner)) => {
                let other = self.intern_heap_type(other);
                if self.heap_type_is_collection(other) {
                    return None;
                }
                let inner = self.unify_heap_types(inner, other)?;
                match self.heap_type(inner) {
                    HeapType::Str => return Some(inner),
                    _ => HeapType::Nullable(inner),
                }
            }
            (HeapType::Enum(None), HeapType::Enum(_)) => return Some(b),
            (HeapType::Enum(_), HeapType::Enum(None)) => return Some(a),
            (HeapType::Enum(Some(a)), HeapType::Enum(Some(b))) => {
                if !self.enum_shapes_compatible(&a, &b) {
                    return None;
                }
                HeapType::Enum(self.merge_enum_shapes(Some(a), Some(b)))
            }
            (
                HeapType::Record { .. } | HeapType::Named(_),
                HeapType::Record { .. } | HeapType::Named(_),
            ) => {
                let (a_name, a_fields) = self.heap_record_fields(a)?;
                let (b_name, b_fields) = self.heap_record_fields(b)?;
                if a_name != b_name || a_fields.len() != b_fields.len() {
                    return None;
                }
                let mut fields = Vec::with_capacity(a_fields.len());
                for ((a_field, a_ty), (b_field, b_ty)) in a_fields.into_iter().zip(b_fields) {
                    if a_field != b_field {
                        return None;
                    }
                    fields.push((a_field, self.unify_heap_types(a_ty, b_ty)?));
                }
                // A declared record keeps its declaration, which has to have
                // room for the nulls the other one may hold.
                for (declared, other) in [(a, b), (b, a)] {
                    if matches!(self.heap_type(declared), HeapType::Named(_)) {
                        return (!self.heap_type_loses_null(declared, other, 0))
                            .then_some(declared);
                    }
                }
                HeapType::Record {
                    name: a_name,
                    fields,
                }
            }
            _ => return None,
        };
        Some(self.intern_heap_type(ty))
    }

    pub(super) fn unify_heap_types_or(
        &self,
        a: HeapTypeId,
        b: HeapTypeId,
        span: Span,
        context: &str,
    ) -> Result<HeapTypeId, Diagnostic> {
        self.unify_heap_types(a, b)
            .ok_or_else(|| unsupported(span, context))
    }

    /// `unify_heap_types`, or `Mixed` when there is no common type.
    pub(super) fn join_heap_types(&self, a: HeapTypeId, b: HeapTypeId) -> HeapTypeId {
        self.unify_heap_types(a, b)
            .unwrap_or_else(|| self.intern_heap_type(HeapType::Mixed))
    }

    // ----- lists and records in enums -----

    /// The type a payload stored as `repr` has in a list or record.
    fn payload_heap_type(
        &self,
        repr: Option<EnumFieldRepr>,
        nested: Option<ConcreteEnumShape>,
    ) -> HeapTypeId {
        let ty = match repr {
            None => HeapType::Unknown,
            Some(EnumFieldRepr::Scalar) => HeapType::Int,
            Some(EnumFieldRepr::BoolField) => HeapType::Bool,
            Some(EnumFieldRepr::DoubleField) => HeapType::Double,
            Some(EnumFieldRepr::StringField) => HeapType::Str,
            Some(EnumFieldRepr::EnumField) => HeapType::Enum(nested),
            Some(EnumFieldRepr::HeapField(ty)) => return ty,
            Some(EnumFieldRepr::DeclaredField(index)) => {
                return self
                    .declared_payload_type(index)
                    .unwrap_or_else(|| self.intern_heap_type(HeapType::Mixed));
            }
        };
        self.intern_heap_type(ty)
    }

    /// The type of a generic variant's list or record payload, given what the
    /// type parameters stand for, and whether it is fully known.
    pub(super) fn generic_payload_type(
        &self,
        annotation: &str,
        type_params: &[String],
        reprs: &[Option<EnumFieldRepr>],
        nested: &[Option<ConcreteEnumShape>],
    ) -> (HeapTypeId, bool) {
        let annotation = annotation.trim();
        if let Some(index) = type_params.iter().position(|param| param == annotation) {
            let repr = reprs.get(index).copied().flatten();
            let nested = nested.get(index).cloned().flatten();
            return (self.payload_heap_type(repr, nested), repr.is_some());
        }
        if let Some(("List", arguments)) = parse_applied_annotation(annotation)
            && let [element] = arguments.as_slice()
        {
            let (element, known) = self.generic_payload_type(element, type_params, reprs, nested);
            return (self.heap_list_of(element), known);
        }
        let generic = annotation
            .split(|ch: char| !(ch.is_alphanumeric() || ch == '_'))
            .any(|word| type_params.iter().any(|param| param == word));
        let ty = match self.heap_type_from_annotation(annotation) {
            Some(ty) if !generic => ty,
            // An enum applied to the parameters: its shape is re-attached by
            // the annotation of whatever function receives it.
            _ if parse_applied_annotation(annotation)
                .is_some_and(|(head, _)| self.generic_enums.contains_key(head)) =>
            {
                self.intern_heap_type(HeapType::Enum(None))
            }
            _ => self.intern_heap_type(HeapType::Mixed),
        };
        (ty, true)
    }

    /// Read what the type parameters of `enum_name` stand for off the type
    /// `ty` of a payload declared as `annotation`.
    pub(super) fn bind_payload_type_params(
        &self,
        enum_name: &str,
        annotation: &str,
        ty: HeapTypeId,
        reprs: &mut [Option<EnumFieldRepr>],
        nested: &mut [Option<ConcreteEnumShape>],
    ) {
        let type_params = &self.generic_enums[enum_name].type_params;
        let annotation = annotation.trim();
        if let Some(index) = type_params.iter().position(|param| param == annotation) {
            let (repr, shape) = match self.heap_type(ty) {
                HeapType::Unknown => return,
                HeapType::Int => (EnumFieldRepr::Scalar, None),
                HeapType::Bool => (EnumFieldRepr::BoolField, None),
                HeapType::Double => (EnumFieldRepr::DoubleField, None),
                HeapType::Str => (EnumFieldRepr::StringField, None),
                HeapType::Enum(shape) => (EnumFieldRepr::EnumField, shape),
                _ => (EnumFieldRepr::HeapField(ty), None),
            };
            if reprs[index].is_none() {
                reprs[index] = Some(repr);
                nested[index] = shape;
            }
            return;
        }
        if let Some(("List", arguments)) = parse_applied_annotation(annotation)
            && let ([element], Some(actual)) = (arguments.as_slice(), self.heap_list_element(ty))
        {
            self.bind_payload_type_params(enum_name, element, actual, reprs, nested);
        }
    }

    fn declared_payload_type(&self, index: usize) -> Option<HeapTypeId> {
        self.heap_type_from_annotation(self.declared_payloads.get(index)?)
    }

    fn declared_payload_type_or(&self, index: usize, span: Span) -> Result<HeapTypeId, Diagnostic> {
        self.declared_payload_type(index).ok_or_else(|| {
            let text = self.declared_payloads.get(index).map_or("", String::as_str);
            unsupported(span, &format!("an enum payload of type `{text}`"))
        })
    }

    /// Turn the just-compiled argument of a type-parameter payload into what
    /// its slot is written from.
    pub(super) fn emit_generic_payload(
        &mut self,
        value: NativeValue,
        span: Span,
    ) -> Result<(NativeValue, EnumFieldRepr), Diagnostic> {
        Ok(match value {
            NativeValue::Int => (value, EnumFieldRepr::Scalar),
            NativeValue::Bool => (value, EnumFieldRepr::BoolField),
            NativeValue::HeapString
            | NativeValue::StaticString { .. }
            | NativeValue::RuntimeString { .. } => (value, EnumFieldRepr::StringField),
            NativeValue::HeapPointer => (value, EnumFieldRepr::EnumField),
            NativeValue::RuntimeDouble | NativeValue::StaticDouble { .. } => (
                self.materialize_runtime_double(value, span)?,
                EnumFieldRepr::DoubleField,
            ),
            _ => {
                let ty = self.emit_to_heap(value, span)?;
                (NativeValue::HeapPointer, EnumFieldRepr::HeapField(ty))
            }
        })
    }

    /// `__gc_read_heap(record, offset, type)` and
    /// `__gc_read_declared(record, offset, index)`: a payload of a type the
    /// last argument numbers.
    pub(super) fn compile_gc_read_payload(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let ty = self
            .payload_read_type(name, arguments)
            .ok_or_else(|| unsupported(span, "an enum payload of this type"))?;
        self.compile_gc_read_qword(&arguments[..2], span, name, NativeValue::HeapPointer)?;
        self.emit_from_heap(ty, span)
    }

    fn payload_read_type(&self, name: &str, arguments: &[Expr]) -> Option<HeapTypeId> {
        let [_, _, Expr::Int { value, .. }] = arguments else {
            return None;
        };
        let index = usize::try_from(*value).ok()?;
        match name {
            "__gc_read_heap" => Some(HeapTypeId(index)),
            "__gc_read_declared" => self.declared_payload_type(index),
            _ => None,
        }
    }

    /// `__gc_declared_payload(value, index)`: `value` as the reference a slot
    /// of that declared type holds.
    pub(super) fn compile_gc_declared_payload(
        &mut self,
        arguments: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let [value, Expr::Int { value: index, .. }] = arguments else {
            return Err(unsupported(span, "an enum payload of this type"));
        };
        let ty = self.declared_payload_type_or(*index as usize, span)?;
        let value = self.compile_expr(value)?;
        self.emit_to_heap_expected(value, ty, span)?;
        self.pending_enum_shape = None;
        Ok(NativeValue::HeapPointer)
    }

    /// `__gc_heap_to_string(value)`: the text of a list or record payload.
    pub(super) fn compile_gc_heap_to_string(
        &mut self,
        arguments: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let [value] = arguments else {
            return Err(unsupported(span, "printing an enum payload"));
        };
        let value = self.compile_expr(value)?;
        let ty = self.emit_to_heap(value, span)?;
        self.emit_heap_display(ty, span)?;
        Ok(NativeValue::HeapString)
    }

    /// The body of the function that renders a recursive enum.
    pub(super) fn compile_enum_show_body(
        &mut self,
        arguments: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let [value, Expr::String { value: name, .. }] = arguments else {
            return Err(unsupported(span, "printing this enum"));
        };
        let mut shape = self
            .mono_enum_shapes
            .get(name)
            .cloned()
            .ok_or_else(|| unsupported(span, "printing this enum"))?;
        // This is the function the shape names.
        shape.show = None;
        self.compile_expr(value)?;
        self.emit_enum_display_runtime_string(&shape, span)
    }

    /// `shape` with the payloads that `arms` take apart further described by
    /// their own shape instead of by their declared type.
    pub(super) fn expand_declared_payloads(
        &self,
        shape: &ConcreteEnumShape,
        arms: &[MatchArm],
    ) -> ConcreteEnumShape {
        let mut shape = shape.clone();
        for arm in arms {
            self.expand_declared_payload(&mut shape, &arm.pattern);
        }
        shape
    }

    fn expand_declared_payload(&self, shape: &mut ConcreteEnumShape, pattern: &Pattern) {
        let Pattern::Constructor { name, args, .. } = pattern else {
            return;
        };
        let Some(variant) = shape.variants.get_mut(name) else {
            return;
        };
        for (field, arg) in variant.fields.iter_mut().zip(args) {
            if !matches!(arg, Pattern::Constructor { .. }) {
                continue;
            }
            let ty = match field.repr {
                EnumFieldRepr::HeapField(ty) => Some(ty),
                EnumFieldRepr::DeclaredField(index) => self.declared_payload_type(index),
                _ => None,
            };
            if let Some(HeapType::Enum(Some(nested))) = ty.map(|ty| self.heap_type(ty)) {
                field.repr = EnumFieldRepr::EnumField;
                field.nested = Some(Box::new(nested));
            }
            if let Some(nested) = &mut field.nested {
                self.expand_declared_payload(nested, arg);
            }
        }
    }

    // ----- moving values in and out of the heap -----

    pub(super) fn emit_test_rax_zero(&mut self) {
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
    }

    /// Rax = a record or cons cell; load its pointer slot at `offset`
    /// through the load barrier.
    pub(super) fn emit_load_heap_field(&mut self, offset: i32) {
        if offset != 0 {
            self.asm.add_reg_imm32(Reg::Rax, offset);
        }
        self.asm.mov_reg_reg(Reg::R10, Reg::Rax);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
        if self.gc_gen.is_some() {
            self.emit_generational_field_load();
        } else {
            let slow = self.gc_load_barrier_slow;
            portable_asm::emit_gc_load_barrier(self, slow);
        }
    }

    /// Store the reference in `value` into `object`'s slot at `offset`.
    fn emit_store_heap_field(&mut self, object: VarSlot, offset: i32, value: VarSlot) {
        self.load_var_slot(Reg::Rsi, value);
        self.load_var_slot(Reg::Rdi, object);
        if offset != 0 {
            self.asm.add_reg_imm32(Reg::Rdi, offset);
        }
        self.emit_gc_store_pointer_call();
    }

    /// Allocate a pointer record holding `slots` in order; Rax = the record.
    pub(super) fn emit_heap_record_from_slots(&mut self, slots: &[VarSlot]) {
        self.push_scope();
        // A record without fields still needs a payload to be an object.
        let bytes = (slots.len().max(1) * 8) as u64;
        portable_asm::emit_gc_alloc_object(self, self.gc_alloc, bytes, BuiltinShape::PointerRecord);
        // Storing never reaches the collector, so the new object needs no
        // root until the caller keeps it.
        let object = self.allocate_unrooted_anonymous_slot(NativeValue::HeapPointer);
        self.store_var_slot(object, Reg::Rax);
        for (index, slot) in slots.iter().enumerate() {
            self.emit_store_heap_field(object, (index * 8) as i32, *slot);
        }
        self.load_var_slot(Reg::Rax, object);
        self.pop_scope();
    }

    /// A rooted temporary holding the reference in Rax.
    pub(super) fn spill_heap_reference(&mut self) -> VarSlot {
        let slot = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.store_var_slot(slot, Reg::Rax);
        slot
    }

    /// Turn the just-compiled `value` into the reference a heap slot holds
    /// and report its type. Rax = the reference (null for an empty list).
    pub(super) fn emit_to_heap(
        &mut self,
        value: NativeValue,
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        let scalar = match value {
            NativeValue::Int => Some(HeapType::Int),
            NativeValue::Bool => Some(HeapType::Bool),
            NativeValue::RuntimeDouble => Some(HeapType::Double),
            NativeValue::StaticDouble { bits } => {
                self.asm.mov_imm64(Reg::Rax, bits);
                Some(HeapType::Double)
            }
            _ => None,
        };
        if let Some(ty) = scalar {
            portable_asm::emit_gc_box_scalar(self, self.gc_alloc);
            return Ok(self.intern_heap_type(ty));
        }
        match value {
            NativeValue::Heap { ty } => Ok(ty),
            NativeValue::Null => {
                self.asm.mov_imm64(Reg::Rax, 0);
                let unknown = self.intern_heap_type(HeapType::Unknown);
                Ok(self.intern_heap_type(HeapType::Nullable(unknown)))
            }
            NativeValue::StaticSet { label } => {
                let elements = self.static_sets[label.0].elements.clone();
                let ty = self.emit_static_values_to_heap_list(&elements, span)?;
                Ok(self.heap_set_of(ty))
            }
            NativeValue::StaticMap { label } => {
                let entries = self.static_maps[label.0].entries.clone();
                self.emit_static_map_to_heap(&entries, span)
            }
            NativeValue::HeapPointer => {
                let shape = self.pending_enum_shape.take();
                Ok(self.intern_heap_type(HeapType::Enum(shape)))
            }
            NativeValue::HeapString
            | NativeValue::StaticString { .. }
            | NativeValue::RuntimeString { .. } => {
                self.emit_heap_string_concat_fragment(value, span, "native heap string", false)?;
                Ok(self.intern_heap_type(HeapType::Str))
            }
            NativeValue::StaticIntList { label, len } => {
                Ok(self.emit_static_int_list_to_heap(label, len))
            }
            NativeValue::StaticList { label } => {
                let elements = self.static_lists[label.0].elements.clone();
                let ty = self.emit_static_values_to_heap_list(&elements, span)?;
                Ok(self.heap_list_of(ty))
            }
            NativeValue::RuntimeList { label }
                if self.runtime_list_kind(label) != RuntimeListKind::Map =>
            {
                let elements = self.runtime_list_elements(label).unwrap_or_default();
                self.push_scope();
                let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let mut element_ty = self.intern_heap_type(HeapType::Unknown);
                for (index, element) in elements.into_iter().enumerate().rev() {
                    let skip = self.begin_runtime_list_dynamic_index_guard(label, index);
                    let value = self.emit_compiled_literal_value(element);
                    let ty = self.emit_to_heap(value, span)?;
                    element_ty = self.unify_heap_types_or(
                        element_ty,
                        ty,
                        span,
                        "a run-time list whose elements are laid out differently",
                    )?;
                    self.emit_push_front(rest);
                    self.end_runtime_list_dynamic_index_guard(skip);
                }
                self.load_var_slot(Reg::Rax, rest);
                self.pop_scope();
                if self.runtime_list_kind(label) == RuntimeListKind::Set {
                    // The fixed form may hold an element more than once.
                    self.emit_heap_list_to_set(element_ty);
                    return Ok(self.heap_set_of(element_ty));
                }
                Ok(self.heap_list_of(element_ty))
            }
            NativeValue::RuntimeLinesList { data, len } => {
                self.emit_lines_to_heap_list(data, len);
                let element = self.intern_heap_type(HeapType::Str);
                Ok(self.heap_list_of(element))
            }
            NativeValue::StaticRecord { label } => {
                let record = self.static_records[label.0].clone();
                let fields = record
                    .fields
                    .into_iter()
                    .map(|(name, value)| (name, RuntimeRecordField::Static(value)))
                    .collect();
                self.emit_record_fields_to_heap(record.name, fields, span)
            }
            NativeValue::RuntimeRecord { label } => {
                let record = self.runtime_records[label.0].clone();
                self.emit_record_fields_to_heap(record.name, record.fields, span)
            }
            NativeValue::StaticLambda { .. } | NativeValue::BuiltinFunction { .. } => {
                self.emit_closure_to_heap(value, span)
            }
            _ => Err(unsupported(
                span,
                "a value of this type inside a list or record built at run time",
            )),
        }
    }

    /// Rax = a list of the constants in `elements`; their type.
    fn emit_static_values_to_heap_list(
        &mut self,
        elements: &[StaticValue],
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        self.push_scope();
        let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let mut element_ty = self.intern_heap_type(HeapType::Unknown);
        for element in elements.iter().rev() {
            let value = self.emit_static_value(element);
            let ty = self.emit_to_heap(value, span)?;
            element_ty = self.unify_heap_types_or(
                element_ty,
                ty,
                span,
                "a run-time list whose elements are laid out differently",
            )?;
            self.emit_push_front(rest);
        }
        self.load_var_slot(Reg::Rax, rest);
        self.pop_scope();
        Ok(element_ty)
    }

    /// Rax = a map of the constants in `entries`, whose keys are distinct;
    /// its type.
    fn emit_static_map_to_heap(
        &mut self,
        entries: &[(StaticValue, StaticValue)],
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        let unknown = self.intern_heap_type(HeapType::Unknown);
        let mut types = [unknown, unknown];
        self.push_scope();
        let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        for (key, value) in entries.iter().rev() {
            self.push_scope();
            let mut slots = Vec::with_capacity(2);
            for (half, ty) in [key, value].into_iter().zip(&mut types) {
                let compiled = self.emit_static_value(half);
                let half_ty = self.emit_to_heap(compiled, span)?;
                *ty = self.unify_heap_types_or(
                    *ty,
                    half_ty,
                    span,
                    "a run-time map whose entries are laid out differently",
                )?;
                slots.push(self.spill_heap_reference());
            }
            self.emit_heap_record_from_slots(&slots);
            self.pop_scope();
            self.emit_push_front(rest);
        }
        self.load_var_slot(Reg::Rax, rest);
        self.pop_scope();
        Ok(self.heap_map_of(types[0], types[1]))
    }

    fn emit_closure_to_heap(
        &mut self,
        value: NativeValue,
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        self.push_scope();
        let mut arguments = LiftedArguments {
            outlives_call: true,
            ..LiftedArguments::default()
        };
        let callable = self.lift_callable(value, &mut arguments, span)?;
        let mut captures = Vec::with_capacity(arguments.list.len());
        let mut slots = Vec::with_capacity(arguments.list.len());
        for argument in arguments.list {
            self.load_var_slot(Reg::Rax, argument.slot);
            self.pending_enum_shape = self.enum_shapes.get(&argument.slot.id).cloned();
            let ty = self.emit_to_heap(argument.slot.value, span)?;
            captures.push((argument.param, ty));
            slots.push(self.spill_heap_reference());
        }
        self.emit_heap_record_from_slots(&slots);
        self.pop_scope();
        Ok(self.intern_heap_type(HeapType::Closure { callable, captures }))
    }

    /// Rax = a stored closure; the function it is, with its captures in
    /// slots of the current scope.
    fn emit_closure_from_heap(
        &mut self,
        callable: &LiftedCallable,
        captures: Vec<(String, HeapTypeId)>,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let closure = self.spill_heap_reference();
        for (index, (param, ty)) in captures.into_iter().enumerate() {
            self.load_var_slot(Reg::Rax, closure);
            self.emit_load_heap_field((index * 8) as i32);
            let value = self.emit_from_heap(ty, span)?;
            let slot = self.allocate_slot(param, value);
            self.store_var_slot(slot, Reg::Rax);
        }
        Ok(self.rebuild_callable(callable))
    }

    fn emit_record_fields_to_heap(
        &mut self,
        name: String,
        fields: Vec<(String, RuntimeRecordField)>,
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        self.push_scope();
        let mut slots = Vec::with_capacity(fields.len());
        let mut types = Vec::with_capacity(fields.len());
        for (field, value) in fields {
            let value = match value {
                RuntimeRecordField::Static(value) => self.emit_static_value(&value),
                RuntimeRecordField::Runtime(value) => value,
                RuntimeRecordField::Scalar { value, slot } => {
                    self.asm.mov_data_addr(Reg::R10, slot);
                    self.asm.load_ptr_disp32(Reg::Rax, Reg::R10, 0);
                    value
                }
            };
            types.push((field, self.emit_to_heap(value, span)?));
            slots.push(self.spill_heap_reference());
        }
        self.emit_heap_record_from_slots(&slots);
        self.pop_scope();
        self.heap_record_type(name, types, span)
    }

    /// The type of a record built from `fields`: its declaration when it has
    /// one, so records of one type from different places agree.
    fn heap_record_type(
        &self,
        name: String,
        fields: Vec<(String, HeapTypeId)>,
        span: Span,
    ) -> Result<HeapTypeId, Diagnostic> {
        let built = self.intern_heap_type(HeapType::Record {
            name: name.clone(),
            fields,
        });
        match self.heap_type_from_annotation(&name) {
            Some(declared) if !name.is_empty() => self.unify_heap_types_or(
                declared,
                built,
                span,
                "a record field laid out differently from its declaration",
            ),
            _ => Ok(built),
        }
    }

    /// `rest = cons(Rax, rest)`, where Rax is an element reference.
    fn emit_push_front(&mut self, rest: VarSlot) {
        self.push_scope();
        let element = self.spill_heap_reference();
        self.emit_heap_record_from_slots(&[element, rest]);
        self.pop_scope();
        self.store_var_slot(rest, Reg::Rax);
    }

    /// Append the element reference in Rax to the list `first`..`last`.
    pub(super) fn emit_push_back(&mut self, first: VarSlot, last: VarSlot) {
        self.push_scope();
        let element = self.spill_heap_reference();
        let nothing = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        self.emit_heap_record_from_slots(&[element, nothing]);
        let cell = self.spill_heap_reference();
        let started = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.load_var_slot(Reg::Rax, last);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, started);
        self.load_var_slot(Reg::Rax, cell);
        self.store_var_slot(first, Reg::Rax);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(started);
        self.emit_store_heap_field(last, 8, cell);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, cell);
        self.store_var_slot(last, Reg::Rax);
        self.pop_scope();
    }

    fn emit_static_int_list_to_heap(&mut self, label: DataLabel, len: usize) -> HeapTypeId {
        if len == 0 {
            self.asm.mov_imm64(Reg::Rax, 0);
            let unknown = self.intern_heap_type(HeapType::Unknown);
            return self.heap_list_of(unknown);
        }
        self.push_scope();
        let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let index = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, len as u64);
        self.store_var_slot(index, Reg::Rax);
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.load_var_slot(Reg::Rax, index);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.asm.dec_reg(Reg::Rax);
        self.store_var_slot(index, Reg::Rax);
        self.asm.shl_reg_imm8(Reg::Rax, 3);
        self.asm.mov_data_addr(Reg::R10, label);
        self.asm.add_reg_reg(Reg::Rax, Reg::R10);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
        portable_asm::emit_gc_box_scalar(self, self.gc_alloc);
        self.emit_push_front(rest);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, rest);
        self.pop_scope();
        let element = self.intern_heap_type(HeapType::Int);
        self.heap_list_of(element)
    }

    /// Split a newline-joined buffer into a list of heap strings.
    fn emit_lines_to_heap_list(&mut self, data: DataLabel, len: DataLabel) {
        self.push_scope();
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let cursor = self.allocate_anonymous_slot(NativeValue::Int);
        let start = self.allocate_anonymous_slot(NativeValue::Int);
        let count = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.store_var_slot(cursor, Reg::Rax);
        let again = self.asm.create_text_label();
        let scan = self.asm.create_text_label();
        let found = self.asm.create_text_label();
        let split = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.load_var_slot(Reg::R9, cursor);
        self.emit_load_native_string_len(Reg::Rdx, NativeStringLen::Runtime(len));
        self.asm.cmp_reg_reg(Reg::R9, Reg::Rdx);
        self.asm.jcc_label(Condition::GreaterEqual, done);
        self.store_var_slot(start, Reg::R9);
        self.asm.mov_data_addr(Reg::Rsi, data);
        self.asm.mov_reg_reg(Reg::R8, Reg::R9);
        self.asm.bind_text_label(scan);
        self.asm.cmp_reg_reg(Reg::R8, Reg::Rdx);
        self.asm.jcc_label(Condition::Equal, found);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::Rax, b'\n' as i8);
        self.asm.jcc_label(Condition::Equal, found);
        self.asm.inc_reg(Reg::R8);
        self.asm.jmp_label(scan);
        self.asm.bind_text_label(found);
        self.asm.mov_reg_reg(Reg::Rax, Reg::R8);
        self.asm.sub_reg_reg(Reg::Rax, Reg::R9);
        self.store_var_slot(count, Reg::Rax);
        self.asm.cmp_reg_reg(Reg::R8, Reg::Rdx);
        self.asm.jcc_label(Condition::Equal, split);
        self.asm.inc_reg(Reg::R8);
        self.asm.bind_text_label(split);
        self.store_var_slot(cursor, Reg::R8);
        self.load_var_slot(Reg::Rax, count);
        self.emit_alloc_heap_string_of_rax_bytes();
        self.load_var_slot(Reg::Rcx, count);
        self.asm.mov_data_addr(Reg::Rsi, data);
        self.load_var_slot(Reg::R9, start);
        self.asm.add_reg_reg(Reg::Rsi, Reg::R9);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rdi, 8);
        self.asm.rep_movsb();
        self.emit_push_back(first, last);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, first);
        self.pop_scope();
    }

    /// Rax = a byte count; allocate a heap string of that length with its
    /// header filled in and its bytes unwritten. Rax = the string.
    fn emit_alloc_heap_string_of_rax_bytes(&mut self) {
        self.asm.push_reg(Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rdi, 8 + 7);
        self.asm.and_reg_imm32(Reg::Rdi, -8);
        portable_asm::emit_gc_alloc_dynamic(self, self.gc_alloc, BuiltinShape::RawBytes);
        self.asm.pop_reg(Reg::Rcx);
        self.asm.store_ptr_disp32(Reg::Rax, 0, Reg::Rcx);
    }

    /// Rax = a reference read out of a heap slot of type `ty`; turn it into
    /// the value it stands for.
    pub(super) fn emit_from_heap(
        &mut self,
        ty: HeapTypeId,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.pending_enum_shape = None;
        let scalar = match self.heap_type(ty) {
            HeapType::Int => Some(NativeValue::Int),
            HeapType::Bool => Some(NativeValue::Bool),
            HeapType::Double => Some(NativeValue::RuntimeDouble),
            _ => None,
        };
        if let Some(value) = scalar {
            self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
            return Ok(value);
        }
        match self.heap_type(ty) {
            HeapType::Str => Ok(NativeValue::HeapString),
            HeapType::Enum(shape) => {
                self.pending_enum_shape = shape;
                Ok(NativeValue::HeapPointer)
            }
            HeapType::List(_)
            | HeapType::Map(..)
            | HeapType::Set(_)
            | HeapType::Nullable(_)
            | HeapType::Record { .. }
            | HeapType::Named(_) => Ok(NativeValue::Heap { ty }),
            HeapType::Closure { callable, captures } => {
                self.emit_closure_from_heap(&callable, captures, span)
            }
            _ => Err(unsupported(
                span,
                "reading an element of a list whose element type is not known here",
            )),
        }
    }

    /// Convert `value` for a place that holds `expected`.
    pub(super) fn emit_to_heap_expected(
        &mut self,
        value: NativeValue,
        expected: HeapTypeId,
        span: Span,
    ) -> Result<(), Diagnostic> {
        const OTHER: &str = "a list or record laid out differently from its declared type";
        let mut value = value;
        if let NativeValue::Heap { ty } = value
            && self.heap_type_loses_null(expected, ty, 0)
        {
            value = self.emit_unwrap_nullable(value, span)?;
        }
        let actual = self.emit_to_heap(value, span)?;
        if self.heap_type_loses_null(expected, actual, 0) {
            return Err(unsupported(span, OTHER));
        }
        self.unify_heap_types_or(expected, actual, span, OTHER)
            .map(|_| ())
    }

    /// Bind the value in Rax to a fresh name and return a reference to it.
    fn bind_heap_temp(&mut self, value: NativeValue, span: Span) -> Expr {
        self.generic_enum_counter += 1;
        let name = format!("__heap_temp{}", self.generic_enum_counter);
        self.bind_value(&name, value);
        en_ident(&name, span)
    }

    fn bind_value(&mut self, name: &str, value: NativeValue) {
        if value_lives_in_rax(value) {
            let slot = self.allocate_slot(name.to_string(), value);
            self.store_var_slot(slot, Reg::Rax);
        } else {
            self.bind_constant(name.to_string(), value);
        }
    }

    /// Run `f` on a heap value that was compiled before its type was known,
    /// through a name for it.
    pub(super) fn with_heap_temp(
        &mut self,
        value: NativeValue,
        span: Span,
        f: impl FnOnce(&mut Self, &Expr) -> Result<NativeValue, Diagnostic>,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let name = self.bind_heap_temp(value, span);
        let result = f(self, &name)?;
        self.pop_scope();
        Ok(result)
    }

    /// The function argument of `map` and friends as something that can be
    /// called repeatedly: a lambda or a name stays as it is, anything else
    /// is evaluated once.
    fn heap_callable(&mut self, callable: &Expr, span: Span) -> Result<Expr, Diagnostic> {
        if matches!(callable, Expr::Lambda { .. } | Expr::Identifier { .. }) {
            return Ok(callable.clone());
        }
        let value = self.compile_expr(callable)?;
        if !matches!(
            value,
            NativeValue::StaticLambda { .. } | NativeValue::BuiltinFunction { .. }
        ) {
            return Err(unsupported(span, "calling this value over a run-time list"));
        }
        Ok(self.bind_heap_temp(value, span))
    }

    // ----- loops -----

    /// Run `body` for each cell of the list in `list`, with Rax = the
    /// element reference. `list` is consumed.
    fn emit_heap_list_loop(
        &mut self,
        list: VarSlot,
        assigned: &HashSet<String>,
        body: impl FnOnce(&mut Self) -> Result<(), Diagnostic>,
    ) -> Result<(), Diagnostic> {
        let saved_static_scopes = self.static_scopes.clone();
        self.static_scopes = vec![HashMap::new(); saved_static_scopes.len()];
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.emit_mutator_poll();
        self.load_var_slot(Reg::Rax, list);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(0);
        // The body runs any number of times, so an assignment in it is not
        // one a surrounding `if` could merge.
        let saved_mergeable = std::mem::take(&mut self.mergeable_dynamic_branch_depth);
        self.dynamic_control_depth += 1;
        self.push_scope();
        self.loop_body_scope_base_offsets
            .push(self.next_stack_offset);
        let result = body(self);
        self.loop_body_scope_base_offsets.pop();
        self.pop_scope();
        self.dynamic_control_depth -= 1;
        self.mergeable_dynamic_branch_depth = saved_mergeable;
        result?;
        self.load_var_slot(Reg::Rax, list);
        self.emit_load_heap_field(8);
        self.store_var_slot(list, Reg::Rax);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.static_scopes = saved_static_scopes;
        for name in assigned {
            self.remove_static_value(name);
        }
        Ok(())
    }

    /// Compile a loop, and again as long as its body finds out more about
    /// the type of a binding from outside it: the first turn is compiled
    /// before what a later turn reads has been seen.
    pub(super) fn compile_until_types_settle(
        &mut self,
        mut emit_loop: impl FnMut(&mut Self) -> Result<(), Diagnostic>,
    ) -> Result<(), Diagnostic> {
        let outer_slots = self.next_var_slot_id;
        loop {
            let checkpoint = self.checkpoint();
            let before = self.heap_slot_types.clone();
            let result = emit_loop(self);
            let settled = self
                .heap_slot_types
                .iter()
                .all(|(id, ty)| *id >= outer_slots || before.get(id) == Some(ty));
            if settled {
                return result;
            }
            self.rollback(checkpoint);
        }
    }

    /// The form a `mutable` binding starts in when a loop or branch assigns
    /// it later: one that can take whatever is computed then. A list the
    /// heap cannot hold keeps the form it has.
    pub(super) fn emit_growable(
        &mut self,
        value: NativeValue,
        annotation: Option<&TypeAnnotation>,
        span: Span,
    ) -> NativeValue {
        if let NativeValue::StaticDouble { bits } = value {
            self.asm.mov_imm64(Reg::Rax, bits);
            return NativeValue::RuntimeDouble;
        }
        if !matches!(
            value,
            NativeValue::StaticIntList { .. }
                | NativeValue::StaticList { .. }
                | NativeValue::RuntimeList { .. }
                | NativeValue::RuntimeLinesList { .. }
                | NativeValue::StaticMap { .. }
                | NativeValue::StaticSet { .. }
        ) {
            return value;
        }
        let annotated = match annotation {
            Some(annotation) => match self.heap_collection_type_from_annotation(&annotation.text) {
                Some(ty) => Some(ty),
                None => return value,
            },
            None => None,
        };
        let checkpoint = self.checkpoint();
        match self.emit_to_heap(value, span) {
            Ok(ty) => {
                let ty = annotated
                    .and_then(|annotated| self.unify_heap_types(annotated, ty))
                    .unwrap_or(ty);
                NativeValue::Heap { ty }
            }
            Err(_) => {
                self.rollback(checkpoint);
                value
            }
        }
    }

    /// Compile `list` as a heap list into a rooted slot; the element type.
    fn compile_heap_list_slot(
        &mut self,
        list: &Expr,
        span: Span,
    ) -> Result<(VarSlot, HeapTypeId), Diagnostic> {
        let value = self.compile_expr(list)?;
        let ty = self.emit_to_heap(value, span)?;
        let element = self
            .heap_chain_element(ty)
            .ok_or_else(|| unsupported(span, "a list operation on this value"))?;
        Ok((self.spill_heap_reference(), element))
    }

    pub(super) fn compile_heap_map(
        &mut self,
        list: &Expr,
        mapper: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, element) = self.compile_heap_list_slot(list, span)?;
        let mapper = self.heap_callable(mapper, span)?;
        let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let mut mapped = self.intern_heap_type(HeapType::Unknown);
        if element != mapped {
            let assigned = assigned_names_in_expr(&mapper);
            let mapped = &mut mapped;
            self.compile_until_types_settle(|this| {
                this.emit_heap_list_loop(source, &assigned, |this| {
                    let value = this.emit_from_heap(element, span)?;
                    let argument = this.bind_heap_temp(value, span);
                    let value = this.compile_call(&mapper, &[argument], span)?;
                    *mapped = this.emit_to_heap(value, span)?;
                    this.emit_push_back(first, last);
                    Ok(())
                })
            })?;
        }
        self.load_var_slot(Reg::Rax, first);
        self.pop_scope();
        let ty = self.heap_list_of(mapped);
        Ok(NativeValue::Heap { ty })
    }

    /// The form an accumulator takes while a loop runs: a value that lives in
    /// one rooted slot, whatever representation it started in.
    fn emit_loop_value(
        &mut self,
        value: NativeValue,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        match value {
            NativeValue::StaticDouble { .. } => self.materialize_runtime_double(value, span),
            NativeValue::StaticString { .. } | NativeValue::RuntimeString { .. } => {
                self.emit_heap_string_concat_fragment(value, span, "native heap string", false)?;
                Ok(NativeValue::HeapString)
            }
            value if value_lives_in_rax(value) => Ok(value),
            NativeValue::Unit => Ok(NativeValue::Unit),
            _ => {
                let ty = self.emit_to_heap(value, span)?;
                Ok(NativeValue::Heap { ty })
            }
        }
    }

    pub(super) fn compile_heap_fold_left(
        &mut self,
        list: &Expr,
        initial: &Expr,
        reducer: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, element) = self.compile_heap_list_slot(list, span)?;
        let initial = self.compile_expr(initial)?;
        let mut kind = self.emit_loop_value(initial, span)?;
        let mut shape = self.pending_enum_shape.clone();
        if kind == NativeValue::Unit {
            return Err(unsupported(span, "foldLeft with a unit accumulator"));
        }
        let accumulator = self.allocate_anonymous_slot(kind);
        self.store_var_slot(accumulator, Reg::Rax);
        let reducer = self.heap_callable(reducer, span)?;
        if !matches!(self.heap_type(element), HeapType::Unknown) {
            let assigned = assigned_names_in_expr(&reducer);
            // `[]` or `None` as the initial value does not say what the
            // accumulator holds; the reducer's result does. Compile the loop
            // again with what the first attempt found.
            loop {
                let checkpoint = self.checkpoint();
                let mut next_kind = kind;
                let mut next_shape = shape.clone();
                self.emit_heap_list_loop(source, &assigned, |this| {
                    let value = this.emit_from_heap(element, span)?;
                    let item = this.bind_heap_temp(value, span);
                    this.load_var_slot(Reg::Rax, accumulator);
                    this.pending_enum_shape = shape.clone();
                    let so_far = this.bind_heap_temp(kind, span);
                    let value = this.compile_call(&reducer, &[so_far, item], span)?;
                    let value = this.emit_loop_value(value, span)?;
                    let result_shape = this.pending_enum_shape.take();
                    next_shape = this.merge_enum_shapes(shape.clone(), result_shape);
                    next_kind = this.join_loop_values(kind, value).ok_or_else(|| {
                        unsupported(span, "foldLeft whose accumulator changes representation")
                    })?;
                    this.store_var_slot(accumulator, Reg::Rax);
                    Ok(())
                })?;
                if next_kind == kind && next_shape == shape {
                    break;
                }
                self.rollback(checkpoint);
                kind = next_kind;
                shape = next_shape;
            }
        }
        self.load_var_slot(Reg::Rax, accumulator);
        self.pop_scope();
        self.pending_enum_shape = shape;
        Ok(kind)
    }

    /// The kind that covers both `a` and `b`, two loop values.
    pub(super) fn join_loop_values(&self, a: NativeValue, b: NativeValue) -> Option<NativeValue> {
        match (a, b) {
            (NativeValue::Heap { ty: a }, NativeValue::Heap { ty: b }) => self
                .unify_heap_types(a, b)
                .map(|ty| NativeValue::Heap { ty }),
            _ => (a == b).then_some(a),
        }
    }

    pub(super) fn compile_heap_foreach(
        &mut self,
        binding: &str,
        list: NativeValue,
        body: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let thread_aliases = self.current_thread_aliases();
        if expr_contains_thread_call(body, &thread_aliases) {
            return Err(unsupported(
                span,
                "native foreach over a run-time list with thread body",
            ));
        }
        self.push_scope();
        let ty = self.emit_to_heap(list, span)?;
        let element = self
            .heap_list_element(ty)
            .ok_or_else(|| unsupported(span, "native foreach over this value"))?;
        let source = self.spill_heap_reference();
        if !matches!(self.heap_type(element), HeapType::Unknown) {
            let assigned = assigned_names_in_expr(body);
            self.materialize_assigned_runtime_list_storage_with_growth_and_body(
                &assigned,
                64,
                Some(body),
                span,
            )?;
            self.compile_until_types_settle(|this| {
                this.emit_heap_list_loop(source, &assigned, |this| {
                    let value = this.emit_from_heap(element, span)?;
                    this.bind_value(binding, value);
                    this.compile_expr(body).map(|_| ())
                })
            })?;
        }
        self.pop_scope();
        Ok(NativeValue::Unit)
    }

    // ----- the list builtins -----

    pub(super) fn compile_heap_size(
        &mut self,
        list: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, _) = self.compile_heap_list_slot(list, span)?;
        let count = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.store_var_slot(count, Reg::Rax);
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.emit_mutator_poll();
        self.load_var_slot(Reg::Rax, source);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(8);
        self.store_var_slot(source, Reg::Rax);
        self.load_var_slot(Reg::Rax, count);
        self.asm.inc_reg(Reg::Rax);
        self.store_var_slot(count, Reg::Rax);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, count);
        self.pop_scope();
        Ok(NativeValue::Int)
    }

    pub(super) fn compile_heap_is_empty(
        &mut self,
        list: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, _) = self.compile_heap_list_slot(list, span)?;
        self.load_var_slot(Reg::Rax, source);
        self.pop_scope();
        self.emit_test_rax_zero();
        self.asm.setcc_al(Condition::Equal);
        self.asm.movzx_rax_al();
        Ok(NativeValue::Bool)
    }

    pub(super) fn compile_heap_head(
        &mut self,
        list: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let predicted = self.heap_yield(list);
        let value = self.compile_expr(list)?;
        let ty = self.emit_to_heap(value, span)?;
        // A call that folded to `[]` while compiling lost its element type.
        let ty = predicted
            .and_then(|predicted| self.unify_heap_types(predicted, ty))
            .unwrap_or(ty);
        let element = self
            .heap_list_element(ty)
            .ok_or_else(|| unsupported(span, "native head for this value type"))?;
        let present = self.asm.create_text_label();
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, present);
        self.emit_head_empty(span);
        self.asm.bind_text_label(present);
        self.emit_load_heap_field(0);
        self.emit_from_heap(element, span)
    }

    pub(super) fn compile_heap_tail(
        &mut self,
        list: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let value = self.compile_expr(list)?;
        let ty = self.emit_to_heap(value, span)?;
        if self.heap_list_element(ty).is_none() {
            return Err(unsupported(span, "native tail for this value type"));
        }
        // `tail([])` is `[]`, as it is for the other list representations.
        let empty = self.asm.create_text_label();
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, empty);
        self.emit_load_heap_field(8);
        self.asm.bind_text_label(empty);
        Ok(NativeValue::Heap { ty })
    }

    pub(super) fn compile_heap_cons(
        &mut self,
        head: &Expr,
        tail: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let value = self.compile_expr(head)?;
        let head_ty = self.emit_to_heap(value, span)?;
        let head = self.spill_heap_reference();
        let value = self.compile_expr(tail)?;
        let tail_ty = self.emit_to_heap(value, span)?;
        let tail = self.spill_heap_reference();
        self.emit_heap_record_from_slots(&[head, tail]);
        self.pop_scope();
        let built = self.heap_list_of(head_ty);
        let ty = self.unify_heap_types_or(
            tail_ty,
            built,
            span,
            "cons onto a list whose elements are laid out differently",
        )?;
        Ok(NativeValue::Heap { ty })
    }

    pub(super) fn compile_heap_list_literal(
        &mut self,
        elements: &[Expr],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let mut element_ty = self.intern_heap_type(HeapType::Unknown);
        let mut slots = Vec::with_capacity(elements.len());
        for element in elements {
            let value = self.compile_expr(element)?;
            let ty = self.emit_to_heap(value, span)?;
            element_ty = self.unify_heap_types_or(
                element_ty,
                ty,
                span,
                "a run-time list whose elements are laid out differently",
            )?;
            slots.push(self.spill_heap_reference());
        }
        let rest = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        for slot in slots.into_iter().rev() {
            self.emit_heap_record_from_slots(&[slot, rest]);
            self.store_var_slot(rest, Reg::Rax);
        }
        self.load_var_slot(Reg::Rax, rest);
        self.pop_scope();
        let ty = self.heap_list_of(element_ty);
        Ok(NativeValue::Heap { ty })
    }

    /// A record with a field only the heap can hold.
    pub(super) fn compile_heap_record(
        &mut self,
        name: &str,
        fields: &[(String, &Expr)],
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let mut slots = Vec::with_capacity(fields.len());
        let mut types = Vec::with_capacity(fields.len());
        for (field, value) in fields {
            let value = self.compile_expr(value)?;
            types.push((field.clone(), self.emit_to_heap(value, span)?));
            slots.push(self.spill_heap_reference());
        }
        self.emit_heap_record_from_slots(&slots);
        self.pop_scope();
        let ty = self.heap_record_type(name.to_string(), types, span)?;
        Ok(NativeValue::Heap { ty })
    }

    /// Rax = a heap value of type `ty`; read one of its fields.
    pub(super) fn emit_heap_field_access(
        &mut self,
        ty: HeapTypeId,
        field: &str,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        if let HeapType::Nullable(inner) = self.heap_type(ty)
            && self.heap_record_fields(inner).is_some()
        {
            self.emit_unwrap_nullable(NativeValue::Heap { ty }, span)?;
            return self.emit_heap_field_access(inner, field, span);
        }
        let Some((_, fields)) = self.heap_record_fields(ty) else {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "no field `{field}` here; if `{field}` is a method, call it as `{field}()`"
                ),
            ));
        };
        let Some(index) = fields.iter().position(|(name, _)| name == field) else {
            return Err(Diagnostic::compile(
                span,
                format!("record has no field `{field}`"),
            ));
        };
        self.emit_load_heap_field((index * 8) as i32);
        self.emit_from_heap(fields[index].1, span)
    }

    pub(super) fn compile_heap_contains(
        &mut self,
        list: &Expr,
        needle: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, element) = self.compile_heap_list_slot(list, span)?;
        let value = self.compile_expr(needle)?;
        let needle_ty = self.emit_to_heap(value, span)?;
        let needle = self.spill_heap_reference();
        let element = self.unify_heap_types_or(
            element,
            needle_ty,
            span,
            "contains for a value of another type than the list's elements",
        )?;
        let found = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.store_var_slot(found, Reg::Rax);
        let done = self.asm.create_text_label();
        let again = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.emit_mutator_poll();
        self.load_var_slot(Reg::Rax, source);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(0);
        self.push_scope();
        let item = self.spill_heap_reference();
        self.emit_heap_equal(element, item, needle, 0);
        self.pop_scope();
        self.store_var_slot(found, Reg::Rax);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, done);
        self.load_var_slot(Reg::Rax, source);
        self.emit_load_heap_field(8);
        self.store_var_slot(source, Reg::Rax);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        self.load_var_slot(Reg::Rax, found);
        self.pop_scope();
        Ok(NativeValue::Bool)
    }

    pub(super) fn compile_heap_join(
        &mut self,
        list: &Expr,
        separator: &Expr,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        self.push_scope();
        let (source, element) = self.compile_heap_list_slot(list, span)?;
        if !matches!(self.heap_type(element), HeapType::Str | HeapType::Unknown) {
            return Err(unsupported(span, "native join over a list of non-strings"));
        }
        let value = self.compile_expr(separator)?;
        self.emit_heap_string_concat_fragment(value, span, "native join separator", false)?;
        let separator = self.spill_heap_reference();
        self.emit_heap_join(source, separator, span);
        self.pop_scope();
        Ok(NativeValue::HeapString)
    }

    /// Rax = the strings of `source` with `separator` between them. The
    /// length is summed first, so the result has no fixed capacity.
    fn emit_heap_join(&mut self, source: VarSlot, separator: VarSlot, span: Span) {
        self.push_scope();
        let cursor = self.allocate_anonymous_slot(NativeValue::HeapPointer);
        let total = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.store_var_slot(total, Reg::Rax);
        self.load_var_slot(Reg::Rax, source);
        self.store_var_slot(cursor, Reg::Rax);
        self.emit_join_walk(cursor, separator, |this| {
            this.asm.load_ptr_disp32(Reg::Rcx, Reg::Rax, 0);
            this.load_var_slot(Reg::Rax, total);
            this.asm.add_reg_reg(Reg::Rax, Reg::Rcx);
            this.store_var_slot(total, Reg::Rax);
        });
        self.load_var_slot(Reg::R8, total);
        self.emit_gc_string_length_check(span, "join", Reg::R8);
        self.load_var_slot(Reg::Rax, total);
        self.emit_alloc_heap_string_of_rax_bytes();
        let result = self.spill_heap_reference();
        let position = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 8);
        self.store_var_slot(position, Reg::Rax);
        self.load_var_slot(Reg::Rax, source);
        self.store_var_slot(cursor, Reg::Rax);
        self.emit_join_walk(cursor, separator, |this| {
            this.asm.mov_reg_reg(Reg::Rsi, Reg::Rax);
            this.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsi, 0);
            this.asm.add_reg_imm32(Reg::Rsi, 8);
            this.load_var_slot(Reg::Rdi, result);
            this.load_var_slot(Reg::Rax, position);
            this.asm.add_reg_reg(Reg::Rdi, Reg::Rax);
            this.asm.add_reg_reg(Reg::Rax, Reg::Rcx);
            this.store_var_slot(position, Reg::Rax);
            this.asm.rep_movsb();
        });
        self.load_var_slot(Reg::Rax, result);
        self.pop_scope();
    }

    /// Visit every string of `cursor` and the separators between them, with
    /// Rax = the string. `visit` must not allocate.
    fn emit_join_walk(
        &mut self,
        cursor: VarSlot,
        separator: VarSlot,
        mut visit: impl FnMut(&mut Self),
    ) {
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.load_var_slot(Reg::Rax, cursor);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(0);
        visit(self);
        self.load_var_slot(Reg::Rax, cursor);
        self.emit_load_heap_field(8);
        self.store_var_slot(cursor, Reg::Rax);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.load_var_slot(Reg::Rax, separator);
        visit(self);
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
    }

    // ----- equality and display -----

    /// Rax = whether the values in slots `a` and `b`, both of type `ty`, are
    /// equal. Lists are walked in a loop, so their length does not cost
    /// stack; Doubles compare as numbers rather than as bits.
    pub(super) fn emit_heap_equal(&mut self, ty: HeapTypeId, a: VarSlot, b: VarSlot, depth: usize) {
        match self.heap_type(ty) {
            HeapType::Double => {
                self.load_var_slot(Reg::Rax, a);
                self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
                self.load_var_slot(Reg::Rcx, b);
                self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rcx, 0);
                self.asm.movq_xmm_from_gpr(XmmReg::Xmm0, Reg::Rax);
                self.asm.movq_xmm_from_gpr(XmmReg::Xmm1, Reg::Rcx);
                self.asm.ucomisd(XmmReg::Xmm0, XmmReg::Xmm1);
                let done = self.asm.create_text_label();
                self.asm.mov_imm64(Reg::Rax, 0);
                self.asm.jcc_label(Condition::Parity, done);
                self.asm.setcc_al(Condition::Equal);
                self.asm.bind_text_label(done);
                self.asm.movzx_rax_al();
            }
            HeapType::List(_) | HeapType::Map(..) | HeapType::Set(_) => {
                let element = self.heap_chain_element(ty).expect("a chain has elements");
                self.push_scope();
                let left = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.load_var_slot(Reg::Rax, a);
                self.store_var_slot(left, Reg::Rax);
                let right = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.load_var_slot(Reg::Rax, b);
                self.store_var_slot(right, Reg::Rax);
                let left_item = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let right_item = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let again = self.asm.create_text_label();
                let ended = self.asm.create_text_label();
                let done = self.asm.create_text_label();
                self.asm.bind_text_label(again);
                self.emit_mutator_poll();
                self.load_var_slot(Reg::Rcx, right);
                self.load_var_slot(Reg::Rax, left);
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::Equal, ended);
                self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
                self.asm.jcc_label(Condition::Equal, ended);
                for (cursor, item) in [(left, left_item), (right, right_item)] {
                    self.load_var_slot(Reg::Rax, cursor);
                    self.emit_load_heap_field(0);
                    self.store_var_slot(item, Reg::Rax);
                    self.load_var_slot(Reg::Rax, cursor);
                    self.emit_load_heap_field(8);
                    self.store_var_slot(cursor, Reg::Rax);
                }
                self.emit_heap_equal(element, left_item, right_item, depth);
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::NotEqual, again);
                self.asm.jmp_label(done);
                self.asm.bind_text_label(ended);
                // At least one side is exhausted; equal when both are.
                self.asm.cmp_reg_reg(Reg::Rax, Reg::Rcx);
                self.asm.setcc_al(Condition::Equal);
                self.asm.movzx_rax_al();
                self.asm.bind_text_label(done);
                self.pop_scope();
            }
            HeapType::Record { .. } | HeapType::Named(_)
                if depth < MAX_RECORD_NESTING && self.heap_record_fields(ty).is_some() =>
            {
                let (_, fields) = self.heap_record_fields(ty).expect("fields were checked");
                self.push_scope();
                let left = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let right = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let done = self.asm.create_text_label();
                self.asm.mov_imm64(Reg::Rax, 1);
                for (index, (_, field)) in fields.into_iter().enumerate() {
                    for (from, to) in [(a, left), (b, right)] {
                        self.load_var_slot(Reg::Rax, from);
                        self.emit_load_heap_field((index * 8) as i32);
                        self.store_var_slot(to, Reg::Rax);
                    }
                    self.emit_heap_equal(field, left, right, depth + 1);
                    self.emit_test_rax_zero();
                    self.asm.jcc_label(Condition::Equal, done);
                }
                self.asm.bind_text_label(done);
                self.pop_scope();
            }
            HeapType::Nullable(_) | HeapType::Str => {
                // One null is enough to tell: they are equal when both are.
                let compare = self.asm.create_text_label();
                let null = self.asm.create_text_label();
                let done = self.asm.create_text_label();
                self.load_var_slot(Reg::Rcx, b);
                self.load_var_slot(Reg::Rax, a);
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::Equal, null);
                self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
                self.asm.jcc_label(Condition::NotEqual, compare);
                self.asm.bind_text_label(null);
                self.asm.cmp_reg_reg(Reg::Rax, Reg::Rcx);
                self.asm.setcc_al(Condition::Equal);
                self.asm.movzx_rax_al();
                self.asm.jmp_label(done);
                self.asm.bind_text_label(compare);
                if let HeapType::Nullable(inner) = self.heap_type(ty) {
                    self.emit_heap_equal(inner, a, b, depth);
                } else {
                    self.load_var_slot(Reg::Rdi, a);
                    self.load_var_slot(Reg::Rsi, b);
                    self.asm.call_label(self.gc_deep_equal);
                }
                self.asm.bind_text_label(done);
            }
            _ => {
                self.load_var_slot(Reg::Rdi, a);
                self.load_var_slot(Reg::Rsi, b);
                self.asm.call_label(self.gc_deep_equal);
            }
        }
    }

    /// `lhs == rhs` where one side is a heap list or record. Rax = Bool.
    pub(super) fn compile_heap_equality(
        &mut self,
        lhs: &Expr,
        rhs: &Expr,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.push_scope();
        let value = self.compile_expr(lhs)?;
        let lhs_ty = self.emit_to_heap(value, span)?;
        let left = self.spill_heap_reference();
        let value = self.compile_expr(rhs)?;
        let rhs_ty = self.emit_to_heap(value, span)?;
        let right = self.spill_heap_reference();
        let ty = self.unify_heap_types_or(
            lhs_ty,
            rhs_ty,
            span,
            "native equality for values with different types",
        )?;
        self.emit_heap_equal(ty, left, right, 0);
        self.pop_scope();
        Ok(())
    }

    /// Rax = a heap reference of type `ty`; replace it with its text as a
    /// heap string.
    pub(super) fn emit_heap_display(
        &mut self,
        ty: HeapTypeId,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.emit_heap_display_at(ty, span, 0)
    }

    pub(super) fn emit_heap_display_at(
        &mut self,
        ty: HeapTypeId,
        span: Span,
        depth: usize,
    ) -> Result<(), Diagnostic> {
        match self.heap_type(ty) {
            HeapType::Str | HeapType::Nullable(_) => {
                let null = self.asm.create_text_label();
                let done = self.asm.create_text_label();
                self.emit_test_rax_zero();
                self.asm.jcc_label(Condition::Equal, null);
                if let HeapType::Nullable(inner) = self.heap_type(ty) {
                    self.emit_heap_display_at(inner, span, depth)?;
                }
                self.asm.jmp_label(done);
                self.asm.bind_text_label(null);
                self.emit_static_text_to_heap_string("null");
                self.asm.bind_text_label(done);
                Ok(())
            }
            HeapType::Map(key, value) => self.emit_heap_map_display(key, value, span, depth),
            HeapType::Unknown => {
                // Only an empty list has elements of no known type, and it
                // has none to print.
                self.emit_static_text_to_heap_string("");
                Ok(())
            }
            HeapType::Int | HeapType::Bool | HeapType::Double => {
                self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
                let (data, offset) = self.heap_scalar_text_buffer();
                // The buffer reset uses scratch registers.
                self.asm.push_reg(Reg::Rax);
                self.emit_reset_runtime_buffer_offset_label(offset);
                self.asm.pop_reg(Reg::Rax);
                let message = "a printed scalar exceeds its buffer";
                match self.heap_type(ty) {
                    HeapType::Int => self.emit_append_i64_rax_to_runtime_buffer_offset_label(
                        data, offset, span, message,
                    ),
                    HeapType::Bool => self.emit_append_bool_rax_to_runtime_buffer_offset_label(
                        data, offset, span, message,
                    ),
                    _ => self.emit_append_whole_runtime_double_to_runtime_buffer_offset_label(
                        Precision::Double,
                        data,
                        offset,
                        span,
                        message,
                    ),
                }
                self.emit_runtime_string_to_heap_string(data, offset);
                Ok(())
            }
            HeapType::Mixed => Err(unsupported(
                span,
                "printing values that are laid out differently",
            )),
            HeapType::Closure { .. } => {
                self.emit_static_text_to_heap_string("<function>");
                Ok(())
            }
            HeapType::Enum(shape) => {
                let Some(shape) = shape else {
                    return Err(unsupported(
                        span,
                        "printing a heap value whose enum could not be named",
                    ));
                };
                let text = self.emit_enum_display_runtime_string(&shape, span)?;
                self.emit_heap_string_concat_fragment(text, span, "native enum display", false)
            }
            HeapType::List(element) | HeapType::Set(element) => {
                let open = match self.heap_type(ty) {
                    HeapType::Set(_) => ("%(", ")"),
                    _ => ("[", "]"),
                };
                self.push_scope();
                let source = self.spill_heap_reference();
                let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                self.emit_heap_list_loop(source, &HashSet::new(), |this| {
                    this.emit_heap_display_at(element, span, depth)?;
                    this.emit_push_back(first, last);
                    Ok(())
                })?;
                self.emit_joined_with_brackets(first, open.0, open.1, span);
                self.pop_scope();
                Ok(())
            }
            HeapType::Record { .. } | HeapType::Named(_) => {
                let Some((name, fields)) = self
                    .heap_record_fields(ty)
                    .filter(|_| depth < MAX_RECORD_NESTING)
                else {
                    return Err(unsupported(span, "printing a record that contains itself"));
                };
                self.push_scope();
                let record = self.spill_heap_reference();
                let first = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                let last = self.allocate_anonymous_slot(NativeValue::HeapPointer);
                for (index, (_, field)) in fields.into_iter().enumerate() {
                    self.load_var_slot(Reg::Rax, record);
                    self.emit_load_heap_field((index * 8) as i32);
                    self.emit_heap_display_at(field, span, depth + 1)?;
                    self.emit_push_back(first, last);
                }
                self.emit_joined_with_brackets(first, &format!("#{name}("), ")", span);
                self.pop_scope();
                Ok(())
            }
        }
    }

    /// Rax = `open` + the strings of `list` separated by `, ` + `close`.
    pub(super) fn emit_joined_with_brackets(
        &mut self,
        list: VarSlot,
        open: &str,
        close: &str,
        span: Span,
    ) {
        self.push_scope();
        self.emit_static_text_to_heap_string(", ");
        let separator = self.spill_heap_reference();
        self.emit_heap_join(list, separator, span);
        let body = self.spill_heap_reference();
        self.emit_static_text_to_heap_string(open);
        let open = self.spill_heap_reference();
        self.emit_heap_string_concat_from_slots(open, body, span, "list display");
        self.store_var_slot(body, Reg::Rax);
        self.emit_static_text_to_heap_string(close);
        let close = self.spill_heap_reference();
        self.emit_heap_string_concat_from_slots(body, close, span, "list display");
        self.pop_scope();
    }

    pub(super) fn emit_static_text_to_heap_string(&mut self, text: &str) {
        let label = self.asm.data_label_with_bytes(text.as_bytes());
        self.emit_static_string_to_heap_string(label, text.len());
    }

    /// The buffer a scalar is formatted into on its way to a heap string,
    /// and the cell holding how much of it is filled.
    fn heap_scalar_text_buffer(&mut self) -> (DataLabel, DataLabel) {
        if let Some(buffer) = self.heap_scalar_text {
            return buffer;
        }
        let buffer = (
            self.asm.data_label_with_bytes(&[0; 512]),
            self.asm.data_label_with_i64s(&[0]),
        );
        self.heap_scalar_text = Some(buffer);
        buffer
    }

    // ----- back to the fixed representations -----

    /// Rax = a heap list of strings; copy it into a newline-joined buffer for
    /// the operations that read one.
    pub(super) fn emit_heap_list_to_lines(
        &mut self,
        ty: HeapTypeId,
        span: Span,
    ) -> Result<(DataLabel, DataLabel), Diagnostic> {
        let strings = self.heap_list_element(ty).is_some_and(|element| {
            matches!(self.heap_type(element), HeapType::Str | HeapType::Unknown)
        });
        if !strings {
            return Err(unsupported(
                span,
                "using this run-time list as a list of strings",
            ));
        }
        const OVERFLOW: &str = "a list of strings exceeds 65536 bytes";
        let NativeValue::RuntimeLinesList { data, len } = self.runtime_lines_list_scratch_value()
        else {
            unreachable!("runtime line-list scratch should be a runtime line list")
        };
        let newline = self.asm.data_label_with_bytes(b"\n");
        self.push_scope();
        let source = self.spill_heap_reference();
        let last_length = self.allocate_anonymous_slot(NativeValue::Int);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.store_var_slot(last_length, Reg::Rax);
        let offset = self.asm.data_label_with_i64s(&[0]);
        self.emit_reset_runtime_buffer_offset_label(offset);
        let newline = NativeStringRef {
            data: newline,
            len: NativeStringLen::Immediate(1),
        };
        let again = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        let terminated = self.asm.create_text_label();
        self.asm.bind_text_label(again);
        self.load_var_slot(Reg::Rax, source);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_load_heap_field(0);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rax, 0);
        self.store_var_slot(last_length, Reg::Rcx);
        self.emit_append_heap_string_to_runtime_buffer_offset_label(data, offset, span, OVERFLOW);
        self.load_var_slot(Reg::Rax, source);
        self.emit_load_heap_field(8);
        self.store_var_slot(source, Reg::Rax);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::Equal, done);
        self.emit_append_native_string_to_runtime_buffer_offset_label(
            data, offset, newline, span, OVERFLOW,
        );
        self.asm.jmp_label(again);
        self.asm.bind_text_label(done);
        // An empty last element is only visible as one more terminator.
        self.load_var_slot(Reg::Rax, last_length);
        self.emit_test_rax_zero();
        self.asm.jcc_label(Condition::NotEqual, terminated);
        self.emit_append_native_string_to_runtime_buffer_offset_label(
            data, offset, newline, span, OVERFLOW,
        );
        self.asm.bind_text_label(terminated);
        self.emit_store_runtime_string_len_from_offset(len, offset);
        self.pop_scope();
        Ok((data, len))
    }

    /// Rax = a heap record; copy it into cells of its own for the operations
    /// that take a record apart while compiling.
    pub(super) fn emit_heap_record_to_runtime(
        &mut self,
        ty: HeapTypeId,
        span: Span,
    ) -> Result<NativeValue, Diagnostic> {
        let (name, fields) = self
            .heap_record_fields(ty)
            .ok_or_else(|| unsupported(span, "using this run-time value as a record"))?;
        self.push_scope();
        let record = self.spill_heap_reference();
        let mut converted = Vec::with_capacity(fields.len());
        for (index, (field, field_ty)) in fields.into_iter().enumerate() {
            self.load_var_slot(Reg::Rax, record);
            self.emit_load_heap_field((index * 8) as i32);
            let value = self.emit_from_heap(field_ty, span)?;
            let value = match value {
                NativeValue::Int | NativeValue::Bool => {
                    let slot = self.asm.data_label_with_i64s(&[0]);
                    self.emit_store_rax_to_data_slot(slot);
                    RuntimeRecordField::Scalar { value, slot }
                }
                NativeValue::HeapString => {
                    RuntimeRecordField::Runtime(self.coerce_heap_string_to_runtime(
                        value,
                        span,
                        "a record field exceeds 65536 bytes",
                    ))
                }
                NativeValue::Heap { ty } if self.heap_list_element(ty).is_some() => {
                    let (data, len) = self.emit_heap_list_to_lines(ty, span)?;
                    RuntimeRecordField::Runtime(NativeValue::RuntimeLinesList { data, len })
                }
                NativeValue::Heap { ty } => {
                    RuntimeRecordField::Runtime(self.emit_heap_record_to_runtime(ty, span)?)
                }
                _ => {
                    return Err(unsupported(
                        span,
                        "passing a run-time record with this field type",
                    ));
                }
            };
            converted.push((field, value));
        }
        self.pop_scope();
        let label = self.intern_runtime_record(name, converted);
        Ok(NativeValue::RuntimeRecord { label })
    }

    // ----- routing -----

    /// Compile a list builtin over a heap list, or `None` when `callee` is
    /// something else or its list is not on the heap. Handles the function,
    /// curried and method spellings.
    pub(super) fn compile_heap_builtin_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<NativeValue>, Diagnostic> {
        if let Some(call) = self.collection_call(callee, arguments)
            && let Some(value) = self.compile_known_collection_call(&call, span)?
        {
            return Ok(Some(value));
        }
        let Some(call) = self.heap_builtin_call(callee, arguments) else {
            return Ok(None);
        };
        let on_heap = match &call {
            HeapBuiltin::Cons { head, tail } => {
                self.inside_recursive_function()
                    || self.heap_yield(tail).is_some()
                    || self.heap_yield(head).is_some()
            }
            HeapBuiltin::FoldLeft { list, initial, .. } => {
                self.heap_yield(list).is_some() || self.heap_yield(initial).is_some()
            }
            HeapBuiltin::Unary { list, .. }
            | HeapBuiltin::Map { list, .. }
            | HeapBuiltin::Contains { list, .. }
            | HeapBuiltin::Join { list, .. } => self.heap_yield(list).is_some(),
        };
        if !on_heap {
            return Ok(None);
        }
        let value = match call {
            HeapBuiltin::Unary { name, list } => match name {
                "size" => self.compile_heap_size(list, span),
                "isEmpty" => self.compile_heap_is_empty(list, span),
                "head" => self.compile_heap_head(list, span),
                "tail" => self.compile_heap_tail(list, span),
                _ => {
                    let value = self.compile_expr(list)?;
                    let ty = self.emit_to_heap(value, span)?;
                    self.emit_heap_display(ty, span)?;
                    Ok(NativeValue::HeapString)
                }
            },
            HeapBuiltin::Cons { head, tail } => self.compile_heap_cons(head, tail, span),
            HeapBuiltin::Map { list, mapper } => self.compile_heap_map(list, mapper, span),
            HeapBuiltin::FoldLeft {
                list,
                initial,
                reducer,
            } => self.compile_heap_fold_left(list, initial, reducer, span),
            HeapBuiltin::Contains { list, needle } => {
                self.compile_heap_contains(list, needle, span)
            }
            HeapBuiltin::Join { list, separator } => self.compile_heap_join(list, separator, span),
        };
        value.map(Some)
    }

    /// The builtin `name` refers to here, unless the program defines it.
    pub(super) fn heap_builtin_name(&self, name: &str) -> Option<String> {
        if self.functions.contains_key(name)
            || self
                .instance_methods
                .iter()
                .any(|method| method.name == name)
        {
            return None;
        }
        if let Some(slot) = self.lookup_var(name)
            && !matches!(slot.value, NativeValue::BuiltinFunction { .. })
        {
            return None;
        }
        Some(self.builtin_name_for_identifier(name))
    }

    fn heap_builtin_call<'a>(
        &self,
        callee: &'a Expr,
        arguments: &'a [Expr],
    ) -> Option<HeapBuiltin<'a>> {
        match callee {
            Expr::Identifier { name, .. } => {
                let name = self.heap_builtin_name(name)?;
                match (name.as_str(), arguments) {
                    ("cons", [head, tail]) => Some(HeapBuiltin::Cons { head, tail }),
                    ("map", [list, mapper]) => Some(HeapBuiltin::Map { list, mapper }),
                    ("contains", [list, needle]) => Some(HeapBuiltin::Contains { list, needle }),
                    ("join", [list, separator]) => Some(HeapBuiltin::Join { list, separator }),
                    (name, [list]) => heap_unary_builtin(name, list),
                    _ => None,
                }
            }
            Expr::FieldAccess { target, field, .. } => match (field.as_str(), arguments) {
                ("map", [mapper]) => Some(HeapBuiltin::Map {
                    list: target,
                    mapper,
                }),
                ("contains", [needle]) => Some(HeapBuiltin::Contains {
                    list: target,
                    needle,
                }),
                ("join", [separator]) => Some(HeapBuiltin::Join {
                    list: target,
                    separator,
                }),
                (name, []) => heap_unary_builtin(name, target),
                _ => None,
            },
            Expr::Call {
                callee: inner,
                arguments: first,
                ..
            } => match (inner.as_ref(), first.as_slice(), arguments) {
                (Expr::Identifier { name, .. }, [first], [second]) => {
                    match self.heap_builtin_name(name)?.as_str() {
                        "cons" => Some(HeapBuiltin::Cons {
                            head: first,
                            tail: second,
                        }),
                        "map" => Some(HeapBuiltin::Map {
                            list: first,
                            mapper: second,
                        }),
                        _ => None,
                    }
                }
                (Expr::FieldAccess { target, field, .. }, [initial], [reducer])
                    if field == "foldLeft" =>
                {
                    Some(HeapBuiltin::FoldLeft {
                        list: target,
                        initial,
                        reducer,
                    })
                }
                (
                    Expr::Call {
                        callee: root,
                        arguments: list,
                        ..
                    },
                    [initial],
                    [reducer],
                ) => match (root.as_ref(), list.as_slice()) {
                    (Expr::Identifier { name, .. }, [list])
                        if self.heap_builtin_name(name).as_deref() == Some("foldLeft") =>
                    {
                        Some(HeapBuiltin::FoldLeft {
                            list,
                            initial,
                            reducer,
                        })
                    }
                    _ => None,
                },
                _ => None,
            },
            _ => None,
        }
    }

    /// The type `expr` has if it compiles to a heap list or record. The type
    /// is best effort (its parts are `Unknown` where it would take compiling
    /// to tell); whether there is one is what routes an operation here. A
    /// wrong answer costs a conversion or a diagnostic, never a wrong value.
    pub(super) fn reset_heap_yield_fuel(&self) {
        self.heap_yield_fuel.set(HEAP_YIELD_FUEL);
    }

    pub(super) fn heap_yield(&self, expr: &Expr) -> Option<HeapTypeId> {
        self.heap_yield_fuel.set(HEAP_YIELD_FUEL);
        self.heap_yield_in(expr, &HashMap::new(), 0)
    }

    /// Whether `expr` reads a string out of a heap list or record.
    pub(super) fn heap_yields_string(&self, expr: &Expr) -> bool {
        self.heap_yield_fuel.set(HEAP_YIELD_FUEL);
        self.heap_value_type(expr, &HashMap::new(), 0)
            .is_some_and(|ty| matches!(self.heap_type(ty), HeapType::Str))
    }

    pub(super) fn heap_yield_in(
        &self,
        expr: &Expr,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        self.heap_value_type(expr, locals, depth)
            .and_then(|ty| self.heap_reference_type(ty))
    }

    fn heap_type_of_bound_value(&self, value: NativeValue) -> Option<HeapTypeId> {
        let ty = match value {
            NativeValue::Heap { ty } => return Some(ty),
            NativeValue::Int => HeapType::Int,
            NativeValue::Bool => HeapType::Bool,
            NativeValue::RuntimeDouble => HeapType::Double,
            NativeValue::HeapString => HeapType::Str,
            NativeValue::HeapPointer => HeapType::Enum(None),
            _ => return None,
        };
        Some(self.intern_heap_type(ty))
    }

    pub(super) fn heap_value_type(
        &self,
        expr: &Expr,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        // Calls are followed into the bodies expanded at the call site.
        const MAX_DEPTH: usize = 24;
        let fuel = self.heap_yield_fuel.get();
        if depth > MAX_DEPTH || fuel == 0 {
            return None;
        }
        self.heap_yield_fuel.set(fuel - 1);
        match expr {
            Expr::Identifier { name, .. } => match locals.get(name) {
                Some(known) => *known,
                None => self.heap_type_of_bound_value(self.lookup_var(name)?.value),
            },
            Expr::Block { expressions, .. } => {
                let (last, before) = expressions.split_last()?;
                let mut inner = locals.clone();
                for expression in before {
                    if let Expr::VarDecl { name, value, .. } = expression {
                        let ty = self.heap_value_type(value, &inner, depth);
                        inner.insert(name.clone(), ty);
                    }
                }
                self.heap_value_type(last, &inner, depth)
            }
            Expr::Cleanup { body, .. } => self.heap_value_type(body, locals, depth),
            Expr::If {
                then_branch,
                else_branch: Some(else_branch),
                ..
            } => {
                let then_ty = self.heap_value_type(then_branch, locals, depth);
                let else_ty = self.heap_value_type(else_branch, locals, depth);
                match (then_ty, else_ty) {
                    (Some(a), Some(b)) => self.unify_heap_types(a, b).or(Some(a)),
                    (a, b) => a.or(b),
                }
            }
            // The cells a list literal is otherwise made of hold neither a
            // heap list nor a heap string.
            Expr::ListLiteral { elements, .. } => elements
                .iter()
                .find_map(|element| self.heap_only_type(element, locals, depth))
                .map(|element| self.heap_list_of(element)),
            Expr::SetLiteral { elements, .. } => elements
                .iter()
                .find_map(|element| self.heap_only_type(element, locals, depth))
                .map(|element| self.heap_set_of(element)),
            Expr::MapLiteral { entries, .. } => {
                let key = entries
                    .iter()
                    .find_map(|(key, _)| self.heap_only_type(key, locals, depth));
                let value = entries
                    .iter()
                    .find_map(|(_, value)| self.heap_only_type(value, locals, depth));
                if key.is_none() && value.is_none() {
                    return None;
                }
                let unknown = self.intern_heap_type(HeapType::Unknown);
                Some(self.heap_map_of(key.unwrap_or(unknown), value.unwrap_or(unknown)))
            }
            Expr::RecordConstructor {
                name, arguments, ..
            } => {
                if self.generic_variant_enum(name).is_some() {
                    return None;
                }
                let schema = self.record_schemas.get(name)?;
                let fields = schema
                    .iter()
                    .map(|field| field.name.clone())
                    .zip(arguments.iter());
                self.heap_record_literal_type(name, fields, locals, depth)
            }
            Expr::RecordLiteral { fields, .. } => {
                let fields = fields.iter().map(|(name, value)| (name.clone(), value));
                self.heap_record_literal_type("", fields, locals, depth)
            }
            Expr::FieldAccess { target, field, .. } => {
                let mut target = self.heap_yield_in(target, locals, depth)?;
                if let HeapType::Nullable(inner) = self.heap_type(target) {
                    target = inner;
                }
                let (_, fields) = self.heap_record_fields(target)?;
                fields
                    .into_iter()
                    .find(|(name, _)| name == field)
                    .map(|(_, ty)| ty)
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                if let Expr::Identifier { name, .. } = callee.as_ref()
                    && !locals.contains_key(name)
                    && let Some(function) = self.functions.get(name)
                {
                    if !function.inline_at_call_site
                        || matches!(function.return_value, NativeValue::Heap { .. })
                    {
                        return self.heap_type_of_bound_value(function.return_value);
                    }
                    if function.params.len() != arguments.len() {
                        return None;
                    }
                    let inner = function
                        .params
                        .iter()
                        .zip(arguments)
                        .map(|(param, argument)| {
                            let ty = self.heap_value_type(argument, locals, depth + 1);
                            (param.clone(), ty)
                        })
                        .collect();
                    return self.heap_value_type(&function.body, &inner, depth + 1);
                }
                if let Expr::Identifier { name, .. } = callee.as_ref() {
                    if let Some(ty) = self.payload_read_type(name, arguments) {
                        return Some(ty);
                    }
                    if name == "__enum_shape_named"
                        && let [_, Expr::String { value, .. }] = arguments.as_slice()
                    {
                        let shape = self.mono_enum_shapes.get(value).cloned();
                        return Some(self.intern_heap_type(HeapType::Enum(shape)));
                    }
                    if self.generic_variant_enum(name).is_some() {
                        return Some(self.intern_heap_type(HeapType::Enum(None)));
                    }
                }
                self.heap_collection_type(callee, arguments, locals, depth)
                    .or_else(|| self.heap_builtin_type(callee, arguments, locals, depth))
                    .or_else(|| match self.callee_return_value_hint(callee)? {
                        NativeValue::Heap { ty } => Some(ty),
                        _ => None,
                    })
            }
            _ => None,
        }
    }

    /// The type of `expr` when only a heap collection can hold its value.
    fn heap_only_type(
        &self,
        expr: &Expr,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        self.heap_value_type(expr, locals, depth).filter(|ty| {
            self.heap_reference_type(*ty).is_some() || matches!(self.heap_type(*ty), HeapType::Str)
        })
    }

    /// The type of a record literal, when one of its fields puts it on the
    /// heap.
    fn heap_record_literal_type<'a>(
        &self,
        name: &str,
        fields: impl Iterator<Item = (String, &'a Expr)>,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        let mut on_heap = false;
        let mut types = Vec::new();
        for (field, value) in fields {
            on_heap |= self.record_field_needs_heap_in(value, locals, depth);
            let ty = self
                .heap_value_type(value, locals, depth)
                .unwrap_or_else(|| self.intern_heap_type(HeapType::Unknown));
            types.push((field, ty));
        }
        on_heap.then(|| {
            self.heap_type_from_annotation(name).unwrap_or_else(|| {
                self.intern_heap_type(HeapType::Record {
                    name: name.to_string(),
                    fields: types,
                })
            })
        })
    }

    fn heap_builtin_type(
        &self,
        callee: &Expr,
        arguments: &[Expr],
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> Option<HeapTypeId> {
        let unknown = self.intern_heap_type(HeapType::Unknown);
        match self.heap_builtin_call(callee, arguments)? {
            HeapBuiltin::Cons { head, tail } => {
                if let Some(ty) = self.heap_yield_in(tail, locals, depth) {
                    return Some(ty);
                }
                if let Some(ty) = self.heap_yield_in(head, locals, depth) {
                    return Some(self.heap_list_of(ty));
                }
                self.inside_recursive_function().then(|| {
                    let element = self.heap_value_type(head, locals, depth).unwrap_or(unknown);
                    self.heap_list_of(element)
                })
            }
            HeapBuiltin::Unary { name, list } => {
                if name == "toString" {
                    self.heap_value_type(list, locals, depth)?;
                    return Some(self.intern_heap_type(HeapType::Str));
                }
                let list = self.heap_yield_in(list, locals, depth)?;
                match name {
                    "tail" => Some(list),
                    "head" => self.heap_list_element(list),
                    "size" => Some(self.intern_heap_type(HeapType::Int)),
                    "isEmpty" => Some(self.intern_heap_type(HeapType::Bool)),
                    _ => Some(self.intern_heap_type(HeapType::Str)),
                }
            }
            HeapBuiltin::Map { list, .. } => {
                self.heap_yield_in(list, locals, depth)?;
                Some(self.heap_list_of(unknown))
            }
            HeapBuiltin::Contains { list, .. } => {
                self.heap_yield_in(list, locals, depth)?;
                Some(self.intern_heap_type(HeapType::Bool))
            }
            HeapBuiltin::Join { list, .. } => {
                self.heap_yield_in(list, locals, depth)?;
                Some(self.intern_heap_type(HeapType::Str))
            }
            HeapBuiltin::FoldLeft { list, initial, .. } => {
                if let Some(ty) = self.heap_yield_in(initial, locals, depth) {
                    return Some(ty);
                }
                self.heap_yield_in(list, locals, depth)?;
                if self.expr_may_yield_static_list_like(initial)
                    || self.expr_may_yield_runtime_list(initial)
                    || self.expr_may_yield_runtime_lines_list(initial)
                {
                    return Some(self.heap_list_of(unknown));
                }
                match initial {
                    Expr::Int { .. } => Some(self.intern_heap_type(HeapType::Int)),
                    Expr::Bool { .. } => Some(self.intern_heap_type(HeapType::Bool)),
                    Expr::Double { .. } => Some(self.intern_heap_type(HeapType::Double)),
                    Expr::String { .. } | Expr::StringInterpolation { .. } => {
                        Some(self.intern_heap_type(HeapType::Str))
                    }
                    other => self.heap_value_type(other, locals, depth),
                }
            }
        }
    }

    /// `ty` when a value of it is itself a list or record.
    fn heap_reference_type(&self, ty: HeapTypeId) -> Option<HeapTypeId> {
        matches!(
            self.heap_type(ty),
            HeapType::List(_)
                | HeapType::Map(..)
                | HeapType::Set(_)
                | HeapType::Nullable(_)
                | HeapType::Record { .. }
                | HeapType::Named(_)
        )
        .then_some(ty)
    }

    /// Whether a record holding `value` has to live on the heap: the cells a
    /// record is otherwise made of cannot hold a reference the collector
    /// moves.
    pub(super) fn record_field_needs_heap(&self, value: &Expr) -> bool {
        self.heap_yield_fuel.set(HEAP_YIELD_FUEL);
        self.record_field_needs_heap_in(value, &HashMap::new(), 0)
    }

    fn record_field_needs_heap_in(
        &self,
        value: &Expr,
        locals: &HashMap<String, Option<HeapTypeId>>,
        depth: usize,
    ) -> bool {
        // The fixed representation of a record has no field for an enum.
        self.heap_value_type(value, locals, depth)
            .is_some_and(|ty| {
                matches!(self.heap_type(ty), HeapType::Enum(_))
                    || self.heap_reference_type(ty).is_some()
            })
    }

    // ----- compiling a stretch of code twice -----

    pub(super) fn checkpoint(&self) -> Checkpoint {
        Checkpoint {
            text: self.asm.text.len(),
            relocs: self.asm.relocs.len(),
            thread_uses: self
                .asm
                .thread_data
                .as_ref()
                .map_or(0, |region| region.uses.len()),
            scopes: self.scopes.clone(),
            static_scopes: self.static_scopes.clone(),
            enum_shapes: self.enum_shapes.clone(),
            next_stack_offset: self.next_stack_offset,
            root_counts: self.scope_gc_root_counts.clone(),
            unrooted_slots: self.unrooted_slots.clone(),
            scope_base_offsets: self.scope_base_offsets.clone(),
            loop_body_scope_base_offsets: self.loop_body_scope_base_offsets.clone(),
            inline_static_params: self.inline_static_params.clone(),
            queued_threads: self.queued_threads.len(),
            spawned_threads: self.spawned_threads.len(),
            dynamic_control_depth: self.dynamic_control_depth,
            mergeable_dynamic_branch_depth: self.mergeable_dynamic_branch_depth,
            static_eval_call_depth: self.static_eval_call_depth,
            active_function_name: self.active_function_name.clone(),
        }
    }

    /// Forget everything emitted since `checkpoint`. Data and interned
    /// tables it added stay, unused.
    pub(super) fn rollback(&mut self, checkpoint: Checkpoint) {
        self.asm.text.truncate(checkpoint.text);
        self.asm.relocs.truncate(checkpoint.relocs);
        if let Some(region) = &mut self.asm.thread_data {
            region.uses.truncate(checkpoint.thread_uses);
        }
        self.scopes = checkpoint.scopes;
        self.static_scopes = checkpoint.static_scopes;
        self.enum_shapes = checkpoint.enum_shapes;
        self.next_stack_offset = checkpoint.next_stack_offset;
        self.scope_gc_root_counts = checkpoint.root_counts;
        self.unrooted_slots = checkpoint.unrooted_slots;
        self.scope_base_offsets = checkpoint.scope_base_offsets;
        self.loop_body_scope_base_offsets = checkpoint.loop_body_scope_base_offsets;
        self.inline_static_params = checkpoint.inline_static_params;
        self.queued_threads.truncate(checkpoint.queued_threads);
        self.spawned_threads.truncate(checkpoint.spawned_threads);
        self.dynamic_control_depth = checkpoint.dynamic_control_depth;
        self.mergeable_dynamic_branch_depth = checkpoint.mergeable_dynamic_branch_depth;
        self.static_eval_call_depth = checkpoint.static_eval_call_depth;
        self.active_function_name = checkpoint.active_function_name;
        self.pending_enum_shape = None;
        self.pending_decl_root = None;
    }

    /// Compile a list operation the way that needs no heap list, and where
    /// that cannot represent the result, on the heap. The first diagnostic
    /// stands when neither works.
    pub(super) fn compile_or_on_heap(
        &mut self,
        direct: impl FnOnce(&mut Self) -> Result<NativeValue, Diagnostic>,
        on_heap: impl FnOnce(&mut Self) -> Result<NativeValue, Diagnostic>,
    ) -> Result<NativeValue, Diagnostic> {
        // Each nested operation may be compiled twice for each attempt at
        // the one around it.
        const MAX_NESTED_RETRIES: usize = 6;
        if self.heap_retry_depth >= MAX_NESTED_RETRIES {
            return direct(self);
        }
        self.heap_retry_depth += 1;
        let checkpoint = self.checkpoint();
        let result = direct(self).or_else(|refusal| {
            self.rollback(checkpoint);
            on_heap(self).map_err(|_| refusal)
        });
        self.heap_retry_depth -= 1;
        result
    }
}

pub(super) struct Checkpoint {
    text: usize,
    relocs: usize,
    thread_uses: usize,
    scopes: Vec<HashMap<String, VarSlot>>,
    static_scopes: Vec<HashMap<String, StaticValue>>,
    enum_shapes: HashMap<usize, ConcreteEnumShape>,
    next_stack_offset: i32,
    root_counts: Vec<usize>,
    unrooted_slots: HashSet<i32>,
    scope_base_offsets: Vec<i32>,
    loop_body_scope_base_offsets: Vec<i32>,
    inline_static_params: Vec<String>,
    queued_threads: usize,
    spawned_threads: usize,
    dynamic_control_depth: usize,
    mergeable_dynamic_branch_depth: usize,
    static_eval_call_depth: usize,
    active_function_name: Option<String>,
}

/// A list builtin, whichever way it was spelled.
enum HeapBuiltin<'a> {
    /// `size`, `isEmpty`, `head`, `tail` or `toString`.
    Unary {
        name: &'static str,
        list: &'a Expr,
    },
    Cons {
        head: &'a Expr,
        tail: &'a Expr,
    },
    Map {
        list: &'a Expr,
        mapper: &'a Expr,
    },
    FoldLeft {
        list: &'a Expr,
        initial: &'a Expr,
        reducer: &'a Expr,
    },
    Contains {
        list: &'a Expr,
        needle: &'a Expr,
    },
    Join {
        list: &'a Expr,
        separator: &'a Expr,
    },
}

/// The fields of a structural record annotation, `{ x: Int; y: String }`.
pub(super) fn record_annotation_fields(text: &str) -> Option<Vec<(&str, &str)>> {
    let inner = text.strip_prefix('{')?.strip_suffix('}')?;
    let mut fields = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (index, ch) in inner.char_indices().chain([(inner.len(), ';')]) {
        match ch {
            '<' | '{' | '(' => depth += 1,
            '>' | '}' | ')' => depth = depth.checked_sub(1)?,
            ';' | ',' if depth == 0 => {
                let field = inner[start..index].trim();
                start = index + 1;
                if !field.is_empty() {
                    let (name, ty) = field.split_once(':')?;
                    fields.push((name.trim(), ty.trim()));
                }
            }
            _ => {}
        }
    }
    (depth == 0).then_some(fields)
}

fn heap_unary_builtin<'a>(name: &str, list: &'a Expr) -> Option<HeapBuiltin<'a>> {
    let name = ["size", "isEmpty", "head", "tail", "toString"]
        .into_iter()
        .find(|known| *known == name)?;
    Some(HeapBuiltin::Unary { name, list })
}

/// Whether the value is one qword in Rax, so that binding it takes a slot.
pub(super) fn value_lives_in_rax(value: NativeValue) -> bool {
    matches!(
        value,
        NativeValue::Int | NativeValue::Bool | NativeValue::RuntimeDouble
    ) || value.is_managed()
}
