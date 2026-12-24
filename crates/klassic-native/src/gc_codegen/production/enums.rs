//! M-G3: heap objects that hold references (enum records and lists).
//!
//! Enum pointer slots hold encoded references and use the pointer barriers.
//! Boxed scalars are raw bytes. The frame and literal root slots retain raw
//! addresses.
//! This file composes heap-field barriers from `fields.rs`, remembered-set
//! roots and collection-literal cells. Copying is in `copy.rs`, the scan in
//! `scan.rs`, marking in `mark.rs`.
use super::Labels;
use crate::portable_asm::PortableAsm;

pub(super) use super::fields::heap_offset;

pub(super) fn emit_enums<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    super::fields::emit_field_load(a, l, runtime);
    super::fields::emit_field_store(a, l, runtime);
    super::store_fast::emit_check(a, l, runtime);
}
