//! Heap-field encoding and barriers for the direct generational runtime.
//! Managed slots hold heap offsets with metadata. Null is zero. A reference
//! outside the managed mapping is encoded as an address shifted by one with
//! bit zero set, so even an odd external address can round-trip.
//!
//! The low 16 bits of a managed field word are its color (`gc_abi`): two
//! remembered bits (0x30), a one-hot Young mark parity (0x100 or 0x200), a
//! one-hot Old mark parity (0x400 or 0x800) and a one-hot remap color
//! (0x1000..0x8000). `field_color` is the color a store encodes now. The
//! remap color changes when a relocation opens, each mark parity when its
//! lane starts. Field words keep the color they were written with, so
//! readers accept either parity of each mark field.
use super::{
    HEAP_BYTES, Labels, RT_FIELD_COLOR, RT_HEAP_BASE, RT_OLD_BASE, RT_REMSET_EPOCH, RT_SPACE_BASE,
    YOUNG_END, copy::HEADER, d, load_runtime,
};
use crate::gc_abi::{OLD_MARK_MASK, PhaseSnapshot, REMEMBERED_MASK, YOUNG_MARK_MASK};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

const HEAP_PAGE: u64 = crate::gc_abi::HEAP_PAGE_BYTES;
/// Lowest heap offset of a Young payload (first page + one header).
const YOUNG_LOW: i32 = HEAP_PAGE as i32 + HEADER;

/// Both mark parity fields of a color.
const MARK_MASKS: u16 = YOUNG_MARK_MASK | OLD_MARK_MASK;

/// The field color before any relocation or mark start. Both remembered
/// bits are set: a store certifies one of them separately (`emit_field_store`).
pub(super) fn initial_field_color() -> u64 {
    u64::from(PhaseSnapshot::initial().color_unremembered())
}

/// Publish the two-bit combination of active Young and Old halves as a
/// one-hot remap color, keeping both current mark parities. Collect calls
/// this with all mutators stopped and the worker lock held. Clobbers V0,
/// V1, V2.
pub(super) fn publish_field_color<E: PortableAsm>(a: &mut E) {
    let young_first = a.create_text_label();
    let old_first = a.create_text_label();
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young_first);
    a.add_reg_imm32(R::V1, 1);
    a.bind_text_label(young_first);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_BASE));
    a.cmp_reg_imm32(R::V0, YOUNG_END as i32);
    a.jcc_label(C::Equal, old_first);
    a.add_reg_imm32(R::V1, 2);
    a.bind_text_label(old_first);
    a.mov_imm64(R::V0, 1 << 12);
    a.shl_reg_count(R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_FIELD_COLOR));
    a.and_reg_imm32(R::V2, i32::from(MARK_MASKS));
    a.or_reg_reg(R::V0, R::V2);
    a.mov_imm64(R::V2, u64::from(REMEMBERED_MASK));
    a.or_reg_reg(R::V0, R::V2);
    a.store_ptr_disp32(R::V3, d(RT_FIELD_COLOR), R::V0);
}

/// A lane's mark start: flip its one-hot parity field in `field_color`.
/// The caller holds the worker lock with every other mutator parked in the
/// start's rendezvous and no relocation phase open, so no healer reads the
/// word. A mutator that encoded a word before the rendezvous may still
/// store it afterwards (`field_store` encodes before it can block): that
/// word carries the previous parity, which every reader accepts and no
/// barrier treats as current. Clobbers V0, V1.
pub(super) fn flip_mark_color<E: PortableAsm>(a: &mut E, lane: &super::lane::Lane) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FIELD_COLOR));
    a.mov_imm64(R::V1, u64::from(lane.mark_color));
    a.xor_reg_reg(R::V0, R::V1);
    // A plain aligned store: the rendezvous release publishes it.
    a.store_ptr_disp32(R::V3, d(RT_FIELD_COLOR), R::V0);
}

/// Convert a raw address to a heap payload offset, or jump to `outside`.
pub(super) fn heap_offset<E: PortableAsm>(a: &mut E, value: R, scratch: R, outside: E::TextLabel) {
    a.mov_reg_reg(scratch, value);
    a.load_ptr_disp32(value, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(scratch, value);
    a.cmp_reg_imm32(scratch, YOUNG_LOW);
    a.jcc_label(C::Below, outside);
    a.mov_imm64(value, HEAP_BYTES);
    a.cmp_reg_reg(scratch, value);
    a.jcc_label(C::AboveOrEqual, outside);
}

/// `value` is a field word. Keep it and leave its managed offset in `out`.
pub(super) fn field_offset<E: PortableAsm>(a: &mut E, value: R, out: R, outside: E::TextLabel) {
    let valid = a.create_text_label();
    a.mov_reg_reg(out, value);
    a.and_reg_imm32(out, i32::from(REMEMBERED_MASK));
    a.test_reg_reg(out, out);
    a.jcc_label(C::Equal, outside);
    // Each mark parity field is one-hot, of either parity: a slot keeps
    // the parity it was written with across mark starts.
    for mask in [YOUNG_MARK_MASK, OLD_MARK_MASK] {
        let low = 1 << mask.trailing_zeros();
        let one_hot = a.create_text_label();
        a.mov_reg_reg(out, value);
        a.and_reg_imm32(out, i32::from(mask));
        a.cmp_reg_imm32(out, i32::from(low));
        a.jcc_label(C::Equal, one_hot);
        a.cmp_reg_imm32(out, i32::from(mask & !low));
        a.jcc_label(C::NotEqual, outside);
        a.bind_text_label(one_hot);
    }
    a.mov_reg_reg(out, value);
    // Include the low four offset bits in the comparison. A valid payload
    // address is 16-byte aligned, so only metadata may remain.
    a.and_reg_imm32(out, 0xfffff & !i32::from(REMEMBERED_MASK | MARK_MASKS));
    // A slot to an unmoved object can keep an earlier color across flips.
    for bit in 12..16 {
        a.cmp_reg_imm32(out, 1 << bit);
        a.jcc_label(C::Equal, valid);
    }
    a.jmp_label(outside);
    a.bind_text_label(valid);
    a.mov_reg_reg(out, value);
    a.shr_reg_imm8(out, 16);
    a.cmp_reg_imm32(out, YOUNG_LOW);
    a.jcc_label(C::Below, outside);
    a.cmp_reg_imm32(out, HEAP_BYTES as i32);
    a.jcc_label(C::AboveOrEqual, outside);
}

pub(super) fn young_field_offset<E: PortableAsm>(
    a: &mut E,
    value: R,
    out: R,
    outside: E::TextLabel,
) {
    field_offset(a, value, out, outside);
    a.cmp_reg_imm32(out, YOUNG_END as i32);
    a.jcc_label(C::AboveOrEqual, outside);
}

/// Encode a typed pointer for a heap slot. The caller owns the slot.
pub(super) fn encode_field<E: PortableAsm>(a: &mut E, value: R, offset: R, scratch: R) {
    let done = a.create_text_label();
    let external = a.create_text_label();
    a.test_reg_reg(value, value);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(offset, value);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(offset, scratch);
    a.cmp_reg_imm32(offset, YOUNG_LOW);
    a.jcc_label(C::Below, external);
    a.cmp_reg_imm32(offset, HEAP_BYTES as i32);
    a.jcc_label(C::AboveOrEqual, external);
    a.mov_reg_reg(value, offset);
    a.shl_reg_imm8(value, 16);
    a.load_ptr_disp32(scratch, R::V3, d(RT_FIELD_COLOR));
    a.or_reg_reg(value, scratch);
    a.jmp_label(done);
    a.bind_text_label(external);
    a.shl_reg_imm8(value, 1);
    a.mov_imm64(scratch, 1);
    a.or_reg_reg(value, scratch);
    a.bind_text_label(done);
}

/// Forward a managed field word in V0. The copier takes the internal
/// reference tag (`super::ref_tag`), never a field color. Translate the
/// result back to the current field color before a healer can publish it.
pub(super) fn forward_field<E: PortableAsm>(a: &mut E, forward: E::TextLabel) {
    a.and_reg_imm32(R::V0, -0x10000);
    a.mov_imm64(R::V1, super::ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(forward);
    a.and_reg_imm32(R::V0, -0x10000);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_FIELD_COLOR));
    a.or_reg_reg(R::V0, R::V1);
}

/// Decode a field word whose source is already safe to read.
pub(super) fn decode_field<E: PortableAsm>(a: &mut E, value: R, scratch: R) {
    let done = a.create_text_label();
    let external = a.create_text_label();
    a.test_reg_reg(value, value);
    a.jcc_label(C::Equal, done);
    a.bt_reg_imm8(value, 0);
    a.jcc_label(C::Below, external);
    a.shr_reg_imm8(value, 16);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(value, scratch);
    a.jmp_label(done);
    a.bind_text_label(external);
    a.shr_reg_imm8(value, 1);
    a.bind_text_label(done);
}

/// field_load: the load barrier. V0 = loaded word, V10 = field address.
/// While a relocation phase is open, a word that addresses from-space is
/// relocated (copied once, or the winner's copy taken) and the field
/// healed by a CAS against the stale word; preserves the rest.
pub(super) fn emit_field_load<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let decode = a.create_text_label();
    let done = a.create_text_label();
    let settled = a.create_text_label();
    let old = a.create_text_label();
    a.bind_text_label(l.field_load);
    a.push_reg(R::V3);
    a.push_reg(R::V1);
    a.push_reg(R::V2);
    load_runtime(a, runtime);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.bt_reg_imm8(R::V0, 0);
    a.jcc_label(C::Below, decode);
    field_offset(a, R::V0, R::V1, l.fail);
    a.push_reg(R::V7);
    super::starts::require(a, R::V1, R::V2, R::V7, l.fail);
    a.pop_reg(R::V7);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, settled);
    a.push_reg(R::V0); // the expected word for the healing CAS
    for reg in [R::V6, R::V7, R::V8, R::V9, R::V10, R::V11] {
        a.push_reg(reg);
    }
    forward_field(a, l.forward);
    for reg in [R::V11, R::V10, R::V9, R::V8, R::V7, R::V6] {
        a.pop_reg(reg);
    }
    a.mov_reg_reg(R::V1, R::V0);
    a.pop_reg(R::V0);
    // Heal only a moved referent or a stale remap color. A mark parity
    // that changed since the store alone does not need a heal.
    a.mov_reg_reg(R::V2, R::V0);
    a.xor_reg_reg(R::V2, R::V1);
    a.and_reg_imm32(R::V2, !i32::from(MARK_MASKS));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, decode);
    if l.worker.is_some() {
        // A concurrent store wins over healing. The load returns the
        // resolved value it originally observed.
        a.atomic_compare_exchange(R::V10, R::V1);
    } else {
        a.store_ptr_disp32(R::V10, 0, R::V1);
    }
    a.mov_reg_reg(R::V0, R::V1);
    a.increment_shared_word(R::V3, d(super::RT_HEALED), R::V1);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 16);
    a.mov_reg_reg(R::V2, R::V10);
    a.call_label(l.record_old_edge);
    a.jmp_label(decode);

    // The retired ranges lose their start bits during background reclaim.
    // Until that job reaches them, only the active halves may be decoded.
    a.bind_text_label(settled);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 16);
    a.cmp_reg_imm32(R::V1, YOUNG_END as i32);
    a.jcc_label(C::AboveOrEqual, old);
    a.shr_reg_imm8(R::V1, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.sub_reg_imm8(R::V1, 1); // guard page
    a.load_ptr_disp32(R::V2, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, super::HALF as i32);
    a.jcc_label(C::AboveOrEqual, l.fail);
    a.jmp_label(decode);
    a.bind_text_label(old);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_OLD_BASE));
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, super::OLD_HALF as i32);
    a.jcc_label(C::AboveOrEqual, l.fail);
    a.bind_text_label(decode);
    decode_field(a, R::V0, R::V1);
    a.bind_text_label(done);
    a.pop_reg(R::V2);
    a.pop_reg(R::V1);
    a.pop_reg(R::V3);
    a.ret();
}

/// A store must never append a new edge to the frozen sparse source row.
/// Resolve a stale Old target before encoding it in the slot.
fn resolve_sparse_store<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V0, R::V6);
    heap_offset(a, R::V0, R::V1, done);
    a.mov_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_RO_LO));
    a.sub_reg_reg(R::V2, R::V0);
    a.cmp_reg_imm32(R::V2, super::sparse_old::PAGE);
    a.jcc_label(C::AboveOrEqual, done);
    let saved = [R::V7, R::V8, R::V9, R::V10, R::V11];
    for reg in saved {
        a.push_reg(reg);
    }
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, super::ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(l.forward);
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V6, R::V0);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.bind_text_label(done);
}

/// field_store: the SATB pre-barrier records an overwritten reference
/// during marking, then stores and applies the generational write barrier:
/// an Old field joins the Young remset or the Old inbound index.
pub(super) fn emit_field_store<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let done = a.create_text_label();
    a.bind_text_label(l.field_store);
    a.push_reg(R::V0);
    a.push_reg(R::V1);
    a.push_reg(R::V2);
    a.push_reg(R::V3);
    load_runtime(a, runtime);
    resolve_sparse_store(a, l);
    encode_field(a, R::V6, R::V0, R::V1);
    if let Some(w) = &l.worker {
        let direct = a.create_text_label();
        let slow = a.create_text_label();
        let retry = a.create_text_label();
        let store = a.create_text_label();
        let restore = a.create_text_label();
        let unlock = a.create_text_label();
        let stored = a.create_text_label();
        // The SATB barrier runs while either mark lane is active.
        a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.active));
        a.load_ptr_disp32(R::V1, R::V3, d(super::lane::YOUNG.active));
        a.or_reg_reg(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, direct);
        // A successful null replacement has no SATB referent. The CAS
        // keeps this true even if another mutator is writing the slot.
        // The remembered-set barrier below still runs.
        a.load_ptr_disp32(R::V0, R::V7, 0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, slow);
        a.atomic_compare_exchange(R::V7, R::V6);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, stored);
        a.bind_text_label(slow);
        for reg in [R::V6, R::V7, R::V8, R::V9] {
            a.push_reg(reg);
        }
        // Serialize the SATB read and replacement with concurrent stores.
        a.call_label(w.lock);
        a.bind_text_label(retry);
        a.load_ptr_disp32(R::V0, R::V7, 0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, store);
        // A null slot is also writable by the fast path. If it just won
        // the CAS, observe its value before trying to replace it.
        a.atomic_compare_exchange(R::V7, R::V6);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, retry);
        a.jmp_label(restore);
        a.bind_text_label(store);
        let replace = a.create_text_label();
        field_offset(a, R::V0, R::V2, replace);
        super::mark::record_previous(a, l);
        a.bind_text_label(replace);
        a.mov_imm64(R::V0, 1);
        a.bind_text_label(restore);
        for reg in [R::V9, R::V8, R::V7, R::V6] {
            a.pop_reg(reg);
        }
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, unlock);
        // A non-null observation excludes fast-path changes.
        a.store_ptr_disp32(R::V7, 0, R::V6);
        a.bind_text_label(unlock);
        a.call_label(w.unlock);
        a.jmp_label(stored);
        a.bind_text_label(direct);
        a.store_ptr_disp32(R::V7, 0, R::V6);
        a.bind_text_label(stored);
    } else {
        a.store_ptr_disp32(R::V7, 0, R::V6);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, YOUNG_END as i32);
    a.jcc_label(C::Below, done);
    a.mov_imm64(R::V1, HEAP_BYTES);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    field_offset(a, R::V6, R::V0, done);
    let young = a.create_text_label();
    a.cmp_reg_imm32(R::V0, YOUNG_END as i32);
    a.jcc_label(C::Below, young);
    a.mov_reg_reg(R::V1, R::V0);
    a.mov_reg_reg(R::V2, R::V7);
    a.call_label(l.record_old_edge);
    a.jmp_label(done);
    a.bind_text_label(young);
    super::remset::record_store(a, l);
    // Certify only the word this store published, and only after recording
    // the slot. A loser can leave the newer value to its own writer.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
    a.and_reg_imm32(R::V1, 1);
    a.mov_imm64(R::V2, 1 << REMEMBERED_MASK.trailing_zeros());
    a.shl_reg_count(R::V2);
    a.mov_reg_reg(R::V0, R::V6);
    a.mov_reg_reg(R::V1, R::V6);
    a.and_reg_imm32(R::V1, !i32::from(REMEMBERED_MASK));
    a.or_reg_reg(R::V1, R::V2);
    a.atomic_compare_exchange(R::V7, R::V1);
    a.bind_text_label(done);
    a.load_ptr_disp32(R::V6, R::V7, 0);
    decode_field(a, R::V6, R::V1);
    a.pop_reg(R::V3);
    a.pop_reg(R::V2);
    a.pop_reg(R::V1);
    a.pop_reg(R::V0);
    a.ret();
}
