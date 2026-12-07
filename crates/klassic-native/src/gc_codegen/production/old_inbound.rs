//! Bounded Old-to-Old slot sets, keyed by the referent's heap page.
//!
//! Record writes and heals conservatively. Entries may outlive a field
//! value, so consumers recheck the slot and the holder page's incarnation.
//! A saturated row sends its relocation through the full inbound walk.
//! Full collection clears the retired half's rows, and sparse retirement
//! clears the source row and advances its holder incarnation.
use super::{
    HEAP_BYTES, L, Labels, RT_HEAP_BASE, RT_OLD_BASE, RT_OLD_SCAN, RT_RO_LO, Runtime, YOUNG_END,
    copy::bump, d, fields, sparse_old, store_rt_imm,
};
use crate::gc_abi::HEAP_PAGE_SHIFT;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const ROW_SHIFT: u8 = 11;
pub(super) const ROW_BYTES: u64 = 1 << ROW_SHIFT;
const ENTRIES: i32 = 128;
const ENTRY_BASE: i32 = 8;
const PROBES: i32 = 8;
pub(super) const INDEXED: usize = offset_of!(Runtime, old_sparse_indexed_cycles);
pub(super) const SLOTS: usize = offset_of!(Runtime, old_sparse_indexed_slots);
const ROW: usize = offset_of!(Runtime, old_inbound_row);
const CURSOR: usize = offset_of!(Runtime, old_inbound_cursor);
const SLOT: usize = offset_of!(Runtime, old_inbound_slot);

/// Map an Old heap offset to its inbound row address.
pub(super) fn row_address<E: PortableAsm>(a: &mut E, reg: R) {
    page_address(a, reg, ROW_SHIFT, L.old_inbound_rows);
}

fn epoch_address<E: PortableAsm>(a: &mut E, reg: R) {
    page_address(a, reg, 3, L.old_inbound_epochs);
}

fn page_address<E: PortableAsm>(a: &mut E, reg: R, shift: u8, base: u64) {
    a.sub_reg_imm32(reg, YOUNG_END as i32);
    a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(reg, shift);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, base as i32);
}

/// V1 = target heap offset, V2 = absolute slot address. Preserve all
/// registers. The verifier uses the same table key and probe sequence.
pub(super) fn emit_access<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    for (label, verify) in [(l.record_old_edge, false), (l.check_old_edge, true)] {
        a.bind_text_label(label);
        if l.worker.is_none() {
            a.ret();
            continue;
        }
        let done = a.create_text_label();
        let restore = a.create_text_label();
        let probe = a.create_text_label();
        a.cmp_reg_imm32(R::V1, YOUNG_END as i32);
        a.jcc_label(C::Below, done);
        a.cmp_reg_imm32(R::V1, HEAP_BYTES as i32);
        a.jcc_label(C::AboveOrEqual, done);
        let saved = [R::V0, R::V6, R::V7, R::V8, R::V9, R::V10];
        for reg in saved {
            a.push_reg(reg);
        }
        a.mov_reg_reg(R::V6, R::V2);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
        a.sub_reg_reg(R::V6, R::V0);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_BASE));
        a.mov_reg_reg(R::V7, R::V6);
        a.sub_reg_reg(R::V7, R::V0);
        a.cmp_reg_imm32(R::V7, super::OLD_HALF as i32);
        a.jcc_label(C::AboveOrEqual, restore);
        a.mov_reg_reg(R::V9, R::V1);
        a.sub_reg_reg(R::V9, R::V0);
        a.cmp_reg_imm32(R::V9, super::OLD_HALF as i32);
        a.jcc_label(C::AboveOrEqual, restore);
        a.mov_reg_reg(R::V9, R::V1);
        row_address(a, R::V9);
        a.atomic_load_acquire(R::V0, R::V9);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, restore);

        a.mov_reg_reg(R::V7, R::V6);
        epoch_address(a, R::V7);
        a.atomic_load_acquire(R::V0, R::V7);
        a.mov_reg_reg(R::V8, R::V6);
        a.shr_reg_imm8(R::V8, 3);
        a.mov_reg_reg(R::V7, R::V6);
        a.shr_reg_imm8(R::V7, HEAP_PAGE_SHIFT);
        a.xor_reg_reg(R::V8, R::V7);
        a.shl_reg_imm8(R::V0, 32);
        a.or_reg_reg(R::V6, R::V0);
        a.mov_imm64(R::V10, PROBES as u64);
        a.bind_text_label(probe);
        a.and_reg_imm32(R::V8, ENTRIES - 1);
        a.mov_reg_reg(R::V7, R::V8);
        a.shl_reg_imm8(R::V7, 3);
        a.add_reg_reg(R::V7, R::V9);
        a.add_reg_imm32(R::V7, ENTRY_BASE);
        a.atomic_load_acquire(R::V0, R::V7);
        a.cmp_reg_reg(R::V0, R::V6);
        a.jcc_label(C::Equal, restore);
        if !verify {
            let occupied = a.create_text_label();
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, occupied);
            a.atomic_compare_exchange(R::V7, R::V6);
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, restore);
            a.cmp_reg_reg(R::V0, R::V6);
            a.jcc_label(C::Equal, restore);
            a.bind_text_label(occupied);
        }
        a.add_reg_imm32(R::V8, 1);
        a.sub_reg_imm8(R::V10, 1);
        a.test_reg_reg(R::V10, R::V10);
        a.jcc_label(C::NotEqual, probe);
        if verify {
            a.jmp_label(l.fail);
        } else {
            a.mov_imm64(R::V0, 1);
            a.atomic_store_release(R::V9, R::V0);
        }
        a.bind_text_label(restore);
        for reg in saved.into_iter().rev() {
            a.pop_reg(reg);
        }
        a.bind_text_label(done);
        a.ret();
    }
}

/// Choose the indexed scan during the opening rendezvous, or rewind the
/// linear Old scan if this row was saturated before the pause.
pub(super) fn open<E: PortableAsm>(a: &mut E) {
    let fallback = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_RO_LO));
    row_address(a, R::V1);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, fallback);
    a.store_ptr_disp32(R::V3, d(ROW), R::V1);
    store_rt_imm(a, CURSOR, 0);
    bump(a, INDEXED, R::V0);
    a.jmp_label(done);
    a.bind_text_label(fallback);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_BASE));
    a.store_ptr_disp32(R::V3, d(RT_OLD_SCAN), R::V0);
    a.bind_text_label(done);
}

/// With mutators stopped, invalidate every recorded slot in the retired
/// holder page before its payload and bitmap can be reused.
pub(super) fn retire<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    store_rt_imm(a, ROW, 0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_RO_LO));
    epoch_address(a, R::V1);
    a.load_ptr_disp32(R::V2, R::V1, 0);
    a.add_reg_imm32(R::V2, 1);
    a.mov_imm64(R::V0, u32::MAX as u64);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::Above, l.fail);
    a.atomic_store_release(R::V1, R::V2);
}

/// Process the frozen row in quanta. A page incarnation mismatch can
/// indicate a RawBytes allocation at the old slot address: skip it
/// without touching its payload.
pub(super) fn scan<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    paused: E::TextLabel,
) {
    let done = a.create_text_label();
    let next = a.create_text_label();
    a.load_ptr_disp32(R::V7, R::V3, d(ROW));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(next);
    a.load_ptr_disp32(R::V0, R::V3, d(CURSOR));
    a.cmp_reg_imm32(R::V0, ENTRIES);
    a.jcc_label(C::AboveOrEqual, done);
    super::scan::spend(a, paused);
    a.mov_reg_reg(R::V8, R::V0);
    a.add_reg_imm32(R::V8, 1);
    a.store_ptr_disp32(R::V3, d(CURSOR), R::V8);
    a.shl_reg_imm8(R::V0, 3);
    a.load_ptr_disp32(R::V7, R::V3, d(ROW));
    a.add_reg_reg(R::V7, R::V0);
    a.load_ptr_disp32(R::V0, R::V7, ENTRY_BASE);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    a.mov_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_OLD_BASE));
    a.sub_reg_reg(R::V2, R::V7);
    a.cmp_reg_imm32(R::V2, super::OLD_HALF as i32);
    a.jcc_label(C::AboveOrEqual, next);
    let holder = a.create_text_label();
    // The selected page's live holders are scanned at their destinations.
    sparse_old::source_offset(a, holder);
    a.jmp_label(next);
    a.bind_text_label(holder);
    a.mov_reg_reg(R::V7, R::V1);
    epoch_address(a, R::V7);
    a.atomic_load_acquire(R::V2, R::V7);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, next);
    bump(a, SLOTS, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    super::worker::remember_read(a, l);
    fields::field_offset(a, R::V0, R::V1, next);
    repair(a, l, fwd, next);
    a.bind_text_label(done);
}

/// Repair a pre-existing Old slot, from either scan path. V0 = field
/// word, V1 = target offset, V2 = slot. Other targets are untouched.
pub(super) fn repair<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    next: E::TextLabel,
) {
    let dead = a.create_text_label();
    let heal = a.create_text_label();
    sparse_old::source_offset(a, next);
    a.store_ptr_disp32(R::V3, d(SLOT), R::V2);
    sparse_old::require_source(a, dead);
    fields::forward_field(a, fwd);
    a.jmp_label(heal);
    a.bind_text_label(dead);
    // The previous mark ruled out any live holder of this target.
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(heal);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(SLOT));
    super::worker::heal(a, l, next);
    a.shr_reg_imm8(R::V1, 16);
    a.call_label(l.record_old_edge);
    a.jmp_label(next);
}
