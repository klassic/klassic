//! Bounded Old-to-Old slot sets, keyed by the referent's heap page.
//!
//! Record writes and heals conservatively. Entries may outlive a field
//! value, so consumers recheck the slot and the holder page's incarnation.
//! A sparse move normally scans only the rows of the selected pages:
//! the cursor runs over `index * ENTRIES + entry` of the open set. When
//! a selected row is saturated, the phase walks its existing Old holders.
//! Full collection clears the retired half's rows, and sparse retirement
//! clears each source row and advances its holder incarnation.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE, RT_OLD_BASE, RT_OLD_SCAN, RT_OLD_TOP, RT_PHASE_OPEN,
    Runtime, copy::bump, d, fields, lea_rt, reloc_set, sparse_old, store_rt_imm,
};
use crate::gc_abi::HEAP_PAGE_SHIFT;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const ROW_SHIFT: u8 = 11;
pub(super) const ROW_BYTES: u64 = 1 << ROW_SHIFT;
const ENTRIES: i32 = 128;
const ENTRIES_SHIFT: u8 = 7;
const _: () = assert!(ENTRIES == 1 << ENTRIES_SHIFT);
const ENTRY_BASE: i32 = 8;
const PROBES: i32 = 8;
/// An entry names its slot by the heap offset in words.
const SLOT_SHIFT: u8 = 3;
/// This state cannot match the 32-bit incarnation packed into a slot.
const UNINDEXABLE_HOLDER: u64 = 1 << 32;
pub(super) const INDEXED: usize = offset_of!(Runtime, old_sparse_indexed_cycles);
pub(super) const SLOTS: usize = offset_of!(Runtime, old_sparse_indexed_slots);
/// Non-zero while the open set's rows are being scanned.
const ROW: usize = offset_of!(Runtime, old_inbound_row);
const CURSOR: usize = offset_of!(Runtime, old_inbound_cursor);
const END: usize = offset_of!(Runtime, old_inbound_end);
const SLOT: usize = offset_of!(Runtime, old_inbound_slot);
/// Nonzero when existing Old holders must be walked, even after the walk ends.
pub(super) const WALK: usize = offset_of!(Runtime, old_inbound_walk);
pub(super) const INFLIGHT: usize = offset_of!(Runtime, old_helper_inflight);

/// Map a heap offset to its inbound row address, skipping the guard page.
pub(super) fn row_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    page_address(a, reg, ROW_SHIFT, g.layout.old_inbound_rows);
}

fn epoch_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    page_address(a, reg, 3, g.layout.old_inbound_epochs);
}

fn page_address<E: PortableAsm>(a: &mut E, reg: R, shift: u8, base: u64) {
    a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
    a.sub_reg_imm8(reg, 1);
    a.shl_reg_imm8(reg, shift);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, base as i32);
}

/// V1 = target heap offset, V2 = absolute slot address. Preserve all
/// registers. The verifier uses the same table key and probe sequence.
pub(super) fn emit_access<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    for (label, verify) in [(l.record_old_edge, false), (l.check_old_edge, true)] {
        a.bind_text_label(label);
        if l.worker.is_none() {
            a.ret();
            continue;
        }
        let done = a.create_text_label();
        let restore = a.create_text_label();
        let probe = a.create_text_label();
        let saturate = a.create_text_label();
        a.cmp_reg_imm32(R::V1, super::fields::YOUNG_LOW);
        a.jcc_label(C::Below, done);
        a.cmp_reg_u64(R::V1, g.heap_bytes);
        a.jcc_label(C::AboveOrEqual, done);
        let saved = [R::V0, R::V6, R::V7, R::V8, R::V9, R::V10];
        for reg in saved {
            a.push_reg(reg);
        }
        super::scan::page_generation(a, g, R::V1, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, restore);
        a.mov_reg_reg(R::V6, R::V2);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
        a.sub_reg_reg(R::V6, R::V0);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_BASE));
        a.mov_reg_reg(R::V7, R::V6);
        a.sub_reg_reg(R::V7, R::V0);
        a.cmp_reg_u64(R::V7, g.old_half);
        a.jcc_label(C::AboveOrEqual, restore);
        a.mov_reg_reg(R::V9, R::V1);
        a.sub_reg_reg(R::V9, R::V0);
        a.cmp_reg_u64(R::V9, g.old_half);
        a.jcc_label(C::AboveOrEqual, restore);
        a.mov_reg_reg(R::V9, R::V1);
        row_address(a, g, R::V9);
        a.atomic_load_acquire(R::V0, R::V9);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, restore);

        a.mov_reg_reg(R::V7, R::V6);
        epoch_address(a, g, R::V7);
        a.atomic_load_acquire(R::V0, R::V7);
        a.mov_imm64(R::V8, UNINDEXABLE_HOLDER);
        a.cmp_reg_reg(R::V0, R::V8);
        a.jcc_label(C::Equal, saturate);
        a.mov_reg_reg(R::V8, R::V6);
        a.shr_reg_imm8(R::V8, 3);
        a.mov_reg_reg(R::V7, R::V6);
        a.shr_reg_imm8(R::V7, HEAP_PAGE_SHIFT);
        a.xor_reg_reg(R::V8, R::V7);
        a.shl_reg_imm8(R::V0, 32);
        a.shr_reg_imm8(R::V6, SLOT_SHIFT);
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
        a.bind_text_label(saturate);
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

/// In the opening rendezvous, choose how to find existing inbound edges.
pub(super) fn open<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let walk = a.create_text_label();
    let done = a.create_text_label();
    reloc_set::each_set_page(a, |a| {
        a.mov_reg_reg(R::V7, R::V8);
        row_address(a, g, R::V7);
        a.atomic_load_acquire(R::V0, R::V7);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, walk);
    });
    store_rt_imm(a, ROW, 1);
    store_rt_imm(a, CURSOR, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(reloc_set::SET_COUNT));
    a.shl_reg_imm8(R::V0, ENTRIES_SHIFT);
    a.store_ptr_disp32(R::V3, d(END), R::V0);
    bump(a, INDEXED, R::V0);
    a.jmp_label(done);
    a.bind_text_label(walk);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_BASE));
    a.store_ptr_disp32(R::V3, d(WALK), R::V0);
    a.bind_text_label(done);
}

/// With mutators stopped, invalidate every recorded slot in the retired
/// holder page V8 before its payload and bitmap can be reused. Clobbers
/// V0..V2.
pub(super) fn retire<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    a.mov_reg_reg(R::V1, R::V8);
    epoch_address(a, g, R::V1);
    a.load_ptr_disp32(R::V2, R::V1, 0);
    let publish = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V0, UNINDEXABLE_HOLDER);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::Equal, done);
    a.add_reg_imm32(R::V2, 1);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::NotEqual, publish);
    // Invalidate old entries permanently for this holder. New edges from
    // the page saturate only the rows of their actual referents.
    bump(a, super::epoch_wrap::WRAPS, R::V0);
    a.bind_text_label(publish);
    a.atomic_store_release(R::V1, R::V2);
    a.bind_text_label(done);
}

/// The rows of the closed set are retired.
pub(super) fn close<E: PortableAsm>(a: &mut E) {
    store_rt_imm(a, ROW, 0);
    store_rt_imm(a, WALK, 0);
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
    let g = &l.geo;
    let done = a.create_text_label();
    let next = a.create_text_label();
    a.load_ptr_disp32(R::V7, R::V3, d(ROW));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(next);
    a.load_ptr_disp32(R::V0, R::V3, d(CURSOR));
    a.load_ptr_disp32(R::V8, R::V3, d(END));
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::AboveOrEqual, done);
    super::scan::spend(a, paused);
    a.mov_reg_reg(R::V8, R::V0);
    a.add_reg_imm32(R::V8, 1);
    a.store_ptr_disp32(R::V3, d(CURSOR), R::V8);
    load_entry(a, g, next);
    super::worker::remember_read(a, l);
    repair(a, l, fwd, next);
    a.bind_text_label(done);
}

/// Resolve cursor position V0 (set index * ENTRIES + entry) to a managed
/// field word in V0, its target offset in V1, and its slot address in V2.
/// Skip excluded set entries and stale row entries.
fn load_entry<E: PortableAsm>(a: &mut E, g: &HeapGeometry, next: E::TextLabel) {
    a.mov_reg_reg(R::V7, R::V0);
    a.shr_reg_imm8(R::V7, ENTRIES_SHIFT);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.load_ptr_disp32(R::V7, R::V7, d(reloc_set::SET));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, next);
    row_address(a, g, R::V7);
    a.and_reg_imm32(R::V0, ENTRIES - 1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V7, R::V0);
    a.load_ptr_disp32(R::V0, R::V7, ENTRY_BASE);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32 - SLOT_SHIFT);
    a.mov_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_OLD_BASE));
    a.sub_reg_reg(R::V2, R::V7);
    a.cmp_reg_u64(R::V2, g.old_half);
    a.jcc_label(C::AboveOrEqual, next);
    let holder = a.create_text_label();
    // The selected pages' live holders are scanned at their destinations.
    reloc_set::member(a, g, R::V1, R::V7, holder);
    a.jmp_label(next);
    a.bind_text_label(holder);
    a.mov_reg_reg(R::V7, R::V1);
    epoch_address(a, g, R::V7);
    a.atomic_load_acquire(R::V2, R::V7);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, next);
    bump(a, SLOTS, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.atomic_load_acquire(R::V0, R::V2);
    fields::field_offset(a, g, R::V0, R::V1, next);
}

/// V3 = runtime. Return one after processing a slot. Claim from the back
/// of the frozen row so the primary can keep scanning from the front.
/// The lease holds the source page and slots live until the CAS completes.
pub(super) fn emit_helper<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let Some(w) = &l.worker else {
        return;
    };
    let idle = a.create_text_label();
    let unlock_idle = a.create_text_label();
    let next = a.create_text_label();
    let dead = a.create_text_label();
    let heal = a.create_text_label();
    let release = a.create_text_label();
    a.bind_text_label(w.old_help);
    check_work(a, idle);
    a.call_label(w.gc_lock);
    a.bind_text_label(next);
    check_work(a, unlock_idle);
    // V0 is the exclusive upper bound. Once decremented, neither scan
    // can claim this slot again.
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(END), R::V0);
    load_entry(a, g, next);
    reloc_set::member(a, g, R::V1, R::V7, next);
    a.push_reg(R::V2);
    a.push_reg(R::V0);
    lea_rt(a, R::V2, INFLIGHT);
    a.mov_imm64(R::V7, 1);
    a.atomic_store_release(R::V2, R::V7);
    a.call_label(w.unlock);

    sparse_old::require_source(a, g, dead);
    fields::forward_field(a, w.old_help_forward);
    a.jmp_label(heal);
    a.bind_text_label(dead);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(heal);
    a.mov_reg_reg(R::V1, R::V0);
    a.pop_reg(R::V0);
    a.pop_reg(R::V2);
    a.mov_reg_reg(R::V7, R::V0);
    a.atomic_compare_exchange(R::V2, R::V1);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, release);
    a.shr_reg_imm8(R::V1, 16);
    a.call_label(l.record_old_edge);
    a.bind_text_label(release);
    lea_rt(a, R::V1, INFLIGHT);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.mov_imm64(R::V0, 1);
    a.ret();

    a.bind_text_label(unlock_idle);
    a.call_label(w.unlock);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

fn check_work<E: PortableAsm>(a: &mut E, idle: E::TextLabel) {
    for flag in [RT_PHASE_OPEN, ROW] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(END));
    a.load_ptr_disp32(R::V1, R::V3, d(CURSOR));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, idle);
}

/// The front and back of the indexed row have met. Wait between
/// quanta for its last helper lease, then check the published frontier
/// again in case the helper reserved a copy during our previous check.
pub(super) fn join_helper<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    paused: E::TextLabel,
    scan_old: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(ROW));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    lea_rt(a, R::V1, INFLIGHT);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, paused);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_SCAN));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_TOP));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, scan_old);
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
    reloc_set::member(a, &l.geo, R::V1, R::V7, next);
    a.store_ptr_disp32(R::V3, d(SLOT), R::V2);
    sparse_old::require_source(a, &l.geo, dead);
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
