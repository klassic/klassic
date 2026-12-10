//! Scoped pins (completion plan step 4.3, G13): a runtime-internal API
//! that lets native code read an object's bytes in place, for example a
//! blocking `write` of a heap string, while other threads collect.
//!
//! A pin holds the Old page of one object. Its count lives in a per-Old-
//! page table (`Layout::old_pins`), beside a count per Old half
//! (`Runtime::pins_half`). The collector never waits for a pin:
//!
//! - A sparse relocation set leaves out a pinned page when it opens
//!   (`reloc_set::open`), as it leaves out a page whose inbound row
//!   saturated. Opening is a rendezvous: a pinning thread is parked or
//!   blocked there, so the counts it reads are those of every pin taken.
//! - A full flip moves the whole Old half whatever is pinned: the pinned
//!   bytes stay where they are, in the half it leaves. When that phase
//!   finishes and the half still holds pins, the reclamation job does not
//!   zero it and the uncommit worker does not release it; the half is
//!   recorded as dirty (`Runtime::pins_dirty_half`). A later job zeroes it
//!   once its pins are gone (`zero_old_half`); pins in a half only end
//!   after it was left, since `pin_begin` only pins the current half.
//!   When the coming flip is full and the half is still dirty, the
//!   allocation stall before it does not leave that to a job: once the pins
//!   are gone it zeroes the half itself in bounded steps under the
//!   collector lock (`stall_step`, 64 KiB per lock hold, like the worker's
//!   reclamation), and while they remain it waits. A Young flip does not
//!   wait. The full flip therefore finds the half clean. Only a pin that
//!   ends inside the stop itself (a blocked writer finishing) leaves work
//!   there: the flip then zeroes the rest of the half (`before_full_flip`),
//!   and fails as a runtime invariant if a pin still holds it, since a pin
//!   would have outlived two full collections.
//!
//! `pin_begin` takes a RootCell, not an address, so that the caller keeps
//! the object reachable and the pin names its current copy: it reads the
//! cell through `root_load` (which relocates a moving object), and only
//! then, with no safepoint in between, counts the pin. An object outside
//! the current Old half (Young, or a large one across a page boundary) is
//! not pinned: the caller copies its bytes out instead, as before. A page
//! that is already in an open relocation set is refused as well.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE, Runtime, d, fields::heap_offset, imm, load_runtime,
};
use crate::gc_abi::{HEAP_PAGE_SHIFT, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const HALF: usize = offset_of!(Runtime, pins_half);
pub(super) const DIRTY: usize = offset_of!(Runtime, pins_dirty_half);
pub(super) const TAKEN: usize = offset_of!(Runtime, pins_taken);
pub(super) const REFUSED: usize = offset_of!(Runtime, pins_refused);
pub(super) const EXCLUDED: usize = offset_of!(Runtime, pins_excluded);
pub(super) const DEFERRED: usize = offset_of!(Runtime, pins_deferred);
pub(super) const DEFERRED_ZEROED: usize = offset_of!(Runtime, pins_deferred_zeroed);
pub(super) const FLIP_ZEROED: usize = offset_of!(Runtime, pins_flip_zeroed);
pub(super) const DIRTY_DONE: usize = offset_of!(Runtime, pins_dirty_done);
pub(super) const STALL_STEPS: usize = offset_of!(Runtime, pins_stall_steps);
const HEADER: i32 = size_of::<ObjectHeader>() as i32;

/// Old heap offset in `reg` -> the address of its page's pin count.
pub(super) fn page_entry<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    a.sub_reg_imm32(reg, imm(g.young_end));
    a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(reg, 3);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, g.layout.old_pins as i32);
}

/// Old heap offset in `reg` -> the address of its half's pin count.
fn half_entry<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    let first = a.create_text_label();
    let done = a.create_text_label();
    a.cmp_reg_imm32(reg, imm(g.young_end + g.old_half));
    a.jcc_label(C::Below, first);
    a.mov_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, d(HALF + 8));
    a.jmp_label(done);
    a.bind_text_label(first);
    a.mov_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, d(HALF));
    a.bind_text_label(done);
}

/// `[address] += delta`, atomically and as a full barrier. Clobbers V0
/// and `scratch`.
fn atomic_add<E: PortableAsm>(a: &mut E, address: R, delta: i32, scratch: R, expected: R) {
    let retry = a.create_text_label();
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, address);
    a.mov_reg_reg(expected, R::V0);
    a.mov_reg_reg(scratch, R::V0);
    a.add_reg_imm32(scratch, delta);
    a.atomic_compare_exchange(address, scratch);
    a.cmp_reg_reg(R::V0, expected);
    a.jcc_label(C::NotEqual, retry);
    a.atomic_fence();
}

/// The page whose pin count is at `page` and the half count at `half`:
/// add `delta` to both. Clobbers V0, V1, V9.
fn count<E: PortableAsm>(a: &mut E, page: R, half: R, delta: i32) {
    atomic_add(a, page, delta, R::V1, R::V9);
    atomic_add(a, half, delta, R::V1, R::V9);
}

pub(super) fn emit_pins<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;

    // pin_begin
    let saved = [R::V1, R::V2, R::V6, R::V7, R::V8, R::V9, R::V3];
    let refuse = a.create_text_label();
    let undo = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.pin_begin);
    for reg in saved {
        a.push_reg(reg);
    }
    a.mov_reg_reg(R::V6, R::V1);
    load_runtime(a, runtime);
    a.call_label(l.root_load);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, refuse);
    a.mov_reg_reg(R::V7, R::V0);
    heap_offset(a, g, R::V0, R::V1, refuse);
    // V2 = the header's offset: the object must lie in the current Old
    // half, in one page.
    a.mov_reg_reg(R::V2, R::V1);
    a.sub_reg_imm32(R::V2, HEADER);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::Below, refuse);
    a.add_reg_reg(R::V1, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    let sized = a.create_text_label();
    a.jcc_label(C::Equal, sized);
    a.sub_reg_imm32(R::V1, 1);
    a.bind_text_label(sized);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, refuse);
    a.mov_reg_reg(R::V0, R::V2);
    a.shr_reg_imm8(R::V0, HEAP_PAGE_SHIFT);
    a.shr_reg_imm8(R::V1, HEAP_PAGE_SHIFT);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, refuse);
    a.mov_reg_reg(R::V8, R::V2);
    page_entry(a, g, R::V8);
    half_entry(a, g, R::V2);
    count(a, R::V8, R::V2, 1);
    // A page in an open relocation set moves: refuse it. The set table
    // parallels the pin table.
    a.load_ptr_disp32(
        R::V0,
        R::V8,
        g.layout.old_reloc_index as i32 - g.layout.old_pins as i32,
    );
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, undo);
    super::copy::bump(a, TAKEN, R::V0);
    a.mov_reg_reg(R::V0, R::V7);
    a.jmp_label(done);
    a.bind_text_label(undo);
    count(a, R::V8, R::V2, -1);
    a.bind_text_label(refuse);
    super::copy::bump(a, REFUSED, R::V0);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    for reg in saved.iter().rev() {
        a.pop_reg(*reg);
    }
    a.ret();

    // pin_end
    let saved = [R::V0, R::V1, R::V2, R::V8, R::V9, R::V3];
    let done = a.create_text_label();
    a.bind_text_label(l.pin_end);
    for reg in saved {
        a.push_reg(reg);
    }
    load_runtime(a, runtime);
    heap_offset(a, g, R::V0, R::V1, done);
    a.sub_reg_imm32(R::V1, HEADER);
    a.mov_reg_reg(R::V8, R::V1);
    page_entry(a, g, R::V8);
    a.mov_reg_reg(R::V2, R::V1);
    half_entry(a, g, R::V2);
    count(a, R::V8, R::V2, -1);
    a.bind_text_label(done);
    for reg in saved.iter().rev() {
        a.pop_reg(*reg);
    }
    a.ret();
}

/// In `reloc_set::open` (opening rendezvous): V8 = a candidate page's heap
/// offset. Jump to `pinned` when a pin holds it. Clobbers V0 and V6.
pub(super) fn if_pinned<E: PortableAsm>(a: &mut E, g: &HeapGeometry, pinned: E::TextLabel) {
    a.mov_reg_reg(R::V6, R::V8);
    page_entry(a, g, R::V6);
    a.atomic_load_acquire(R::V0, R::V6);
    a.test_reg_reg(R::V0, R::V0);
    let free = a.create_text_label();
    a.jcc_label(C::Equal, free);
    super::copy::bump(a, EXCLUDED, R::V0);
    a.jmp_label(pinned);
    a.bind_text_label(free);
}

/// In `reclaim::open_job` (lock held): the Old-half zero range, `cursor`
/// and `limit` (qwords). After a full flip it is the half just left,
/// unless pins still hold it (then that half is dirty and nothing is
/// zeroed now); otherwise it is a dirty half whose pins are gone, if any.
/// Clobbers V0, V1, V2.
pub(super) fn zero_old_half<E: PortableAsm>(a: &mut E, g: &HeapGeometry, cursor: i32, limit: i32) {
    let not_full = a.create_text_label();
    let defer = a.create_text_label();
    let set = a.create_text_label();
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, not_full);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_FROM));
    half_entry(a, g, R::V0);
    a.atomic_load_acquire(R::V0, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, defer);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_OLD_FROM));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.sub_reg_reg(R::V1, R::V2);
    a.shr_reg_imm8(R::V1, 3);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.jmp_label(set);
    a.bind_text_label(defer);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_OLD_FROM));
    a.add_reg_imm32(R::V2, 1);
    a.store_ptr_disp32(R::V3, d(DIRTY), R::V2);
    super::copy::bump(a, DEFERRED, R::V0);
    a.jmp_label(set);
    a.bind_text_label(not_full);
    a.load_ptr_disp32(R::V2, R::V3, d(DIRTY));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, set);
    a.sub_reg_imm32(R::V2, 1);
    a.mov_reg_reg(R::V0, R::V2);
    half_entry(a, g, R::V0);
    a.atomic_load_acquire(R::V0, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, set);
    super::store_rt_imm(a, DIRTY, 0);
    rest_of_dirty(a, g, R::V2, R::V2);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    super::copy::bump(a, DEFERRED_ZEROED, R::V0);
    a.bind_text_label(set);
    a.store_ptr_disp32(R::V3, limit, R::V1);
}

/// In `uncommit::arm`: jump to `dirty` while an Old half waits for its
/// pins, so the uncommit worker leaves it alone. Clobbers V0.
pub(super) fn if_dirty<E: PortableAsm>(a: &mut E, dirty: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, dirty);
}

/// In a full flip's stop, before the Old halves trade places: the half it
/// is about to fill must be clean. A dirty one is zeroed here once no pin
/// holds it. Preserves V1; clobbers the caller-saved registers.
pub(super) fn before_full_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let clean = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(DIRTY));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, clean);
    a.push_reg(R::V1);
    a.sub_reg_imm32(R::V2, 1);
    a.mov_reg_reg(R::V0, R::V2);
    half_entry(a, g, R::V0);
    a.atomic_load_acquire(R::V0, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    rest_of_dirty(a, g, R::V2, R::V7);
    a.call_label(l.zero);
    super::store_rt_imm(a, DIRTY, 0);
    super::copy::bump(a, FLIP_ZEROED, R::V0);
    a.pop_reg(R::V1);
    a.bind_text_label(clean);
}

/// `half` = the dirty half's heap offset -> `dst` = the first qword the
/// stall has not zeroed, V1 = the qwords left; resets the stall's
/// progress. Clobbers V0; `dst` may be `half`.
fn rest_of_dirty<E: PortableAsm>(a: &mut E, g: &HeapGeometry, half: R, dst: R) {
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY_DONE));
    a.mov_imm64(R::V1, g.old_half / 8);
    a.sub_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, half);
    a.load_ptr_disp32(dst, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(dst, R::V0);
    super::store_rt_imm(a, DIRTY_DONE, 0);
}

/// Jump to `pending` when the coming flip is full and an Old half is still
/// dirty: the stall zeroes it, or waits for its pins to end. A Young flip
/// leaves it to the next reclamation job. V3 = runtime; clobbers V0, V1,
/// V2.
pub(super) fn if_stall_pending<E: PortableAsm>(a: &mut E, g: &HeapGeometry, pending: E::TextLabel) {
    let clean = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, clean);
    super::stall::unless_full(a, g, clean);
    a.jmp_label(pending);
    a.bind_text_label(clean);
}

/// In the allocation stall, lock held, no phase or reclamation job open,
/// when the coming flip is full: zero up to 64 KiB of a dirty half whose
/// pins are gone, or wait while pins remain; either way jump to `next`,
/// which releases the lock. Falls through when there is nothing to do.
/// V3 = runtime; clobbers V0, V1, V2, V7.
pub(super) fn stall_step<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, next: E::TextLabel) {
    let g = &l.geo;
    let nothing = a.create_text_label();
    let pinned = a.create_text_label();
    let fits = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(DIRTY));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, nothing);
    super::stall::unless_full(a, g, nothing);
    a.load_ptr_disp32(R::V2, R::V3, d(DIRTY));
    a.sub_reg_imm32(R::V2, 1);
    a.mov_reg_reg(R::V0, R::V2);
    half_entry(a, g, R::V0);
    a.atomic_load_acquire(R::V0, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, pinned);
    // V7 = next qword, V1 = min(left, chunk).
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY_DONE));
    a.mov_imm64(R::V1, g.old_half / 8);
    a.sub_reg_reg(R::V1, R::V0);
    a.cmp_reg_imm32(R::V1, super::reclaim::WORKER_CHUNK as i32);
    a.jcc_label(C::Below, fits);
    a.mov_imm64(R::V1, super::reclaim::WORKER_CHUNK);
    a.bind_text_label(fits);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V2);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.push_reg(R::V1);
    a.push_reg(R::V1);
    a.call_label(l.zero);
    a.pop_reg(R::V1);
    a.pop_reg(R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY_DONE));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(DIRTY_DONE), R::V0);
    super::copy::bump(a, STALL_STEPS, R::V1);
    a.cmp_reg_imm32(R::V0, imm(g.old_half / 8));
    a.jcc_label(C::Below, next);
    super::store_rt_imm(a, DIRTY, 0);
    super::store_rt_imm(a, DIRTY_DONE, 0);
    super::copy::bump(a, DEFERRED_ZEROED, R::V0);
    a.jmp_label(next);
    a.bind_text_label(pinned);
    a.jmp_label(next);
    a.bind_text_label(nothing);
}
