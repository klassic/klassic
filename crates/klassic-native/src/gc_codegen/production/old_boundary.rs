//! The Old lane's Young boundary roots (completion-plan step 1.3).
//!
//! The Old trace does not follow references into Young. Instead, when it
//! starts, it walks every Young object present in the snapshot: the
//! mutator TLAB pages `[space_base, next_page)` and the worker copy pages
//! `[copy_low, space_end)` as they were at the start, each up to its
//! published `allocated_top`. Every Old referent of every such object,
//! live or floating garbage, is offered to the Old lane. Like
//! `kgd_old_young` in `runtime/gc/gc_native_driver.c`, this conservative
//! boundary keeps every Old child of every physically present Young object,
//! so a later walk never meets a reclaimed Old address.
//!
//! Young objects allocated after the start are black for the Old lane: the
//! SATB barrier records every overwritten Old referent, so the Old values
//! such an object can hold were reachable from the snapshot or allocated
//! after it. A promotion during the trace is born black for the same
//! reason: its source is walked here, or was allocated after the start.
//!
//! A Young flip does not wait for the walk, and no pause runs it. The walk
//! keeps reading the snapshot pages after they become from-space: an
//! evacuated object keeps its payload there, and its descriptor is read
//! back through the forwarding word. Walking survivors only at their new
//! addresses would not be enough, because an object that died at the flip
//! may have passed an Old referent to a root or a black object after the
//! snapshot. The relocation phase therefore stays open until the walk is
//! complete (`collect::finish`), so from-space is not reclaimed under it,
//! and the next flip waits for the phase as always. Every site that
//! advances the phase advances the walk first (`step`). Mark validation
//! also requires the walk to be complete (`mark::drain`).
//!
//! The walk runs under the collector lock (or in the relocation quantum
//! that owns the phase state when no worker is alive). Every state word is
//! written there. Field reads race only with null-replacing stores; any
//! other overwrite takes the same lock for its SATB record.
use super::{
    HeapGeometry, Labels, RT_BUDGET, RT_HEAP_BASE, RT_MARK_ACTIVE, RT_NEXT_PAGE, RT_SPACE_BASE,
    RT_SPACE_END, Runtime,
    copy::{DESCRIPTOR, HEADER, bump, footprint, load_copy_low, unless_forwarded},
    d,
    fields::field_offset,
    scan::{page_ptr, spend, spend_field_block},
    store_rt_imm,
    worker::WorkerLabels,
};
use crate::gc_abi::{AllocationPage, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const PENDING: usize = offset_of!(Runtime, old_boundary_pending);
const PAGE: usize = offset_of!(Runtime, old_boundary_page);
/// The snapshot's TLAB page frontier (exclusive).
const END: usize = offset_of!(Runtime, old_boundary_end);
/// The snapshot's lowest worker copy page.
const LOW: usize = offset_of!(Runtime, old_boundary_low);
/// The snapshot's semispace end: the flip moves `RT_SPACE_END`.
const SPACE_END: usize = offset_of!(Runtime, old_boundary_space_end);
/// Heap offset of the next object header, or zero to enter `PAGE`.
const OFFSET: usize = offset_of!(Runtime, old_boundary_offset);
const FIELD: usize = offset_of!(Runtime, old_boundary_field);
const COUNT: usize = offset_of!(Runtime, old_boundary_count);
pub(super) const OBJECTS: usize = offset_of!(Runtime, old_boundary_objects);

/// At the Old mark start, with mutators stopped and the lock held.
/// Clobbers V0 and V1.
pub(super) fn start<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.store_ptr_disp32(R::V3, d(PAGE), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.store_ptr_disp32(R::V3, d(END), R::V0);
    load_copy_low(a, R::V0);
    a.store_ptr_disp32(R::V3, d(LOW), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_END));
    a.store_ptr_disp32(R::V3, d(SPACE_END), R::V0);
    for field in [OFFSET, FIELD, COUNT] {
        store_rt_imm(a, field, 0);
    }
    store_rt_imm(a, PENDING, 1);
}

/// Jump to `pending` while an active Old mark has not finished its walk.
/// Clobbers V0.
pub(super) fn if_pending<E: PortableAsm>(a: &mut E, pending: E::TextLabel) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V0, R::V3, d(PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, pending);
    a.bind_text_label(done);
}

/// Before a site advances or closes the relocation phase (lock held, or
/// the owning quantum): one bounded walk step while the walk is pending.
/// Jumps to `unfinished` if the walk needs more; otherwise falls through
/// with nothing left to walk. Clobbers the walk's registers.
pub(super) fn step<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    budget: u64,
    unfinished: E::TextLabel,
) {
    let Some(w) = &l.worker else {
        return;
    };
    let done = a.create_text_label();
    let walk = a.create_text_label();
    if_pending(a, walk);
    a.jmp_label(done);
    a.bind_text_label(walk);
    a.mov_imm64(R::V0, budget);
    a.store_ptr_disp32(R::V3, d(RT_BUDGET), R::V0);
    a.call_label(w.old_boundary);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, unfinished);
    a.bind_text_label(done);
}

/// `step` for a mutator quantum: the walk advances in `pace::run` chunks
/// until the armed time budget or `cap` units run out, then jumps to
/// `unfinished`; falls through once nothing is left to walk.
pub(super) fn paced_step<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    cap: u64,
    unfinished: E::TextLabel,
) {
    let Some(w) = &l.worker else {
        return;
    };
    let done = a.create_text_label();
    let walk = a.create_text_label();
    if_pending(a, walk);
    a.jmp_label(done);
    a.bind_text_label(walk);
    let entry = w.old_boundary;
    super::pace::run(
        a,
        RT_BUDGET,
        Some(cap),
        super::pace::CHUNK,
        |a| a.call_label(entry),
        done,
    );
    a.jmp_label(unfinished);
    a.bind_text_label(done);
}

/// `old_boundary` (V3 = runtime, lock held, budget in `RT_BUDGET`):
/// V0 = 1 once the walk is complete, 0 when the budget ran out. A later
/// call resumes inside the same object. Clobbers V0, V1, V2, V6..V9.
pub(super) fn emit<E: PortableAsm>(a: &mut E, g: &HeapGeometry, w: &WorkerLabels<E::TextLabel>) {
    let object = a.create_text_label();
    let fields = a.create_text_label();
    let field_loop = a.create_text_label();
    let next_field = a.create_text_label();
    let object_done = a.create_text_label();
    let next_page = a.create_text_label();
    let enter_page = a.create_text_label();
    let chain_b = a.create_text_label();
    let in_range = a.create_text_label();
    let complete = a.create_text_label();
    let paused = a.create_text_label();
    a.bind_text_label(w.old_boundary);
    a.load_ptr_disp32(R::V0, R::V3, d(PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, complete);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::Below, field_loop);

    // The next object of the current page, below its published top. Every
    // header below the top was written before the top was released.
    a.bind_text_label(object);
    a.load_ptr_disp32(R::V1, R::V3, d(OFFSET));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, enter_page);
    a.load_ptr_disp32(R::V0, R::V3, d(PAGE));
    page_ptr(a, R::V8, R::V0, R::V2);
    a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_load_acquire(R::V2, R::V8);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, next_page);
    spend(a, paused);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    // After a flip an evacuated source keeps its payload but its
    // descriptor word forwards: read the descriptor from the copy, which
    // cannot move again before the walk completes.
    let plain = a.create_text_label();
    unless_forwarded(a, R::V0, R::V9, plain);
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V9);
    a.load_ptr_disp32(R::V0, R::V0, DESCRIPTOR);
    a.bind_text_label(plain);
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.mov_imm64(R::V7, 0);
    // Reference-bearing descriptors: 2 and 4 (skip the list's length word).
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, object_done);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(COUNT), R::V6);
    a.store_ptr_disp32(R::V3, d(FIELD), R::V7);
    bump(a, OBJECTS, R::V0);

    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, object_done);
    spend_field_block(a, paused);
    a.shl_reg_imm8(R::V7, 3);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(OFFSET));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V0, R::V7, HEADER);
    field_offset(a, g, R::V0, R::V2, next_field);
    // Only Old referents are boundary roots of the Old lane.
    super::scan::page_generation(a, g, R::V2, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next_field);
    a.call_label(w.mark_ref);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(FIELD), R::V7);
    a.jmp_label(field_loop);

    a.bind_text_label(object_done);
    store_rt_imm(a, FIELD, 0);
    store_rt_imm(a, COUNT, 0);
    a.load_ptr_disp32(R::V1, R::V3, d(OFFSET));
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    footprint(a, R::V6, R::V0);
    a.add_reg_reg(R::V1, R::V6);
    a.store_ptr_disp32(R::V3, d(OFFSET), R::V1);
    a.jmp_label(object);

    a.bind_text_label(next_page);
    a.load_ptr_disp32(R::V0, R::V3, d(PAGE));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(PAGE), R::V0);
    // Pages bound after the start hold only objects born black.
    a.bind_text_label(enter_page);
    a.load_ptr_disp32(R::V0, R::V3, d(PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, in_range);
    a.load_ptr_disp32(R::V1, R::V3, d(LOW));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, chain_b);
    a.mov_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(PAGE), R::V0);
    a.bind_text_label(chain_b);
    a.load_ptr_disp32(R::V1, R::V3, d(SPACE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, complete);
    a.bind_text_label(in_range);
    page_ptr(a, R::V8, R::V0, R::V2);
    a.load_ptr_disp32(R::V1, R::V8, d(offset_of!(AllocationPage, start)));
    a.store_ptr_disp32(R::V3, d(OFFSET), R::V1);
    a.jmp_label(object);

    a.bind_text_label(complete);
    store_rt_imm(a, PENDING, 0);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(paused);
    a.mov_imm64(R::V0, 0);
    a.ret();
}
