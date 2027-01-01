//! Reuse, merge, and split large RawBytes extents in the active Old half.
//!
//! Only a validated mark followed by weak processing can identify dead
//! extents. Reclamation merges adjacent extents. Promotion windows need
//! cleared descriptors before concurrent bump allocation, but ordinary
//! RawBytes can wait until a request takes its share of a dead extent.
//! A split allocates from the tail. The allocator publishes the tail's start
//! with a fresh header.
//!
//! Only dead RawBytes become extents: a dead pointer object may still own
//! remembered slots, which must not come to name the bytes of a later
//! string. Any object kind can be placed into an extent (step 3.4). A
//! direct large allocation finds a zeroed payload and registers its fields
//! through the store barrier; a worker copy of a pointer object is scanned
//! from the phase's list (`old_holes.rs`).
use super::header::ObjectHeader;
use super::{
    HeapGeometry, Labels, MAX_PAYLOAD, RT_FULL, RT_FULL_COLLECTIONS, RT_HEAP_BASE, RT_MARK_VALID,
    RT_OLD_BASE, RT_OLD_TOP, RT_PHASE_OPEN, RT_RC_BUDGET, RT_RC_STAGE, Runtime, copy, d, mark,
    starts, store_rt_imm, threads,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

// Small heaps rely on promotion windows to avoid Full collections. For
// larger heaps keep those windows for small runs and prepare big buffers
// on demand. Discarding collectors must still clear before uncommitting.
fn lazy_clear<L>(l: &Labels<L>) -> bool {
    l.discard_payload.is_none() && l.geo.old_capacity >= super::geometry::MAX_OLD_TRIGGER
}

pub(super) const CAPACITY: usize = 16;
const CURSOR: usize = offset_of!(Runtime, old_reuse_cursor);
const END: usize = offset_of!(Runtime, old_reuse_end);
/// Nonzero while a job prepares the pool (`old_runs::extend`).
pub(super) const PREPARE_END: usize = END;
const ZEROED: usize = offset_of!(Runtime, old_reuse_zeroed);
pub(super) const LEN: usize = offset_of!(Runtime, old_reuse_len);
pub(super) const EXTENTS: i32 = offset_of!(Runtime, old_reuse_extents) as i32;
pub(super) const REUSED: usize = offset_of!(Runtime, old_reused_allocations);
pub(super) const REUSED_BYTES: usize = offset_of!(Runtime, old_reused_bytes);
pub(super) const SPLIT: usize = offset_of!(Runtime, old_split_allocations);
pub(super) const COALESCED: usize = offset_of!(Runtime, old_coalesced_extents);
pub(super) const TRIMMED: usize = offset_of!(Runtime, old_trimmed_bytes);
pub(super) const RAW_BYTES: i8 = 1;
pub(super) const CLEAR_BIT: i32 = 1;
/// A directory entry of a dead run's core or a window's rest (`old_runs.rs`,
/// `old_window.rs`): only those extents open a promotion window.
pub(super) const RUN_BIT: i32 = 2;
const DESC: i32 = offset_of!(ObjectHeader, descriptor_id) as i32;
const HEADER: i32 = copy::HEADER;
pub(super) const MIN_EXTENT: i32 = (MAX_PAYLOAD + 1).next_multiple_of(16) as i32 + HEADER;

pub(super) fn directory_entry<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    page_offset: R,
    entry: R,
) {
    a.mov_reg_reg(entry, page_offset);
    a.sub_reg_imm32(entry, HEAP_PAGE_BYTES as i32);
    a.shr_reg_imm8(entry, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(entry, 4);
    a.add_reg_reg(entry, R::V3);
    a.add_reg_imm32(entry, g.layout.old_large_extents as i32);
}

/// Record an Old allocation (encoded reference in V0, preserved). Each
/// matching extent is wider than a page, so its header owns the entry.
/// The directory is read only after all allocations in the snapshot have
/// published. Tag entries with the Old incarnation instead of clearing them.
/// A large pointer object can take an exact extent whose entry still names
/// the same header as cleared: retire the entry instead.
pub(super) fn record<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let tag = a.create_text_label();
    a.mov_reg_reg(R::V6, R::V0);
    a.shr_reg_imm8(R::V6, 16);
    a.sub_reg_imm32(R::V6, HEADER);
    a.load_ptr(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    super::header::load_size(a, R::V1, R::V7, super::header::AT_HEADER);
    a.cmp_reg_imm32(R::V1, MAX_PAYLOAD as i32 + 1);
    a.jcc_label(C::Below, done);
    a.load_ptr(R::V2, R::V7, DESC);
    directory_entry(a, g, R::V6, R::V7);
    a.mov_imm64(R::V1, 0);
    a.cmp_reg_imm8(R::V2, RAW_BYTES);
    a.jcc_label(C::NotEqual, tag);
    a.store_ptr(R::V7, 0, R::V6);
    a.load_ptr(R::V1, R::V3, d(RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V1, 1);
    a.bind_text_label(tag);
    a.add_reg_imm32(R::V7, 8);
    a.atomic_store_release(R::V7, R::V1);
    a.bind_text_label(done);
}

/// A Full flip invalidates cached offsets. A newly validated mark replaces
/// the candidates, starting after weak handles to dead objects were retired.
pub(super) fn open<E: PortableAsm>(a: &mut E) {
    let full = a.create_text_label();
    let done = a.create_text_label();
    store_rt_imm(a, END, 0);
    a.load_ptr(R::V0, R::V3, d(RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, full);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_VALID));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V0, R::V3, d(RT_OLD_BASE));
    a.store_ptr(R::V3, d(CURSOR), R::V0);
    a.load_ptr(R::V0, R::V3, d(offset_of!(Runtime, old_mark_limit)));
    a.store_ptr(R::V3, d(END), R::V0);
    store_rt_imm(a, ZEROED, 0);
    a.bind_text_label(full);
    store_rt_imm(a, LEN, 0);
    a.bind_text_label(done);
}

/// A mark job rebuilds the pool from the directory under the mark it
/// just finished (`reclaim::open_mark_job`).
pub(super) fn open_after_mark<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_OLD_BASE));
    a.store_ptr(R::V3, d(CURSOR), R::V0);
    a.load_ptr(R::V0, R::V3, d(offset_of!(Runtime, old_mark_limit)));
    a.store_ptr(R::V3, d(END), R::V0);
    store_rt_imm(a, ZEROED, 0);
    store_rt_imm(a, LEN, 0);
}

pub(super) fn stop_preparing<E: PortableAsm>(a: &mut E) {
    store_rt_imm(a, END, 0);
}

/// Give a direct large allocation first use of the pool. `take_extent`
/// refuses while a reclamation job is open, so wait for a job that is
/// preparing extents, and also for one that leaves a filled pool alone:
/// this allocation may have closed the relocation, and thereby opened the
/// job, itself. The caller drives the job outside a pause and retries the
/// pool before reserving more Old bump space.
pub(super) fn wait_if_preparing<E: PortableAsm>(a: &mut E, wait: E::TextLabel) {
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    for field in [END, LEN] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, wait);
    }
    a.bind_text_label(done);
}

/// Run before reclaiming the mark bitmap. Each iteration inspects a single
/// directory entry or clears part of one payload. The worker lock protects the job;
/// allocations wait until the reclamation stage is idle to consume results.
pub(super) fn step<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, next: E::TextLabel) {
    let g = &l.geo;
    let skip = a.create_text_label();
    let size = a.create_text_label();
    let finished = a.create_text_label();
    let prepared = a.create_text_label();
    let pinned = a.create_text_label();
    let fits = a.create_text_label();
    let budget_ready = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V8, R::V3, d(CURSOR));
    a.load_ptr(R::V0, R::V3, d(END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr(R::V0, R::V3, d(LEN));
    a.cmp_reg_imm32(R::V0, CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, done);

    directory_entry(a, g, R::V8, R::V9);
    a.load_ptr(R::V0, R::V3, d(RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr(R::V1, R::V9, 8);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::NotEqual, skip);
    a.load_ptr(R::V8, R::V9, 0);
    a.and_reg_imm32(R::V8, !(CLEAR_BIT | RUN_BIT));
    a.load_ptr(R::V0, R::V3, d(END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, skip);
    super::reloc_set::if_pinned(a, g, R::V8, R::V7, pinned);
    a.mov_reg_reg(R::V2, R::V8);
    a.add_reg_imm32(R::V2, HEADER);
    mark::test_mark(a, g, R::V2, R::V0, R::V7);
    a.jcc_label(C::NotEqual, skip);
    if lazy_clear(l) {
        // A single mark may find gigabytes of dead image buffers. Avoid
        // making an allocator wait for the entire pool to be zeroed.
        a.load_ptr(R::V0, R::V9, 0);
        a.and_reg_imm32(R::V0, RUN_BIT);
        a.jcc_label(C::Equal, finished);
        let small_run = a.create_text_label();
        a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V0, R::V8);
        super::header::load_size(a, R::V1, R::V0, super::header::AT_HEADER);
        a.cmp_reg_imm32(R::V1, 2 << 20);
        a.jcc_label(C::Below, small_run);
        a.store_ptr(R::V9, 0, R::V8);
        a.jmp_label(finished);
        a.bind_text_label(small_run);
    }
    // A previous mark may have prepared this extent without finding a
    // consumer. Avoid faulting in pages the OS discarded in the meantime.
    a.load_ptr(R::V0, R::V9, 0);
    a.and_reg_imm32(R::V0, CLEAR_BIT);
    a.jcc_label(C::NotEqual, finished);

    a.load_ptr(R::V9, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V9, R::V8);
    super::header::load_size(a, R::V1, R::V9, super::header::AT_HEADER);
    a.add_reg_imm32(R::V1, 15);
    a.and_reg_imm32(R::V1, -16);
    if l.discard_payload.is_some() {
        let started = a.create_text_label();
        a.load_ptr(R::V0, R::V3, d(ZEROED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, started);
        // This extent may have been physically discarded before it entered
        // the pool. Clearing it faults pages in, so let stage 8 discard them
        // again during this job.
        a.push_reg(R::V1);
        forget_discarded_pages(a, g, R::V2, R::V1);
        a.pop_reg(R::V1);
        a.bind_text_label(started);
    }
    a.shr_reg_imm8(R::V1, 3);
    a.load_ptr(R::V7, R::V3, d(ZEROED));
    a.sub_reg_reg(R::V1, R::V7);
    a.jcc_label(C::Equal, finished);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V2);
    a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.load_ptr(R::V2, R::V3, d(RT_RC_BUDGET));
    a.cmp_reg_imm32(R::V2, super::reclaim::WORKER_CHUNK as i32);
    a.jcc_label(C::Below, budget_ready);
    a.mov_imm64(R::V2, super::reclaim::WORKER_CHUNK);
    a.bind_text_label(budget_ready);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, fits);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(fits);
    a.sub_reg_reg(R::V2, R::V1);
    a.store_ptr(R::V3, d(RT_RC_BUDGET), R::V2);
    a.load_ptr(R::V0, R::V3, d(ZEROED));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(ZEROED), R::V0);
    a.call_label(l.zero);
    a.jmp_label(next);

    a.bind_text_label(finished);
    merge_adjacent(a, l, prepared);
    directory_entry(a, g, R::V8, R::V9);
    a.load_ptr(R::V0, R::V9, 0);
    a.and_reg_imm32(R::V0, RUN_BIT);
    if lazy_clear(l) {
        let dirty = a.create_text_label();
        a.jcc_label(C::Equal, dirty);
        a.add_reg_imm32(R::V0, CLEAR_BIT);
        a.bind_text_label(dirty);
    } else {
        a.add_reg_imm32(R::V0, CLEAR_BIT);
    }
    a.add_reg_reg(R::V0, R::V8);
    a.store_ptr(R::V9, 0, R::V0);
    a.load_ptr(R::V0, R::V3, d(LEN));
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 3);
    a.add_reg_reg(R::V1, R::V3);
    a.store_ptr(R::V1, EXTENTS, R::V8);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(LEN), R::V0);
    a.bind_text_label(prepared);
    a.bind_text_label(pinned);
    store_rt_imm(a, ZEROED, 0);
    a.bind_text_label(skip);
    // Charge directory inspection as well as actual zeroing to this quantum.
    a.load_ptr(R::V2, R::V3, d(RT_RC_BUDGET));
    a.cmp_reg_imm32(R::V2, 64);
    a.jcc_label(C::AboveOrEqual, size);
    a.mov_imm64(R::V2, 64);
    a.bind_text_label(size);
    a.sub_reg_imm8(R::V2, 64);
    a.store_ptr(R::V3, d(RT_RC_BUDGET), R::V2);
    a.load_ptr(R::V0, R::V3, d(CURSOR));
    a.add_reg_imm32(R::V0, HEAP_PAGE_BYTES as i32);
    a.store_ptr(R::V3, d(CURSOR), R::V0);
    a.jmp_label(next);
    a.bind_text_label(done);
}

/// V8 is the header offset of a just-cleared extent. The pool is built in
/// address order, so only its last entry can be adjacent on the left.
fn merge_adjacent<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, merged: E::TextLabel) {
    let g = &l.geo;
    let separate = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(LEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, separate);
    a.sub_reg_imm8(R::V0, 1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.load_ptr(R::V6, R::V0, EXTENTS);
    a.load_ptr(R::V9, R::V3, d(RT_HEAP_BASE));
    a.mov_reg_reg(R::V7, R::V9);
    a.add_reg_reg(R::V7, R::V6);
    super::header::load_size(a, R::V1, R::V7, super::header::AT_HEADER);
    a.add_reg_imm32(R::V1, 15);
    a.and_reg_imm32(R::V1, -16);
    a.add_reg_imm32(R::V1, HEADER);
    a.add_reg_reg(R::V1, R::V6);
    a.cmp_reg_reg(R::V1, R::V8);
    a.jcc_label(C::NotEqual, separate);
    if lazy_clear(l) {
        // A cleared run must never admit dirty bytes into a promotion
        // window. Keep unlike neighbours as separate pool entries.
        directory_entry(a, g, R::V6, R::V1);
        a.load_ptr(R::V0, R::V1, 0);
        a.and_reg_imm32(R::V0, RUN_BIT);
        directory_entry(a, g, R::V8, R::V1);
        a.load_ptr(R::V1, R::V1, 0);
        a.and_reg_imm32(R::V1, RUN_BIT);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, separate);
    }
    // Absorb the right footprint, including its header, into the left
    // payload. Both are dead and allocations wait for reclamation to finish.
    a.add_reg_reg(R::V9, R::V8);
    super::header::load_size(a, R::V0, R::V9, super::header::AT_HEADER);
    a.add_reg_imm32(R::V0, 15);
    a.and_reg_imm32(R::V0, -16);
    a.add_reg_reg(R::V0, R::V8);
    a.sub_reg_reg(R::V0, R::V6);
    super::header::store_filler(a, R::V7, R::V0);

    directory_entry(a, g, R::V8, R::V9);
    a.mov_imm64(R::V1, 0);
    a.store_ptr(R::V9, 8, R::V1);
    if l.discard_payload.is_some() {
        // Both extents are wider than a page. The absorbed header's page
        // is now inside the combined extent and has no other header.
        starts::stamp_old_header_page(a, g, R::V8, R::V1);
    }
    a.push_reg(R::V8);
    a.mov_reg_reg(R::V0, R::V8);
    a.add_reg_imm32(R::V0, HEADER);
    a.shl_reg_imm8(R::V0, 16);
    starts::unpublish(a, g, l.worker.is_some());
    a.pop_reg(R::V8);
    a.load_ptr(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V8);
    a.mov_imm64(R::V1, (HEADER / 8) as u64);
    a.call_label(l.zero);
    copy::bump(a, COALESCED, R::V0);
    a.jmp_label(merged);
    a.bind_text_label(separate);
}

/// Take space for a direct large allocation of any kind. V2 is the
/// request footprint. On a hit, V6 is the chosen header offset. The
/// allocating mutator holds the registry gate and the job is idle.
pub(super) fn take<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, found: E::TextLabel) {
    let miss = a.create_text_label();
    let hit = a.create_text_label();
    take_extent(a, l, hit);
    a.jmp_label(miss);
    a.bind_text_label(hit);
    threads::ALLOC_TAG.load(a, R::V7);
    super::old_holes::count_pointer(a, R::V7, R::V0);
    a.jmp_label(found);
    a.bind_text_label(miss);
}

/// Take space for an object (footprint in V2, header offset out in V6).
/// A mutator can consume the pool between relocations. During a Young
/// relocation only the worker can consume it, under its collector lock.
pub(super) fn take_extent<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    found: E::TextLabel,
) {
    let g = &l.geo;
    let scan = a.create_text_label();
    let miss = a.create_text_label();
    let exact = a.create_text_label();
    let split = a.create_text_label();
    let reused = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, miss);
    // Keep pre-existing headers stable while the sparse phase walks them.
    a.load_ptr(R::V0, R::V3, d(super::old_inbound::WALK));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, miss);
    a.load_ptr(R::V0, R::V3, d(super::lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, miss);
    super::sparse_old::take(a, l, found);
    a.mov_imm64(R::V7, 0); // First splittable header, if no exact fit exists.
    a.load_ptr(R::V8, R::V3, d(LEN));
    a.mov_reg_reg(R::V9, R::V8);
    a.bind_text_label(scan);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, split);
    a.sub_reg_imm8(R::V9, 1);
    a.mov_reg_reg(R::V1, R::V9);
    a.shl_reg_imm8(R::V1, 3);
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr(R::V6, R::V1, EXTENTS);
    a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V6);
    super::header::load_size(a, R::V0, R::V0, super::header::AT_HEADER);
    a.add_reg_imm32(R::V0, 15);
    a.and_reg_imm32(R::V0, -16);
    a.add_reg_imm32(R::V0, HEADER);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, exact);
    a.jcc_label(C::Below, scan);
    a.sub_reg_reg(R::V0, R::V2);
    a.cmp_reg_imm32(R::V0, MIN_EXTENT);
    a.jcc_label(C::Below, scan);
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::NotEqual, scan);
    a.mov_reg_reg(R::V7, R::V6);
    a.jmp_label(scan);
    a.bind_text_label(exact);
    remove_extent(a);
    a.jmp_label(reused);

    a.bind_text_label(split);
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, miss);
    // The prefix keeps its header, payload, and directory entry.
    // A prefix larger than a page gives the tail its own directory entry.
    // Reclaim is idle and the relocation scanner starts at the Old bump
    // frontier, past these extents. A worker copy of a pointer object is
    // listed for the scan by its caller (`old_holes.rs`).
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V1, R::V7);
    super::header::load_size(a, R::V0, R::V1, super::header::AT_HEADER);
    a.add_reg_imm32(R::V0, 15);
    a.and_reg_imm32(R::V0, -16);
    a.sub_reg_reg(R::V0, R::V2);
    a.mov_reg_reg(R::V6, R::V7);
    a.add_reg_reg(R::V6, R::V0);
    a.add_reg_imm32(R::V6, HEADER);
    super::header::store_filler(a, R::V1, R::V0);
    copy::bump(a, SPLIT, R::V0);

    a.bind_text_label(reused);
    if lazy_clear(l) {
        // Keep the published header intact until the allocator replaces
        // it. Clear the requested payload including alignment padding
        // before publishing any pointer fields.
        a.load_ptr(R::V7, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V6);
        a.add_reg_imm32(R::V7, HEADER);
        a.mov_reg_reg(R::V1, R::V2);
        a.sub_reg_imm32(R::V1, HEADER);
        a.shr_reg_imm8(R::V1, 3);
        a.call_label(l.zero);
    }
    super::reclaim::reset_old_candidate(a, true);
    if l.discard_payload.is_some() {
        forget_discarded_pages(a, g, R::V6, R::V2);
    }
    copy::bump(a, REUSED, R::V0);
    a.add_shared_word(R::V3, d(REUSED_BYTES), R::V2, R::V0);
    a.jmp_label(found);
    a.bind_text_label(miss);
}

/// Remove the pool entry at V1 + EXTENTS. V8 is the current pool length.
pub(super) fn remove_extent<E: PortableAsm>(a: &mut E) {
    a.sub_reg_imm8(R::V8, 1);
    a.store_ptr(R::V3, d(LEN), R::V8);
    a.shl_reg_imm8(R::V8, 3);
    a.add_reg_reg(R::V8, R::V3);
    a.load_ptr(R::V0, R::V8, EXTENTS);
    a.store_ptr(R::V1, EXTENTS, R::V0);
}

/// Return one cleared trailing extent to the Old bump allocator. The
/// mutator holds the registry gate, and an idle phase and reclaim job
/// exclude worker reservations and pool changes. Returns 1 on a trim.
pub(super) fn emit_trim_tail<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let scan = a.create_text_label();
    let miss = a.create_text_label();
    let bounded = a.create_text_label();
    a.bind_text_label(l.trim_old_tail);
    for field in [RT_PHASE_OPEN, RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, miss);
    }
    a.load_ptr(R::V0, R::V3, d(super::lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, miss);
    a.load_ptr(R::V8, R::V3, d(LEN));
    a.mov_reg_reg(R::V9, R::V8);
    a.bind_text_label(scan);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, miss);
    a.sub_reg_imm8(R::V9, 1);
    a.mov_reg_reg(R::V1, R::V9);
    a.shl_reg_imm8(R::V1, 3);
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr(R::V6, R::V1, EXTENTS);
    a.load_ptr(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    super::header::load_size(a, R::V0, R::V7, super::header::AT_HEADER);
    copy::footprint(a, R::V2, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_reg(R::V0, R::V2);
    a.load_ptr(R::V7, R::V3, d(RT_OLD_TOP));
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, scan);
    remove_extent(a);
    super::reclaim::reset_old_candidate(a, true);

    // Retire the directory entry and start. Bump allocation requires
    // the whole returned range to be zero, including future headers.
    directory_entry(a, g, R::V6, R::V9);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V9, 8, R::V0);
    a.push_reg(R::V6);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, HEADER);
    a.shl_reg_imm8(R::V0, 16);
    starts::unpublish(a, g, l.worker.is_some());
    a.pop_reg(R::V6);
    a.load_ptr(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    if !lazy_clear(l) {
        a.mov_imm64(R::V1, (HEADER / 8) as u64);
    } else {
        a.mov_reg_reg(R::V1, R::V2);
        a.shr_reg_imm8(R::V1, 3);
    }
    a.call_label(l.zero);
    if l.discard_payload.is_some() {
        // Future bump allocations may write into pages discarded by
        // the previous mark. They must be eligible for discard again.
        forget_discarded_pages(a, g, R::V6, R::V2);
    }
    let mark_limit = d(offset_of!(Runtime, old_mark_limit));
    a.load_ptr(R::V0, R::V3, mark_limit);
    a.cmp_reg_reg(R::V6, R::V0);
    a.jcc_label(C::AboveOrEqual, bounded);
    a.store_ptr(R::V3, mark_limit, R::V6);
    a.bind_text_label(bounded);
    a.store_ptr(R::V3, d(RT_OLD_TOP), R::V6);
    a.add_shared_word(R::V3, d(TRIMMED), R::V2, R::V0);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(miss);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// Clear the discard stamps of the pages the caller will write.
/// Clobbers V0, V1, V7 and V9.
pub(super) fn forget_discarded_pages<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    start: R,
    bytes: R,
) {
    let page = a.create_text_label();
    a.mov_reg_reg(R::V7, start);
    a.sub_reg_imm32(R::V7, HEAP_PAGE_BYTES as i32);
    a.mov_reg_reg(R::V9, R::V7);
    a.add_reg_reg(R::V9, bytes);
    a.sub_reg_imm8(R::V9, 1);
    for reg in [R::V7, R::V9] {
        a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
        a.shl_reg_imm8(reg, 3);
    }
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(page);
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_reg(R::V1, R::V7);
    a.store_ptr(R::V1, g.layout.old_discards as i32, R::V0);
    a.add_reg_imm32(R::V7, 8);
    a.cmp_reg_reg(R::V9, R::V7);
    a.jcc_label(C::AboveOrEqual, page);
}
