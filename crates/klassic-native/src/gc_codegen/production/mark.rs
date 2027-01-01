//! M-G6 step 4: concurrent marking (worker builds only).
//!
//! A short mark-start pause (the worker stopped) records which RootCells
//! are live and visits any roots still held in raw shadow-stack slots.
//! The worker then scans RootCells and traces the heap in budgeted quanta
//! while the mutator runs. Marks are valid in the current epoch of their
//! semispace. Young relocation can reuse a half during the same trace.
//! Objects allocated during marking are born marked. The SATB barrier
//! records overwritten references, and mutators publish their batches
//! before the mark-finish rendezvous validates a drained trace. The
//! relocation rendezvous can also validate it. A validated mark lets the collector
//! drop dead remembered-set entries and count copies of unmarked objects.
//! Young relocation repairs pending Young references. The second worker
//! can keep tracing the Old queue while those objects move. A full flip
//! ends the mark.
use super::{
    HeapGeometry, Labels, RT_COLLECTIONS, RT_MARK_CYCLES, RT_MARK_DRAINS, RT_MARK_FINISHED_PAGES,
    RT_MARK_TRIGGER_PAGES, RT_NEXT_PAGE, RT_PHASE_OPEN, RT_SPACE_BASE, RT_WORKER_ALIVE,
    copy::bump,
    d,
    lane::{self, Lane},
};
use crate::gc_abi::{AllocationPage, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) use super::mark_bits::test as test_mark;
pub(super) use super::mark_satb::{
    emit_satb_flush, enqueue_barrier, record_previous, record_previous_unlocked,
    records_without_lock,
};
pub(super) use super::mark_trace::*;

const TRIGGER_STEP: i32 = 8;
pub(super) const START_YOUNG_PAGES: usize = offset_of!(super::Runtime, mark_start_young_pages);
pub(super) const YOUNG_TRIGGER_STARTS: usize =
    offset_of!(super::Runtime, young_trigger_mark_starts);
const START_COLLECTION: usize = offset_of!(super::Runtime, mark_start_collection);
pub(super) const FLIP_ASSISTS: usize = offset_of!(super::Runtime, mark_flip_assists);
pub(super) const MAX_YOUNG_OVERLAPS: usize = offset_of!(super::Runtime, mark_max_young_overlaps);
pub(super) const ASSIST_BUDGET: u64 = 256;
pub(super) const OLD_TRIGGER_BYTES: usize = offset_of!(super::Runtime, old_mark_trigger_bytes);
pub(super) const OLD_START_PENDING: usize = offset_of!(super::Runtime, old_mark_start_pending);
const STARTED_FOR_OLD: usize = offset_of!(super::Runtime, mark_started_for_old_pressure);
/// Allocation traffic below the Old frontier at the last full collection.
const REUSE_BASE: usize = offset_of!(super::Runtime, old_trigger_reuse_base);
pub(super) const OLD_PRESSURE_STARTS: usize = offset_of!(super::Runtime, old_pressure_mark_starts);
pub(super) const CUT_SWEEP_PENDING: i8 = 1;
const CUT_SWEPT: u64 = 2;
pub(super) const INDEPENDENT_FINISHES: usize =
    offset_of!(super::Runtime, old_marks_finished_independently);
pub(super) const MAX_FINISH_NS: usize = offset_of!(super::Runtime, pause_max_mark_finish);

/// What the exit report needs summed up. This is a routine of the collector,
/// since the report itself is written by an assembler that does not know where
/// a thread's words are.
///
/// Snapshot the latest mark's start-page charges and the exit counters
/// together. Mutators have already joined. The worker lock excludes mark
/// publication, so no tracing progress can split the summary.
pub(super) fn emit_summary<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    a.bind_text_label(l.summarize_old_mark);
    a.push_reg(R::V3);
    super::load_runtime(a, runtime);
    super::threads::sum_allocated(a);
    if !l.timing {
        a.pop_reg(R::V3);
        a.ret();
        return;
    }
    super::worker::lock(a, l);
    super::lea_rt(a, R::V6, g.layout.old_mark_pages as usize);
    let heap_pages = g.pages + g.old_pages;
    a.mov_imm64(R::V1, heap_pages);
    a.load_ptr(R::V7, R::V3, d(super::epoch_wrap::MARK_TAG));
    a.mov_imm64(R::V8, 0);
    a.mov_imm64(R::V9, 0);
    a.mov_imm64(R::V10, 0); // number of physically covered pages
    a.mov_imm64(R::V11, 0); // end of the latest covered page range
    let scan = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(scan);
    a.load_ptr(R::V0, R::V6, 0);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 32);
    a.cmp_reg_reg(R::V2, R::V7);
    a.jcc_label(C::NotEqual, next);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_reg(R::V8, R::V0);
    a.add_reg_imm32(R::V9, 1);
    a.mov_imm64(R::V2, heap_pages);
    a.sub_reg_reg(R::V2, R::V1);
    let one_page = a.create_text_label();
    let end_ready = a.create_text_label();
    a.load_ptr(R::V0, R::V6, old_mark_span_disp(g));
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, one_page);
    a.load_ptr(R::V0, R::V6, old_mark_span_disp(g));
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, super::HEAP_PAGE_BYTES as i32 - 1);
    a.shr_reg_imm8(R::V0, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.jmp_label(end_ready);
    a.bind_text_label(one_page);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, 1);
    a.bind_text_label(end_ready);
    // Start pages are visited in order. Count only the part of the range
    // that was not already covered by an earlier object.
    let add_range = a.create_text_label();
    a.cmp_reg_reg(R::V2, R::V11);
    a.jcc_label(C::AboveOrEqual, add_range);
    a.mov_reg_reg(R::V2, R::V11);
    a.bind_text_label(add_range);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::AboveOrEqual, next);
    a.mov_reg_reg(R::V11, R::V0);
    a.sub_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V10, R::V0);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V6, 8);
    a.sub_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, scan);
    a.bind_text_label(done);
    a.store_ptr(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_footprint_bytes)),
        R::V8,
    );
    a.store_ptr(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_start_pages)),
        R::V9,
    );
    a.store_ptr(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_covered_pages)),
        R::V10,
    );
    super::reclaim::snapshot_old_candidate(a);
    if let Some(w) = &l.worker {
        // One reclamation worker may still be clearing a page outside the
        // lock. Its release publishes both discarded bytes and pages done
        // without reacquiring the lock. The lock excludes new leases.
        let check = a.create_text_label();
        let ready = a.create_text_label();
        a.bind_text_label(check);
        super::lea_rt(a, R::V1, super::reclaim::PAYLOAD_INFLIGHT);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, ready);
        a.call_label(w.hooks.relax);
        a.jmp_label(check);
        a.bind_text_label(ready);
    }
    // Stop delayed uncommit before capturing the final heap counters.
    super::uncommit::freeze(a, l);
    if l.pause_samples {
        super::worker_cpu::summarize(a);
    }
    super::stats::emit_snapshot(a);
    super::worker::unlock(a, l);
    a.pop_reg(R::V3);
    a.ret();
}

/// In `alloc_raw`, V0 = the new object's bits (preserved). A new object
/// is born marked while the lane of its generation traces, and an Old one
/// also while an independent snapshot waits for Young. Clobbers V1, V2,
/// V6..V9.
pub(super) fn alloc_black<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    if l.worker.is_none() {
        return;
    }
    let mark = a.create_text_label();
    let skip = a.create_text_label();
    let old = a.create_text_label();
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    super::scan::page_generation(a, g, R::V2, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, old);
    a.load_ptr(R::V2, R::V3, d(lane::YOUNG.active));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, skip);
    super::threads::BLACK_PAGE.load(a, R::V1);
    a.load_ptr(R::V2, R::V3, d(super::young_lane::STARTED));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::NotEqual, mark);
    a.jmp_label(skip);
    a.bind_text_label(old);
    a.load_ptr(R::V2, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, mark);
    a.load_ptr(R::V2, R::V3, d(lane::OLD.cut));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, skip);
    a.bind_text_label(mark);
    a.push_reg(R::V0);
    a.push_reg(R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    set_mark(a, g, R::V2, R::V6, R::V7);
    a.pop_reg(R::V0);
    a.pop_reg(R::V0);
    a.bind_text_label(skip);
}

/// A mutator bound the empty Young page V6 (an `AllocationPage`): while the
/// Young lane traces, mark every granule of it at once, so that `alloc_black`
/// need not mark its objects one by one. Marks are only ever tested at
/// objects, so granules without one do no harm. No poll separates the test
/// of the lane from the marks, and a later start has another number.
/// Clobbers V0, V1, V2 and V7.
pub(super) fn blacken_page<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    const STEP: u64 = 8;
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    let next = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(lane::YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V2, R::V6, d(offset_of!(AllocationPage, start)));
    super::mark_bits::full_word(a, &l.geo, R::V2, R::V0);
    a.shr_reg_imm8(R::V2, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V2, HEAP_PAGE_SHIFT);
    super::mark_bits::word_address(a, &l.geo, R::V2, R::V7);
    a.mov_imm64(R::V1, super::mark_bits::WORDS_PER_PAGE / STEP);
    a.bind_text_label(next);
    for word in 0..STEP as i32 {
        a.store_ptr(R::V7, word * 8, R::V0);
    }
    a.add_reg_imm32(R::V7, STEP as i32 * 8);
    a.sub_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, next);
    // The tracer must see the marks before a reference to an object here.
    a.atomic_fence();
    a.load_ptr(R::V0, R::V3, d(super::young_lane::STARTED));
    super::threads::BLACK_PAGE.store(a, R::V0);
    a.bind_text_label(done);
}

/// In `alloc` (V3 = runtime): start a mark cycle when either generation
/// reaches its allocation watermark and no phase or trace is open.
pub(super) fn trigger<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let skip = a.create_text_label();
    let young = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    super::young_lane::trigger(a, w);
    a.load_ptr(R::V0, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, skip);
    // Keep an Old request pending even while a short-lived blocker owns
    // the bitmap. The next allocation can then start the trace.
    latch_old_pressure(a, l);
    // Let reclamation finish using the prior snapshot before advancing its epoch.
    // A certified page consumes the previous mark before another cycle.
    for flag in [
        RT_PHASE_OPEN,
        lane::OLD.valid,
        super::RT_RC_STAGE,
        super::sparse_old::READY,
    ] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, skip);
    }
    a.load_ptr(R::V0, R::V3, d(lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, skip);
    a.load_ptr(R::V0, R::V3, d(OLD_START_PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young);
    a.call_label(w.mark_start);
    a.jmp_label(skip);

    a.bind_text_label(young);
    // A Young trigger can reuse the previous snapshot at the next flip.
    a.load_ptr(R::V0, R::V3, d(lane::OLD.cut));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, skip);
    compare_trigger(a);
    a.jcc_label(C::Below, skip);
    skip_if_already_started(a, skip);
    a.call_label(w.mark_start);
    a.bind_text_label(skip);
}

pub(super) fn reset_old_trigger<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    super::store_rt_imm(a, OLD_TRIGGER_BYTES, g.old_trigger);
    super::store_rt_imm(a, OLD_START_PENDING, 0);
    a.load_ptr(R::V0, R::V3, d(super::old_window::PROMOTED));
    a.load_ptr(R::V1, R::V3, d(super::old_reuse::REUSED_BYTES));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(REUSE_BASE), R::V0);
}

/// Latch Old pressure after publication or on an allocation slow path.
/// The registry gate serializes requests. Preserves V0.
pub(super) fn latch_old_pressure<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    let request = a.create_text_label();
    let check_interval = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V1, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, done);
    old_usage(a, R::V1, R::V2);
    a.load_ptr(R::V2, R::V3, d(OLD_TRIGGER_BYTES));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, request);
    if l.geo.soft_max != 0 {
        let normal_headroom = a.create_text_label();
        // When the two active generations share a soft footprint limit,
        // more Young pages leave less room for the Old frontier.
        a.load_ptr(R::V1, R::V3, d(super::RT_OLD_TOP));
        a.load_ptr(R::V2, R::V3, d(super::RT_OLD_BASE));
        a.sub_reg_reg(R::V1, R::V2);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, normal_headroom);
        a.push_reg(R::V0);
        super::copy::load_copy_low(a, R::V2);
        a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
        a.sub_reg_reg(R::V2, R::V0);
        super::young_size::load_fraction(a, R::V0, 0);
        a.sub_reg_reg(R::V0, R::V2);
        a.shl_reg_imm8(R::V0, crate::gc_abi::HEAP_PAGE_SHIFT);
        a.add_reg_reg(R::V1, R::V0);
        a.pop_reg(R::V0);
        a.mov_imm64(R::V2, l.geo.soft_max);
        a.cmp_reg_reg(R::V1, R::V2);
        a.jcc_label(C::AboveOrEqual, check_interval);
        a.bind_text_label(normal_headroom);
    }
    // If the frontier leaves less than a Young semispace of promotion
    // headroom, take a fresh Old snapshot early in the next interval.
    // Limit this extra trigger to one start per Young/Full collection.
    let headroom_watermark = l
        .geo
        .old_capacity
        .saturating_sub(l.geo.young_semi_bytes)
        .max(l.geo.old_trigger);
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V2, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_u64(R::V1, headroom_watermark);
    a.jcc_label(C::Below, done);
    a.bind_text_label(check_interval);
    a.load_ptr(R::V1, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V1, 1);
    a.load_ptr(R::V2, R::V3, d(START_COLLECTION));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(request);
    a.mov_imm64(R::V1, 1);
    a.store_ptr(R::V3, d(OLD_START_PENDING), R::V1);
    a.bind_text_label(done);
}

/// The frontier's distance from the Old base, plus traffic through reused
/// extents and promotion windows below it since the last full collection.
pub(super) fn old_usage<E: PortableAsm>(a: &mut E, used: R, base: R) {
    a.load_ptr(used, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(base, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(used, base);
    a.load_ptr(base, R::V3, d(super::old_window::PROMOTED));
    a.add_reg_reg(used, base);
    a.load_ptr(base, R::V3, d(super::old_reuse::REUSED_BYTES));
    a.add_reg_reg(used, base);
    a.load_ptr(base, R::V3, d(REUSE_BASE));
    a.sub_reg_reg(used, base);
}

fn record_start_pressure<E: PortableAsm>(a: &mut E, g: &HeapGeometry, timing: bool) {
    let watermark = a.create_text_label();
    let store = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(OLD_START_PENDING));
    a.store_ptr(R::V3, d(STARTED_FOR_OLD), R::V0);
    if timing {
        // `--gc-log`: the Young occupancy a Young-triggered start saw.
        let old = a.create_text_label();
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, old);
        allocated_pages(a);
        a.load_ptr(R::V1, R::V3, d(START_YOUNG_PAGES));
        a.add_reg_reg(R::V1, R::V0);
        a.store_ptr(R::V3, d(START_YOUNG_PAGES), R::V1);
        bump(a, YOUNG_TRIGGER_STARTS, R::V0);
        a.bind_text_label(old);
        a.load_ptr(R::V0, R::V3, d(STARTED_FOR_OLD));
    }
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, watermark);
    super::store_rt_imm(a, OLD_START_PENDING, 0);
    bump(a, OLD_PRESSURE_STARTS, R::V0);
    a.bind_text_label(watermark);
    // The headroom is an eighth of the space in use, and at least the step:
    // a trace costs in proportion to what is live.
    let step = a.create_text_label();
    a.load_ptr(R::V2, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    a.shr_reg_imm8(R::V2, 3);
    a.cmp_reg_u64(R::V2, g.old_trigger_step);
    a.jcc_label(C::AboveOrEqual, step);
    a.mov_imm64(R::V2, g.old_trigger_step);
    a.bind_text_label(step);
    old_usage(a, R::V0, R::V1);
    a.add_reg_reg(R::V0, R::V2);
    a.cmp_reg_u64(R::V0, g.old_trigger);
    a.jcc_label(C::AboveOrEqual, store);
    a.mov_imm64(R::V0, g.old_trigger);
    a.bind_text_label(store);
    a.store_ptr(R::V3, d(OLD_TRIGGER_BYTES), R::V0);
}

fn allocated_pages<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V0, R::V1);
}

/// Compare allocated pages with the mark trigger. Clobbers V0 and V1.
pub(super) fn compare_trigger<E: PortableAsm>(a: &mut E) {
    allocated_pages(a);
    a.load_ptr(R::V1, R::V3, d(RT_MARK_TRIGGER_PAGES));
    a.cmp_reg_reg(R::V0, R::V1);
}

/// Limit mark starts to one per Young allocation interval. An early
/// validation can leave the allocation trigger exceeded for a long time.
pub(super) fn skip_if_already_started<E: PortableAsm>(a: &mut E, skip: E::TextLabel) {
    a.load_ptr(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr(R::V1, R::V3, d(START_COLLECTION));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, skip);
}

/// V0 = completed Young flips since starting the active trace. Clobbers V1.
pub(super) fn young_flips_since_start<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr(R::V1, R::V3, d(START_COLLECTION));
    a.sub_reg_reg(R::V0, R::V1);
}

/// The slow allocator owns the registry gate. Take a separate rendezvous
/// for a drained trace or the next bounded slice of its weak sweep.
pub(super) fn try_finish<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, lane: &Lane) {
    let Some(w) = &l.worker else {
        return;
    };
    let skip = a.create_text_label();
    let finish = a.create_text_label();
    for field in [RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, skip);
    }
    a.load_ptr(R::V0, R::V3, d(lane.cut));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, finish);
    a.load_ptr(R::V0, R::V3, d(lane.done));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    a.bind_text_label(finish);
    a.call_label(w.mark_finish);
    a.bind_text_label(skip);
}

/// At a Young or Full flip, use the standalone snapshot until relocation
/// closes. Objects allocated since its cutoff were born marked.
pub(super) fn adopt_cut<E: PortableAsm>(a: &mut E, lane: &Lane) {
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(lane.cut));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::store_rt_imm(a, lane.cut, 0);
    super::store_rt_imm(a, lane.valid, 1);
    a.bind_text_label(done);
}

/// Publish completion with a sample of the Young allocation headroom.
/// Called under the mark lock after a quantum has drained all work.
pub(super) fn complete<E: PortableAsm>(a: &mut E, lane: &Lane) {
    let same_cycle = a.create_text_label();
    let sampled = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_MARK_RELOC_CURSOR));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, same_cycle);
    super::young_size::load_fraction(a, R::V0, 0);
    a.jmp_label(sampled);
    a.bind_text_label(same_cycle);
    allocated_pages(a);
    a.bind_text_label(sampled);
    a.store_ptr(R::V3, d(RT_MARK_FINISHED_PAGES), R::V0);
    super::store_rt_imm(a, lane.done, 1);
}

/// V0 = the number of mutator pages used when marking completed, or a
/// full semispace when it was abandoned. Use a wide deadband to avoid
/// changing the trigger on ordinary cycle-to-cycle variation. Clobbers
/// V0..V2.
fn tune_trigger<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let later = a.create_text_label();
    let update = a.create_text_label();
    let done = a.create_text_label();
    // An Old-triggered trace did not start at the Young watermark.
    a.load_ptr(R::V1, R::V3, d(STARTED_FOR_OLD));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, done);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V1, R::V3, d(RT_MARK_TRIGGER_PAGES));
    super::young_size::load_fraction(a, R::V2, 1);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, later);
    super::young_size::load_fraction(a, R::V2, 3);
    a.add_reg_reg(R::V0, R::V2);
    super::young_size::load_fraction(a, R::V2, 0);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, done);
    super::young_size::load_fraction(a, R::V2, 4);
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.sub_reg_imm32(R::V1, TRIGGER_STEP);
    a.jmp_label(update);
    a.bind_text_label(later);
    if super::young_size::varies(g) {
        super::young_size::load_fraction(a, R::V2, 1);
        a.cmp_reg_reg(R::V1, R::V2);
    } else {
        a.cmp_reg_imm32(R::V1, super::imm(g.mark_trigger_cap));
    }
    a.jcc_label(C::AboveOrEqual, done);
    a.add_reg_imm32(R::V1, TRIGGER_STEP);
    a.bind_text_label(update);
    a.store_ptr(R::V3, d(RT_MARK_TRIGGER_PAGES), R::V1);
    a.bind_text_label(done);
}

pub(super) fn after_young_flip<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lane: &Lane) {
    drain(a, g, lane, false);
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(lane.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::store_rt_imm(a, super::RT_MARK_RELOC_CURSOR, 0);
    bump(a, super::RT_MARK_YOUNG_OVERLAPS, R::V0);
    // The allocation path increments the collection count after the flip.
    young_flips_since_start(a);
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr(R::V1, R::V3, d(MAX_YOUNG_OVERLAPS));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.store_ptr(R::V3, d(MAX_YOUNG_OVERLAPS), R::V0);
    a.bind_text_label(done);
}

/// Validate a complete mark. An unfinished mark survives Young relocation
/// and can be abandoned at a full flip, which also recycles Old addresses.
pub(super) fn drain<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lane: &Lane, full: bool) {
    let none = a.create_text_label();
    let drained = a.create_text_label();
    let tune = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(lane.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, none);
    let work = if full { a.create_text_label() } else { none };
    let fields = [lane.roots_pending, lane.count, lane.young_stack_len];
    // Validation also requires the lane's boundary walk to be complete.
    for field in fields
        .into_iter()
        .chain(lane.boundary_pending)
        .chain(super::mark_help::slots(lane).map(|slot| slot.count))
    {
        a.load_ptr(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, work);
    }
    a.load_ptr(R::V0, R::V3, d(lane.old_stack_len));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    if full {
        a.jmp_label(drained);
        a.bind_text_label(work);
        bump(a, RT_MARK_DRAINS, R::V0);
        a.mov_imm64(R::V0, 0);
        let fields = [
            lane.active,
            lane.done,
            lane.valid,
            lane.young_stack_len,
            lane.old_stack_len,
            lane.count,
            lane.roots_pending,
        ];
        for field in fields
            .into_iter()
            .chain(lane.boundary_pending)
            .chain(super::mark_help::slots(lane).map(|slot| slot.count))
        {
            a.store_ptr(R::V3, d(field), R::V0);
        }
        lane::publish_roots_pending(a);
        super::young_size::load_fraction(a, R::V0, 0);
        a.jmp_label(tune);
    }
    a.bind_text_label(drained);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(lane.active), R::V0);
    a.store_ptr(R::V3, d(lane.done), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(lane.valid), R::V0);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr(R::V3, d(offset_of!(super::Runtime, old_mark_limit)), R::V0);
    super::reclaim::reset_old_candidate(a, false);
    if lane.boundary_pending.is_some() {
        super::old_assist::record_validation(a);
    }
    super::director::sample_allocation(a, g);
    // Weak lookups must honor the completed mark before they can acquire
    // a strong reference. The relocation sweep retires its dead entries.
    if g.live_limit != 0 {
        a.load_ptr(R::V0, R::V3, d(super::director::OLD_LIVE));
        super::director::check_assumption(a, g.live_limit, super::director::ASSUMPTION_LAST_LIVE);
    }
    super::weak::publish_mark(a);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_FINISHED_PAGES));
    a.bind_text_label(tune);
    tune_trigger(a, g);
    a.bind_text_label(none);
}

pub(super) fn emit_mark<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, lane: &Lane) {
    let g = &l.geo;
    let Some(w) = &l.worker else {
        return;
    };
    // mark_ref: V2 = payload offset (preserved). Return nonzero in V0 if
    // it was queued. Caller holds the lock. Clobbers V1, V6..V9.
    let known = a.create_text_label();
    a.bind_text_label(lane.labels(w).mark_ref);
    super::starts::require(a, g, R::V2, R::V6, R::V7, l.fail);
    if lane.ignores_young {
        // The Old lane reaches Old objects behind Young through its
        // boundary walk (`old_boundary.rs`), not by tracing Young.
        super::scan::page_generation(a, g, R::V2, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, known);
    }
    if lane.ignores_old {
        // The Young lane leaves Old objects to the Old lane: an Old->Young
        // edge reaches it through the remembered set instead.
        super::scan::page_generation(a, g, R::V2, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, known);
    }
    set_mark(a, g, R::V2, R::V6, R::V7);
    a.test_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, known);
    if lane.ignores_old {
        super::young_lane::account_age(a);
    }
    bump(a, lane.marked, R::V0);
    a.load_ptr(R::V6, R::V3, d(lane.young_stack_len));
    a.load_ptr(R::V7, R::V3, d(lane.old_stack_len));
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_reg(R::V0, R::V7);
    a.cmp_reg_u64(R::V0, lane.stack_entries(g));
    a.jcc_label(C::AboveOrEqual, l.fail);
    if lane.ignores_young {
        super::on_demand::ensure(a, l, super::on_demand::Array::OldMarks, R::V7);
        push_object(a, g, lane, R::V7, lane.old_stack_len);
    } else if lane.ignores_old {
        push_object(a, g, lane, R::V6, lane.young_stack_len);
    } else {
        let young = a.create_text_label();
        super::scan::page_generation(a, g, R::V2, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, young);
        push_object(a, g, lane, R::V7, lane.old_stack_len);
        a.ret();
        a.bind_text_label(young);
        push_object(a, g, lane, R::V6, lane.young_stack_len);
    }
    a.ret();
    a.bind_text_label(known);
    a.mov_imm64(R::V0, 0);
    a.ret();

    emit_mark_loop(a, l, w, lane);
    if lane.ignores_old {
        super::young_lane::emit_start(a, l, w);
        return;
    }
    if lane.boundary_pending.is_some() {
        super::old_boundary::emit(a, g, w);
    }
    super::mark_help::emit(a, g, w, lane);
    emit_mark_start(a, l, lane, w.mark_start);
    emit_mark_finish(a, l, lane, w.mark_finish);
}

fn emit_mark_finish<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    lane: &Lane,
    entry: E::TextLabel,
) {
    let g = &l.geo;
    let release = a.create_text_label();
    let sweep = a.create_text_label();
    a.bind_text_label(entry);
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    super::worker::lock(a, l);
    if l.timing {
        bump(
            a,
            std::mem::offset_of!(super::Runtime, old_mark_finish_attempts),
            R::V0,
        );
    }
    a.load_ptr(R::V0, R::V3, d(lane.cut));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, sweep);
    // Parked mutators published their SATB buffers before they acknowledged
    // the rendezvous. Publishing this mutator's buffer can rearm tracing.
    a.call_label(l.flush_satb_locked);
    drain(a, g, lane, false);
    // A validated lane no longer adds its stale parity to the store mask.
    super::masks::publish(a);
    a.load_ptr(R::V0, R::V3, d(lane.valid));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    super::store_rt_imm(a, lane.valid, 0);
    super::store_rt_imm(a, lane.cut, CUT_SWEEP_PENDING as u64);
    bump(a, INDEPENDENT_FINISHES, R::V0);

    a.bind_text_label(sweep);
    super::weak::sweep_mark(a, g, release);
    super::reclaim::open_mark_job(a);
    super::store_rt_imm(a, lane.cut, CUT_SWEPT);
    super::worker::request_work(a);
    a.bind_text_label(release);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, MAX_FINISH_NS);
    a.ret();
}

/// mark_start (mutator, from `alloc`): the snapshot pause.
fn emit_mark_start<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    lane: &Lane,
    entry: E::TextLabel,
) {
    let g = &l.geo;
    let busy = a.create_text_label();
    let release = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(entry);
    super::epoch_wrap::prepare_trace_bitmaps(a, l, lane, done);
    super::epoch_wrap::prepare_mark_tag(a, l, done);
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    // Nothing is open, so the worker is idle and the lock free; if it is
    // not (the worker is on its way to park), start at a later allocation.
    super::worker::try_lock(a, l);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, busy);
    for flag in [RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, release);
    }
    a.load_ptr(R::V0, R::V3, d(lane.cut));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, release);
    // A swept cut has no outstanding weak readers. Change its epoch
    // before starting the next trace in the same rendezvous.
    super::store_rt_imm(a, lane.cut, 0);
    super::mark_bits::advance_trace_epochs(a, l, lane);
    super::fields::flip_mark_color(a, lane);
    a.mov_imm64(R::V0, 0);
    for field in [
        lane.young_stack_len,
        lane.old_stack_len,
        lane.count,
        lane.done,
        RT_MARK_FINISHED_PAGES,
        super::RT_MARK_RELOC_CURSOR,
        super::director::OLD_LIVE,
        lane.valid,
    ]
    .into_iter()
    .chain(super::mark_help::slots(lane).map(|slot| slot.count))
    {
        a.store_ptr(R::V3, d(field), R::V0);
    }
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(lane.active), R::V0);
    super::masks::publish(a);
    bump(a, RT_MARK_CYCLES, R::V0);
    bump(a, super::epoch_wrap::MARK_TAG, R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(START_COLLECTION), R::V0);
    super::old_assist::record_start(a);
    record_start_pressure(a, g, l.timing);
    // The root snapshot is not taken here: the cells live now, [1,
    // cell_sp], are marked by `mark_loop` while the mutator runs, and until
    // it has visited them all a cell that loses a reference marks it first
    // (`roots::satb_root`). Cells pushed later hold objects that are
    // reachable from the snapshot or born marked.
    lane::set_roots_pending(a, lane, 1);
    super::threads::snapshot(a, lane.snap, lane.root_rec, lane.root_scan);
    if lane.boundary_pending.is_some() {
        super::old_boundary::start(a);
    }
    super::worker::request_work(a);
    a.bind_text_label(release);
    super::worker::unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_MARK_START);
    a.bind_text_label(busy);
    super::threads::start(a, l);
    a.bind_text_label(done);
    a.ret();
}
