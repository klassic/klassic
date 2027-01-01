//! Test-only emission helpers for the machine-code harness in
//! `gc_barrier_harness_tests.rs`. They read runtime state that the harness
//! program reports (mark bits, remembered-set contents, counters), so the
//! tests observe the real emitted collector rather than a model of it.
use super::{
    HeapGeometry, Labels, RT_COLLECTIONS, RT_FULL_COLLECTIONS, RT_HEAP_BASE, RT_MARK_ACTIVE,
    RT_MARK_CYCLES, RT_MARKED, RT_PHASE_OPEN, RT_REMSET_BASE, RT_REMSET_DROPPED, RT_REMSET_FLIPPED,
    RT_REMSET_FLIPS, RT_REMSET_KEPT, RT_REMSET_LEN, RT_UNMARKED, RT_WORKER_SCANNED, d, mark,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

pub(crate) use super::masks::{BadMask, expected as expected_masks, load_bad_mask};
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
pub(crate) use super::reclaim::emit_payload_lease_probe;
/// Entries of a mutator's private SATB buffer.
pub(crate) const SATB_CAPACITY: u32 = super::threads::SATB_CAPACITY as u32;

/// A runtime counter or flag the harness can report.
#[derive(Clone, Copy)]
pub(crate) enum Counter {
    Collections,
    FullCollections,
    FullSurvivorBytes,
    AssumptionLastFullLive,
    AssumptionViolations,
    MarkScannerFields,
    MarkExtraFields,
    YoungFromBytes,
    Marked,
    MarkCycles,
    MarkYoungOverlaps,
    MarkMaxYoungOverlaps,
    MarkFlipAssists,
    MarkHelperFields,
    MarkHelperRemaps,
    OldFieldsMarkedDuringYoung,
    MarkActive,
    MarkDrains,
    MarkValid,
    MarkCut,
    WeakMarkYields,
    WeakRelocationYields,
    MarkTriggerPages,
    MarkLockTickets,
    WorkRequests,
    Unmarked,
    PhaseOpen,
    RemsetLen,
    RemsetDropped,
    RemsetFlips,
    RemsetFlipped,
    RemsetKept,
    WorkerScanned,
    WorkerDone,
    Healed,
    WeakCleared,
    DiscardedDeadOldBytes,
    OldCandidatePage,
    OldCandidateLiveBytes,
    OldSparseIndexedCycles,
    OldSparseIndexedSlots,
    OldOnlyCollections,
    OldSparsePagesMovedMax,
    OldSparseFree,
    OldRunBytes,
    OldReusedAllocations,
    OldPressureStarts,
    OldTop,
    OldWindowAverted,
    OldWindowPromoted,
    OldReusePointerObjects,
    OldHelperCopies,
    YoungHelperSurvivors,
    OldBoundaryPending,
    OldBoundaryObjects,
    YoungMarkActive,
    YoungMarkValid,
    YoungMarksStarted,
    YoungMarksCompleted,
    YoungMarksAbandoned,
    YoungMarked,
    YoungCutAgeBytes(usize),
    YoungCutAllocatedBytes,
    YoungPromotionAge,
    YoungEarlyCollections,
    YoungEarlyFreeBytes,
    YoungSoftTargetBytes,
    OldPinWaits,
    YoungPinWaits,
    OldPins,
    YoungPins,
    OldPinScopes,
    YoungPinScopes,
    YoungStackLen,
    OldStackLen,
    RootsAnyPending,
    FieldColor,
    RemsetEpoch,
    LoadBad,
    StoreBad,
    SparseLimit,
    LoadRecolored,
    SlowStores,
    RemsetRerecorded,
    RemsetStaleDropped,
    RemsetRemapped,
    EpochWraps,
    MarkTag,
    YoungScanEpoch,
    ReservePhases,
    ReserveUsedMax,
}

pub(crate) fn counter_offset(counter: Counter) -> i32 {
    d(match counter {
        Counter::Collections => RT_COLLECTIONS,
        Counter::FullCollections => RT_FULL_COLLECTIONS,
        Counter::FullSurvivorBytes => super::director::FULL_SURVIVORS,
        Counter::AssumptionLastFullLive => super::director::ASSUMPTION_LAST_FULL_LIVE,
        Counter::AssumptionViolations => super::director::ASSUMPTION_VIOLATIONS,
        Counter::MarkScannerFields => super::mark_help::SCANNER_FIELDS,
        Counter::MarkExtraFields => super::mark_help::EXTRA_FIELDS,
        Counter::YoungFromBytes => super::RT_YOUNG_FROM_BYTES,
        Counter::Marked => RT_MARKED,
        Counter::MarkCycles => RT_MARK_CYCLES,
        Counter::MarkYoungOverlaps => super::RT_MARK_YOUNG_OVERLAPS,
        Counter::MarkMaxYoungOverlaps => mark::MAX_YOUNG_OVERLAPS,
        Counter::MarkFlipAssists => mark::FLIP_ASSISTS,
        Counter::MarkHelperFields => super::mark_help::FIELDS,
        Counter::MarkHelperRemaps => super::mark_help::REMAPS,
        Counter::OldFieldsMarkedDuringYoung => super::mark_help::OLD_FIELDS_DURING_YOUNG,
        Counter::MarkActive => RT_MARK_ACTIVE,
        Counter::MarkDrains => super::RT_MARK_DRAINS,
        Counter::MarkValid => super::RT_MARK_VALID,
        Counter::MarkCut => super::lane::OLD.cut,
        Counter::WeakMarkYields => super::weak::MARK_SWEEP_YIELDS,
        Counter::WeakRelocationYields => super::weak::RELOCATION_YIELDS,
        Counter::MarkTriggerPages => super::RT_MARK_TRIGGER_PAGES,
        Counter::MarkLockTickets => super::RT_LOCK_NEXT,
        Counter::WorkRequests => super::RT_WORK_SEQ,
        Counter::Unmarked => RT_UNMARKED,
        Counter::PhaseOpen => RT_PHASE_OPEN,
        Counter::RemsetLen => RT_REMSET_LEN,
        Counter::RemsetDropped => RT_REMSET_DROPPED,
        Counter::RemsetFlips => RT_REMSET_FLIPS,
        Counter::RemsetFlipped => RT_REMSET_FLIPPED,
        Counter::RemsetKept => RT_REMSET_KEPT,
        Counter::WorkerScanned => RT_WORKER_SCANNED,
        Counter::WorkerDone => super::RT_WORKER_DONE,
        Counter::Healed => super::RT_HEALED,
        Counter::WeakCleared => super::RT_WEAK_CLEARED,
        Counter::DiscardedDeadOldBytes => {
            std::mem::offset_of!(super::Runtime, discarded_dead_old_bytes)
        }
        Counter::OldCandidatePage => super::reclaim::OLD_CANDIDATE_PAGE,
        Counter::OldCandidateLiveBytes => super::reclaim::OLD_CANDIDATE_LIVE_BYTES,
        Counter::OldSparseIndexedCycles => {
            std::mem::offset_of!(super::Runtime, old_sparse_indexed_cycles)
        }
        Counter::OldSparseIndexedSlots => {
            std::mem::offset_of!(super::Runtime, old_sparse_indexed_slots)
        }
        Counter::OldOnlyCollections => super::sparse_old::OLD_ONLY_COLLECTIONS,
        Counter::OldSparsePagesMovedMax => super::sparse_old::PAGES_MOVED_MAX,
        Counter::OldSparseFree => super::sparse_old::FREE,
        Counter::OldRunBytes => super::old_runs::BYTES,
        Counter::OldReusedAllocations => super::old_reuse::REUSED,
        Counter::OldPressureStarts => mark::OLD_PRESSURE_STARTS,
        Counter::OldTop => super::RT_OLD_TOP,
        Counter::OldWindowAverted => super::old_window::AVERTED,
        Counter::OldWindowPromoted => super::old_window::PROMOTED,
        Counter::OldReusePointerObjects => super::old_holes::POINTER_OBJECTS,
        Counter::OldHelperCopies => super::copy::OLD_HELPER_COPIES,
        Counter::YoungHelperSurvivors => super::copy::YOUNG_HELPER_SURVIVORS,
        Counter::OldBoundaryPending => super::old_boundary::PENDING,
        Counter::OldBoundaryObjects => super::old_boundary::OBJECTS,
        Counter::YoungMarkActive => super::lane::YOUNG.active,
        Counter::YoungMarkValid => super::lane::YOUNG.valid,
        Counter::YoungMarksStarted => super::young_lane::STARTED,
        Counter::YoungMarksCompleted => super::young_lane::COMPLETED,
        Counter::YoungMarksAbandoned => super::young_lane::ABANDONED,
        Counter::YoungMarked => super::young_lane::MARKED,
        Counter::YoungCutAgeBytes(age) => super::young_lane::CUT_AGE_BYTES + 8 * age,
        Counter::YoungPromotionAge => super::RT_PROMOTION_AGE,
        Counter::YoungCutAllocatedBytes => super::young_lane::CUT_ALLOCATED_BYTES,
        Counter::YoungEarlyCollections => super::director::EARLY_COLLECTIONS,
        Counter::YoungEarlyFreeBytes => super::director::EARLY_FREE_BYTES,
        Counter::YoungSoftTargetBytes => super::director::YOUNG_SOFT_TARGET,
        Counter::OldPinWaits => super::pins::WAITS,
        Counter::YoungPinWaits => super::pins::YOUNG_WAITS,
        Counter::OldPins => super::pins::ACQUIRED,
        Counter::YoungPins => super::pins::YOUNG_ACQUIRED,
        Counter::OldPinScopes => super::pins::SCOPES,
        Counter::YoungPinScopes => super::pins::YOUNG_SCOPES,
        Counter::YoungStackLen => super::lane::YOUNG.young_stack_len,
        Counter::OldStackLen => super::lane::OLD.old_stack_len,
        Counter::RootsAnyPending => super::lane::ROOTS_ANY_PENDING,
        Counter::FieldColor => super::RT_FIELD_COLOR,
        Counter::RemsetEpoch => super::RT_REMSET_EPOCH,
        Counter::LoadBad => super::masks::RT_LOAD_BAD,
        Counter::StoreBad => super::masks::RT_STORE_BAD,
        Counter::SparseLimit => super::sparse_old::LIMIT,
        Counter::LoadRecolored => super::fields::RECOLORED,
        Counter::SlowStores => super::store_fast::SLOW_STORES,
        Counter::RemsetRerecorded => super::remset_lease::RERECORDED,
        Counter::RemsetStaleDropped => super::remset_lease::STALE_DROPPED,
        Counter::RemsetRemapped => super::remset_remap::REMAPPED,
        Counter::EpochWraps => super::epoch_wrap::WRAPS,
        Counter::MarkTag => super::epoch_wrap::MARK_TAG,
        Counter::YoungScanEpoch => super::RT_YOUNG_SCAN_EPOCH,
        Counter::ReservePhases => super::reserve::PHASES,
        Counter::ReserveUsedMax => super::reserve::USED_MAX,
    })
}

/// V0 = the mark epoch of space `space` (0, 1 Young; 2, 3 Old).
pub(crate) fn emit_mark_epoch<E: PortableAsm>(a: &mut E, space: usize) {
    let offset = std::mem::offset_of!(super::Runtime, mark_epochs) + space * 8;
    a.load_ptr(R::V0, R::V3, d(offset));
}

/// Return 1 if wrapping Old's epoch clears its reassigned page and its
/// ordinary Old page, while leaving the neighboring Young page alone.
pub(crate) fn emit_reassigned_mark_page_wrap<E: PortableAsm>(a: &mut E) {
    let g = HeapGeometry::default();
    let metadata = g.layout.page_generations as usize;
    let epoch = std::mem::offset_of!(super::Runtime, mark_epochs) + 2 * 8;
    let word = |offset| (g.layout.mbits + ((offset >> super::mark_bits::WORD_SHIFT) * 8)) as usize;
    let moved = word(super::HEAP_PAGE_BYTES);
    let neighbor = word(2 * super::HEAP_PAGE_BYTES);
    let old = word(g.young_end);
    super::store_rt_imm(a, metadata, 2 << 1);
    for offset in [moved, neighbor, old] {
        super::store_rt_imm(a, offset, (1 << 32) | 1);
    }
    super::store_rt_imm(a, epoch, u32::MAX as u64);
    super::lea_rt(a, R::V2, epoch);
    super::epoch_wrap::advance_mark_epoch(a, &g);
    let restore = a.create_text_label();
    a.mov_imm64(R::V2, 0);
    for offset in [moved, old] {
        a.load_ptr(R::V0, R::V3, d(offset));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, restore);
    }
    a.load_ptr(R::V0, R::V3, d(neighbor));
    a.mov_imm64(R::V1, (1 << 32) | 1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, restore);
    a.mov_imm64(R::V2, 1);
    a.bind_text_label(restore);
    for offset in [metadata, moved, neighbor, old] {
        super::store_rt_imm(a, offset, 0);
    }
    a.mov_reg_reg(R::V0, R::V2);
}

/// Try to retire Young space before the mark helper has published its batch.
pub(crate) fn emit_finish_with_mark_lease<E: PortableAsm>(
    a: &mut E,
    l: &HarnessLabels<E::TextLabel>,
) {
    super::store_rt_imm(a, super::lane::OLD.helper_inflight, 1);
    a.call_label(l.finish);
    super::store_rt_imm(a, super::lane::OLD.helper_inflight, 0);
}

/// The labels a harness program calls.
pub(crate) struct HarnessLabels<T> {
    pub alloc: T,
    pub close_tlab: T,
    pub field_store: T,
    pub field_load: T,
    pub flush_remembered: T,
    pub flush_satb: T,
    pub root_adopt: T,
    pub root_load: T,
    pub root_pop: T,
    pub root_pop_n: T,
    pub root_store: T,
    pub weak_new: T,
    pub weak_load_into: T,
    pub weak_alive: T,
    pub weak_release: T,
    pub mark_start: T,
    pub mark_loop: T,
    pub mark_assist_loop: T,
    pub mark_help: T,
    pub old_help: T,
    pub young_help: T,
    pub young_help_copy: T,
    pub mark_finish: T,
    pub old_boundary: T,
    pub young_mark_start: T,
    pub young_mark_loop: T,
    pub lock: T,
    pub unlock: T,
    pub cheney: T,
    pub worker_cheney: T,
    pub reclaim_all: T,
    pub collect_old: T,
    collect: T,
    finish: T,
}

pub(crate) fn harness_labels<T: Copy>(l: &Labels<T>) -> HarnessLabels<T> {
    let w = l.worker.as_ref().expect("the harness needs a worker build");
    HarnessLabels {
        alloc: l.alloc,
        close_tlab: l.close_tlab,
        field_store: l.field_store,
        field_load: l.field_load,
        flush_remembered: l.flush_remembered,
        flush_satb: l.flush_satb,
        root_adopt: l.root_adopt,
        root_load: l.root_load,
        root_pop: l.root_pop,
        root_pop_n: l.root_pop_n,
        root_store: l.root_store,
        weak_new: l.weak_new,
        weak_load_into: l.weak_load_into,
        weak_alive: l.weak_alive,
        weak_release: l.weak_release,
        mark_start: w.mark_start,
        mark_loop: w.mark_loop,
        mark_assist_loop: w.mark_assist_loop,
        mark_help: w.mark_help,
        old_help: w.old_help,
        young_help: w.young_help,
        young_help_copy: w.young_help_copy,
        mark_finish: w.mark_finish,
        old_boundary: w.old_boundary,
        young_mark_start: w.young_mark_start,
        young_mark_loop: w.young_mark_loop,
        lock: w.lock,
        unlock: w.unlock,
        cheney: l.cheney,
        worker_cheney: w.wcheney,
        reclaim_all: l.reclaim_all,
        collect_old: l.collect_old,
        collect: l.collect,
        finish: l.finish,
    }
}

/// Claim the next Young slot and let the primary scan run before the
/// helper resumes it. The immutable slot index is returned in V0.
pub(crate) fn emit_delayed_young_claim<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    a.load_ptr(R::V0, R::V3, d(super::remset::SCAN_END));
    super::remset::claim_helper(a);
    a.push_reg(R::V0);
    a.mov_imm64(R::V0, u64::MAX);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(l.worker_cheney);
    a.call_label(l.finish);
    a.pop_reg(R::V0);
}

/// Simulate the interval while the second copier has the row's last slot.
/// Return the primary's completion bit without retiring the Old page.
pub(crate) fn emit_old_copy_lease_probe<E: PortableAsm>(
    a: &mut E,
    l: &HarnessLabels<E::TextLabel>,
) {
    let lease = super::old_inbound::INFLIGHT;
    super::store_rt_imm(a, lease, 1);
    a.mov_imm64(R::V0, u64::MAX);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(l.worker_cheney);
    a.push_reg(R::V0);
    a.call_label(l.finish);
    a.pop_reg(R::V0);
    a.mov_imm64(R::V1, 0);
    a.store_ptr(R::V3, d(lease), R::V1);
}

/// Model a concurrent promotion before its forwarding claim has
/// resolved. V0 reports the scan's completion bit.
pub(crate) fn emit_unpublished_promotion_probe<E: PortableAsm>(
    a: &mut E,
    l: &HarnessLabels<E::TextLabel>,
    descriptor_written: bool,
) {
    let top = d(super::RT_OLD_TOP);
    a.load_ptr(R::V1, R::V3, top);
    a.push_reg(R::V1);
    if descriptor_written {
        use super::header::ObjectHeader;
        use std::mem::offset_of;

        a.load_ptr(R::V6, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V6, R::V1);
        a.mov_imm64(R::V0, 64);
        super::header::store_new(a, R::V6, R::V0, 1);
        super::header::initializing(a, R::V0);
        a.store_ptr(R::V6, super::header::ABOUT, R::V0);
        a.mov_imm64(R::V0, 2);
        a.store_ptr(R::V6, d(offset_of!(ObjectHeader, descriptor_id)), R::V0);
    }
    a.add_reg_imm32(R::V1, super::copy::HEADER + 64);
    a.store_ptr(R::V3, top, R::V1);
    a.mov_imm64(R::V1, u64::MAX);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V1);
    a.call_label(l.cheney);
    a.pop_reg(R::V1);
    a.store_ptr(R::V3, top, R::V1);
}

/// V0 = object payload address -> V0 = the bytes the program asked for.
pub(crate) fn emit_object_size<E: PortableAsm>(a: &mut E) {
    super::header::load_size(a, R::V0, R::V0, super::header::AT_PAYLOAD);
}

/// V0 = object payload address -> V0 = the Young collections it has survived.
pub(crate) fn emit_object_age<E: PortableAsm>(a: &mut E) {
    super::header::load_age(a, R::V0, R::V0, super::header::AT_PAYLOAD);
}

/// V0 = Old payload pointer -> 1 if an object start is published there.
pub(crate) fn emit_has_object_start<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let absent = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    super::starts::require(a, g, R::V0, R::V6, R::V2, absent);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(absent);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

/// V0 = Old payload pointer -> charge for its page during the current mark.
pub(crate) fn emit_old_mark_page_bytes<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    emit_old_mark_page_word(a, g, 0);
}

/// V0 = Old payload pointer -> exclusive end of a live span after the guard page.
pub(crate) fn emit_old_mark_span_end<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    emit_old_mark_page_word(a, g, mark::old_mark_span_disp(g));
}

/// A losing promotion whose header straddles the first two Old pages.
pub(crate) fn emit_canceled_old_header<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    // The payload begins with the second page, the header ends the first.
    let payload = g.young_end + super::HEAP_PAGE_BYTES;
    a.mov_imm64(R::V0, (payload << 16) | super::ref_tag());
    super::starts::protect_old_header(a, g);
    super::starts::publish(a, g, true);
    super::starts::unpublish(a, g, true);
}

pub(crate) fn emit_old_header_tag<E: PortableAsm>(a: &mut E, page: usize) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let page = g.pages as usize + page;
    a.load_ptr(R::V0, R::V3, d(g.layout.old_headers as usize + page * 8));
}

fn emit_old_mark_page_word<E: PortableAsm>(a: &mut E, g: &HeapGeometry, displacement: i32) {
    let current = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    mark::old_mark_page_address(a, g, R::V1, R::V0);
    a.load_ptr(R::V0, R::V1, displacement);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 32);
    a.load_ptr(R::V2, R::V3, d(super::epoch_wrap::MARK_TAG));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Equal, current);
    a.mov_imm64(R::V0, 0);
    a.jmp_label(done);
    a.bind_text_label(current);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.bind_text_label(done);
}

/// Enter a full relocation cycle (V3 = runtime).
pub(crate) fn emit_full_collection<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    super::store_rt_imm(a, super::RT_FORCE_FULL, 1);
    emit_collection(a, l);
}

pub(crate) fn emit_collection<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    a.call_label(l.collect);
}

/// V0 is an address inside the heap. Return 1 if its page is a Young source.
pub(crate) fn emit_young_source_membership<E: PortableAsm>(a: &mut E) {
    let g = HeapGeometry::default();
    let outside = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    super::scan::young_from_member(a, &g, R::V0, R::V1, R::V2, outside);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(outside);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

/// Rearrange the first mutator slot and the first destination worker slot
/// before either half binds pages.
pub(crate) fn emit_permute_young_slots<E: PortableAsm>(a: &mut E, cross_halves: bool) {
    let g = HeapGeometry::default();
    let last = g.pages - 1;
    let pairs = if cross_halves {
        [(0, last - 5), (last, 5)]
    } else {
        [(0, 5), (last, last - 5)]
    };
    for (left, right) in pairs {
        let left = (g.layout.young_slots + left * 8) as i32;
        let right = (g.layout.young_slots + right * 8) as i32;
        a.load_ptr(R::V0, R::V3, left);
        a.load_ptr(R::V1, R::V3, right);
        a.store_ptr(R::V3, left, R::V1);
        a.store_ptr(R::V3, right, R::V0);
    }
}

pub(crate) fn emit_tenuring_collection<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    super::store_rt_imm(a, super::collect::TENURE_YOUNG, 1);
    emit_collection(a, l);
}

/// Drive an open relocation to completion through ordinary allocation assists.
pub(crate) fn emit_settle<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    let again = a.create_text_label();
    a.bind_text_label(again);
    a.mov_imm64(R::V7, 16);
    a.mov_imm64(R::V6, 1);
    a.call_label(l.alloc);
    a.load_ptr(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, again);
}

/// V0 is the source RootCell. Return the first handle in the second chunk.
pub(crate) fn emit_weak_chunk_boundary<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    let next = a.create_text_label();
    a.push_reg(R::V6);
    a.push_reg(R::V8);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_imm64(R::V6, (super::weak::CHUNK_ENTRIES + 1) as u64);
    a.bind_text_label(next);
    a.mov_reg_reg(R::V0, R::V8);
    a.call_label(l.weak_new);
    a.sub_reg_imm8(R::V6, 1);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::NotEqual, next);
    a.pop_reg(R::V8);
    a.pop_reg(R::V6);
}

/// Set synthetic Old occupancy before a Young pause; the harness never
/// walks the unpopulated prefix and promotion appends at its end.
pub(crate) fn emit_old_pressure<E: PortableAsm>(a: &mut E, percent: u64) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let promotion_limit = g.old_capacity - g.young_semi_bytes;
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.add_reg_imm32(R::V0, (promotion_limit * percent / 100) as i32);
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V0);
}

pub(crate) fn emit_young_prediction<E: PortableAsm>(a: &mut E, cycle_ns: u64) {
    super::store_rt_imm(a, super::director::CYCLE_NS, cycle_ns);
    super::store_rt_imm(a, super::director::ALLOCATION_BYTES_PER_MS, 1 << 20);
    // Keep marking progress out of the first prediction interval. The
    // combined soft limit can request Old independently of the Young trigger.
    super::store_rt_imm(a, super::RT_MARK_TRIGGER_PAGES, u64::MAX);
    super::store_rt_imm(a, mark::OLD_TRIGGER_BYTES, u64::MAX);
    super::store_rt_imm(
        a,
        std::mem::offset_of!(super::Runtime, mark_start_collection),
        1,
    );
}

/// Feed the production size selector a survivor cohort of whole pages.
/// Leave the measured allocation rate at zero to isolate survivor demand.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
pub(crate) fn emit_young_size_sample<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    survivors: u64,
) {
    let bytes = survivors * super::HEAP_PAGE_BYTES;
    super::store_rt_imm(a, super::lane::YOUNG.valid, 1);
    super::store_rt_imm(a, super::young_lane::CUT_AGE_BYTES, bytes);
    super::store_rt_imm(a, super::young_lane::PROMOTION_BOUND, bytes);
    super::young_size::choose(a, l);
    a.load_ptr(R::V0, R::V3, d(super::young_size::PAGES));
}

/// Simulate a pin count on the Old page holding the payload in V0.
pub(crate) fn emit_old_pin_count<E: PortableAsm>(a: &mut E, count: u64) {
    let g = &HeapGeometry::default();
    a.load_ptr(R::V1, R::V3, d(super::RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    super::pins::count_address(a, g, R::V0);
    a.mov_imm64(R::V1, count);
    a.atomic_store_release(R::V0, R::V1);
}

/// Probe the pre-stall bound with eight historical child slots and four
/// pages of Old headroom. V0 reports whether a Young flip is possible.
pub(crate) fn emit_promotion_headroom<E: PortableAsm>(a: &mut E, live_children: u64) {
    let g = &HeapGeometry::default();
    let fields = [
        super::RT_THREAD_HIGH,
        super::RT_LIVE_THREADS,
        super::RT_OLD_TOP,
    ];
    for field in fields {
        a.load_ptr(R::V0, R::V3, d(field));
        a.push_reg(R::V0);
    }
    super::store_rt_imm(a, super::RT_THREAD_HIGH, 9);
    super::store_rt_imm(a, super::RT_LIVE_THREADS, live_children);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.add_reg_imm32(R::V0, (g.old_capacity - 4 * super::HEAP_PAGE_BYTES) as i32);
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V0);
    let fits = a.create_text_label();
    let done = a.create_text_label();
    super::stall::unless_full(a, g, fits);
    a.mov_imm64(R::V0, 0);
    a.jmp_label(done);
    a.bind_text_label(fits);
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(done);
    for field in fields.into_iter().rev() {
        a.pop_reg(R::V1);
        a.store_ptr(R::V3, d(field), R::V1);
    }
}

/// Add a cleared RawBytes object, passed as a payload address in V0, to
/// the prepared run pool at the given index.
pub(crate) fn emit_add_promotion_run<E: PortableAsm>(a: &mut E, index: i32) {
    let g = &HeapGeometry::default();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.mov_reg_reg(R::V6, R::V0);
    a.sub_reg_reg(R::V6, R::V1);
    a.sub_reg_imm32(R::V6, super::copy::HEADER);
    super::old_reuse::directory_entry(a, g, R::V6, R::V7);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(
        R::V0,
        super::old_reuse::RUN_BIT | super::old_reuse::CLEAR_BIT,
    );
    a.store_ptr(R::V7, 0, R::V0);
    a.store_ptr(R::V3, super::old_reuse::EXTENTS + index * 8, R::V6);
    super::store_rt_imm(a, super::old_reuse::LEN, (index + 1) as u64);
}

pub(crate) fn emit_promotion_window_room<E: PortableAsm>(a: &mut E) {
    super::old_window::room_from_pool(a, &HeapGeometry::default());
}

/// Arm an Old allocation watermark just beyond the frontier and let the
/// harness drive the ordinary allocator trigger without a racing worker.
pub(crate) fn emit_arm_old_pressure_probe<E: PortableAsm>(a: &mut E, headroom: u32) {
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.add_reg_imm32(R::V0, headroom as i32);
    a.store_ptr(R::V3, d(mark::OLD_TRIGGER_BYTES), R::V0);
    super::store_rt_imm(a, super::RT_WORKER_ALIVE, 1);
}

pub(crate) fn emit_sample_old_pressure<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    young_pages: u64,
) {
    // Simulate the two frontiers without starting a collector thread.
    super::store_rt_imm(a, super::RT_WORKER_ALIVE, 1);
    super::store_rt_imm(a, mark::OLD_TRIGGER_BYTES, u64::MAX);
    super::store_rt_imm(a, super::RT_NEXT_PAGE, young_pages);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.add_reg_imm32(R::V0, 8 << 20);
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V0);
    super::mark::latch_old_pressure(a, l);
    super::store_rt_imm(a, super::RT_WORKER_ALIVE, 0);
    super::store_rt_imm(a, super::RT_NEXT_PAGE, 0);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V0);
    a.load_ptr(R::V0, R::V3, d(mark::OLD_START_PENDING));
}

/// Set a near-full frontier below the regular allocation watermark. The
/// probe runs without a real worker and observes mark start, not scanning.
pub(crate) fn emit_low_headroom_pressure_probe<E: PortableAsm>(a: &mut E, started: u64) {
    let g = &HeapGeometry::default();
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.add_reg_imm32(R::V0, super::imm(g.old_capacity - g.young_semi_bytes));
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V0);
    super::store_rt_imm(a, mark::OLD_TRIGGER_BYTES, u64::MAX);
    super::store_rt_imm(
        a,
        std::mem::offset_of!(super::Runtime, mark_start_collection),
        started,
    );
    super::store_rt_imm(a, super::RT_WORKER_ALIVE, 1);
}

/// V0 = payload address -> V0 = 1 if its mark bit is set, else 0
/// (V3 = runtime; clobbers V1, V2, V6, V8).
pub(crate) fn emit_marked<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let unset = a.create_text_label();
    let end = a.create_text_label();
    a.mov_reg_reg(R::V2, R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V0);
    mark::test_mark(a, g, R::V2, R::V6, R::V8);
    a.jcc_label(C::Equal, unset);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(end);
    a.bind_text_label(unset);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(end);
}

/// V0 = RootCell pointer -> V0 = the payload address it holds, read raw (no
/// barrier).
pub(crate) fn emit_cell_referent<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V0, 0);
}

/// V0 = payload address -> V0 = 1 if it lies in the Old generation.
pub(crate) fn emit_is_old<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let no = a.create_text_label();
    let end = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, no);
    a.mov_imm64(R::V1, g.young_end);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, no);
    a.mov_imm64(R::V1, g.heap_bytes);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, no);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(end);
    a.bind_text_label(no);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(end);
}

/// V0 = entry `index` of the current remembered set (V3 = runtime;
/// clobbers V1).
pub(crate) fn emit_current_entry<E: PortableAsm>(a: &mut E, index: u32) {
    a.load_ptr(R::V1, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr(R::V0, R::V1, (index * 8) as i32);
    super::remset::decode_entry(a);
}

/// Hold the calling mutator's remembered batch back from the flushes a
/// collection runs: V0 = its length, and the buffer looks empty. The slots
/// and the epoch stamp stay in place for `emit_resume_remembered_batch`.
/// Harness only: production code never hides a batch.
pub(crate) fn emit_hold_remembered_batch<E: PortableAsm>(a: &mut E) {
    a.load_mutator_word(R::V0, R::V3, 0, super::threads::TH_REMEMBERED_TOP);
    a.mov_imm64(R::V1, 0);
    a.store_mutator_word(R::V3, 0, super::threads::TH_REMEMBERED_TOP, R::V1);
}

/// Give the held batch (length in V0) back to the calling mutator.
pub(crate) fn emit_resume_remembered_batch<E: PortableAsm>(a: &mut E) {
    a.store_mutator_word(R::V3, 0, super::threads::TH_REMEMBERED_TOP, R::V0);
}

/// Flip the low epoch bit of the first current entry without moving its slot.
pub(crate) fn emit_corrupt_current_entry_epoch<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V1, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr(R::V0, R::V1, 0);
    a.mov_imm64(R::V2, 1 << super::remset::ENTRY_OFFSET_BITS);
    a.xor_reg_reg(R::V0, R::V2);
    a.store_ptr(R::V1, 0, R::V0);
}

/// Set a scan quantum (V3 = runtime; clobbers V0).
pub(crate) fn emit_scan_budget<E: PortableAsm>(a: &mut E, budget: u64) {
    a.mov_imm64(R::V0, budget);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
}

pub(crate) fn emit_mark_validation<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    mark::drain(a, g, &super::lane::OLD, true);
}

/// V0 = 1 if the flip's validation returns the Young lane to the allocator.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
pub(crate) fn emit_young_mark_retry<E: PortableAsm>(a: &mut E) {
    let retry = a.create_text_label();
    let done = a.create_text_label();
    super::young_lane::at_flip(a, &HeapGeometry::default(), retry);
    a.mov_imm64(R::V0, 0);
    a.jmp_label(done);
    a.bind_text_label(retry);
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(done);
}

/// V0 = raw payload address, returns 1 if selected from the Old page.
pub(crate) fn emit_old_candidate_start<E: PortableAsm>(a: &mut E) {
    let g = HeapGeometry::default();
    let absent = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr(R::V1, R::V3, d(super::reclaim::OLD_CANDIDATE_PAGE));
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, super::HEAP_PAGE_BYTES as i32);
    a.jcc_label(C::AboveOrEqual, absent);
    a.add_reg_reg(R::V0, R::V1);
    super::starts::location(a, g.layout.reloc_starts, R::V0, R::V6, R::V2);
    a.load_ptr(R::V0, R::V6, 0);
    a.test_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, absent);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(absent);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

pub(crate) fn emit_corrupt_old_candidate_start<E: PortableAsm>(a: &mut E) {
    let g = HeapGeometry::default();
    a.load_ptr(R::V6, R::V3, d(super::reclaim::OLD_CANDIDATE_PAGE));
    a.shr_reg_imm8(R::V6, 7);
    a.add_reg_reg(R::V6, R::V3);
    a.load_ptr(R::V0, R::V6, g.layout.reloc_starts as i32);
    a.mov_imm64(R::V1, 1); // Page boundary, before its first possible payload.
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V6, g.layout.reloc_starts as i32, R::V0);
}

/// Inject the page count observed when a mark completed.
pub(crate) fn emit_mark_finish_sample<E: PortableAsm>(a: &mut E, pages: u64) {
    super::store_rt_imm(a, super::RT_MARK_FINISHED_PAGES, pages);
}
pub(crate) fn emit_field_bits<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    super::fields::encode_field(a, g, R::V6, R::V0, R::V1);
}

pub(crate) fn emit_field_address<E: PortableAsm>(a: &mut E) {
    super::fields::decode_field(a, R::V0, R::V1);
}

/// Stand in for a mark helper holding a claimed batch.
pub(crate) fn emit_mark_slot<E: PortableAsm>(a: &mut E, index: usize, inflight: u64, count: u64) {
    let slot = super::mark_help::slots(&super::lane::OLD)
        .nth(index)
        .unwrap();
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(slot.object), R::V0);
    a.store_ptr(R::V3, d(slot.field), R::V0);
    super::store_rt_imm(a, slot.count, count);
    super::store_rt_imm(a, slot.inflight, inflight);
}

/// Feed the scanner a controlled queue-depth sample. V0 is a valid
/// Old object whose header will supply the scanner's first batch.
pub(crate) fn emit_scanner_backlog<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    cycle: u64,
    depth: u64,
) {
    let lane = &super::lane::OLD;
    a.mov_reg_reg(R::V6, R::V0);
    super::store_rt_imm(a, super::RT_MARK_CYCLES, cycle);
    super::store_rt_imm(a, lane.old_stack_len, depth);
    if depth != 0 {
        a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
        a.sub_reg_reg(R::V6, R::V1);
        a.mov_imm64(R::V0, depth - 1);
        super::mark_trace::stack_slot(a, &l.geo, lane, lane.old_stack_len);
        a.store_ptr(R::V1, 0, R::V6);
    }
    super::mark_help::observe_test_backlog(a);
}

pub(crate) fn emit_scanner_batch<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, extra: bool) {
    let worker = l.worker.as_ref().unwrap();
    a.call_label(if extra {
        worker.mark_extra
    } else {
        worker.mark_scanner
    });
}

/// What `emit_pace_probe` reports.
#[derive(Clone, Copy)]
pub(crate) enum PaceProbe {
    /// 1 when the cycle counter paces.
    Counter,
    /// The budget in clock units.
    BudgetTicks,
    /// Units spent by a quantum whose work never completes.
    SpinningUnits,
    /// Nanoseconds that quantum took.
    SpinningNs,
    /// Units spent by a quantum whose work waits without spending.
    BlockedUnits,
    /// 1 when a quantum whose work completes jumps to its exit.
    Completed,
}

/// The step 3.6 time budget (`pace.rs`) applied to a stand-in work routine.
/// V0 = the requested observation. Clobbers the caller-saved registers.
pub(crate) fn emit_pace_probe<E: PortableAsm>(a: &mut E, what: PaceProbe) {
    const CAP: u64 = 1 << 40;
    let budget = super::RT_BUDGET;
    match what {
        PaceProbe::Counter => a.load_ptr(R::V0, R::V3, d(super::pace::COUNTER)),
        PaceProbe::BudgetTicks => a.load_ptr(R::V0, R::V3, d(super::pace::BUDGET_TICKS)),
        PaceProbe::SpinningUnits | PaceProbe::SpinningNs => {
            let never = a.create_text_label();
            super::pace::monotonic_ns(a);
            a.push_reg(R::V0);
            super::pace::arm(a);
            // Spend the whole chunk, never finish.
            let spend = |a: &mut E| {
                a.mov_imm64(R::V0, 0);
                a.store_ptr(R::V3, d(budget), R::V0);
            };
            super::pace::run(a, budget, Some(CAP), 1, spend, never);
            a.bind_text_label(never);
            super::pace::monotonic_ns(a);
            a.pop_reg(R::V1);
            a.sub_reg_reg(R::V0, R::V1);
            if matches!(what, PaceProbe::SpinningUnits) {
                super::pace::unspent(a, budget, R::V1, R::V2);
                a.mov_imm64(R::V0, CAP);
                a.sub_reg_reg(R::V0, R::V1);
            }
        }
        PaceProbe::BlockedUnits => {
            let never = a.create_text_label();
            super::pace::arm(a);
            super::pace::run(a, budget, Some(CAP), 8, |a| a.mov_imm64(R::V0, 0), never);
            a.bind_text_label(never);
            super::pace::unspent(a, budget, R::V1, R::V2);
            a.mov_imm64(R::V0, CAP);
            a.sub_reg_reg(R::V0, R::V1);
        }
        PaceProbe::Completed => {
            let complete = a.create_text_label();
            let done = a.create_text_label();
            super::pace::arm(a);
            super::pace::run(a, budget, Some(CAP), 8, |a| a.mov_imm64(R::V0, 1), complete);
            a.mov_imm64(R::V0, 0);
            a.jmp_label(done);
            a.bind_text_label(complete);
            a.mov_imm64(R::V0, 1);
            a.bind_text_label(done);
        }
    }
}
