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
#[cfg(all(
    target_arch = "x86_64",
    any(target_os = "linux", target_os = "windows")
))]
pub(crate) use super::reclaim::emit_payload_lease_probe;
/// Entries of a mutator's private SATB buffer.
pub(crate) const SATB_CAPACITY: u32 = super::threads::SATB_CAPACITY as u32;

/// A runtime counter or flag the harness can report.
#[derive(Clone, Copy)]
pub(crate) enum Counter {
    Collections,
    PromotionAge,
    YoungSurvivedAgeOne,
    DirectorLate,
    DirectorLatePhases,
    DirectorEngaged,
    IdleOldQuanta,
    IdleOldDrained,
    OldMarkForced,
    AssumptionViolations,
    AssumptionLiveBytes,
    AssumptionExhaustionNs,
    FullCollections,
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
    Healed,
    WeakCleared,
    WeakCapacity,
    DiscardedDeadOldBytes,
    OldCandidatePage,
    OldCandidateLiveBytes,
    OldSparseIndexedCycles,
    OldSparseIndexedSlots,
    OldOnlyCollections,
    OldSparsePagesMovedMax,
    OldSparseFree,
    OldReusedAllocations,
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
    YoungMarkReturns,
    YoungMarked,
    YoungLiveBytes,
    YoungStackLen,
    OldStackLen,
    RootsAnyPending,
    FieldColor,
    RemsetEpoch,
    LoadBad,
    StoreBad,
    SparseLimit,
    SparsePageHelps,
    LoadRecolored,
    SlowStores,
    RemsetRerecorded,
    RemsetStaleDropped,
    RemsetRemapped,
    EpochWraps,
    OldInboundSwept,
    HandlesLive,
    HandleChunksMapped,
    PinsHeld,
    PinsHeldSecond,
    PinsTaken,
    PinsRefused,
    PinsExcluded,
    PinsDeferred,
    PinsDeferredZeroed,
    PinsDirtyHalf,
    PinsFlipZeroed,
    PinsStallSteps,
    MarkTag,
    YoungScanEpoch,
    ReservePhases,
    ReserveUsedMax,
}

pub(crate) fn counter_offset(counter: Counter) -> i32 {
    d(match counter {
        Counter::Collections => RT_COLLECTIONS,
        Counter::FullCollections => RT_FULL_COLLECTIONS,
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
        Counter::Healed => super::RT_HEALED,
        Counter::WeakCleared => super::RT_WEAK_CLEARED,
        Counter::WeakCapacity => super::weak::CAPACITY_COUNTER,
        Counter::DiscardedDeadOldBytes => {
            std::mem::offset_of!(super::Runtime, discarded_dead_old_bytes)
        }
        Counter::OldCandidatePage => super::reclaim::OLD_CANDIDATE_PAGE,
        Counter::PromotionAge => super::RT_PROMOTION_AGE,
        Counter::DirectorLate => super::director::LATE,
        Counter::DirectorLatePhases => super::director::LATE_PHASES,
        Counter::DirectorEngaged => super::director::ENGAGED,
        Counter::IdleOldQuanta => super::alloc::IDLE_QUANTA,
        Counter::IdleOldDrained => super::alloc::IDLE_DRAINED,
        Counter::OldMarkForced => super::old_assist::FORCED,
        Counter::AssumptionViolations => super::admission::VIOLATIONS,
        Counter::AssumptionLiveBytes => super::admission::LIVE,
        Counter::AssumptionExhaustionNs => super::admission::EXHAUSTION,
        Counter::YoungSurvivedAgeOne => super::RT_YOUNG_SURVIVED,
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
        Counter::OldReusedAllocations => super::old_reuse::REUSED,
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
        Counter::YoungMarkReturns => super::young_lane::RETURNS,
        Counter::YoungMarked => super::young_lane::MARKED,
        Counter::YoungLiveBytes => super::young_lane::LIVE_BYTES,
        Counter::YoungStackLen => super::lane::YOUNG.young_stack_len,
        Counter::OldStackLen => super::lane::OLD.old_stack_len,
        Counter::RootsAnyPending => super::lane::ROOTS_ANY_PENDING,
        Counter::FieldColor => super::RT_FIELD_COLOR,
        Counter::RemsetEpoch => super::RT_REMSET_EPOCH,
        Counter::LoadBad => super::masks::RT_LOAD_BAD,
        Counter::StoreBad => super::masks::RT_STORE_BAD,
        Counter::SparseLimit => super::sparse_old::LIMIT,
        Counter::SparsePageHelps => super::page_help::SPARSE_PAGES,
        Counter::LoadRecolored => super::fields::RECOLORED,
        Counter::SlowStores => super::store_fast::SLOW_STORES,
        Counter::RemsetRerecorded => super::remset_lease::RERECORDED,
        Counter::RemsetStaleDropped => super::remset_lease::STALE_DROPPED,
        Counter::RemsetRemapped => super::remset_remap::REMAPPED,
        Counter::EpochWraps => super::epoch_wrap::WRAPS,
        Counter::OldInboundSwept => super::epoch_wrap::INBOUND_SWEPT,
        Counter::HandlesLive => super::handles::LIVE,
        Counter::HandleChunksMapped => super::handles::GROWN,
        Counter::PinsHeld => super::pins::HALF,
        Counter::PinsHeldSecond => super::pins::HALF + 8,
        Counter::PinsTaken => super::pins::TAKEN,
        Counter::PinsRefused => super::pins::REFUSED,
        Counter::PinsExcluded => super::pins::EXCLUDED,
        Counter::PinsDeferred => super::pins::DEFERRED,
        Counter::PinsDeferredZeroed => super::pins::DEFERRED_ZEROED,
        Counter::PinsDirtyHalf => super::pins::DIRTY,
        Counter::PinsFlipZeroed => super::pins::FLIP_ZEROED,
        Counter::PinsStallSteps => super::pins::STALL_STEPS,
        Counter::MarkTag => super::epoch_wrap::MARK_TAG,
        Counter::YoungScanEpoch => super::RT_YOUNG_SCAN_EPOCH,
        Counter::ReservePhases => super::reserve::PHASES,
        Counter::ReserveUsedMax => super::reserve::USED_MAX,
    })
}

/// V0 = the mark epoch of space `space` (0, 1 Young; 2, 3 Old).
pub(crate) fn emit_mark_epoch<E: PortableAsm>(a: &mut E, space: usize) {
    let offset = std::mem::offset_of!(super::Runtime, mark_epochs) + space * 8;
    a.load_ptr_disp32(R::V0, R::V3, d(offset));
}

/// Set space `space`'s mark epoch to `value` (no sweep).
pub(crate) fn emit_set_mark_epoch<E: PortableAsm>(a: &mut E, space: usize, value: u64) {
    super::epoch_wrap::epoch_address(a, space);
    a.mov_imm64(R::V0, value);
    a.store_ptr_disp32(R::V2, 0, R::V0);
}

/// Advance space `space`'s mark epoch as a lane start or flip does.
pub(crate) fn emit_advance_mark_epoch<E: PortableAsm>(a: &mut E, space: usize) {
    super::epoch_wrap::epoch_address(a, space);
    super::epoch_wrap::advance_mark_epoch(a, &HeapGeometry::default());
}

/// Bitmap word `index` of space `space`: store `value` there, or with
/// `None` load it into V0.
pub(crate) fn emit_mark_word<E: PortableAsm>(
    a: &mut E,
    space: usize,
    index: u64,
    value: Option<u64>,
) {
    super::epoch_wrap::bitmap_word_address(a, &HeapGeometry::default(), space, index);
    match value {
        Some(value) => {
            a.mov_imm64(R::V0, value);
            a.store_ptr_disp32(R::V7, 0, R::V0);
        }
        None => a.load_ptr_disp32(R::V0, R::V7, 0),
    }
}

/// Inbound row entry `index` of Old page `row`: store a holder slot on
/// Old page `holder` tagged with incarnation `tag` there, or with `None`
/// load the entry into V0.
pub(crate) fn emit_inbound_entry<E: PortableAsm>(
    a: &mut E,
    row: u64,
    index: u64,
    value: Option<(u64, u64)>,
) {
    let g = HeapGeometry::default();
    let offset = g.layout.old_inbound_rows
        + row * super::old_inbound::ROW_BYTES
        + super::old_inbound::ENTRY_BASE as u64
        + index * 8;
    super::lea_rt(a, R::V7, offset as usize);
    match value {
        Some((holder, tag)) => {
            a.mov_imm64(R::V0, (tag << 32) | inbound_slot(&g, holder));
            a.store_ptr_disp32(R::V7, 0, R::V0);
        }
        None => a.load_ptr_disp32(R::V0, R::V7, 0),
    }
}

fn inbound_slot(g: &HeapGeometry, holder: u64) -> u64 {
    g.young_end + holder * crate::gc_abi::HEAP_PAGE_BYTES + 16
}

/// Set Old page `holder`'s inbound holder incarnation to `value`.
pub(crate) fn emit_set_inbound_incarnation<E: PortableAsm>(a: &mut E, holder: u64, value: u64) {
    let g = HeapGeometry::default();
    a.mov_imm64(R::V7, inbound_slot(&g, holder));
    super::old_inbound::epoch_address(a, &g, R::V7);
    a.mov_imm64(R::V0, value);
    a.store_ptr_disp32(R::V7, 0, R::V0);
}

/// Sweep inbound entries as one holder incarnation advance does.
pub(crate) fn emit_sweep_inbound<E: PortableAsm>(a: &mut E) {
    super::epoch_wrap::sweep_inbound(a, &HeapGeometry::default());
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
    pub field_store: T,
    pub field_load: T,
    pub flush_remembered: T,
    pub flush_satb: T,
    pub root_adopt: T,
    pub root_load: T,
    pub root_pop: T,
    pub root_store: T,
    pub weak_new: T,
    pub weak_get: T,
    pub weak_alive: T,
    pub handle_new: T,
    pub handle_get: T,
    pub handle_free: T,
    pub pin_begin: T,
    pub pin_end: T,
    pub mark_start: T,
    pub mark_loop: T,
    pub mark_assist_loop: T,
    pub mark_help: T,
    pub old_help: T,
    pub young_help: T,
    pub young_help_copy: T,
    pub mark_finish: T,
    pub idle_assist: T,
    pub old_boundary: T,
    pub young_mark_start: T,
    pub young_mark_loop: T,
    pub lock: T,
    pub unlock: T,
    pub cheney: T,
    pub worker_cheney: T,
    pub page_help: T,
    pub reclaim_all: T,
    pub collect_old: T,
    collect: T,
    finish: T,
}

pub(crate) fn harness_labels<T: Copy>(l: &Labels<T>) -> HarnessLabels<T> {
    let w = l.worker.as_ref().expect("the harness needs a worker build");
    HarnessLabels {
        alloc: l.alloc,
        field_store: l.field_store,
        field_load: l.field_load,
        flush_remembered: l.flush_remembered,
        flush_satb: l.flush_satb,
        root_adopt: l.root_adopt,
        root_load: l.root_load,
        root_pop: l.root_pop,
        root_store: l.root_store,
        weak_new: l.weak_new,
        weak_get: l.weak_get,
        weak_alive: l.weak_alive,
        handle_new: l.handle_new,
        handle_get: l.handle_get,
        handle_free: l.handle_free,
        pin_begin: l.pin_begin,
        pin_end: l.pin_end,
        mark_start: w.mark_start,
        mark_loop: w.mark_loop,
        mark_assist_loop: w.mark_assist_loop,
        mark_help: w.mark_help,
        old_help: w.old_help,
        young_help: w.young_help,
        young_help_copy: w.young_help_copy,
        mark_finish: w.mark_finish,
        idle_assist: l.idle_assist,
        old_boundary: w.old_boundary,
        young_mark_start: w.young_mark_start,
        young_mark_loop: w.young_mark_loop,
        lock: w.lock,
        unlock: w.unlock,
        cheney: l.cheney,
        worker_cheney: w.wcheney,
        page_help: w.page_help,
        reclaim_all: l.reclaim_all,
        collect_old: l.collect_old,
        collect: l.collect,
        finish: l.finish,
    }
}

/// Claim the next Young slot and let the primary scan run before the
/// helper resumes it. The immutable slot index is returned in V0.
pub(crate) fn emit_delayed_young_claim<E: PortableAsm>(a: &mut E, l: &HarnessLabels<E::TextLabel>) {
    a.load_ptr_disp32(R::V0, R::V3, d(super::remset::SCAN_END));
    super::remset::claim_helper(a);
    a.push_reg(R::V0);
    a.mov_imm64(R::V0, u64::MAX);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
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
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(l.worker_cheney);
    a.push_reg(R::V0);
    a.call_label(l.finish);
    a.pop_reg(R::V0);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(R::V3, d(lease), R::V1);
}

/// Model a concurrent promotion before its forwarding claim has
/// resolved. V0 reports the scan's completion bit.
pub(crate) fn emit_unpublished_promotion_probe<E: PortableAsm>(
    a: &mut E,
    l: &HarnessLabels<E::TextLabel>,
    descriptor_written: bool,
) {
    let top = d(super::RT_OLD_TOP);
    a.load_ptr_disp32(R::V1, R::V3, top);
    a.push_reg(R::V1);
    if descriptor_written {
        use crate::gc_abi::{OBJECT_INITIALIZING, ObjectHeader};
        use std::mem::offset_of;

        a.load_ptr_disp32(R::V6, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V6, R::V1);
        a.mov_imm64(R::V0, 64);
        a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
        a.mov_imm64(R::V0, OBJECT_INITIALIZING);
        a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, state)), R::V0);
        a.mov_imm64(R::V0, 2);
        a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, descriptor_id)), R::V0);
    }
    a.add_reg_imm32(R::V1, super::copy::HEADER + 64);
    a.store_ptr_disp32(R::V3, top, R::V1);
    a.mov_imm64(R::V1, u64::MAX);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V1);
    a.call_label(l.cheney);
    a.pop_reg(R::V1);
    a.store_ptr_disp32(R::V3, top, R::V1);
}

/// V0 = object payload address -> V0 = its allocation identity.
pub(crate) fn emit_object_identity<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V0, super::identity::PAYLOAD_STATE);
    a.shr_reg_imm8(R::V0, super::identity::STATE_SHIFT);
}

/// V0 = Old payload pointer -> charge for its page during the current mark.
pub(crate) fn emit_old_mark_page_bytes<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    emit_old_mark_page_word(a, g, 0);
}

/// V0 = Old payload pointer -> exclusive Old-relative end of a live span.
pub(crate) fn emit_old_mark_span_end<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    emit_old_mark_page_word(a, g, mark::old_mark_span_disp(g));
}

/// A losing promotion whose header straddles the first two Old pages.
pub(crate) fn emit_canceled_old_header<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let payload = g.young_end + super::HEAP_PAGE_BYTES + 16;
    a.mov_imm64(R::V0, (payload << 16) | super::ref_tag());
    super::starts::protect_old_header(a, g);
    super::starts::publish(a, g, true);
    super::starts::unpublish(a, g, true);
}

pub(crate) fn emit_old_header_tag<E: PortableAsm>(a: &mut E, page: usize) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    a.load_ptr_disp32(R::V0, R::V3, d(g.layout.old_headers as usize + page * 8));
}

fn emit_old_mark_page_word<E: PortableAsm>(a: &mut E, g: &HeapGeometry, displacement: i32) {
    let current = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    mark::old_mark_page_address(a, g, R::V1, R::V0);
    a.load_ptr_disp32(R::V0, R::V1, displacement);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 32);
    a.load_ptr_disp32(R::V2, R::V3, d(super::epoch_wrap::MARK_TAG));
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

/// Set synthetic Old occupancy before a Young pause; the harness never
/// walks the unpopulated prefix and promotion appends at its end.
/// Set the age-one survivor footprint the next Young flip reads, as if
/// the phase before it had copied a whole semispace of new survivors
/// (step 5.1).
pub(crate) fn emit_young_survived_age_one<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    a.mov_imm64(R::V0, HeapGeometry::default().young_semi_bytes);
    a.store_ptr_disp32(R::V3, d(super::RT_YOUNG_SURVIVED), R::V0);
}

/// Give the relocation director averages (ns) as if earlier cycles had
/// measured them (step 5.2).
pub(crate) fn emit_director_averages<E: PortableAsm>(a: &mut E, interval: u64, phase: u64) {
    for (field, value) in [
        (super::director::INTERVAL, interval),
        (super::director::PHASE, phase),
    ] {
        a.mov_imm64(R::V0, value);
        a.store_ptr_disp32(R::V3, d(field), R::V0);
    }
}

/// Bound the promotion age the next Young flips choose (step 5.1).
pub(crate) fn emit_promotion_age_cap<E: PortableAsm>(a: &mut E, cap: u64) {
    a.mov_imm64(R::V0, cap);
    a.store_ptr_disp32(R::V3, d(super::RT_PROMOTION_AGE_CAP), R::V0);
}

/// V0 = payload address -> V0 = 1 if its mark bit is set, else 0
/// (V3 = runtime; clobbers V1, V2, V6, V8).
pub(crate) fn emit_marked<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let unset = a.create_text_label();
    let end = a.create_text_label();
    a.mov_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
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
    a.load_ptr_disp32(R::V0, R::V0, 0);
}

/// V0 = payload address -> V0 = 1 if it lies in the Old generation.
pub(crate) fn emit_is_old<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    let no = a.create_text_label();
    let end = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    // Compare first: a plain AArch64 `sub` sets no flags.
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, no);
    a.sub_reg_reg(R::V0, R::V1);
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
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr_disp32(R::V0, R::V1, (index * 8) as i32);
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
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr_disp32(R::V0, R::V1, 0);
    a.mov_imm64(R::V2, 1 << super::remset::ENTRY_OFFSET_BITS);
    a.xor_reg_reg(R::V0, R::V2);
    a.store_ptr_disp32(R::V1, 0, R::V0);
}

/// Set a scan quantum (V3 = runtime; clobbers V0).
pub(crate) fn emit_scan_budget<E: PortableAsm>(a: &mut E, budget: u64) {
    a.mov_imm64(R::V0, budget);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
}

pub(crate) fn emit_mark_validation<E: PortableAsm>(a: &mut E) {
    // The barrier harness builds at the default geometry.
    let g = &HeapGeometry::default();
    mark::drain(a, g, &super::lane::OLD, true);
}

/// V0 = raw payload address, returns 1 if selected from the Old page.
pub(crate) fn emit_old_candidate_start<E: PortableAsm>(a: &mut E) {
    let absent = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(super::reclaim::OLD_CANDIDATE_PAGE));
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, super::HEAP_PAGE_BYTES as i32);
    a.jcc_label(C::AboveOrEqual, absent);
    super::starts::location(
        a,
        super::reclaim::OLD_CANDIDATE_STARTS as u64,
        R::V0,
        R::V6,
        R::V2,
    );
    a.load_ptr_disp32(R::V0, R::V6, 0);
    a.test_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, absent);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(absent);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

pub(crate) fn emit_corrupt_old_candidate_start<E: PortableAsm>(a: &mut E) {
    let starts = d(super::reclaim::OLD_CANDIDATE_STARTS);
    a.load_ptr_disp32(R::V0, R::V3, starts);
    a.mov_imm64(R::V1, 1); // Page boundary, before its first possible payload.
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, starts, R::V0);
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

/// Stand in for the mark helper holding a claimed batch: `count` fields
/// of `V0`'s object remain on the helper cursor and `inflight` says
/// whether the batch is still outside the lock (clobbers V0).
pub(crate) fn emit_helper_batch<E: PortableAsm>(a: &mut E, inflight: u64, count: u64) {
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::lane::OLD.helper_object), R::V0);
    a.store_ptr_disp32(R::V3, d(super::lane::OLD.helper_field), R::V0);
    super::store_rt_imm(a, super::lane::OLD.helper_count, count);
    super::store_rt_imm(a, super::lane::OLD.helper_inflight, inflight);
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
        PaceProbe::Counter => a.load_ptr_disp32(R::V0, R::V3, d(super::pace::COUNTER)),
        PaceProbe::BudgetTicks => a.load_ptr_disp32(R::V0, R::V3, d(super::pace::BUDGET_TICKS)),
        PaceProbe::SpinningUnits | PaceProbe::SpinningNs => {
            let never = a.create_text_label();
            super::pace::monotonic_ns(a);
            a.push_reg(R::V0);
            super::pace::arm(a);
            // Spend the whole chunk, never finish.
            let spend = |a: &mut E| {
                a.mov_imm64(R::V0, 0);
                a.store_ptr_disp32(R::V3, d(budget), R::V0);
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

/// Set the work the previous validated Old mark did, as if it had marked
/// `objects` objects (step 1.6 pacing estimate).
pub(crate) fn emit_old_mark_previous_work<E: PortableAsm>(a: &mut E, objects: u64) {
    a.mov_imm64(R::V0, objects);
    a.store_ptr_disp32(R::V3, d(super::old_assist::PREVIOUS_WORK), R::V0);
}
