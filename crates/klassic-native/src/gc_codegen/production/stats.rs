//! Field order and meanings for the direct generational GC report.
use super::*;

/// Names and live runtime offsets in report order.
const fn counters() -> &'static [(&'static str, usize)] {
    &[
        ("collections", RT_COLLECTIONS),
        ("cycle_events", cycle_log::LEN),
        ("cycle_events_dropped", cycle_log::DROPPED),
        ("full_collections", RT_FULL_COLLECTIONS),
        (
            "full_old_allocation",
            offset_of!(Runtime, full_old_allocation),
        ),
        ("full_young_retry", offset_of!(Runtime, full_young_retry)),
        ("full_remset_wrap", offset_of!(Runtime, full_remset_wrap)),
        (
            "full_promotion_bound",
            offset_of!(Runtime, full_promotion_bound),
        ),
        ("young_from_bytes", RT_YOUNG_FROM_BYTES),
        ("young_pages", super::young_size::PAGES),
        ("young_extensions", super::young_size::EXTENSIONS),
        ("young_cycle_ewma_ns", director::CYCLE_NS),
        ("young_early_collections", director::EARLY_COLLECTIONS),
        (
            "allocation_ewma_bytes_per_ms",
            director::TOTAL_ALLOCATION_EWMA,
        ),
        (
            "assumption_last_allocation_bytes_per_ms",
            director::ASSUMPTION_LAST_ALLOCATION_RATE,
        ),
        ("assumption_violations", director::ASSUMPTION_VIOLATIONS),
        ("assumption_last_live_bytes", director::ASSUMPTION_LAST_LIVE),
        ("full_survivor_bytes", director::FULL_SURVIVORS),
        (
            "assumption_last_full_live_bytes",
            director::ASSUMPTION_LAST_FULL_LIVE,
        ),
        (
            "assumption_last_young_bytes_per_ms",
            director::ASSUMPTION_LAST_RATE,
        ),
        ("young_early_free_bytes", director::EARLY_FREE_BYTES),
        ("young_soft_target_bytes", director::YOUNG_SOFT_TARGET),
        (
            "young_allocation_ewma_bytes_per_ms",
            director::ALLOCATION_BYTES_PER_MS,
        ),
        ("healed", RT_HEALED),
        ("load_recolored", fields::RECOLORED),
        ("slow_loads", fields::SLOW_LOADS),
        ("slow_stores", store_fast::SLOW_STORES),
        ("root_satb", super::roots::ROOT_SATB),
        ("promoted_bytes", RT_PROMOTED),
        ("allocated_bytes", super::threads::ALLOCATED_TOTAL),
        ("pages_used", RT_PAGES_USED),
        ("pretouched_bytes", RT_PRETOUCHED_BYTES),
        ("committed_bytes", uncommit::COMMITTED),
        (
            "heap_reserved_bytes",
            offset_of!(Runtime, heap_reserved_bytes),
        ),
        (
            "metadata_reserved_bytes",
            offset_of!(Runtime, metadata_reserved_bytes),
        ),
        ("reserve_bytes", reserve::BYTES),
        ("reserve_phases", reserve::PHASES),
        ("reserve_used_max", reserve::USED_MAX),
        ("uncommitted_pages", uncommit::UNCOMMITTED_PAGES),
        ("recommitted_pages", uncommit::RECOMMITTED_PAGES),
        ("young_recommitted_pages", uncommit::YOUNG_RECOMMITTED_PAGES),
        ("old_recommitted_pages", uncommit::OLD_RECOMMITTED_PAGES),
        ("uncommit_failures", uncommit::FAILURES),
        ("hugetlb_bytes", offset_of!(Runtime, hugetlb_bytes)),
        (
            "discarded_payload_bytes",
            offset_of!(Runtime, discarded_payload_bytes),
        ),
        ("objects", RT_OBJECTS),
        ("published", RT_VERIFIED),
        ("old_objects", offset_of!(Runtime, old_objects)),
        ("old_published", offset_of!(Runtime, old_verified)),
        ("old_reused_allocations", old_reuse::REUSED),
        ("old_reused_bytes", old_reuse::REUSED_BYTES),
        ("old_split_allocations", old_reuse::SPLIT),
        ("old_coalesced_extents", old_reuse::COALESCED),
        ("old_trimmed_bytes", old_reuse::TRIMMED),
        ("old_sparse_cycles", sparse_old::CYCLES),
        ("old_only_collections", sparse_old::OLD_ONLY_COLLECTIONS),
        ("old_only_mutators_max", sparse_old::OLD_ONLY_MUTATORS_MAX),
        ("old_page_candidates", reclaim::OLD_PAGE_CANDIDATES),
        ("old_page_walks", reclaim::OLD_PAGE_WALKS),
        ("old_dead_pages", reclaim::OLD_DEAD_PAGES),
        ("old_runs_formed", super::old_runs::FORMED),
        ("old_lab_tail_bytes", super::old_lab::TAIL_BYTES),
        ("old_run_bytes", super::old_runs::BYTES),
        ("old_runs_rejected", super::old_runs::REJECTED),
        ("old_neutralized", super::old_runs::NEUTRALIZED),
        ("old_windows_opened", super::old_window::OPENED),
        ("old_window_promoted_bytes", super::old_window::PROMOTED),
        ("old_windows_returned", super::old_window::RETURNED),
        ("old_window_full_averted", super::old_window::AVERTED),
        ("old_sparse_moved_objects", sparse_old::MOVED),
        ("old_sparse_pages_moved", sparse_old::PAGES_MOVED),
        ("old_pages_moved_max", sparse_old::PAGES_MOVED_MAX),
        ("old_helper_copies", super::copy::OLD_HELPER_COPIES),
        ("young_helper_copies", super::copy::YOUNG_HELPER_COPIES),
        ("young_page_helps", super::page_help::PAGES),
        (
            "young_helper_survivors",
            super::copy::YOUNG_HELPER_SURVIVORS,
        ),
        ("helper_lost_copies", super::copy::HELPER_LOST),
        ("old_sparse_reuses", sparse_old::REUSES),
        ("old_sparse_indexed_cycles", old_inbound::INDEXED),
        ("old_sparse_indexed_slots", old_inbound::SLOTS),
        (
            "old_hole_promotions",
            offset_of!(Runtime, old_hole_promotions),
        ),
        ("old_reuse_pointer_objects", old_holes::POINTER_OBJECTS),
        ("worker_scanned", RT_WORKER_SCANNED),
        ("primary_worker_started", RT_WORKER_ALIVE),
        ("gc_worker_cpu_ns", offset_of!(Runtime, worker_cpu_ns)),
        (
            "gc_worker_cpu_sampled",
            offset_of!(Runtime, worker_cpu_sampled),
        ),
        (
            "gc_worker_cpu_failed",
            offset_of!(Runtime, worker_cpu_failed),
        ),
        ("worker_finished_phases", RT_WORKER_FINISHED_PHASES),
        ("old_pin_waits", pins::WAITS),
        ("old_pins_acquired", pins::ACQUIRED),
        ("old_pin_scopes", pins::SCOPES),
        ("young_pins_acquired", pins::YOUNG_ACQUIRED),
        ("young_pin_scopes", pins::YOUNG_SCOPES),
        ("young_pin_waits", pins::YOUNG_WAITS),
        ("young_cut_age_0_bytes", young_lane::CUT_AGE_BYTES),
        ("young_cut_age_1_bytes", young_lane::CUT_AGE_BYTES + 8),
        ("young_cut_age_2_bytes", young_lane::CUT_AGE_BYTES + 16),
        ("young_cut_age_3_bytes", young_lane::CUT_AGE_BYTES + 24),
        ("young_cut_age_4_bytes", young_lane::CUT_AGE_BYTES + 32),
        ("young_promotion_age", RT_PROMOTION_AGE),
        ("young_cut_allocated_bytes", young_lane::CUT_ALLOCATED_BYTES),
        ("worker_copies", RT_WORKER_COPIES),
        ("worker_lost", RT_WORKER_LOST),
        ("scanner_started", super::scanner::ALIVE),
        ("scanner_copies", super::copy::SCANNER_COPIES),
        ("scanner_survivors", super::copy::SCANNER_SURVIVORS),
        ("reclaim_worker_started", reclaim::WORKER_ALIVE),
        ("reclaim_worker_pages", reclaim::WORKER_PAGES),
        ("young_bind_zeroed_bytes", reclaim::BIND_ZEROED),
        ("mutator_copies", RT_MUTATOR_COPIES),
        ("mutator_lost", RT_MUTATOR_LOST),
        ("mark_cycles", RT_MARK_CYCLES),
        ("mark_helper_fields", mark_help::FIELDS),
        ("mark_scanner_fields", mark_help::SCANNER_FIELDS),
        ("mark_extra_started", mark_help::EXTRA_ALIVE),
        ("mark_extra_fields", mark_help::EXTRA_FIELDS),
        ("mark_helper_marked", mark_help::MARKED),
        (
            "old_fields_traced_during_young",
            mark_help::OLD_FIELDS_DURING_YOUNG,
        ),
        ("mark_helper_remaps", mark_help::REMAPS),
        ("old_pressure_mark_starts", mark::OLD_PRESSURE_STARTS),
        ("young_trigger_mark_starts", mark::YOUNG_TRIGGER_STARTS),
        ("mark_start_young_pages", mark::START_YOUNG_PAGES),
        (
            "old_marks_finished_independently",
            mark::INDEPENDENT_FINISHES,
        ),
        ("mark_young_overlaps", RT_MARK_YOUNG_OVERLAPS),
        ("mark_max_young_overlaps", mark::MAX_YOUNG_OVERLAPS),
        // The most Young flips one Old mark has crossed (step 1.6).
        ("old_mark_young_cycles_max", mark::MAX_YOUNG_OVERLAPS),
        ("mark_flip_assists", mark::FLIP_ASSISTS),
        ("old_mark_overdue_assists", old_assist::OVERDUE_ASSISTS),
        ("old_marks_completed", old_assist::COMPLETED),
        ("mark_trigger_pages", RT_MARK_TRIGGER_PAGES),
        ("marked", RT_MARKED),
        ("old_boundary_objects", old_boundary::OBJECTS),
        ("young_marks_started", super::young_lane::STARTED),
        ("young_marks_completed", super::young_lane::COMPLETED),
        ("young_marks_abandoned", super::young_lane::ABANDONED),
        ("young_marked", super::young_lane::MARKED),
        ("mark_drains", RT_MARK_DRAINS),
        ("unmarked_copied", RT_UNMARKED),
        ("remset_dropped", RT_REMSET_DROPPED),
        ("remset_len", RT_REMSET_LEN),
        ("remset_flips", RT_REMSET_FLIPS),
        ("remset_epoch", RT_REMSET_EPOCH),
        (
            "weak_relocation_yields",
            offset_of!(Runtime, weak_relocation_yields),
        ),
        ("weak_mark_yields", weak::MARK_SWEEP_YIELDS),
        (
            "old_mark_start_pages",
            offset_of!(Runtime, old_mark_start_pages),
        ),
        (
            "old_mark_covered_pages",
            offset_of!(Runtime, old_mark_covered_pages),
        ),
        (
            "old_mark_footprint_bytes",
            offset_of!(Runtime, old_mark_footprint_bytes),
        ),
        (
            "old_candidate_page",
            offset_of!(Runtime, old_candidate_report_page),
        ),
        (
            "old_candidate_live_bytes",
            offset_of!(Runtime, old_candidate_report_live_bytes),
        ),
        (
            "discarded_dead_old_bytes",
            offset_of!(Runtime, discarded_dead_old_bytes),
        ),
        ("remset_flipped", RT_REMSET_FLIPPED),
        ("remset_kept", RT_REMSET_KEPT),
        ("remset_rerecorded", remset_lease::RERECORDED),
        ("remset_stale_dropped", remset_lease::STALE_DROPPED),
        ("remset_remapped", remset_remap::REMAPPED),
        ("epoch_wraps", epoch_wrap::WRAPS),
        ("weak_handles", RT_WEAK_LEN),
        ("weak_cleared", RT_WEAK_CLEARED),
        ("pauses", RT_PAUSE_COUNT),
        ("global_stops", offset_of!(Runtime, global_stops)),
        (
            "relocation_finish_attempts",
            offset_of!(Runtime, relocation_finish_attempts),
        ),
        (
            "old_mark_finish_attempts",
            offset_of!(Runtime, old_mark_finish_attempts),
        ),
        (
            "shadow_roots_visited",
            offset_of!(Runtime, shadow_roots_visited),
        ),
        (
            "safepoint_total_ns",
            offset_of!(Runtime, safepoint_total_ns),
        ),
        ("safepoint_max_ns", offset_of!(Runtime, safepoint_max_ns)),
        ("stopped_total_ns", offset_of!(Runtime, stopped_total_ns)),
        ("stopped_max_ns", offset_of!(Runtime, stopped_max_ns)),
        ("pause_samples", offset_of!(Runtime, pause_sample_len)),
        (
            "pause_samples_dropped",
            offset_of!(Runtime, pause_samples_dropped),
        ),
        ("park_samples", offset_of!(Runtime, park_sample_len)),
        (
            "park_samples_dropped",
            offset_of!(Runtime, park_samples_dropped),
        ),
        ("max_pause_ns", RT_PAUSE_MAX),
        ("min_pause_ns", RT_PAUSE_MIN_INVERSE),
        ("total_pause_ns", RT_PAUSE_TOTAL),
        ("pause_le_1us", RT_PAUSE_LE_1US),
        ("pause_le_10us", RT_PAUSE_LE_10US),
        ("pause_le_100us", RT_PAUSE_LE_100US),
        ("pause_le_1ms", RT_PAUSE_LE_1MS),
        ("pause_over_1ms", RT_PAUSE_OVER_1MS),
        ("max_mark_start_ns", RT_PAUSE_MAX_MARK_START),
        ("max_mark_finish_ns", mark::MAX_FINISH_NS),
        ("max_relocate_ns", RT_PAUSE_MAX_RELOCATE),
        ("max_finish_ns", RT_PAUSE_MAX_FINISH),
        ("max_quantum_ns", RT_PAUSE_MAX_QUANTUM),
        ("stalls", RT_STALL_COUNT),
        ("stall_samples", offset_of!(Runtime, stall_sample_len)),
        (
            "stall_samples_dropped",
            offset_of!(Runtime, stall_samples_dropped),
        ),
        ("total_stall_ns", RT_STALL_TOTAL),
        ("max_stall_ns", RT_STALL_MAX),
        ("max_young_stall_ns", offset_of!(Runtime, young_stall_max)),
        ("barrier_waits", offset_of!(Runtime, barrier_waits)),
        (
            "total_barrier_wait_ns",
            offset_of!(Runtime, barrier_wait_total),
        ),
        ("max_barrier_wait_ns", offset_of!(Runtime, barrier_wait_max)),
        ("pace_counter", pace::COUNTER),
        ("pace_budget_ns", pace::BUDGET),
        ("pace_budget_ticks", pace::BUDGET_TICKS),
        ("assists", pace::ASSISTS),
        ("assist_total_ns", pace::ASSIST_TOTAL),
        ("assist_max_ns", pace::ASSIST_MAX),
        ("assist_overruns", pace::OVERRUNS),
        ("assist_overrun_total_ns", pace::OVERRUN_TOTAL),
        ("retired_phases", pace::RETIRES),
        ("retire_latency_total_ns", pace::RETIRE_TOTAL),
        ("retire_latency_ns", pace::RETIRE_MAX),
    ]
}

// Keep one word per reported value immediately after Runtime, before the
// page descriptors. The report can block on stderr without holding the
// collector lock or mixing counters from different stages of an Old mark.
pub(super) const SNAPSHOT_END: usize = size_of::<Runtime>() + counters().len() * 8;

fn slot(index: usize) -> i32 {
    d(size_of::<Runtime>() + index * 8)
}

/// V3 = runtime. Called under the same worker lock as the mark footprint
/// calculation, after the mutators have joined and relocation has settled.
pub(super) fn emit_snapshot<E: PortableAsm>(a: &mut E) {
    for (index, &(_, offset)) in counters().iter().enumerate() {
        a.load_ptr(R::V0, R::V3, d(offset));
        a.store_ptr(R::V3, slot(index), R::V0);
    }
}

/// Each item has its output label, snapshot offset and whether to decode
/// the complemented minimum pause value.
pub(crate) fn log_fields(json: bool) -> impl Iterator<Item = (String, i32, bool)> {
    counters()
        .iter()
        .enumerate()
        .map(move |(index, &(name, offset))| {
            let label = if json {
                format!(",\"{name}\":")
            } else {
                format!(" {name}=")
            };
            (label, slot(index), offset == RT_PAUSE_MIN_INVERSE)
        })
}

pub(crate) fn log_delimiters(json: bool) -> (&'static [u8], &'static [u8]) {
    if json {
        (br#"{"collector":"generational","event":"summary""#, b"}\n")
    } else {
        (b"gc[generational]:", b"\n")
    }
}

/// A violation event repeats values from the same frozen summary.
fn captured(offset: usize) -> i32 {
    slot(
        counters()
            .iter()
            .position(|&(_, source)| source == offset)
            .expect("assumption counters are included in the GC summary"),
    )
}

pub(super) fn assumption_count_offset() -> i32 {
    captured(director::ASSUMPTION_VIOLATIONS)
}

pub(crate) const ASSUMPTION_EVENT_START: &[u8] =
    b"{\"collector\":\"generational\",\"event\":\"assumption_violation\"";

pub(crate) fn assumption_log_fields() -> impl Iterator<Item = (String, i32, bool)> {
    [
        ("count", director::ASSUMPTION_VIOLATIONS),
        ("live_bytes", director::ASSUMPTION_LAST_LIVE),
        ("full_live_bytes", director::ASSUMPTION_LAST_FULL_LIVE),
        ("young_bytes_per_ms", director::ASSUMPTION_LAST_RATE),
        (
            "allocation_bytes_per_ms",
            director::ASSUMPTION_LAST_ALLOCATION_RATE,
        ),
    ]
    .into_iter()
    .map(|(name, offset)| (format!(",\"{name}\":"), captured(offset), false))
}

#[cfg(all(test, target_os = "linux", target_arch = "x86_64"))]
#[test]
fn exit_counters_stay_together_when_a_worker_publishes_another_batch() {
    use crate::gc_barrier_harness_tests::{H, run};

    fn probe(g: &mut crate::X64Runtime, _: u64) {
        let mut h = H::begin(g);
        store_rt_imm(h.g, mark_help::FIELDS, 12);
        store_rt_imm(h.g, mark_help::MARKED, 7);
        store_rt_imm(h.g, director::ASSUMPTION_VIOLATIONS, 3);
        emit_snapshot(h.g);
        // Simulate progress while stderr blocks between two fields.
        store_rt_imm(h.g, mark_help::FIELDS, 24);
        store_rt_imm(h.g, mark_help::MARKED, 19);
        store_rt_imm(h.g, director::ASSUMPTION_VIOLATIONS, 4);
        for (key, json, name) in [
            ("fields", false, " mark_helper_fields="),
            ("marked", true, ",\"mark_helper_marked\":"),
        ] {
            let (_, offset, _) = log_fields(json)
                .find(|(label, _, _)| label == name)
                .unwrap();
            h.report(key, |h| h.g.load_ptr(R::V0, R::V3, offset));
        }
        let (_, offset, _) = assumption_log_fields().next().unwrap();
        assert_eq!(offset, assumption_count_offset());
        h.report("violations", |h| h.g.load_ptr(R::V0, R::V3, offset));
        h.report("live", |h| h.g.load_ptr(R::V0, R::V3, d(mark_help::MARKED)));
    }
    let observed = run(probe, 0, false);
    assert_eq!(observed.get("fields"), 12);
    assert_eq!(observed.get("marked"), 7);
    assert_eq!(observed.get("violations"), 3);
    assert_eq!(observed.get("live"), 19);
}
