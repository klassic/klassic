//! The runtime block of the production collector: every scalar the
//! emitted routines address through `V3`. Field offsets are taken with
//! `offset_of!` in `offsets.rs` and the modules. Split from `production.rs`.
use super::*;
use crate::gc_abi::*;

/// Promotion stripes; a power of two. Four collector threads collide on
/// 64 stripes often enough for the yield in the retry loop to show up.
pub(super) const PROMOTE_LOCKS: usize = 1024;

/// The M-G1 runtime block, at offset 0 of the metadata mapping.
#[repr(C)]
pub(super) struct Runtime {
    pub(super) ctx: MutatorContext,
    pub(super) builtins: [u64; 25],
    pub(super) heap_base: u64,
    pub(super) pretouched_bytes: u64,
    pub(super) hugetlb_bytes: u64,
    pub(super) discarded_payload_bytes: u64,
    pub(super) discarded_dead_old_bytes: u64,
    pub(super) pages: u64,
    pub(super) next_page: u64,
    pub(super) segment: u64,
    pub(super) journal: u64,
    /// Bootstrap and single-mutator frame roots: the top live cell (cell 0, the scratch root,
    /// when no frame root is live), the end of the reserved cells, and the
    /// cell array itself.
    pub(super) cell_top: u64,
    pub(super) cell_limit: u64,
    pub(super) cells: u64,
    pub(super) alloc_size: u64,
    pub(super) adopt_slot: u64,
    pub(super) bind_page: u64,
    pub(super) pending_ref: u64,
    pub(super) pending_page: u64,
    pub(super) pending_cell: u64,
    pub(super) published: u64,
    pub(super) objects: u64,
    pub(super) verified: u64,
    pub(super) old_objects: u64,
    pub(super) old_verified: u64,
    pub(super) verify_fields: u64,
    pub(super) pages_used: u64,
    pub(super) space_base: u64,
    pub(super) space_end: u64,
    pub(super) collections: u64,
    pub(super) scan_old: u64,
    pub(super) from_base: u64,
    pub(super) from_end: u64,
    pub(super) from_marks: u64,
    pub(super) alloc_tag: u64,
    pub(super) cs_page: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_cheney_cursor: [u64; 8],
    pub(super) cs_off: u64,
    pub(super) cs_field: u64,
    pub(super) cs_count: u64,
    pub(super) cs_resume: u64,
    pub(super) forward_cell: u64,
    pub(super) scan_new: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_cheney_cursor: [u64; 8],
    pub(super) old_top: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_old_top: [u64; 8],
    pub(super) young_mutator_closed_bytes: u64,
    pub(super) young_worker_closed_bytes: u64,
    pub(super) young_from_bytes: u64,
    pub(super) promote_locks: [u64; PROMOTE_LOCKS],
    pub(super) old_base: u64,
    pub(super) old_from: u64,
    pub(super) old_from_end: u64,
    pub(super) full: u64,
    pub(super) full_collections: u64,
    pub(super) phase_open: u64,
    pub(super) field_color: u64,
    /// The bad masks every thread record copies (`masks.rs`).
    pub(super) load_bad: u64,
    pub(super) store_bad: u64,
    pub(super) pause_depth: u64,
    pub(super) safepoint_started_ns: u64,
    pub(super) stopped_started_ns: u64,
    pub(super) global_stops: u64,
    pub(super) shadow_roots_visited: u64,
    pub(super) safepoint_total_ns: u64,
    pub(super) safepoint_max_ns: u64,
    pub(super) stopped_total_ns: u64,
    pub(super) stopped_max_ns: u64,
    pub(super) safepoint_last_ns: u64,
    /// When the last global stop was released (`--gc-pause-samples`).
    pub(super) sample_end_ns: u64,
    pub(super) pause_sample_len: u64,
    pub(super) pause_samples_dropped: u64,
    pub(super) park_sample_len: u64,
    pub(super) park_samples_dropped: u64,
    /// The sample counters as the `--gc-log` report read them, before it
    /// wrote anything (`report_snapshot`): a stop that runs while the
    /// report's writes block must not make the summary and the samples
    /// it prints disagree.
    pub(super) report_global_stops: u64,
    pub(super) report_pause_len: u64,
    pub(super) report_pause_dropped: u64,
    pub(super) report_park_len: u64,
    pub(super) report_park_dropped: u64,
    pub(super) report_stall_len: u64,
    pub(super) stall_sample_len: u64,
    pub(super) stall_samples_dropped: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_budget: [u64; 8],
    pub(super) budget: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_budget: [u64; 8],
    pub(super) ry_lo: u64,
    pub(super) ry_hi: u64,
    pub(super) ro_lo: u64,
    pub(super) ro_hi: u64,
    /// The span of granules the root load barrier's table marks while a
    /// relocation phase is open (`root_window.rs`).
    pub(super) root_bad_first: u64,
    pub(super) root_bad_last: u64,
    /// Heap offsets [lo, hi) whose granules `root_window::prepare` marked
    /// before the stop, for the Young and the Old from-space (lo = hi:
    /// none).
    pub(super) root_bad_young: [u64; 2],
    pub(super) root_bad_old: [u64; 2],
    /// Flips whose granules were marked before the stop, and the openings
    /// that still marked granules inside one (`root_window.rs`).
    pub(super) root_bad_prepared: u64,
    pub(super) root_bad_marked_in_stop: u64,
    pub(super) healed: u64,
    /// Settled loads that installed the good remap color (`fields.rs`).
    pub(super) load_recolored: u64,
    /// Loads that missed the inline fast path (`--gc-log` builds only).
    pub(super) slow_loads: u64,
    /// Stores that missed the inline fast path (`--gc-log` and
    /// `--gc-verify` builds only). Shared: `increment_shared_word` is
    /// atomic in builds that can spawn mutators.
    pub(super) slow_stores: u64,
    /// Root SATB slow paths: a cell lost a heap reference while a lane was
    /// still taking its root snapshot (`--gc-log` and `--gc-verify` builds).
    pub(super) root_satb: u64,
    /// Barrier lock acquisitions outside any pause (a full SATB buffer
    /// published by `flush_satb`), their total and longest wait
    /// (`--gc-log` builds).
    pub(super) barrier_waits: u64,
    pub(super) barrier_wait_total: u64,
    pub(super) barrier_wait_max: u64,
    /// Allocation-stall steps' waits for the collector lock (`stall.rs`).
    pub(super) stall_lock_waits: u64,
    /// Mutator TLAB pages bound during background phases (`alloc.rs`).
    pub(super) alloc_pages_phase_open: u64,
    pub(super) alloc_pages_mark_active: u64,
    /// Young capacity within the soft max (`young_cap.rs`).
    pub(super) young_cap_pages: u64,
    pub(super) young_cap_min_pages: u64,
    pub(super) young_cap_shrinks: u64,
    pub(super) young_cap_grows: u64,
    pub(super) stall_lock_wait_total: u64,
    pub(super) stall_lock_wait_max: u64,
    pub(super) old_scan: u64,
    pub(super) promoted: u64,
    pub(super) remset_len: u64,
    pub(super) rs_index: u64,
    /// The slot of the remembered entry the scan is processing.
    pub(super) rs_slot: u64,
    /// Lazy frame roots (`roots.rs`): the relocation scan's cursor over
    /// the cells live at the pause and the cell it is healing; the mark
    /// cycle's cursor over the cells live at mark start, and whether that
    /// snapshot is still being taken.
    pub(super) root_rec: u64,
    pub(super) root_scan: u64,
    pub(super) root_cell: u64,
    pub(super) mroot_rec: u64,
    pub(super) mroot_scan: u64,
    pub(super) mroots_pending: u64,
    /// Mutator registry gate (ticket counter and serving futex), pause
    /// request depth, live-thread futex, and record high-water bound.
    pub(super) gate_next: u64,
    pub(super) gate_serving: u64,
    pub(super) pause_requested: u64,
    pub(super) live_threads: u64,
    pub(super) thread_high: u64,
    /// Weak handle high-water mark, number cleared, and the one-based free
    /// list head (`weak.rs`). The table is at the end of the block.
    pub(super) weak_len: u64,
    pub(super) weak_cleared: u64,
    pub(super) weak_free: u64,
    pub(super) weak_sweep_cursor: u64,
    pub(super) weak_mark_yields: u64,
    pub(super) weak_relocation_yields: u64,
    pub(super) weak_mark_epoch: u64,
    pub(super) weak_write_lock: u64,
    /// Entries the table's chunks hold, and each chunk's address: chunk 0
    /// is `weak` below, later ones are mapped as the table grows.
    pub(super) weak_capacity: u64,
    pub(super) weak_chunks: [u64; weak::WEAK_CHUNKS],
    /// Double-buffered remembered sets (G07): byte offset (from the
    /// runtime block) of the *current* set, entries still unconsumed in
    /// the *previous* set (non-zero only inside a pause), and counters.
    pub(super) remset_base: u64,
    pub(super) remset_prev_len: u64,
    pub(super) remset_epoch: u64,
    pub(super) old_mark_start_pages: u64,
    pub(super) old_mark_covered_pages: u64,
    pub(super) old_mark_footprint_bytes: u64,
    pub(super) old_mark_limit: u64,
    /// Relocation candidates of the last Old page walk, ascending by live
    /// bytes (`reloc_set.rs`). Entry 0 is the reported candidate. Written
    /// by the walk under the collector lock and read in its rendezvous.
    pub(super) old_candidate_pages: [u64; RELOC_PAGES],
    pub(super) old_candidate_live: [u64; RELOC_PAGES],
    pub(super) old_candidate_count: u64,
    pub(super) old_page_candidates: u64,
    /// Completed Old page walks, and the pages they found with no marked
    /// object (`reclaim_old.rs`).
    pub(super) old_page_walks: u64,
    pub(super) old_dead_pages: u64,
    /// Dead Old page runs (`old_runs.rs`).
    pub(super) old_run_first: u64,
    pub(super) old_run_s: u64,
    pub(super) old_run_e: u64,
    /// A page start the next run must end at, or 0 (`old_runs::close`).
    pub(super) old_run_clip: u64,
    pub(super) old_runs_formed: u64,
    pub(super) old_run_bytes: u64,
    pub(super) old_runs_rejected: u64,
    pub(super) old_run_entries_purged: u64,
    pub(super) old_neutralized: u64,
    /// The next header offset `neutralize_page` visits on a page whose
    /// walk ran out of budget, or 0 (`old_runs::neutralize_page`).
    pub(super) old_neutralize_at: u64,
    /// The last dead object the walk found crossing out of its header
    /// page, `[head, end)`, or 0 (`old_runs::neutralize_page`).
    pub(super) old_run_dead_head: u64,
    pub(super) old_run_dead_end: u64,
    /// Runs that start at such an object's header (`old_runs::close`).
    pub(super) old_run_dead_heads: u64,
    /// The promotion window (`old_window.rs`).
    pub(super) old_window_base: u64,
    pub(super) old_window_top: u64,
    pub(super) old_window_end: u64,
    pub(super) old_window_scan: u64,
    pub(super) old_windows_opened: u64,
    pub(super) old_window_promoted_bytes: u64,
    pub(super) old_windows_returned: u64,
    pub(super) old_window_full_averted: u64,
    pub(super) old_candidate_blocked: u64,
    pub(super) old_candidate_ready: u64,
    /// Each candidate's saved mark bitmap, one page of starts per entry.
    pub(super) old_candidate_starts: [u64; STARTS_WORDS as usize * RELOC_PAGES],
    /// The open relocation set by candidate index (0: excluded), written
    /// only in the opening and closing rendezvous.
    pub(super) old_reloc_pages: [u64; RELOC_PAGES],
    pub(super) old_reloc_count: u64,
    /// Retired then free sparse pages, in selection order
    /// (`sparse_old.rs` names their exclusion), and moved-page statistics.
    pub(super) old_sparse_pages: [u64; RELOC_PAGES],
    pub(super) old_sparse_len: u64,
    pub(super) old_sparse_pages_moved: u64,
    pub(super) old_sparse_pages_moved_max: u64,
    pub(super) old_candidate_report_page: u64,
    pub(super) old_candidate_report_live_bytes: u64,
    pub(super) old_sparse_limit: u64,
    pub(super) old_only_phase: u64,
    pub(super) old_only_collections: u64,
    pub(super) old_sparse_retired: u64,
    pub(super) old_sparse_free: u64,
    pub(super) old_sparse_cycles: u64,
    pub(super) old_sparse_moved_objects: u64,
    pub(super) old_sparse_reuses: u64,
    pub(super) old_sparse_indexed_cycles: u64,
    pub(super) old_sparse_indexed_slots: u64,
    pub(super) old_inbound_row: u64,
    pub(super) old_inbound_cursor: u64,
    pub(super) old_inbound_end: u64,
    pub(super) old_inbound_slot: u64,
    pub(super) old_helper_inflight: u64,
    pub(super) copy_helper_source: u64,
    pub(super) copy_helper_target: u64,
    pub(super) copy_helper_descriptor: u64,
    pub(super) copy_helper_promoted: u64,
    pub(super) copy_helper_unmarked: u64,
    pub(super) copy_helper_lost: u64,
    pub(super) old_helper_copies: u64,
    pub(super) young_helper_copies: u64,
    pub(super) young_helper_survivors: u64,
    pub(super) young_helper_page: u64,
    pub(super) young_helper_top: u64,
    pub(super) young_helper_limit: u64,
    pub(super) young_helper_closed_bytes: u64,
    pub(super) remset_scan_end: u64,
    pub(super) remset_helper_slot: u64,
    pub(super) remset_helper_word: u64,
    pub(super) remset_helper_inflight: u64,
    pub(super) remset_helper_dirty: u64,
    /// The second worker's to-space page scan (`page_help.rs`): its own
    /// cache lines, written by that worker alone while it scans.
    pub(super) pad_before_page_help: [u64; 8],
    pub(super) page_help_helper: PageHelpSlot,
    pub(super) pad_after_helper_slot: [u64; 8],
    pub(super) page_help_primary: PageHelpSlot,
    pub(super) pad_after_primary_slot: [u64; 8],
    /// The stalled mutator's bounded claims (one stall at a time).
    pub(super) page_help_mutator: PageHelpSlot,
    pub(super) pad_after_mutator_slot: [u64; 8],
    pub(super) page_help_dirty: u64,
    pub(super) page_help_pages: u64,
    /// Set by the finish before it checks the claim slots: a claim that
    /// sees it backs out (`page_help.rs`).
    pub(super) page_help_finishing: u64,
    /// With claimers, the header offset of the promoted Old object the
    /// primary claimed and scans; `old_scan` is then the shared frontier
    /// claims move by CAS (`scan.rs`).
    pub(super) old_scan_cursor: u64,
    pub(super) pad_after_page_help: [u64; 6],
    /// The workers' Old promotion buffers (`old_lab.rs`), each on its own
    /// cache lines.
    pub(super) old_lab_worker: OldLab,
    pub(super) pad_after_worker_lab: [u64; 8],
    pub(super) old_lab_aux: OldLab,
    pub(super) pad_after_aux_lab: [u64; 8],
    /// The third collector thread (`scanner.rs`): its copier, Young copy
    /// page, page claims and Old buffer, apart from the other threads'.
    pub(super) scanners: [ScannerState; super::scanner::MAX],
    pub(super) pad_after_scanner: [u64; 8],
    pub(super) remset_helper_kept: u64,
    pub(super) remset_helper_dropped: u64,
    pub(super) remset_flips: u64,
    pub(super) remset_flipped: u64,
    pub(super) remset_kept: u64,
    /// Step 2.5 epoch leases (`remset_lease.rs`): slots of stale mutator
    /// batches re-recorded at the current epoch, and stale slots dropped
    /// (no longer Young, or the holder moved). Atomic increments.
    pub(super) remset_rerecorded: u64,
    pub(super) remset_stale_dropped: u64,
    /// The first remembered epoch after the last full collection moved
    /// every Old holder. Written in that pause with every mutator parked.
    pub(super) remset_full_moved_epoch: u64,
    /// Step 2.6 (`remset_remap.rs`): previous-set entries whose slot lay
    /// in a moving sparse Old page and were rewritten to the forwarded
    /// holder. Atomic increments (primary scanner and helper).
    pub(super) remset_remapped: u64,
    /// Step 2.6 (`epoch_wrap.rs`): epoch wraps handled. Incremented under
    /// the collector lock only.
    pub(super) epoch_wraps: u64,
    /// The 32-bit liveness tag of the latest lane start (`epoch_wrap.rs`).
    /// Written at a lane start under the collector lock with every mutator
    /// parked; read by markers and reclamation after that rendezvous.
    pub(super) mark_tag: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_lock: [u64; 8],
    /// M-G6 worker: ticket lock, wake sequence (futex word), liveness,
    /// phase-scanned flag, objects scanned by the worker, pending wake,
    /// and the field word a Cheney heal expects (CAS).
    pub(super) lock_next: u64,
    pub(super) lock_serving: u64,
    /// Waiters parked on `lock_serving` (atomic; a fence orders it
    /// against the serving word on both sides).
    pub(super) lock_waiters: u64,
    pub(super) work_seq: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_lock: [u64; 8],
    pub(super) worker_alive: u64,
    pub(super) worker_done: u64,
    pub(super) worker_scanned: u64,
    pub(super) cs_old: u64,
    /// M-G6 lock-free copying: packed to-space page bounds (next_page in
    /// the low half, the worker's copy_low in the high half), the worker
    /// copy-page chain (top-down), the scan cursor over it, per-copier
    /// scratch and counters.
    pub(super) bounds: u64,
    pub(super) from_copy_low: u64,
    /// Background reclamation of the evacuated space (`reclaim.rs`).
    /// Stage 0 means there is no pending job.
    pub(super) rc_stage: u64,
    /// The helper owns the payload of each Young page at or above its
    /// range's descending cursor. The in-flight lease is page index + 1.
    pub(super) rc_payload_cursors: [u64; 2],
    pub(super) rc_payload_inflight: u64,
    pub(super) reclaim_worker_alive: u64,
    pub(super) reclaim_worker_pages: u64,
    /// Eleven (cursor, limit) pairs for the primary's reclamation work.
    pub(super) rc: [u64; 22],
    /// Progress inside the page being recycled (which part, qwords done),
    /// the qwords a step may still zero, and the size of the allocation
    /// that paces a mutator-side step.
    pub(super) rc_part: u64,
    pub(super) rc_done: u64,
    pub(super) rc_budget: u64,
    pub(super) rc_pace: u64,
    /// Bounds and live-span cursor for the Old page walk.
    pub(super) rc_old_cursor: u64,
    pub(super) rc_old_end: u64,
    pub(super) rc_old_live_end: u64,
    pub(super) old_reuse_cursor: u64,
    pub(super) old_reuse_end: u64,
    pub(super) old_reuse_zeroed: u64,
    pub(super) old_reuse_len: u64,
    pub(super) old_reuse_extents: [u64; old_reuse::CAPACITY],
    pub(super) old_reused_allocations: u64,
    pub(super) old_split_allocations: u64,
    pub(super) old_coalesced_extents: u64,
    pub(super) old_hole_promotions: u64,
    /// 1 while the finish's closing pass scans: it waits for a held
    /// promotion stripe instead of ending (`copy::if_promotion_busy`).
    pub(super) scan_waits_for_stripes: u64,
    pub(super) old_trimmed_bytes: u64,
    /// Header offsets of pointer objects copied below the Old Cheney
    /// cursor in this relocation phase (`old_holes.rs`).
    pub(super) old_hole_scan: [u64; old_holes::CAPACITY],
    /// Cross-thread: appended by the GC worker's copier (release store),
    /// read by whichever thread runs the Cheney pass (acquire load).
    pub(super) old_hole_len: u64,
    pub(super) old_hole_index: u64,
    pub(super) old_hole_cursor: u64,
    pub(super) old_reuse_pointer_objects: u64,
    /// Liveness epochs of the two Young and two Old semispaces.
    pub(super) mark_epochs: [u64; 4],
    /// Per space, the next bitmap word `epoch_wrap::sweep_space_bitmap`
    /// visits.
    pub(super) mark_sweep_cursors: [u64; 4],
    /// The next Young page whose saved scan frontier
    /// `epoch_wrap::scan_epoch` visits.
    pub(super) scan_sweep_cursor: u64,
    /// The next word of the per-Old-page mark tables
    /// `epoch_wrap::mark_tag` visits.
    pub(super) tag_sweep_cursor: u64,
    /// The next inbound row entry `epoch_wrap::sweep_inbound` visits.
    pub(super) inbound_sweep_cursor: u64,
    /// Stale inbound row entries removed by `epoch_wrap::sweep_inbound`.
    pub(super) old_inbound_swept: u64,
    pub(super) retired_mark_cycle: u64,
    pub(super) cb_page: u64,
    pub(super) cb_off: u64,
    pub(super) progress: u64,
    /// Fully scanned Young pages the Cheney pass stepped over (`scan.rs`).
    pub(super) cs_skips: u64,
    pub(super) w_page: u64,
    pub(super) w_top: u64,
    pub(super) w_limit: u64,
    pub(super) w_src: u64,
    pub(super) w_new: u64,
    pub(super) w_desc: u64,
    pub(super) w_promoted: u64,
    pub(super) w_unmarked: u64,
    pub(super) worker_copies: u64,
    pub(super) worker_lost: u64,
    pub(super) mutator_copies: u64,
    pub(super) mutator_lost: u64,
    /// Delayed copy publication for single-mutator backends.
    pub(super) copy_top: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_mark_flags: [u64; 8],
    /// M-G6 concurrent marking state and counters.
    pub(super) mark_active: u64,
    pub(super) mark_done: u64,
    pub(super) mark_trigger_pages: u64,
    pub(super) mark_finished_pages: u64,
    pub(super) mark_reloc_cursor: u64,
    pub(super) mark_valid: u64,
    /// A validated standalone snapshot surviving outside relocation.
    /// One while weak entries are pending, two once swept.
    pub(super) mark_cut: u64,
    /// Young/Full collection count at the last mark start, plus one.
    pub(super) mark_start_collection: u64,
    pub(super) old_mark_trigger_bytes: u64,
    pub(super) old_trigger_window_base: u64,
    pub(super) old_mark_start_pending: u64,
    pub(super) mark_started_for_old_pressure: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_mark_flags: [u64; 8],
    /// Young and Old pending offsets grow from opposite ends of the mark arena.
    pub(super) mstack_len: u64,
    pub(super) old_mark_stack_len: u64,
    pub(super) m_obj: u64,
    pub(super) m_field: u64,
    pub(super) m_count: u64,
    /// The second worker's tracing cursor and its out-of-lock field batch.
    pub(super) mark_helper_obj: u64,
    pub(super) mark_helper_field: u64,
    pub(super) mark_helper_count: u64,
    pub(super) mark_helper_paused: u64,
    pub(super) mark_helper_inflight: u64,
    pub(super) mark_helper_batch: [u64; mark_help::BATCH_FIELDS as usize],
    pub(super) mark_helper_fields: u64,
    pub(super) mark_helper_marked: u64,
    pub(super) mark_helper_remaps: u64,
    pub(super) old_fields_traced_during_young: u64,
    /// The Old lane's walk of the Young pages present at its start
    /// (`old_boundary.rs`). Every word is read and written under the
    /// collector lock, or by the relocation quantum that owns the phase
    /// state when no worker is alive.
    pub(super) old_boundary_pending: u64,
    pub(super) old_boundary_page: u64,
    pub(super) old_boundary_end: u64,
    pub(super) old_boundary_space_end: u64,
    pub(super) old_boundary_low: u64,
    pub(super) old_boundary_offset: u64,
    pub(super) old_boundary_field: u64,
    pub(super) old_boundary_count: u64,
    pub(super) old_boundary_objects: u64,
    /// Phase closes the pending walk deferred (`collect::finish`).
    pub(super) old_boundary_holds: u64,
    /// Closed Old buffer tails returned to the shared frontier, and bytes
    /// of the tails that became fillers instead (`old_lab::close`).
    pub(super) old_lab_retracted: u64,
    pub(super) old_lab_filler_bytes: u64,
    /// The Young lane (`young_lane.rs`), laid out like the Old lane's
    /// words above. Every word is written under the collector lock (in a
    /// stop or a quantum). The helper words stay zero: the second worker
    /// serves only the Old lane.
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_young_flags: [u64; 8],
    pub(super) young_mark_active: u64,
    pub(super) young_mark_done: u64,
    pub(super) young_mark_valid: u64,
    pub(super) young_mark_cut: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_young_flags: [u64; 8],
    pub(super) young_mstack_len: u64,
    pub(super) young_old_stack_len: u64,
    pub(super) young_m_obj: u64,
    pub(super) young_m_field: u64,
    pub(super) young_m_count: u64,
    pub(super) young_mroot_rec: u64,
    pub(super) young_mroot_scan: u64,
    pub(super) young_mroots_pending: u64,
    pub(super) young_helper_obj: u64,
    pub(super) young_helper_field: u64,
    pub(super) young_helper_count: u64,
    pub(super) young_helper_inflight: u64,
    /// The Young lane's remembered-set roots: entries `[cursor, end)` of
    /// the current set, `end` taken at the Young mark start.
    pub(super) young_remset_cursor: u64,
    pub(super) young_remset_end: u64,
    /// Young/Full collection count at the last Young lane start, plus one.
    pub(super) young_start_collection: u64,
    pub(super) young_marks_started: u64,
    pub(super) young_marks_completed: u64,
    pub(super) young_marks_abandoned: u64,
    pub(super) young_marked: u64,
    pub(super) young_mark_returns: u64,
    /// Claims completed while a sparse Old move rides a Young flip.
    pub(super) page_help_sparse_pages: u64,
    pub(super) young_mark_returns_now: u64,
    /// Young flips that the live bound kept from becoming full collections.
    pub(super) young_live_full_averted: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_young_live: [u64; 8],
    /// Footprint of the Young objects marked since the Young lane started.
    /// Mutators (black allocation) and tracers add atomically; the start
    /// stop clears it.
    pub(super) young_live_bytes: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_young_live: [u64; 8],
    /// The primary worker's next lane when both have work (collector lock).
    pub(super) mark_lane_turn: u64,
    /// Nonzero while either lane still scans its root snapshot: the inline
    /// root-store barrier's single flag. Written under the collector lock;
    /// mutators read it without the lock as one aligned word (a stale
    /// nonzero only sends a store through the slow path).
    pub(super) mroots_any_pending: u64,
    pub(super) mark_cycles: u64,
    pub(super) old_pressure_mark_starts: u64,
    pub(super) old_marks_finished_independently: u64,
    pub(super) mark_young_overlaps: u64,
    pub(super) mark_max_young_overlaps: u64,
    pub(super) mark_flip_assists: u64,
    /// Step 1.6 pacing (`old_assist.rs`). Written under the collector
    /// lock: flip assists sized by the Old backlog, validated Old marks,
    /// `marked` at the Old mark start, and the objects the latest
    /// validated Old mark marked.
    pub(super) old_mark_overdue_assists: u64,
    pub(super) old_mark_forced_completions: u64,
    /// `alloc::emit_idle_assist`: the current call's deadline (registry
    /// gate), Old trace quanta spent before blocking, Old marks those
    /// quanta drained, and Old marks it validated.
    pub(super) idle_rounds: u64,
    pub(super) idle_quanta: u64,
    pub(super) idle_drained: u64,
    pub(super) idle_finishes: u64,
    pub(super) old_marks_completed: u64,
    pub(super) old_mark_marked_base: u64,
    pub(super) old_mark_previous_work: u64,
    /// The open stall's remaining Old quantum plus one; written only by
    /// the stalling allocator, which holds the registry gate.
    pub(super) old_assist_left: u64,
    pub(super) marked: u64,
    pub(super) mark_drains: u64,
    pub(super) unmarked: u64,
    pub(super) remset_dropped: u64,
    pub(super) lit_mark: u64,
    /// `--gc-log` pause accounting (`pause.rs`): the open pause's start,
    /// totals, a decade histogram and the longest pause of each kind.
    pub(super) pause_start: u64,
    pub(super) pause_max_mark_finish: u64,
    pub(super) pause_count: u64,
    pub(super) pause_total: u64,
    pub(super) pause_max: u64,
    /// Shortest pause, stored as `u64::MAX - ns` so that zero means none.
    pub(super) pause_min_inverse: u64,
    pub(super) pause_le_1us: u64,
    pub(super) pause_le_10us: u64,
    pub(super) pause_le_100us: u64,
    pub(super) pause_le_1ms: u64,
    pub(super) pause_over_1ms: u64,
    pub(super) pause_max_mark_start: u64,
    pub(super) pause_max_relocate: u64,
    pub(super) pause_max_finish: u64,
    pub(super) pause_max_quantum: u64,
    /// Allocation stalls (`stall.rs`): count, open start, total, longest.
    pub(super) stall_count: u64,
    pub(super) stall_start: u64,
    pub(super) stall_total: u64,
    pub(super) stall_max: u64,
    /// The longest Young-exhausted stall (registry gate holder).
    pub(super) young_stall_max: u64,
    /// Shared, read-only age records for Young copies.
    pub(super) survivor: MarkRecord,
    pub(super) survivor_twice: MarkRecord,
    pub(super) survivor_three: MarkRecord,
    pub(super) survivor_four: MarkRecord,
    /// Footprints of the Young survivors copied since the last flip, by
    /// the age they reach (1-4; `copy::record_survivor`).
    pub(super) young_survived: [u64; 4],
    /// The largest promotion age a Young flip has chosen.
    pub(super) promotion_age_max: u64,
    /// The highest promotion age a Young flip may choose (4; the barrier
    /// harness lowers it to promote at the second flip).
    pub(super) promotion_age_cap: u64,
    /// The relocation director (`director.rs`): the last phase opening,
    /// the averaged interval between openings and phase duration (ns),
    /// whether the open phase was predicted late, and how many were.
    pub(super) director_last_open: u64,
    pub(super) director_interval: u64,
    pub(super) director_phase: u64,
    pub(super) director_late: u64,
    pub(super) director_late_phases: u64,
    /// Phases predicted late in a row, and whether the director engages
    /// the scanners past the first (two in a row, G12 step 5.3).
    pub(super) director_late_streak: u64,
    pub(super) director_engaged: u64,
    pub(super) director_engaged_phases: u64,
    /// Admission control (`admission.rs`): measurements beyond the stated
    /// live-set and allocation-rate bounds, the largest live set and the
    /// shortest time to exhaustion among them, and the open walk's sum.
    pub(super) assumption_violations: u64,
    pub(super) assumption_live_bytes: u64,
    pub(super) assumption_exhaustion_ns: u64,
    pub(super) assumption_walk_live: u64,
    /// The largest Young survival rate (bytes/s) over the bound S.
    pub(super) assumption_survival_rate: u64,
    /// The last two times to exhaustion (`admission::exhausted`).
    pub(super) assumption_interval: u64,
    pub(super) assumption_previous_interval: u64,
    /// Minimum source age for normal promotion, fixed for each cycle.
    pub(super) promotion_age: u64,
    /// Shared MarkRecord (age 0) of every freshly allocated object.
    pub(super) nursery: MarkRecord,
    /// Reference bits of the object `alloc_raw` returned last.
    pub(super) last_ref: u64,
    /// The next unreserved identity, and the single-mutator batch cursor.
    pub(super) identity_high: u64,
    pub(super) identity_next: u64,
    pub(super) identity_end: u64,
    /// The next collection must be a full one (a large allocation did not
    /// fit Old), and whether that allocation already forced one.
    pub(super) force_full: u64,
    pub(super) large_retry: u64,
    /// The thread records, after every scalar a pause reads so that they
    /// keep the offsets (and pages) they had before threads existed.
    pub(super) threads: [u64; threads::MAX_THREADS as usize * threads::RECORD_WORDS],
    /// The strong-handle pseudo records (`handles.rs`): they must follow
    /// the mutator records, as records `MAX_THREADS..`. Record 0's cells
    /// are `handle_cells`; later records own mapped chunks.
    pub(super) handle_records: [u64; handles::HANDLE_RECORDS * threads::RECORD_WORDS],
    /// Handle records in use (at least 1).
    pub(super) handle_high: u64,
    /// Record 0's cells (cell 0 is never a handle), the one-based free
    /// list head, the writers' lock and the live handle count.
    pub(super) handle_cells: [u64; handles::HANDLE_WORDS],
    pub(super) handle_free: u64,
    pub(super) handle_lock: u64,
    pub(super) handles_live: u64,
    pub(super) handle_chunks_mapped: u64,
    /// Scoped pins (`pins.rs`): pins held per Old half, the dirty idle
    /// half (its heap offset plus one; 0: none) and counters.
    pub(super) pins_half: [u64; 2],
    pub(super) pins_dirty_half: u64,
    pub(super) pins_taken: u64,
    pub(super) pins_refused: u64,
    pub(super) pins_excluded: u64,
    pub(super) pins_deferred: u64,
    pub(super) pins_deferred_zeroed: u64,
    pub(super) pins_flip_zeroed: u64,
    /// Qwords of the dirty half the allocation stall has already zeroed,
    /// and the stall steps that zeroed part of one.
    pub(super) pins_dirty_done: u64,
    pub(super) pins_stall_steps: u64,
    /// Relocation scan frontier of each mutator allocation page, while the
    /// geometry has at most this many Young pages (else the metadata
    /// mapping holds the array: `Layout::young_scan_top`).
    pub(super) young_scan_top: [u64; geometry::RUNTIME_YOUNG_PAGES as usize],
    pub(super) young_scan_epoch: u64,
    /// Per Old page (from `YOUNG_END`), the first remembered epoch after a
    /// sparse Old move took the page's holders elsewhere
    /// (`remset_lease.rs`). Written in the move's pause with every mutator
    /// parked. Spilled like `young_scan_top` (`Layout::remset_page_moved`).
    pub(super) remset_page_moved: [u64; geometry::RUNTIME_OLD_PAGES as usize],
    /// Per Young page, the payload bytes from its `start` that the
    /// reclamation job left unzeroed; the next bind zeroes them
    /// (`reclaim::emit_clean_young_page`). Spilled like `young_scan_top`
    /// (`Layout::young_dirty`).
    pub(super) young_dirty: [u64; geometry::RUNTIME_YOUNG_PAGES as usize],
    /// Payload bytes zeroed when a Young page was bound (`--gc-log`).
    pub(super) young_bind_zeroed_bytes: u64,
    pub(super) marks: MarkArena,
    pub(super) request: AllocationRequest,
    pub(super) into: AllocationInto,
    pub(super) result: AllocationResult,
    pub(super) alloc_root: RootRequest,
    pub(super) frame_root: RootRequest,
    pub(super) spec: RootStorageSpec,
    pub(super) access: SourceAccessRequest,
    pub(super) publish: GuardedMarkPrepare,
    /// Native bounce buffer: heap-string bytes are copied here before a
    /// blocking `write`, so no managed address reaches the kernel.
    pub(super) copy_out: [u8; COPY_OUT_BYTES as usize],
    /// Registry gate wake words: the waiter holding ticket `t` sleeps on
    /// slot `t % GATE_SLOTS`, so a release wakes only the next holder.
    pub(super) gate_slots: [u64; threads::GATE_SLOTS as usize],
    /// The weak table's first chunk, last: it is large and a program
    /// without weak handles never touches it.
    pub(super) weak: [u64; weak::WEAK_ENTRIES * weak::WEAK_WORDS],
    /// Delayed uncommit and the committed heap size (`uncommit.rs`). After
    /// the weak table, so every earlier field keeps its offset.
    pub(super) uncommit: uncommit::State,
    /// `--gc-log`: Young pages in use at the mark starts the Young trigger
    /// caused, and their count (`mark::record_start_pressure`).
    pub(super) mark_start_young_pages: u64,
    pub(super) young_trigger_mark_starts: u64,
    /// The relocation reserve's size and use (`reserve.rs`).
    pub(super) reserve: reserve::State,
    /// Time-based pacing and its `--gc-log` accounting (`pace.rs`).
    pub(super) pace: pace::State,
    /// Per-cycle JSON event records (`events.rs`), last: a run without
    /// `--gc-log-format=json` output still records them but never prints.
    pub(super) events: events::State,
}

/// The third collector thread's private state (`scanner.rs`).
#[repr(C)]
#[derive(Clone, Copy)]
pub(super) struct ScannerState {
    pub(super) alive: u64,
    pub(super) source: u64,
    pub(super) target: u64,
    pub(super) descriptor: u64,
    pub(super) promoted: u64,
    pub(super) unmarked: u64,
    pub(super) lost: u64,
    pub(super) copies: u64,
    pub(super) survivors: u64,
    pub(super) page: u64,
    pub(super) top: u64,
    pub(super) limit: u64,
    pub(super) closed_bytes: u64,
    pub(super) pad_before_slot: [u64; 8],
    pub(super) slot: PageHelpSlot,
    pub(super) pad_before_lab: [u64; 8],
    pub(super) lab: OldLab,
    /// Keeps the next scanner's words off this one's cache lines.
    pub(super) pad_after: [u64; 8],
}

/// One worker's Old promotion buffer (`old_lab.rs`).
#[repr(C)]
#[derive(Clone, Copy)]
pub(super) struct OldLab {
    pub(super) top: u64,
    pub(super) end: u64,
}

/// One claimer's state in `page_help.rs`.
#[repr(C)]
#[derive(Clone, Copy)]
pub(super) struct PageHelpSlot {
    pub(super) inflight: u64,
    pub(super) cursor: u64,
    pub(super) end: u64,
    pub(super) field: u64,
    pub(super) count: u64,
    pub(super) old: u64,
}
