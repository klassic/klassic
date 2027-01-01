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
    pub(super) page_metadata: u64,
    pub(super) pretouched_bytes: u64,
    pub(super) hugetlb_bytes: u64,
    pub(super) discarded_payload_bytes: u64,
    pub(super) discarded_dead_old_bytes: u64,
    pub(super) young_slots: u64,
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
    pub(super) alloc_tag: u64,
    pub(super) cs_page: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_cheney_cursor: [u64; 8],
    pub(super) cs_off: u64,
    pub(super) cs_field: u64,
    pub(super) cs_count: u64,
    pub(super) cs_resume: u64,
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
    pub(super) full_old_allocation: u64,
    pub(super) full_young_retry: u64,
    /// Legacy log field. Epoch wrap no longer requests a Full collection.
    pub(super) full_remset_wrap: u64,
    pub(super) full_promotion_bound: u64,
    pub(super) phase_open: u64,
    pub(super) field_color: u64,
    /// The bad masks every thread record copies (`masks.rs`).
    pub(super) load_bad: u64,
    pub(super) poison_barriers: u64,
    pub(super) store_bad: u64,
    pub(super) pause_depth: u64,
    pub(super) safepoint_started_ns: u64,
    pub(super) stopped_started_ns: u64,
    pub(super) global_stops: u64,
    pub(super) relocation_finish_attempts: u64,
    pub(super) old_mark_finish_attempts: u64,
    pub(super) shadow_roots_visited: u64,
    pub(super) safepoint_total_ns: u64,
    pub(super) safepoint_max_ns: u64,
    pub(super) stopped_total_ns: u64,
    pub(super) stopped_max_ns: u64,
    pub(super) safepoint_last_ns: u64,
    pub(super) pause_sample_len: u64,
    pub(super) pause_samples_dropped: u64,
    pub(super) park_sample_len: u64,
    pub(super) park_samples_dropped: u64,
    pub(super) stall_sample_len: u64,
    pub(super) stall_samples_dropped: u64,
    pub(super) heap_reserved_bytes: u64,
    pub(super) metadata_reserved_bytes: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_budget: [u64; 8],
    pub(super) budget: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_budget: [u64; 8],
    /// The Young allocation epoch being evacuated, or zero.
    pub(super) young_from_epoch: u64,
    pub(super) young_allocation_epoch: u64,
    pub(super) ro_lo: u64,
    pub(super) ro_hi: u64,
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
    pub(super) strong_len: u64,
    pub(super) strong_free: u64,
    pub(super) old_pin_scopes: u64,
    pub(super) old_pins_acquired: u64,
    pub(super) old_pin_waits: u64,
    pub(super) young_pin_scopes: u64,
    pub(super) young_pins_acquired: u64,
    pub(super) young_pin_waits: u64,
    pub(super) strong_snapshot_end: [u64; 3],
    pub(super) weak_cleared: u64,
    pub(super) weak_free: u64,
    pub(super) weak_sweep_cursor: u64,
    pub(super) weak_mark_yields: u64,
    pub(super) weak_relocation_yields: u64,
    pub(super) weak_mark_epoch: u64,
    pub(super) weak_write_lock: u64,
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
    /// Tails of closed promotion buffers (`old_lab.rs`), and the total at
    /// which the running full collection stops taking new ones.
    pub(super) old_lab_tail_bytes: u64,
    pub(super) old_lab_tail_limit: u64,
    pub(super) old_lab_used_from: u64,
    pub(super) old_run_bytes: u64,
    pub(super) old_runs_rejected: u64,
    pub(super) old_neutralized: u64,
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
    pub(super) old_only_mutators_max: u64,
    pub(super) old_sparse_retired: u64,
    pub(super) old_sparse_free: u64,
    pub(super) old_sparse_extents: [u64; super::sparse_old::EXTENT_CAPACITY],
    pub(super) old_sparse_cycles: u64,
    pub(super) old_sparse_moved_objects: u64,
    pub(super) old_sparse_reuses: u64,
    pub(super) old_sparse_indexed_cycles: u64,
    pub(super) old_sparse_indexed_slots: u64,
    pub(super) old_inbound_row: u64,
    pub(super) old_inbound_cursor: u64,
    pub(super) old_inbound_end: u64,
    pub(super) old_inbound_slot: u64,
    pub(super) old_inbound_walk: u64,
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
    pub(super) pad_after_page_help: [u64; 8],
    /// The workers' Old promotion buffers (`old_lab.rs`), each on its own
    /// cache lines.
    pub(super) old_lab_worker: OldLab,
    pub(super) pad_after_worker_lab: [u64; 8],
    pub(super) old_lab_aux: OldLab,
    pub(super) pad_after_aux_lab: [u64; 8],
    /// The third collector thread (`scanner.rs`): its copier, Young copy
    /// page, page claims and Old buffer, apart from the other threads'.
    pub(super) scanner: ScannerState,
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
    /// Relocations closed by the primary while every mutator was blocked.
    pub(super) worker_finished_phases: u64,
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
    /// Cursor and limit for each stage of the primary's reclamation work.
    pub(super) rc: [u64; super::reclaim::STAGES as usize * 2],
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
    pub(super) old_reused_bytes: u64,
    pub(super) old_split_allocations: u64,
    pub(super) old_coalesced_extents: u64,
    pub(super) old_hole_promotions: u64,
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
    pub(super) retired_mark_cycle: u64,
    pub(super) cb_page: u64,
    pub(super) cb_off: u64,
    pub(super) progress: u64,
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
    pub(super) old_trigger_reuse_base: u64,
    /// Old bump usage plus cumulative extent reuse when the last Young/Full evacuation began.
    pub(super) old_used_at_young_flip: u64,
    pub(super) old_mark_start_pending: u64,
    pub(super) mark_started_for_old_pressure: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_mark_flags: [u64; 8],
    /// Young and Old pending offsets grow from opposite ends of the mark arena.
    pub(super) mstack_len: u64,
    /// Entries of the Old mark stack and of each remembered set that are
    /// committed (`on_demand.rs`; unused where the system does it).
    pub(super) mstack_usable: u64,
    pub(super) remset_usable: u64,
    /// Heap offsets up to which the current Old half and the other one are
    /// committed (likewise).
    pub(super) old_usable: u64,
    pub(super) old_usable_idle: u64,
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
    pub(super) mark_scanner_object: u64,
    pub(super) mark_scanner_field: u64,
    pub(super) mark_scanner_count: u64,
    pub(super) mark_scanner_inflight: u64,
    pub(super) mark_scanner_batch: [u64; mark_help::BATCH_FIELDS as usize],
    pub(super) mark_scanner_fields: u64,
    pub(super) mark_backlog_cycle: u64,
    pub(super) mark_backlog_streak: u64,
    pub(super) mark_extra_object: u64,
    pub(super) mark_extra_field: u64,
    pub(super) mark_extra_count: u64,
    pub(super) mark_extra_inflight: u64,
    pub(super) mark_extra_batch: [u64; mark_help::BATCH_FIELDS as usize],
    pub(super) mark_extra_fields: u64,
    pub(super) mark_extra_alive: u64,
    pub(super) mark_extra_backlog_cycle: u64,
    pub(super) mark_extra_backlog_streak: u64,
    pub(super) mark_extra_sequence: u64,
    pub(super) rests: [super::worker::Rest; super::worker::SLEEPERS],
    pub(super) worker_cpu: [super::worker_cpu::Sample; super::worker::SLEEPERS],
    pub(super) worker_cpu_ns: u64,
    pub(super) worker_cpu_sampled: u64,
    pub(super) worker_cpu_failed: u64,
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
    /// Times the Young semispace grew instead of waiting for the lane.
    pub(super) young_extensions: u64,
    /// Heap offsets up to which the scanner thread touched Young, and Old
    /// behind its frontier (`touch_ahead.rs`).
    pub(super) touched_young: u64,
    pub(super) touched_old: u64,
    pub(super) young_marked: u64,
    /// The primary worker's next lane when both have work (collector lock).
    pub(super) mark_lane_turn: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_roots_pending: [u64; 8],
    /// Nonzero while either lane still scans its root snapshot: the inline
    /// root-store barrier's single flag. Written under the collector lock;
    /// mutators read it without the lock as one aligned word (a stale
    /// nonzero only sends a store through the slow path).
    pub(super) mroots_any_pending: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_roots_pending: [u64; 8],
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
    /// Minimum source age for normal promotion, fixed for each cycle.
    pub(super) promotion_age: u64,
    /// Footprint by source age in the in-progress and last validated Young cuts.
    pub(super) young_mark_age_bytes: [u64; super::MAX_YOUNG_AGE + 1],
    pub(super) young_cut_age_bytes: [u64; super::MAX_YOUNG_AGE + 1],
    pub(super) young_mark_start_bytes: u64,
    pub(super) young_cut_allocated_bytes: u64,
    pub(super) young_cycle_started_ns: u64,
    pub(super) young_cycle_ewma_ns: u64,
    pub(super) young_allocation_ewma_bytes_per_ms: u64,
    pub(super) young_early_collections: u64,
    pub(super) young_early_free_bytes: u64,
    pub(super) young_soft_target_bytes: u64,
    pub(super) cycle_event_id: u64,
    pub(super) cycle_events_sealed: u64,
    pub(super) cycle_events: u64,
    pub(super) cycle_events_dropped: u64,
    pub(super) assumption_violations: u64,
    pub(super) assumption_old_live_bytes: u64,
    pub(super) assumption_last_live_bytes: u64,
    pub(super) full_survivor_bytes: u64,
    pub(super) assumption_last_full_live_bytes: u64,
    pub(super) assumption_last_young_bytes_per_ms: u64,
    pub(super) assumption_last_allocation_bytes_per_ms: u64,
    pub(super) allocation_rate_sample_ns: u64,
    pub(super) allocation_rate_sample_bytes: u64,
    pub(super) allocation_rate_ewma: u64,
    /// Reference bits of the object `alloc_raw` returned last.
    pub(super) last_ref: u64,
    /// `young_marks_started` when this mutator marked its whole TLAB page.
    pub(super) black_page: u64,
    pub(super) window: u64,
    pub(super) paid: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_copy_pages: [u64; 8],
    /// Mutator pages with copies in the open relocation phase, and the ends
    /// of both copy chains as of the last pass over them (`scan.rs`).
    pub(super) copy_pages: u64,
    pub(super) seen_a: u64,
    pub(super) seen_b: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_copy_pages: [u64; 8],
    /// `threads::sum_allocated`, as of its last call.
    pub(super) allocated_total: u64,
    /// The next collection must be Full because a large allocation did
    /// not fit Old.
    pub(super) force_full: u64,
    /// Retry an exhausted Young allocation with all survivors tenured.
    pub(super) tenure_young: u64,
    /// The most bytes that this Young flip can promote (`young_lane.rs`).
    pub(super) young_promotion_bound: u64,
    /// Pages of the current Young semispace and of the evacuated one
    /// (`young_size.rs`).
    pub(super) young_pages: u64,
    pub(super) young_from_pages: u64,
    /// Whether the current Young collection has tried an Old trace for space.
    pub(super) young_pressure_trace: u64,
    /// The pending large allocation's collection retry stage.
    pub(super) large_retry: u64,
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_before_threads: [u64; 8],
    /// The thread records, after every scalar a pause reads so that they
    /// keep the offsets (and pages) they had before threads existed.
    pub(super) threads: [u64; threads::MAX_THREADS as usize * threads::RECORD_WORDS],
    /// Keeps the words around it off this cache line (`isolate`).
    pub(super) pad_after_threads: [u64; 8],
    /// Relocation scan frontier of each mutator allocation page, while the
    /// geometry has at most this many Young pages (else the metadata
    /// mapping holds the array: `Layout::young_scan_top`).
    pub(super) young_scan_top: [u64; geometry::RUNTIME_HEAP_PAGES as usize],
    pub(super) young_scan_epoch: u64,
    /// Per heap page, `young_scan_epoch` when a mutator last copied an object
    /// into it (`scan::note_mutator_copy`). Spilled like `young_scan_top`
    /// (`Layout::young_copies`).
    pub(super) young_copies: [u64; geometry::RUNTIME_HEAP_PAGES as usize],
    /// Per Old page (from `YOUNG_END`), the first remembered epoch after a
    /// sparse Old move took the page's holders elsewhere
    /// (`remset_lease.rs`). Written in the move's pause with every mutator
    /// parked. Spilled like `young_scan_top` (`Layout::remset_page_moved`).
    pub(super) remset_page_moved: [u64; geometry::RUNTIME_HEAP_PAGES as usize],
    /// Per Young page, the payload bytes from its `start` that the
    /// reclamation job left unzeroed; the next bind zeroes them
    /// (`reclaim::emit_clean_young_page`). Spilled like `young_scan_top`
    /// (`Layout::young_dirty`).
    pub(super) young_dirty: [u64; geometry::RUNTIME_HEAP_PAGES as usize],
    /// Payload bytes zeroed when a Young page was bound (`--gc-log`).
    pub(super) young_bind_zeroed_bytes: u64,
    pub(super) request: AllocationRequest,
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
    /// The weak table, last: it is large and a program without weak
    /// handles never touches it.
    pub(super) weak: [u64; weak::WEAK_CHUNKS],
    pub(super) strong: [RootCell; handles::CAPACITY],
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
    /// The heap offset up to which Young is committed (`on_demand.rs`).
    pub(super) young_usable: u64,
    /// The owner has begun its final join. Only registered mutators may
    /// create more work. Read and written under the registry gate.
    pub(super) foreign_closed: u64,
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
