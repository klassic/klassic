# G01-G15 status against the production `--gc=generational` path

Date: 2026-10-23; pause-latency update 2026-12-06 (see
[pause-latency-2026-12-06.md](pause-latency-2026-12-06.md)); mutator threads
and weak handles 2026-12-07. The production path is selected by
`--gc=generational` and is the default for direct Linux x86-64, Windows x86-64,
and Apple Silicon builds (`docs/gc/production-integration-plan.md`,
`docs/gc/concurrent-plan.md`). The spec is
`klassic-generational-zgc-instructions.md` section 1. A capability is marked
**met** only if the production path implements it and a named test passes;
**partial** if a real but narrower form runs; **open** otherwise. Component
work under `gc_codegen/` and `runtime/gc/` that no ordinary program reaches
does not count here (see `capabilities.md` for that inventory).

| ID | Capability | Status | Implementation path | Evidence | Gap |
|---|---|---|---|---|---|
| G01 | Young/Old, age, promotion | partial | Two Young semispaces and two Old halves. A validated Young cut selects a promotion threshold from 1 through 4 using the cumulative live bytes by source age and post-snapshot allocations. Fallback flips use Old occupancy, and copy-time checks enforce actual reserve limits. The direct allocator assigns IDs from per-mutator batches. Young and Old copies preserve the ID through forwarding. | `tenuring_age_follows_the_young_copy_budget`, `a_small_survivor_cohort_can_stay_young_for_four_flips`, `old_pressure_delays_promotion_across_young_cycles`, `generational_promotes_long_lived_data`, `object_identity_survives_young_relocation_promotion_and_full_collection` | The PE and Mach-O foreign-thread fixtures exercise identity through Young relocation, promotion, and a Full move. The three-page sparse Old move and address reuse are covered by the ELF identity harness; a cross-platform multi-page workload remains open. |
| G02 | N mutators + GC workers | partial | Direct ELF, PE and Mach-O run managed code on OS threads. Each mutator owns its RootCells, TLAB, SATB and remembered-set buffers, and static storage. Loop and function polls rendezvous for GC pauses. A registry gate serializes lifecycle operations and slow allocations. A second worker traces fields in bounded batches, evacuates targets of indexed Old slots and remembered Young slots, and clears retired Young payload. During a plain Young flip the second worker, the primary worker and a stalled mutator (8 KiB at a time) also claim whole to-space pages the Cheney scan has not reached, and 256 KiB chunks of the promoted Old range, and scan them without the collector lock (`page_help.rs`, `young_page_helps` in `--gc-log`); in full collections they do so too, promoting into private Old buffers (`old_lab.rs`). On Linux with at least four CPUs a third collector thread (`scanner.rs`) claims through its own slot, copier, Young page and Old buffer. | `native_mutator_acceptance_runs_one_two_and_eight`, `allocating_mutator_can_pause_a_busy_mutator_without_sleep`, `allocating_mutators_bind_separate_young_pages`, `collections_see_the_roots_of_every_thread`, `native_second_worker_copies_young_referents_of_shared_captures`, `repro/mutator-scaling.sh` | Worker counts are fixed (the third thread only by CPU count). Sparse Old moves are still scanned by one scanner at a time, and claims still take the collector lock; cross-platform scheduling measurements remain open. |
| G03 | Concurrent marking, both generations | partial | `production/mark.rs` and `mark_bits.rs`: per-semispace bitmap epochs, worker traces and SATB for overwritten roots and mutable capture fields. Young and Old pending queues grow from opposite ends of the mark arena. Both workers keep resumable field cursors. The helper reads a bounded field batch outside the collector lock and publishes new referents under it. A swept mark can restart in one rendezvous. The Old lane (`lane::OLD`) no longer marks or traces Young objects. Its Young boundary roots come from `old_boundary.rs`, a resumable, budgeted walk over the snapshot's Young pages that offers every Old referent. The primary worker runs it first. Every site that advances a relocation phase (worker, mutator quanta, allocation stalls) also advances it, in bounded steps. Mark termination waits for it, and promotions during the trace are born black. An independent Young lane (`lane::YOUNG`, `young_lane.rs`) starts at the Young watermark in its own short stop (fresh Young epochs, per-thread `TH_YSNAP` snapshot, literal cells, the current remembered set's length). It traces Young objects only, from the snapshot cells, the Old slots of the remembered entries present at its start, and its own work stack (`L.ystack`). Young objects allocated while it runs are born black. The primary worker alternates quanta between the lanes; the helper serves only the Old lane. An allocation stall drains it in bounded steps before a flip, whose stop validates a drained lane or abandons it (no tracing in the stop). One SATB buffer per mutator is routed by address: a Young referent to the Young lane, an Old one to the Old lane, each only while that lane is active. The root-store gate is "either lane has roots pending". An Old mark that has crossed four Young flips gets a backlog-sized quantum at each Young-exhausted stall (`old_assist.rs`, step 1.6), so it validates within a bounded number of Young cycles; `old_marks_completed` and `old_mark_young_cycles_max` report it. Termination does not complete while the helper holds a batch outside the lock. | `termination_waits_for_the_helpers_inflight_batch`, `generational_worker_marks_concurrently_and_claims_copies_by_cas`, `a_swept_mark_can_restart_without_clearing_the_heap_bitmap`, `a_mark_quantum_can_resume_inside_a_large_object`, `satb_prebarrier_marks_the_overwritten_referent`, `an_old_object_reachable_only_from_young_survives_the_old_mark`, `old_lane::a_large_old_string_held_only_by_a_young_box_is_not_reclaimed`, `young_lane_marks_through_remembered_slots`, `an_overwritten_young_reference_reaches_only_the_young_lane`, `without_the_prebarrier_the_young_lane_loses_an_overwritten_referent`, `an_overwritten_old_reference_survives_a_young_lane_finish`, `native_mutator_acceptance_runs_one_two_and_eight` (`young_marks_completed>0`) | Young relocation still evacuates by the Cheney scan; the Young cut filters remembered entries, checks copies (`unmarked_copied`) and decides Young weak referents. Because the Young lane's roots include every remembered slot, a dead Old holder still keeps its Young referent until an Old cut filters those roots. A flip that finds SATB work left abandons the Young cut (`young_marks_abandoned`), as does an Old-only relocation. |
| G04 | Concurrent relocation/compaction | met | The workers claim Old inbound slots and previous remembered-set slots from opposite ends. Each worker can copy into its own Young pages. Each page keeps a scan frontier, and the primary revisits it after the last auxiliary copy and heal. Up to 16 sparse Old pages can be evacuated in one phase while Young keeps its active space and TLABs (step 3.3, `reloc_set.rs`): the Old page walk keeps the integral pages with the fewest live bytes whose inbound slot rows are not saturated, cut to a live-byte budget of max(Old half / 32, 32 KiB); the opening pause drops the highest-live pages until every copy fits the Old half, and a per-Old-page index table is the only membership test while the set is open. Each page has its own saved mark starts and inbound row, so `remset_remap` finds holders on any selected page, and the cleared pages are offered to every object kind in selection order; a pointer object copied into one during a relocation is scanned from the phase's hole list (step 3.4, `old_holes.rs`). `old_pages_moved_max` reports the largest set. `old_helper_copies` counts the second worker's Old copies, and `young_helper_survivors` counts its copies kept in Young. Each relocation phase is timed from its close to the end of its reclamation job, when the evacuated semispace is cleared, the retired sparse pages are free and dead extents are offered again (step 3.6, `retire_latency_ns`, `retired_phases` in `--gc-log`); Young payload is not zeroed by the job but by the next bind of each page (`young_bind_zeroed_bytes`), so the job is mostly metadata; the job always ends before the next flip, which completes it in the stall that precedes the flip's stop. | `relocation_resumes_inside_a_large_object`, `finishing_a_phase_does_not_reclaim_the_evacuated_space_in_a_pause`, `evacuates_an_old_page_and_reuses_it_after_healing_references`, `reloc_set::three_old_pages_move_in_one_phase_and_are_reused`, `native_moves_sparse_old_objects_while_two_mutators_churn`, `native_moves_several_sparse_old_pages_while_two_mutators_churn` (`old_pages_moved_max>=3`, `unmarked_copied=0`, output equal to the evaluator), `the_second_worker_evacuates_a_young_referent_from_an_old_slot`, `mutator_scan_waits_for_a_resolved_promotion`, `free_runs::a_record_and_a_list_promoted_into_a_free_run_keep_their_young_referents`, `assist_quanta_stay_within_four_time_budgets_under_the_latency_workloads` (every relocation phase of the churn and live-burst workloads retires; measured `retire_latency_ns` 11-80 ms on Linux, 7-17 ms on Windows) | Contract evidence met: Young and Old are both relocated concurrently (every Young flip, sparse Old pages each Old mark, Full collections), and the race tests show one logical object under concurrent readers and writers. Runs of dead Old pages are cut into reusable extents by the page walk and filled by promotion windows (`old_runs.rs`, `old_window.rs`). Policy limits that remain: a page whose inbound row saturated, or whose first or last object crosses the page boundary, is not selected for a sparse move and is compacted only by the next full collection (section 5.4 allows large objects to stay in place); the retirement latency is measured and bounded by one Young cycle, not by a separate time target. |
| G05 | Generational colored refs + load barrier | met | Direct pointer fields hold a 48-bit relative offset and a 16-bit color. The remap color has four one-hot values for the active Young and Old halves; each lane's mark parity flips at its start (step 2.1). An Old-to-Young store certifies the current remembered-set parity after recording the slot. Every heap-field load tests its word against the thread's load mask inline (step 2.3, x86-64 ELF/PE and AArch64) and decodes a hit without a call; a miss runs `field_load`, which forwards from-space referents, heals by CAS and recolors a settled stale-remap word. Null decodes to null on the fast path. RootCells keep raw addresses. | `pointer_fields_store_encoded_offsets_and_heal_them_during_relocation`, `remembered_field_colors_follow_the_young_epoch`, `heap_verification_rejects_a_reference_to_an_aligned_object_interior`, `boxed_scalar_reads_preserve_bits_that_match_a_moving_address`, `mark_colors_alternate_per_lane_cycle`, `masks::bad_masks_follow_each_color_change`, `load_fast_path_has_no_call_or_lock_on_hit`, `masks::settled_slow_load_recolors_a_stale_remap_word`, `epochs::colors_and_epochs_survive_wrap_under_stress` (1/2/8 mutators, `--gc-epoch-stress --gc-verify`) | None against the section 1 contract (Young/Old remap combinations, stale-reference repair, null). Color reuse is gated as in `gc_model_generational.rs` and argued for the runtime in the `field_load` comment (`fields.rs`); colors are one-hot bits with no counter, and every 32-bit epoch the barriers depend on now survives its wrap (step 2.6, `epoch_wrap.rs`). `--gc-verify` reruns the slow path on every hit. While a sparse Old page moves every remap color is bad for loads, so loads take the slow path during that phase. Met on the Linux x86-64 runs listed here; the macOS and Windows CI jobs run the same acceptance tests. |
| G06 | Generational store barrier | met | Direct backend mutators batch overwritten referents in private SATB buffers. A batch is published on overflow, at a mutator rendezvous, and before relocation starts or closes. Where the mutator has a private SATB buffer (Linux, Mach-O and TLS Windows builds), the slow path buffers the old word and replaces exactly that word by CAS, retrying (and recording again) if another writer or a heal changed it, so no store takes the collector lock; elsewhere the mark lock protects non-null overwrites and a CAS replaces a null field. Both paths register the Old-to-Young source slot. Every heap-field store first tests the slot's old word against the thread's store mask inline (step 2.4); a hit (no lane marking, no sparse move, an old word certified for the current remembered parity, a null or Young value) stores without a call, any other store runs `field_store`. | `a_full_satb_buffer_publishes_without_losing_referents`, `collection_publishes_satb_without_a_parallel_mutator_rendezvous`, `satb_prebarrier_marks_the_overwritten_referent`, `concurrent_heap_capture_stores_survive_relocation`, `store_fast_path_has_no_call_or_lock_on_hit`, `store_fast::a_certified_slot_skips_reregistration_until_the_next_flip`, `marking_sends_every_store_to_the_slow_path`, `an_only_old_to_young_reference_races_promotion_and_the_remset_flip`, `self_heal_races_a_real_update_of_the_same_slot`, `remset_lease::*` | None against the section 1 contract (SATB of the overwritten value, remembered registration of the source slot, null stores included). Performance limit, not a correctness gap: the store fast path is off while either lane marks (the store mask holds the whole mark field of a marking lane, so SATB sees every overwrite then); step 2.4 measured roughly half of all stores missing the fast path for this reason. Null old words, Old and external values also always take `field_store`. A batch held past its epoch is re-recorded slot by slot (step 2.5). Klassic has no language-level CAS or bulk copy, so the dedicated paths of section 5.1 have no user. |
| G07 | Double remembered sets | met | Direct backend mutators buffer Old slot addresses and publish them when the buffer fills, before leaving managed execution and before every flip. Young collections flip the shared arrays and consume the previous one during relocation, re-registering slots that still hold Young words. A full collection rebuilds the sets at the moved Old addresses; while a sparse Old page moves, a previous-set entry inside it is rewritten to the holder's copy (step 2.6, `remset_remap.rs`). A batch held past its epoch is re-recorded at the current one (step 2.5, `remset_lease.rs`). The Young flip that would wrap the entries' 32-bit stamps is a forced full collection that empties both sets (`epoch_wrap.rs`). | `a_mutator_buffer_is_published_before_the_remembered_set_flip`, `a_full_mutator_buffer_publishes_without_losing_slots`, `a_mutator_publishes_remembered_stores_before_blocking`, `a_full_collection_heals_edges_in_both_directions`, `a_stale_batch_is_rerecorded_at_the_current_epoch`, `a_stale_batch_is_rerecorded_while_the_worker_scans_the_same_slots`, `epochs::a_remembered_slot_in_a_moving_old_page_is_remapped_to_the_forwarded_holder`, `old_lane::an_old_holder_on_a_moving_page_keeps_its_only_young_referent` (`remset_remapped>0`, `unmarked_copied=0`), `epochs::colors_and_epochs_survive_wrap_under_stress`, `epochs::colors_and_epochs_survive_wrap_harness` | None against the section 1 contract (current/previous sets, pre-flip buffers, moving slots). Limits: a held mutator batch whose holder page moved since its stamp is dropped unread rather than remapped, because the move has registered the copy's Young fields itself and the page's starts and forwarding records may be gone by the time the batch is flushed (production pauses publish every batch first, so only the harness reaches this path). The forced full collection at the stamp wrap is the existing full-collection pause, once per 2^32 flips. The sets are two arrays plus one slot bitmap, not per-page precise bitmaps; the relocation set holds at most 16 sparse pages (G04). |
| G08 | Concurrent root processing | met | The direct collector snapshots each mutator's RootCell top. Every root the direct ELF, PE and Mach-O code generators emit is a RootCell: function parameters, local declarations, collection-literal slots, and (since step 4.1) every Mach-O temporary -- match scrutinees and bindings, `foreach`/fold/map cursors and accumulators, inlined-lambda arguments, machine-stack operands, string-routine scratch slots and a blocked write's buffer. A spawned child copies the frame's cells into its own cells. The worker processes frame roots and collection-literal slots concurrently, and no pause walks a stack or a shadow stack: the Mach-O `literals` hook returns at once and `shadow_roots_visited` stays 0. An x86-64 child inherits the parent's literal values through the load barrier into its own cells before publication. The root SATB barrier records overwritten references until the marker has consumed the snapshot. | `the_relocation_pause_leaves_frame_roots_to_the_load_barrier`, `a_deep_stack_does_not_stretch_pauses_and_its_roots_are_relocated_lazily`, `a_root_cell_that_loses_a_reference_before_the_marker_visits_it_marks_it`, `collection_literal_roots_survive_recursive_relocation`, `nested_threads_inherit_private_literal_roots`, `literal_cells_of_parked_threads_follow_their_referents`, `aarch64_recursive_parameters_are_scanned_outside_the_pause`, `aarch64_recursive_locals_and_child_captures_use_root_cells`, `aarch64_deep_recursion_temporaries_are_root_cells`, `aarch64_deep_recursion_pause_is_independent_of_depth` (arm64 macOS only) | Mutator registers are not roots, so each mutator still reaches a safepoint before a pause; the per-mutator work in a pause is a RootCell-top snapshot, independent of stack depth. |
| G09 | Old mark vs Young collection | partial | Each Young flip advances the destination bitmap epoch and remaps the Young queue and both partial objects, preserving source and Old marks. The helper traces Old while the primary evacuates Young. Phase close waits for the helper's published batch. After a mark spans two Young flips, an exhaustion-driven flip with promotion headroom gives it an allocation-side quantum before stopping mutators. From the fourth flip on (`old_assist.rs`), that quantum is proportional to the Old backlog: the previous validated mark's size minus what this mark has marked, plus the work stacks and any pending root snapshot or boundary walk, paced to finish by the seventh flip. It is capped at 262,144 trace units per stall and spent in 1,024-unit chunks between collector-lock holds, while the other mutators keep running; the flip stop never traces. The Old lane ignores Young targets. A Young flip does not wait for the Old lane's Young boundary walk, and no pause runs any of it. After the flip, the walk keeps reading the snapshot pages as from-space, taking descriptors through forwarding words. The relocation phase stays open, so from-space is not reclaimed, until the walk completes. The Young lane starts independently of the Old lane, runs while an Old trace is active, and its cut is consumed by the next Young relocation, which the Old trace continues across. | `an_old_trace_keeps_its_marks_across_young_half_reuse`, `a_promotion_during_an_old_trace_is_born_black`, `the_old_marker_publishes_cross_generation_edges_during_young_relocation`, `a_live_old_tree_is_traced_during_parallel_young_relocation`, `a_third_young_flip_makes_progress_on_the_existing_old_mark`, `old_lane::old_objects_held_only_by_young_boxes_survive_a_sparse_old_move`, `young_lane_runs_while_an_old_mark_is_active`, `old_lane::an_old_mark_finishes_under_continuing_cross_generation_writes` ([constant Old-to-Young stores](repro/mark-young-overlap.kl), `old_mark_young_cycles_max<=8`) | The completion bound is a pacing target, not a hard limit: an Old backlog larger than the per-stall cap allows can still span more than eight Young flips, and the estimate comes from the previous mark's size. The source test runs on Linux x86-64 only. A pending boundary walk can hold the relocation phase open, so a Young flip can wait for Old-lane walk steps and the from-space reclamation is delayed. |
| G10 | Heap/TLAB/metadata | met | Direct builds size the heap at build time from `--gc-hard-max` (32 MiB to 2 GiB, default 192 MiB = 2 x 32 MiB Young + 2 x 64 MiB Old) on ELF, PE and Mach-O; every page table, bitmap, remembered set and work stack follows the geometry (`production/geometry.rs`). Large raw-byte objects, pointer records and pointer lists allocate directly in Old. Direct builds on ELF, PE and Mach-O also take `--gc-soft-max` (scales the Young and Old mark triggers), `--gc-uncommit-delay-ms` (the reclamation worker returns the idle Young semispace and idle Old half to the OS after the delay, in bounded chunks under the collector lock: `madvise(MADV_DONTNEED)` / `VirtualFree(MEM_DECOMMIT)` / `MADV_FREE_REUSABLE`, recommitted at the flip that reuses them with an honest OOM on failure), `--gc-min-heap` (uncommit floor) and `--gc-pre-touch`; `--gc-log` reports `committed_bytes`, `uncommitted_pages` and `recommitted_pages` (`production/bounds.rs`, `production/uncommit.rs`). Linux also supports explicit 2 MiB HugeTLB mappings and immediate physical discard of retired ordinary heap pages. The direct collector can reuse, merge, and split dead large RawBytes extents from the active Old half, and places every object kind into them and into freed sparse pages (step 3.4): a direct large record or list finds a zeroed payload and registers its fields through the store barrier, and a worker promotion of a pointer object below the Cheney cursor is scanned from the phase's hole list, so its fields are forwarded and remembered at the new address. A 32 MiB heap runs a large-object churn of about 380 MB with full collections in a small minority of cycles. Generational C/LLVM builds accept the same four heap options. The last max(Old half / 32, two pages) of each Old half, rounded up to whole pages, is the relocation reserve (step 3.5, `production/reserve.rs`): 384 KiB at 32 MiB, 2 MiB at the default 192 MiB, 28 MiB at 2 GiB; `--gc-log` reports it as `reserve_bytes`. | `generational_keeps_fields_of_a_record_larger_than_a_page`, `a_large_record_in_old_keeps_its_young_referent_and_rebuilds_its_remembered_slot`, `generational_collects_old_when_large_strings_fill_it`, `generational_huge_page_policy_reports_actual_backing`, `native_old_mark_reuses_and_splits_large_extents`, `a_large_raw_allocation_reuses_a_cleared_old_extent_without_reviving_its_weak_handle`, `a_dead_old_extent_can_supply_three_smaller_allocations`, `adjacent_dead_old_extents_can_supply_one_larger_allocation`, `worker_promotes_a_survivor_into_a_cleared_old_extent`, `free_runs::a_record_and_a_list_promoted_into_a_free_run_keep_their_young_referents`, `free_runs::a_large_record_and_list_reuse_exact_extents_and_remember_their_fields`, `free_runs::a_dead_large_record_in_a_reused_extent_is_not_offered_again`, `large_object_churn_reuses_runs_below_max`, `direct_build_honors_hard_max_32m_and_256m`, `direct_build_runs_at_the_2g_hard_max`, `hard_max_outside_the_supported_range_is_a_build_error`, `aarch64_generational_honors_the_hard_max`, `uncommit_returns_idle_pages_after_delay`, `uncommit_recommits_released_pages_before_reuse`, `soft_max_starts_marks_earlier`, `pre_touch_works_with_and_without_uncommit`, `heap_bound_combinations_are_build_errors` | Contract evidence met on ELF, PE and Mach-O: hard and soft max, large objects, delayed uncommit and pre-touch each have a named test. Large pages stay environment-gated: only Linux supports explicit 2 MiB HugeTLB, no successful run on a provisioned host is recorded, and the other targets reject `--gc-large-pages` with a diagnostic. Not covered by this row and still open: the Young/Old split is fixed by the hard max rather than drawn from a shared pool by demand (section 7; tracked with G12 generation sizing); dead RawBytes extents and runs of Old pages without a marked header become reusable extents (`old_runs.rs`; a dead large pointer object alone still waits for a full collection, runs form in flip jobs and in the mark job after a standalone mark, and a Young flip that a run's window can absorb no longer flips Old, and the Old pressure trigger counts window promotions; `latency-stall-burst` has 2-5 full collections where it had 11); the per-phase hole list is bounded; uncommit releases whole idle semispaces and halves only; TLAB sizing and metadata uncommit are open. |
| G11 | Exhaustion and progress | met | Each Old half ends in a relocation reserve of max(half / 32, two pages), rounded up to whole pages, which holds the largest relocation set (step 3.5, `production/reserve.rs`). Large allocations in Old, the Young flip's promotion reservation, the stall's prediction of that decision and the promotion-age policy stop at the accounted capacity before it; only relocation copies (worker, helper and mutator promotions, sparse Old evacuation, full-collection copies) bump into it, through the same CAS on `old_top`. A started relocation therefore finishes even when allocation has filled Old to capacity, and `--gc-log` reports `reserve_bytes`, `reserve_phases` and `reserve_used_max`. Exhaustion follows allocation stall, full collection, honest OOM: a large allocation past the capacity waits for in-flight relocation and its reclamation, trims a cleared tail, forces one full collection (which may use the whole other half and Young) and only then exits 1 with the Old message; a Young refill that still finds no page after its flip forces one full collection before the Young message; a remembered set that would exceed its capacity exits 1 with its own message instead of the Old one. Young flips reserve capacity for the published Young footprint, excluding unused page tails. Under pressure, a cleared Old extent at the bump frontier restores contiguous allocation and promotion capacity. A Young copy can promote when its destination is full. Full collection uses both generations as destinations and keeps one Young page available for allocation. Mutator collector work is time-budgeted (step 3.6, `production/pace.rs`): each allocation quantum, worker hand-off and stall lock hold, including the backlog-proportional Old assist, ends at a 50 us deadline read from `rdtsc` (invariant TSC, calibrated at startup against the monotonic clock) or `cntvct_el0`, at its object-count cap, or when its work is done, whichever comes first; `--gc-log` reports `assist_max_ns`. A finish rendezvous is one pause kind (`max_finish_ns`) and is excluded from the stall around it. | `young_promotion_reserve_excludes_unused_page_tails`, `a_cleared_old_tail_restores_bump_capacity_without_a_full_flip`, `generational_full_collection_uses_young_and_old_destination_space`, `reserve::a_relocation_past_old_capacity_finishes_in_the_reserve` (harness: a three-page set opens 4 KiB below the capacity and its copies end 8,288 bytes into the reserve with no full collection; the next bump allocation forces one), `reserve::a_full_remembered_set_is_an_honest_metadata_oom` (harness, metadata exhaustion), `reserve::a_full_relocation_past_old_capacity_finishes_in_the_reserve` (Linux, 32 MiB, `--gc-verify`, output equal to the evaluator, `reserve_used_max>0` in one of up to ten runs; the PE build of the fixture gives the same output without reaching the reserve), `reserve::the_reserve_size_follows_the_hard_max`, `generational_live_data_beyond_old_is_an_honest_oom` (relocation exhaustion, default and 32 MiB), `native_allocating_child_reports_oom_for_live_old_data` (allocation exhaustion, default and 32 MiB), `work_left_from_the_previous_cycle_is_a_stall_not_a_pause`, `pace::a_quantum_ends_at_its_time_budget_its_work_or_a_wait` (harness), `assist_quanta_stay_within_four_time_budgets_under_the_latency_workloads` (`assist_max_ns` within four budgets: 35-83 us on quiet Linux runs, 38-41 us on Windows) | Contract evidence met: relocation reserve, allocation stall (now time-paced) and honest out-of-memory exits for allocation, relocation and metadata exhaustion. What remains is behavior near the limit, not unsoundness: the outcome of a full collection at the exhaustion point is timing-dependent (Young survivors that do not fit the to-space pages left free are promoted, so the same program can finish, finish through the reserve, or exit with the Old message); a full remembered set is a metadata out-of-memory exit, not a fallback to a full scan; a promotion that finds even the reserve exhausted during a Young-only relocation exits rather than retaining its source (reachable only through copies lost to races). A first-touch page fault inside a quantum is operating-system time the budget cannot cut (up to a few hundred microseconds under WSL2 without `--gc-pre-touch`), and preemption can stretch one, so `assist_overruns` counts quanta over four budgets (a few per ten thousand under full-suite load, none on a quiet run); GC-thread quanta stay count-bounded. |
| G12 | Adaptive control, many workers | partial | The direct collector selects a promotion age from the Young live-byte cohorts, with an Old occupancy fallback. The director compares the smoothed refill rate in whole pages and relocation duration with the free space remaining at the mutator and copy frontiers. It starts marking earlier after a late or abandoned mark and later after an early finish, within 16 to 128 Young pages. Mutators assist relocation as to-space runs short. | `old_pressure_delays_promotion_across_young_cycles`, `mark_trigger_adjusts_with_headroom_and_has_bounds`, `young_flip_starts_before_exhaustion_when_prediction_is_due`, `--gc-log`'s `young_early_free_bytes` | Predictive flips may start in the final eighth of the semispace when the collector has no unfinished work and sufficient Old headroom. On the direct Linux, Windows and macOS backends the scanner can join Old tracing after two consecutive cycles with at least 128 queued Old objects. It finishes any partial object before returning to its relocation and idle duties. A fourth worker joins Old marking after two consecutive cycles with at least 192 queued Old objects. The scanner and fourth worker start at four and five available logical CPUs, respectively, leaving a CPU for a mutator. With an explicit soft max, Young and Old occupancy share a scheduling budget: Old occupation can lower the Young target, and Young occupation can advance an Old mark. Physical generation sizes remain fixed. A plain Young relocation promotes into a dead Old run before the frontier (`old_window.rs`), and the collection decision counts that window's room, and the Old pressure trigger counts promotions into those windows; `latency-stall-burst` falls from 11 to 2-5 full collections, but its Young allocation stalls do not shrink with them. |
| G13 | Native boundary | partial | Linux, Windows and Mach-O mutators publish a blocked state for sleep, stdin, file reads and writes, and, when the program can spawn mutators, every program-output write: literal, integer, Double, Boolean, unit, interpolated, collection, record and enum fragments on all three direct targets, plus program-level fatal diagnostics. The bytes a blocked write hands the kernel live in rodata, fixed runtime buffers or native stack buffers; heap strings can use the chunked writer, which roots and re-reads its owner after each blocked chunk. The Linux, Windows and macOS regular-file writers can instead pin a Young or Old string for one write. A live pin defers a semispace flip outside the stop. Mach-O copies pathname arguments to native stack buffers for blocking file operations. Joining and waiting for the registry gate publish blocked states too. Internal strong handles use a shared table of RootCells scanned by the normal budgeted root cursor. Release publishes the old referent for active SATB marking. Collector-internal fatal diagnostics, the stack-overflow handler and the exit-time GC report stay raw writes because they do not run as an ordinary mutator. | `blocked_stdin_does_not_hold_up_a_collection`, `blocked_integer_output_does_not_hold_up_a_collection`, `blocked_literal_output_does_not_hold_up_a_collection`, `blocked_stderr_does_not_hold_up_a_collection`, `opening_a_fifo_by_a_managed_path_does_not_hold_up_a_collection`, `generational_prints_multi_chunk_heap_strings`, `a_thread_runs_while_the_main_program_sleeps`, `blocked_double_output_does_not_hold_up_a_collection`, `blocked_boolean_and_unit_output_does_not_hold_up_a_collection`, `blocked_heap_string_output_does_not_hold_up_a_collection`, `blocked_interpolated_output_does_not_hold_up_a_collection`, `blocked_collection_output_does_not_hold_up_a_collection`, `a_strong_handle_keeps_its_referent_across_relocation`, `heap_strings_use_scoped_pins_when_writing_a_regular_file`, `a_foreign_linux_thread_attaches_allocates_and_restores_native_tls` | Other descriptor types use the rooted native-buffer writer. Semispace flips wait for their pins to release, so they do not evacuate unpinned pages during that wait. The internal Linux x86-64 attach/detach leaves register an existing OS thread for GC runtime calls and restore its native FS base. The Windows x86-64 leaves use and clear a dedicated TLS slot, verified by `gc_windows_foreign_thread_attaches_and_clears_its_klassic_tls`. The arm64 Mach-O leaves register an existing pthread for GC runtime calls via the x28 mutator context. The native pthread probe runs on macOS arm64. The internal strong table is limited to 4096 reserved slots. |
| G14 | Runtime weak handles | partial | `production/weak.rs`: a table of generation-tagged handles that maps 4096-entry chunks on demand under the registry gate. Weak reads honor completed marks before turning a referent into a strong reference. Relocation close processes up to 128 weak entries per stop in parallel programs, holding mark bits and forwarding state between stops. Cleared entries go on a free list for constant-time allocation. The handles are a runtime-internal API: `weakRef`, `weakGet`, `weakAlive` and `Weak<a>` were removed from the language on 2026-12-08, and the table is exercised by machine-code harness tests. | `weak_lookup_honors_the_completed_mark_before_the_table_is_swept`, `young_flip_keeps_a_post_cut_referent_when_it_interrupts_weak_sweeping`, `a_large_raw_allocation_reuses_a_cleared_old_extent_without_reviving_its_weak_handle`, `weak_table_grows_across_chunks_and_reuses_a_retired_slot` | The directory supports up to 1024 chunks. Direct managed referents include enums, nominal records and heap strings. Reference queues, finalizers and soft/phantom strengths remain open. The evaluator retains referents. |
| G15 | Backend parity and diagnostics | partial | The direct Linux, Windows and Mach-O paths launch GC workers and share JSON summaries and versioned Young, Old-only, and Full relocation phase records. `reclaim_worker_started` and `reclaim_worker_pages` report the second worker's startup and completed nonempty pages; `young_bind_zeroed_bytes` reports Young payload zeroed when a page is bound. `--gc-pause-samples` separately records time to safepoint, global stopped intervals and park intervals by mutator slot. `--gc-verify` checks headers and colored references at exit. Canonical C/LLVM share the version 1 relocation event fields and log startup and verification records. Both lower `thread(namedFunction)` for a static zero-argument entry to the managed runtime launcher. Inline zero-argument callbacks transport immutable scalar and String captures through an owned root. Mutable captures of these types share a managed cell and read and write it through rooted load and store barriers. Non-generic recursive enums use managed payloads, with constructor patterns and shared enum captures covered through executable builds. The acceptance workload can read command-line arguments, check assertions, and sleep in the Native state. They can verify after each cycle. | `generational_emits_each_global_stop_sample`, `allocating_mutator_can_pause_a_busy_mutator_without_sleep`, `windows_generational_emits_a_json_summary`, `aarch64_generational_emits_a_json_summary`, `heap_verification_rejects_a_reference_to_an_aligned_object_interior`, `canonical_gc_logs_json_startup_cycle_and_verification_events`, `collections_preserve_record_and_enum_results`, `collections_preserve_stdout_and_language_error` | CI runs the deterministic generational schedule model, separate C ASan+UBSan and TSan suites, and native poison/stress/verify checks. Remaining counters, canonical backend workload parity, and the section 11 matrix remain open. |

## Counts

Met: 7 (G04-G08, G10, G11). Partial: 8 (G01-G03, G09, G12-G15). Open: 0.

## Linux x86-64 acceptance

The direct backend is the Linux baseline. Direct ELF, PE and Mach-O builds
default to the generational collector. `--gc=legacy` selects the legacy
collector, and `--gc-poison` selects it when no collector is specified.
Target-less Apple Silicon builds can still fall back to portable C for
programs outside the direct compiler's coverage. To require the
generational collector, pass `--gc=generational` or a generational-only
diagnostic flag. Canonical C and LLVM also build the allocation fixture with
shared captures and recursive enums. Their acceptance results are recorded
under Canonical executable acceptance.

Run the [allocation fixture](repro/linux-mutator-acceptance.kl) through the
normal build command and give its executable one, two or eight arguments.
The [integration test](../../tests/gc_generational.rs) builds it once and checks
all three runs. Every worker acknowledges startup before allocation begins.
One worker updates a shared tree through a mutable capture. The test checks the
allocation totals and the shared tree checksum. It requires Young flips, Old collections and Young
flips during Old marking, with zero copies of unmarked objects.
`generational_live_data_beyond_old_is_an_honest_oom` checks the failure case.
`native_allocating_child_reports_oom_for_live_old_data` runs the OOM test
inside a managed child instead of the main mutator.
The direct backend copies loop-local bindings at native spawn. It rejects
indirect captures of dynamic loop locals through other callables, whose slots
may outlive the parent's scope without a corresponding child RootCell.

Every Young flip, Full flip, or Old-only relocation advances `remset_epoch`. A mutator records that
epoch when it begins a remembered-slot batch. The runtime checks the stamp
when publishing the batch, including at the rendezvous before a flip.
Published entries pair a heap-relative slot offset with the low 32 bits of
that epoch. Relocation checks the previous epoch before dereferencing
a slot, and the verifier checks the current epoch. An Old-to-Young pointer
store can certify its field word with the epoch's
parity after the slot has been recorded. A healed word carries both
remembered bits, so it cannot certify a later store across a parity wrap.

Each Old allocation is charged once to its header page when marked.
The charge is tagged with the mark epoch, so starting a new mark needs no
page-table clear in a pause. Promotion and born-marked allocation use the
same accounting. After mark validation and weak processing, background
reclamation selects a nonempty Old page with at most 25% marked bytes. It
prefers cuts at object boundaries and then minimizes marked bytes, breaking
ties by lower address. It skips partial pages and pages with a marked object
crossing either cut. Reuse of an Old extent, a bump frontier trim, or a Full
flip invalidates the selection. The worker saves the selected page's
marked starts before retiring the bitmap epoch.

One atomic bitmap word holds a 32-bit epoch and 32 marks. A writer replaces
a stale word or adds a bit to a current word with compare-and-exchange.
Reusing a Young semispace advances only its destination epoch, so copies
can still read source marks and keep marking Old objects against the same
Old epoch. A swept snapshot can be retired without a heap bitmap clear.

When both cuts are at object boundaries and Old has room for the selected
bytes, the allocation slow path can open an Old-only phase. Young keeps
its active space and TLABs. A new scan epoch restarts the Young reference
walk, and the worker repairs Young-to-Old references in place. The
remembered sets retain Young edges at their current or relocated Old
slot addresses. An impending Young flip can instead move the selected
page alongside Young when Old also has room for the Young promotion
reserve. The load barrier and copier preserve identities. The worker
resolves the recorded Old slots into the selected page and clears edges
from dead holders into unmarked parts of the page.
If the selected page's index saturates, it visits the active Old half.
Pointer writes and healing record Old-to-Old edges, including edges whose
targets have just been promoted. An entry carries its holder page's
incarnation so later phases skip slots in recycled pages. The new Old
copies register their Young fields at their new slot addresses. Once
root, heap and weak processing finishes, the closing rendezvous installs
an iterable filler. The background job clears its payload and metadata,
then offers the extent to RawBytes promotions. Old-only reclamation leaves
Young payload and metadata intact. Full collection remains
available when Old needs more capacity than one selected page can supply.

A drained mark can now finish at an allocation rendezvous without a Young
flip. Mutators publish their SATB buffers before the collector validates the
trace. A standalone validation retires weak handles in slices of at most
128 entries, then schedules Old page selection. Young can interrupt the
sweep and resume weak processing at relocation close. New objects are born
marked while the standalone snapshot is retained for the next Young flip.
Old-only evacuation consumes the page's saved starts and retires the
snapshot. Coalescing Old extents still waits for relocation to resolve dead
edges. See `young_flip_keeps_a_post_cut_referent_when_it_interrupts_weak_sweeping`.
The `old_page_candidates` counter records completed candidate selections
even if a later mark has already begun at process exit.

The second worker claims at most 64 fields at a time, reads them while the
primary traces other work, and publishes their referents before releasing
the batch. A flip closes helper claims and waits in the allocation stall,
then remaps both workers' partial objects alongside the mark stack. The
primary can take over a partial object when the helper is between batches.
`the_second_mark_worker_resumes_its_cursor_across_young_flips` checks
both resuming and taking over an Old holder across Young flips.
`mark_helper_fields`, `mark_helper_marked`, and `mark_helper_remaps`
report field visits, new referents, and cursor remaps.

Old allocation also schedules tracing below the Young threshold. The first
Old watermark is a quarter of its arena. Each mark start sets the next one
at an eighth of the arena above the current Old frontier, with the same
minimum. A direct Old allocation latches the request after publication
based on the actual frontier.
The request waits through relocation, weak sweeping, and reclamation.
When another Old mark supersedes a swept snapshot, a rendezvous stops black
allocation into that bitmap and a background job clears it before the next
trace. `native_old_pressure_restarts_marks_below_young_trigger` exercises
repeated starts with zero Young flips.

After a Young relocation closes, the second GC worker claims payload
from the end of each retired Young range while the primary processes
pages from the beginning. A claim reserves only payload and excludes the
primary's current page. The claimant clears that payload outside the
collector lock and releases the lease. The primary can clear page
metadata during the lease and waits for its release before publishing
the page as ready. `leased_young_payload_delays_page_retirement` exercises
that ordering with zeroing and with Linux physical discard.

The primary itself no longer zeroes the payload of the pages it
retires (unless the build discards retired payload): it records each
page's used extent in a per-page table (`Runtime::young_dirty`), and the
thread that next binds the page, as a mutator TLAB or a worker or helper
copy page, zeroes that extent right after its claim and before any
object lands there (`reclaim::emit_clean_young_page`). Pages the second
worker cleared stay clean. A flip and an allocation stall therefore wait
only for page metadata, forward cells and mark records, not for a
semispace of payload; `young_bind_zeroed_bytes` in `--gc-log` counts the
zeroing done at bind time.
`a_reclaimed_young_page_is_zeroed_when_it_is_bound_again` checks that a
reclaimed page keeps its stale words until it is bound and reads zero
after.

With Linux physical discard enabled, a completed mark also lets the
background job return whole pages of dead continuation payload in the
active Old half. It excludes pages with live spans or object headers. This
returns physical backing while keeping those allocations in the Old arena
until its next relocation.

Large RawBytes headers have an Old-incarnation-tagged directory. After a
validated mark and weak cleanup, background reclamation clears the payloads
of up to 16 dead extents in bounded quanta. Adjacent cleared extents are
merged while building the pool. Reclamation removes the absorbed start and
directory entry, clears its header, and lets Linux discard its former header
pages. A large RawBytes allocation waits for in-progress extent preparation
as an allocation stall before trying the pool and the Old bump frontier.
It reuses an exact footprint when available.
It can also take the tail of a larger extent when the cleared prefix remains
larger than one GC page. The new object receives a fresh identity and a
published start, and the prefix keeps its directory entry. During a Young
relocation, the worker can also promote RawBytes into a cleared tail below
the Old bump frontier. The survivor keeps its identity, and its payload
needs no scan for managed fields. Full flips invalidate the pool. Repeated
marks leave previously cleared payloads cold, and Linux clears discard
stamps only on pages written by preparation or allocation. The collector
reports reuse in `old_reused_allocations`, splits in `old_split_allocations`,
and merges in `old_coalesced_extents`. `old_hole_promotions` counts promotion
reservations in these extents. Under allocation or promotion pressure, a
cleared extent ending at Old's bump frontier can extend contiguous capacity.
The allocator retires its start and directory entry, clears its header and
discard stamps, and lowers the frontier with the registry gate held while
relocation and reclamation are idle. `old_trimmed_bytes` reports the restored
capacity.

Step 3.4 places every object kind into these free runs; only dead RawBytes
still become extents, because a dead pointer object's slots may remain in a
remembered set. A large pointer record or pointer list (now also accepted
directly in Old) can take an extent: its payload is already zero, it waits
for any open phase, and its later stores register Young children through
the store barrier. Taking an exact extent retires that header's directory
entry, so a dead large record is never offered uncleared. During a Young
relocation the worker can promote a pointer record or list into a cleared
tail or a freed sparse page. Such a copy lies below the Old Cheney cursor,
so the worker appends its header to the phase's bounded scan list
(`old_holes.rs`, 128 entries, emptied in the opening rendezvous) after its
header is complete, and takes a run for a pointer object only while the
list has room. The Cheney pass scans the listed objects after the promoted
range with the same field loop: from-space referents are forwarded and
healed, Young children are remembered at the new slot addresses, Old edges
are recorded for the inbound rows, and the mark state follows the existing
promotion rules (born black during a trace, marked below the validated
frontier). `old_reuse_pointer_objects` counts pointer objects placed in
reused runs.

On the shared WSL machine on 2026-12-07, the 1, 2 and 8 mutator allocation
runs each recorded 63 Young flips and 5 Old collections. They recorded 30,
41 and 34 Young flips while marking was active, respectively. The separate
[fixed-work CPU fixture](repro/mutator-scaling.sh) completed the same 80 million
iterations using 101%, 194% and 601% CPU, respectively.

## Windows x86-64 acceptance

PE mutators use Windows TLS and Windows-owned stacks. The registry and
per-mutator root, allocation and barrier protocols are shared with ELF.
The Windows waiting path polls the rendezvous predicates with scheduler
yields. Win64 also runs the same single-binary 1/2/8 mutator integration test
and a stress test for nested threads inheriting collection-literal roots.

On the Windows host, the same allocation fixture recorded 63 Young flips
and 5 Old collections in each run, including 35, 58 and 60 Young flips during
marking for 1, 2 and 8 mutators respectively. Output matched Linux.

## AArch64 Mach-O mutators

The collector uses each pthread's X28 context, including its RootCells,
shadow stack, and barrier buffers. Captured mutable bindings live in
managed boxes. The parent resolves captured parameters and local declarations
through the root load barrier and copies their values into private child cells
before publication. Blocking reads, sleep and chunked heap-string output
release the mutator's running state. Temporaries and bindings emitted by the
match, foreach, and inline-lambda helpers still use the stop-time shadow scan.
The GC log reports its total entry visits under `shadow_roots_visited`.
Mutators that reach a safepoint wait on a pthread condition variable. The
outermost rendezvous releases the pause and then broadcasts under the event
mutex.

`aarch64_captured_mutable_boxes_survive_relocation` runs in the emulator
and on Apple Silicon. The full native fixture also runs in Apple Silicon
CI. The emulator schedules mutators cooperatively and uses the synchronous
collector fallback, so it cannot establish actual CPU scaling or overlap
with the background marker.

## What this does not claim

Pause latency has been measured on one shared machine (2026-12-06,
[pause-latency-2026-12-06.md](pause-latency-2026-12-06.md)); that is not the
spec section 11 matrix (dedicated machine, three platforms, 10,000-sample
percentiles, throughput and memory baselines). The mutator still pauses for
the flip and for whatever an earlier phase,
reclamation job or mark cycle left unfinished when the next collection
arrives. The ticket lock remains for pauses, phase finish and the SATB slow
paths (heap fields and frame roots). Throughput under `--gc=generational`
was several times below the legacy collector's and is within about 10-20 %
of it on the three larger latency workloads since 2026-12-07 (same
document). The spec's final completion report
(section 12) cannot be filed until every row is met with a named test and a
measurement.

The CI workflow accepts `gc_baseline` together with `gc_performance` to build
two revisions and alternate the same workload on a single Apple Silicon
runner. Each revision emits its own pause and park trace.

## SATB coverage

`field_store` runs in enum constructors and in stores to mutable heap
captures. A capture can replace a non-null reference during marking.
`crates/klassic-native/src/gc_barrier_harness_tests*`
compiles the real production runtime around a hand-written instruction
sequence and observes mark bits, counters and remembered-set contents (see
`concurrent-plan.md`, "G06/G07 as implemented"). Mutation checks done while
writing it: removing the SATB mark, the slot-bit dedupe, the re-registration
of kept entries, and the full-collection discard each fail a named test.

## Next in order of dependency

1. G05/G06/G07: validate encoded object starts, adopt mark and remembered
   epochs, and track remembered-slot remapping during independent Old relocation.
2. G03/G04/G09: represent page liveness, select a partial relocation set,
   and let multiple workers mark and relocate independently.
3. G02/G13/G14: move weak processing out of pauses, and add
   native pins and handles.
4. G10/G11/G12: share page capacity across generations, add relocation and
   allocation pacing controls, then run the section 11 matrix and audit.

## Direct executable acceptance

A Linux x86-64 run of the normal direct build acceptance test at the
default 192 MiB heap verified the same expected output and shared tree
checksum with one, two, and eight mutators. It recorded the following
counts.

| Mutators | Young/full collections | Old-only collections | Young flips during Old marking | Unmarked copies |
| --- | ---: | ---: | ---: | ---: |
| 1 | 91 | 1 | 55 | 0 |
| 2 | 92 | 1 | 54 | 0 |
| 8 | 91 | 1 | 61 | 0 |

The allocating-child OOM test passed at its default and 32 MiB heap
settings, and nine direct runtime weak-handle harness tests passed.
The separate 80-million-iteration managed CPU workload checked matching
output and no GC work. It measured 1.070, 0.546, and 0.201 seconds of
wall time and 1.083, 1.053, and 1.278 seconds of user CPU time for one,
two, and eight mutators, respectively. This establishes parallel
execution on the test host. The performance figures are from WSL2
and do not qualify dedicated-host pause latency.

The [hosted Windows x86-64 and macOS arm64 jobs](https://github.com/klassic/klassic/actions/runs/49041938805)
also passed both the regular direct-build acceptance test and the child
OOM test at the default and 32 MiB heap limits. Each acceptance run
checked the same output and shared tree checksum. The uploaded
`gc-acceptance-*` traces contain these summary counters.

| Runner | Mutators | Collections | Full collections | Old-only collections | Young flips during Old marking | Unmarked copies |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Windows x86-64 | 1 | 93 | 5 | 1 | 46 | 0 |
| Windows x86-64 | 2 | 93 | 5 | 1 | 37 | 0 |
| Windows x86-64 | 8 | 90 | 5 | 1 | 47 | 0 |
| macOS arm64 | 1 | 93 | 5 | 1 | 53 | 0 |
| macOS arm64 | 2 | 92 | 5 | 1 | 29 | 0 |
| macOS arm64 | 8 | 92 | 5 | 1 | 55 | 0 |

The [Windows and macOS CPU scaling jobs](https://github.com/klassic/klassic/actions/runs/49043954304)
checked identical output with 320 million total iterations per trial and
zero collections. User CPU time exceeded wall time with both 2 and 8
mutators, demonstrating overlapping execution on each hosted runner.

| Runner | 1 mutator wall/user (s) | 2 mutators wall/user (s) | 8 mutators wall/user (s) |
| --- | ---: | ---: | ---: |
| Windows x86-64 | 3.373 / 3.469 | 1.898 / 3.688 | 1.594 / 6.031 |
| macOS arm64 | 16.967 / 16.937 | 8.002 / 15.885 | 3.224 / 15.712 |

With the portable fixture holder promoted through Young collections, the
[Windows and macOS acceptance artifacts](https://github.com/klassic/klassic/actions/runs/49046969103)
each recorded three sparse Old pages moved in a single phase and six
moved objects, with no Full collection or unmarked copy.

The same host passed 128 of 129 integration tests. The assist timing
test exceeded its overrun allowance under parallel test load, with
102 overruns in 4,887 assists. Run on its own, it passed with a
71,189 ns maximum assist and zero overruns in 2,268 live-burst assists.

The first three-OS hosted performance dispatch rejected its input logs:
the 32,768-entry stop sample buffer overflowed on all three runners.
The captured stop totals were 219,298 on Linux x86-64, 78,569 on Windows
x86-64, and 45,725 on macOS arm64. The optional buffer now holds 524,288
stops. The same reporter passed locally under WSL2 with all 167,081 stops
and 131,283 park samples recorded. Its stopped p99.9 was 10.4 us and the
maximum was 60.2 us. The hosted rerun and dedicated-host qualification
are tracked separately.

## Canonical executable acceptance

Run [the canonical matrix checker](repro/canonical-mutator-acceptance.py)
to build the same source once per backend, run each executable with one,
two, and eight mutators, and retain the output and GC logs. It checks
matching output, Young and Old collections, an overlapping Young cycle
with live roots, and an empty heap at shutdown.

The C runtime handles repeated audit invalidation by asking mutators
whose root revisions changed to assist at their next safe poll. An
assisting mutator publishes Native while it executes a bounded batch of
GC work. This gives the mark-end and retirement audits a chance to
finish against a stable root inventory without weakening their checks.
The shared-capture stress test passes in both C and LLVM with this
change. Its previous failure repeatedly invalidated a child mutator's
root audit while the parent waited for allocation-triggered GC.

After that fix, the [Linux hosted matrix](https://github.com/klassic/klassic/actions/runs/49045737132)
and a local WSL2 repetition each passed all six C and LLVM cells.
Every cell completed 18 Young and six Old collections, including six
Young collections during Old marking, with matching output and an
empty heap at shutdown.

```sh
python3 docs/gc/repro/canonical-mutator-acceptance.py /tmp/klassic-canonical-results
```

The unmodified [Linux acceptance program](repro/linux-mutator-acceptance.kl)
builds with both C and LLVM. Before the metadata headroom changes, all six
64 MiB trials exhausted relocation metadata in the first Young cycle
(`GC_POOL_METADATA_LIMIT`). All six 192 MiB trials exhausted runtime
metadata before completing a cycle. One diagnostic 192 MiB trial reached
Young marking at 60,293,120 heap bytes, 268,431,360 of 268,435,456 metadata
bytes, and 5,120 of 5,120 metadata leases active.

Mutator refill now requests collection while metadata headroom remains.
Relocation targets allocate forwarding and import slots and reuse the
original logical mark records. With both changes, a Linux x86-64 C build
using 192 MiB and heap verification completed the following cycles before a
240-second deadline in each invocation.

| Worker arguments | Young completed | Old completed |
| --- | ---: | ---: |
| 1 | 16 | 15 |
| 2 | 30 | 29 |
| 8 | 31 | 30 |

All three processes reached the timeout with empty stdout. The logs show
no out-of-budget error and no overlap in the recorded relocation intervals.
Those events do not cover the Old marking interval. The argument count
is the requested configuration, and this run did not establish
simultaneous mutator execution. Full output and collection
coverage, a rerun at 64 MiB with verification, and LLVM revalidation are
still pending.

A 64 MiB C trial without heap verification completed 16 Young and 15 Old
cycles before its 180-second timeout, also with empty stdout. A separate
192 MiB diagnostic trial sampled explicit collection requests. The first
metadata request occurred at 30,408,704 managed heap bytes and 134,709,248
metadata bytes. A later metadata request occurred at 1,703,936 heap bytes
and 134,385,664 metadata bytes with no active mark leases. This narrows
the next investigation to the metadata retained between cycles.

Owner and TLAB tracing identified sparsely populated runs. Before the first
cycle, 232 runs held 25,812 object records in 633,360 reserved slots.
Original mark slabs used 106,430,464 bytes. The same amount remained
attached to retired source runs at the next metadata request. In the quiet
phase, native root-storage growth repeatedly closed TLABs with only a small
fraction of their payload in use.

The native runtime now reuses released cells in full root segments before
growing storage. Reuse increments the cell generation and keeps the
published scan prefix unchanged. In an instrumented 192 MiB single-worker
trial, 262,378 records had been used before the first metadata-triggered
collection, compared with 25,812 before the change. The verified C
eight-worker invocation reached nine OS threads, including the collector.
A one-second Linux thread accounting sample recorded CPU time on all nine
threads and 6.52 CPU seconds in total. This includes GC assistance and
waiting loops. It does not measure parallel application throughput.

A stage trace completed the first Young marking pass in 262,297 driver
quanta. The same attempt then spent more than 44 million quanta in the
first Young relocation stage and timed out after 80 seconds. The next
bottleneck is the per-source work in that stage, including rebinding the
frozen Old mark queue.

The driver now scans up to 64 unrelated Old queue entries per lock
interval and skips a source when it has no metadata leases beyond its
selected pin registry. In a follow-up trace the first Young relocation
stage took 1,749,410 quanta and reached source retirement. The retirement
stage then spent more than 34 million quanta traversing the heap for
individual source ranges. A cycle-wide incoming-reference proof for the
selected source set addresses that repeated traversal. The driver now
audits heap edges and forwarding entries against all evacuated pages
before uncommitting any one source. The same trace spent about 1.08
million driver quanta in the combined root repair, heap repair and
incoming audit stage. A per-source queue traversal then dominated
retirement. The driver now proves queue absence from the exact run's
lease count and authenticated pin registry token when possible, and
revalidates that proof under the heap lock before unmapping.

The instrumented 192 MiB C executable started Young relocation while
the Old mark frontier was frozen. With both retirement changes, actual
C single- and two-worker trials completed Young and Old reclamation and
passed heap verification after those cycles. In the 210-second trials the
C executable completed 14 Young and 13 Old cycles with one worker, 5 Young
and 5 Old with two workers, and started its first Young relocation with
eight workers. The LLVM executable completed 5 Young and 5 Old cycles with
two workers. All four trials timed out with empty stdout. Full output and
the complete multi-worker acceptance matrix are still pending.

Allocation-pressure waiters now enter BlockedNative and pause between
bounded collector assists. This closes their TLAB and publishes their
buffers through the ordinary handshake. In a 210-second C matrix at
192 MiB with verification, the one-, two-, and eight-worker processes
completed 21/21, 18/17, and 19/19 Young/Old cycles, respectively. All
three timed out before the first output line.

Canonical string concatenation now copies up to 4 KiB per access guard.
Only a native scratch buffer crosses a guard boundary, and destination
writes are to the private string under construction. The UTF-8 regression
also covers a multi-chunk copy with an unaligned join and aliased output.
A separate experiment that reduced large-run metadata slots let allocations
reach the heap limit before relocation could complete. That change was
reverted.

With the committed pressure wait and chunked copy changes, the
240-second C trials completed 37/36, 30/30, and 27/27 Young/Old cycles
for one, two, and eight workers. All three timed out with empty stdout.

With projected heap-pressure checks and the smaller large-run metadata
reservation re-enabled, the verified 192 MiB C executable exited normally
for both one and two workers, matching the fixture's three expected lines.
The final verification showed zero roots, objects and active heap bytes.
The eight-worker trial completed 13 cycles and then exhausted relocation
to-space in the next Young collection. With 512 MiB and C and LLVM runs
started together, each one-worker process passed. The two-worker C
process printed the first expected line before the deadline. The other
two- and eight-worker trials timed out without completing the output.
The new JSON cycle field records a Young relocation while the independent
Old marking lane is still active, and the native frontier test verifies a
completed overlapping Young cycle.

A separate live-allocation workload with a 16 MiB heap failed on both
canonical backends with the to-space heap-limit diagnostic. The observed
failure is a process abort during relocation, and does not establish the
successful-allocation boundary for that workload.

Mutator run admission now checks pressure and reserves the run under the
same heap lock, with the owner already in BlockedNative. The check before
mapping run control still protects its metadata budget. A failed relocation
reservation emits its requested page count and the committed, pending, and
metadata totals. At 16 MiB, the live-allocation workload requested nine
more pages with 15 MiB already committed and none pending.

A 192 MiB build from the admission investigation completed both LLVM
one- and two-worker runs with the expected output. The same intermediate
build timed out with eight C workers after 16 completed cycles. The
earlier 192 MiB C trial using a 96 MiB soft limit completed 18 cycles,
including Young during Old marking, and timed out at 320 seconds.
The final admission build retains the Native ownership invariant covered
by the delayed-uncommit race test. At 192 MiB it again passed the LLVM
one- and two-worker runs with matching output, both generations
reclaimed, overlapping Young relocation recorded, and zero active bytes
on shutdown. The final eight-worker C trial completed 16 cycles without
a relocation admission failure, but timed out at 320 seconds before
printing. The corresponding eight-worker LLVM trial completed 17 cycles
and also timed out before output.

The driver now combines the poll-side phase check and helper acquisition
under one lock. A raw string chunk adopts the handshake and validates
its saved root in the first access lock interval. Scalar and allocation
operations still assist the driver, and an access that retries does so
as well. This avoids redundant driver work on each successful chunk
while preserving polling and guarded access.

Collector transport skips a root journal inventory walk after a fully
drained pass if the root revision is unchanged. A root change during the
walk invalidates its revision for the next quantum. Empty SATB and
remembered buffers also skip claim attempts, while any published work
continues through its normal receipt, processing, and acknowledgement.
The canonical runtime, thread, C, and LLVM integration tests passed.

The earlier lock-reduction build reached 17 completed cycles with eight
C workers, then produced no more cycle events before a 600-second
timeout. Its final verification reported 40,501,248 active heap bytes;
the process never printed the first output line. This distinguishes
that run from the earlier explicit relocation admission failure.

The follow-up 192 MiB C build with revision-based root journal skipping
finished with eight mutators and heap verification enabled. It printed
the expected three lines, completed 18 Young and six Old cycles, and
recorded six Young relocations that finished during Old marking. The
final verifier showed zero roots, objects, and active heap bytes. This
build preceded the additional empty-buffer claim check.

The subsequent matrix included both transport changes. At 192 MiB,
the Linux x86-64 C and LLVM builds each passed with one, two, and eight
mutators. All six processes exited normally with the same three expected
output lines, passed heap verification at shutdown with zero roots,
objects, and active bytes, and reported 18 Young and six Old collections.
Each trial finished six Young cycles during an active Old mark, including
overlap while application roots were still live.

```sh
klassic --gc=generational --gc-hard-max=201326592 --gc-verify   --gc-log-format=json build --backend c docs/gc/repro/linux-mutator-acceptance.kl -o /tmp/klassic-acceptance
/tmp/klassic-acceptance worker worker
```
