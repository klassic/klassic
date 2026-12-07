# G01-G15 status against the production `--gc=generational` path

Date: 2026-10-23; pause-latency update 2026-12-06 (see
[pause-latency-2026-12-06.md](pause-latency-2026-12-06.md)); mutator threads
and weak handles 2026-12-07. Scope of "production path": the opt-in
`--gc=generational` flag (`docs/gc/production-integration-plan.md`,
`docs/gc/concurrent-plan.md`). The spec is
`klassic-generational-zgc-instructions.md` section 1. A capability is marked
**met** only if the production path implements it and a named test passes;
**partial** if a real but narrower form runs; **open** otherwise. Component
work under `gc_codegen/` and `runtime/gc/` that no ordinary program reaches
does not count here (see `capabilities.md` for that inventory).

| ID | Capability | Status | Implementation path | Evidence | Gap |
|---|---|---|---|---|---|
| G01 | Young/Old, age, promotion | partial | Two Young semispaces, Old halves, and a two-survival promotion rule. The direct allocator assigns IDs from per-mutator batches. Young and Old copies preserve the ID through forwarding. | `generational_promotes_long_lived_data_and_collects_old`, `object_identity_survives_young_relocation_promotion_and_full_collection` | Adaptive tenuring and the cross-platform identity workload remain open. |
| G02 | N mutators + GC workers | partial | Direct ELF Linux x86-64 runs managed code concurrently on OS threads. Each mutator owns its RootCells, TLAB and static storage, and shares captured mutable qwords through managed boxes. Loop and function polls rendezvous for GC pauses. A registry gate serializes lifecycle operations and slow allocations. One worker runs concurrently. | `allocating_mutator_can_pause_a_busy_mutator_without_sleep`, `allocating_mutators_bind_separate_young_pages`, `collections_see_the_roots_of_every_thread`, `recursive_spawns_keep_each_activation_capture`, `generational_worker_thread_relocates_concurrently`; `repro/mutator-scaling.sh` | Windows and Mach-O still queue thread bodies. There is one worker, and per-mutator SATB and remembered-set buffers are pending. |
| G03 | Concurrent marking, both generations | partial | `production/mark.rs`: bitmap, worker trace, SATB mark of overwritten refs | `generational_worker_marks_concurrently_and_claims_copies_by_cas`; `satb_prebarrier_marks_the_overwritten_referent`, `without_the_prebarrier_the_same_overwrite_loses_the_object`, `overwriting_null_scalars_or_outside_a_cycle_marks_nothing` (harness) | marking does not drive evacuation (copy is reachability-driven); SATB is only exercised by the machine-code harness, never by a Klassic program; no per-generation marking |
| G04 | Concurrent relocation/compaction | partial | `production/{copy,scan}.rs`: CAS-claimed copies, worker-private to-space, load-barrier relocation and CAS healing. A mutator copy publishes the TLAB top after copying or converting a loser to a filler. Each mutator page has its own relocation scan frontier. Empty-space reclamation is a background job. | `finishing_a_phase_does_not_reclaim_the_evacuated_space_in_a_pause`, `concurrent_heap_capture_stores_survive_relocation` | Allocation and copy pages are semispaces. The final scan uses a bounded object quantum at the Linux rendezvous and resumes concurrent scanning on exhaustion. Page selection by liveness and a measured retirement latency bound remain open. |
| G05 | Generational colored refs + load barrier | partial | raw payload addresses in RootCells with an inline root load barrier (`lib.rs` `load_value_slot`: cell, address, phase flag by `jrcxz`; `root_load` only while a phase is open); `field_load` barrier for from-space ranges | `generational_enums_survive_evacuation`, stress-default `cli_smoke` | no per-generation remap epochs; heap fields hold raw addresses (range rule), not colored refs |
| G06 | Generational store barrier | partial | `production/{fields,remset}.rs`: a shared heap capture is stored through the SATB pre-barrier and registers Old-to-Young slots. The mark lock covers the overwrite when marking is active. | `concurrent_heap_capture_stores_survive_relocation`; `satb_prebarrier_marks_the_overwritten_referent`, `without_the_prebarrier_the_same_overwrite_loses_the_object`, `only_old_to_young_stores_register_and_a_slot_registers_once` | Per-generation color/epoch checks and per-mutator buffers remain open. |
| G07 | Double remembered sets | partial | `production/remset.rs`: two arrays, flip at Young collection start, previous consumed as roots, kept entries re-registered, slot bitmap dedupe, full collection discards both | harness: `entries_flip_survive_while_young_and_are_dropped_when_old_or_dead`, `an_entry_of_a_dead_holder_is_dropped_by_a_complete_mark`, `a_full_collection_discards_both_sets_and_new_stores_use_the_moved_slot`, `stores_racing_with_the_worker_keep_the_sets_bounded_and_the_values_alive`; source level: `remembered_sets_flip_once_per_young_collection`, `remembered_sets_stay_bounded_under_stress_and_full_collections_discard_them` | the flip happens in the pause by the one mutator, so there are no per-mutator buffers or epochs; the previous set is consumed by the relocation scan concurrently with the mutator (`remset::scan_entries`, slot bits cleared by CAS) since 2026-12-06; Old->Old slot remap is not needed (Old moves only in a full collection, which discards the sets); AArch64/Mach-O keeps its own single set |
| G08 | Concurrent root processing | partial | Relocation and mark start publish each Linux mutator's RootCell top at a rendezvous. The worker processes frame roots concurrently. The root load barrier relocates and heals stale cells, and the root SATB barrier records overwritten references until the marker has consumed the snapshot. | `frame_roots_use_the_main_mutators_tls_record`, `collections_see_the_roots_of_every_thread`, `the_relocation_pause_leaves_frame_roots_to_the_load_barrier`, `a_root_cell_that_loses_a_reference_before_the_marker_visits_it_marks_it` | Collection-literal cells are processed in the pauses. AArch64 Mach-O forwards its shadow stack during evacuation. |
| G09 | Old mark vs Young collection | open | full collections are stop-the-world flips; the mutator assists an unfinished mark cycle at allocation (256 objects, last eighth of the semispace) and a cycle a Young collection still overtakes is abandoned, not finished in the pause (2026-12-07) | `a_burst_of_live_data_is_not_relocated_inside_a_pause` (`mark_drains == 0`) | no Old mark preserved across Young cycles |
| G10 | Heap/TLAB/metadata | partial | emitted `alloc_into` TLAB, 2^20 root cells, fixed 64+128 MiB heap | `generational_heap_exhaustion...`-class tests | fixed sizes; no hard/soft max, uncommit or pre-touch; allocation is a direct TLAB bump with shared age records (2026-12-07); a raw-bytes object above 128 KiB is allocated in Old (`generational_allocates_strings_larger_than_a_page_in_old`, `generational_collects_old_when_large_strings_fill_it`), a reference-bearing one is still an error |
| G11 | Exhaustion and progress | partial | a Young copy can promote when its destination is full. Concurrent promoters of the same source recheck forwarding after acquiring the source stripe, before reserving Old bytes. Exhausted Old space is reported as OOM | `generational_survivors_beyond_a_semispace_overflow_into_old`, `generational_live_data_beyond_old_is_an_honest_oom` | mutator allocation assist (one 64-object quantum per allocation while the phase is behind its backlog, promotion of copies made there; `a_burst_of_live_data_is_not_relocated_inside_a_pause`, 2026-12-07) and an allocation stall: a collection that arrives while a phase, its reclamation or a mark is unfinished drains them in lock quanta before its relocation pause, timed as `stalls`/`max_stall_ns`. A finish rendezvous can also contribute to pause time (`work_left_from_the_previous_cycle_is_a_stall_not_a_pause`, 2026-12-07); no relocation reserve, no time-based pacing |
| G12 | Adaptive control, many workers | open | fixed quantum (64), fixed trigger (semispace full); one adaptive rule: the mutator assists relocation only while free to-space is below twice the unscanned backlog plus 8 pages (`worker::unless_behind`, 2026-12-07) | - | no scheduler, one worker (the spec says one worker / fixed age is not G12) |
| G13 | Native boundary | partial | Linux mutators publish a blocked state for sleep, stdin and file I/O. Heap-string output copies into a private stack buffer and keeps a RootCell across each write. Joining and waiting for the registry gate publish blocked states too. | `blocked_stdin_does_not_hold_up_a_collection`, `generational_prints_multi_chunk_heap_strings`, `a_thread_runs_while_the_main_program_sleeps` | Some native output paths still issue raw writes. Public attach/detach, strong handles and scoped pinning remain open on the direct path. |
| G14 | Runtime weak handles | partial | `production/weak.rs` (2026-12-07): a 4096-entry table of raw addresses with generations, not a root; cleared when a validated mark did not reach the referent (either generation) and when a relocation phase finishes without having forwarded it; `weak_get` relocates through `root_load` and marks during a mark cycle. Language surface `weakRef` / `weakGet` / `weakAlive`, type `Weak<a>` | `tests/gc_generational/weak.rs`: `a_referent_that_is_strongly_held_stays_reachable_through_its_handle`, `a_referent_nothing_else_holds_is_cleared_and_the_fallback_answers`, `an_old_referent_is_cleared_by_the_mark_without_a_full_collection`, `handles_stay_exact_while_referents_move_die_and_entries_are_reused`, `a_handle_made_on_one_thread_is_read_on_another`, `a_full_weak_table_is_a_runtime_error` | the table is processed inside the relocation pause and the phase finish (bounded by 4096 entries, not concurrent); fixed capacity; referents are enum values and nominal records only (no strings or collections); no finalizers, no reference queues, no phantom/soft strengths; Linux and Windows x86-64 only (Mach-O emits the table code but nothing was executed there); the evaluator never clears a handle |
| G15 | Backend parity and diagnostics | partial | The direct Linux, Windows and Mach-O paths emit a GC worker. Mach-O uses libSystem pthreads and exposes worker and mark counters. `--gc-log` reports pause and stall time. | `generational_windows_build_matches_the_evaluator_when_runnable`, AArch64 emulator tests for pthread creation failure, `every_pause_is_timed_and_the_histogram_accounts_for_all_of_them` | The Mach-O worker requires a real Apple Silicon run of `aarch64_generational_worker_relocates_while_the_mutator_sleeps`. The full section 11 matrix and integration with all C/LLVM workloads remain open. |

## Counts

Met: 0. Partial: 13 (G01, G02, G03, G04, G05, G06, G07, G08, G10, G11, G13, G14, G15). Open: 2 (G09, G12).

## What this does not claim

Pause latency has been measured on one shared machine (2026-12-06,
[pause-latency-2026-12-06.md](pause-latency-2026-12-06.md)); that is not the
spec section 11 matrix (dedicated machine, three platforms, 10,000-sample
percentiles, throughput and memory baselines). The mutator still pauses for
the flip, for collection-literal cells, and for whatever an earlier phase,
reclamation job or mark cycle left unfinished when the next collection
arrives. The ticket lock remains for pauses, phase finish and the SATB slow
paths (heap fields and frame roots). Throughput under `--gc=generational`
was several times below the legacy collector's and is within about 10-20 %
of it on the three larger latency workloads since 2026-12-07 (same
document). The spec's final completion report
(section 12) cannot be filed until every row is met with a named test and a
measurement.

## SATB is reached only through a machine-code harness (2026-10-23)

`field_store` runs on every `__gc_write`, but those are emitted only by the
enum constructor, which writes into a freshly allocated record whose slots are
null, so the SATB branch that marks a non-null overwritten reference never
executes for a Klassic program (`__gc_write` is a post-typecheck desugar
product; the language has no assignment to a heap field). The language stays
unchanged; instead `crates/klassic-native/src/gc_barrier_harness_tests*`
compiles the real production runtime around a hand-written instruction
sequence and observes mark bits, counters and remembered-set contents (see
`concurrent-plan.md`, "G06/G07 as implemented"). Mutation checks done while
writing it: removing the SATB mark, the slot-bit dedupe, the re-registration
of kept entries, and the full-collection discard each fail a named test.

## Next in order of dependency

1. G06/G03/G07: done to the extent above; remaining are per-mutator buffers,
   epochs and a SATB path reachable from source (needs mutable fields).
2. G05: per-generation colored references in heap fields.
3. G08/G09: concurrent root scan, Old mark across Young cycles.
4. G12: scheduler. G02/G13/G14 have a first real form since 2026-12-07
   (threads under a mutator lock, `sleep` as a blocked state, a weak
   table); what each still lacks is in its row: parallel mutators with
   safepoints, pins and handles for native code, concurrent weak
   processing.
5. G10/G11, then measurement (section 11) and the final audit.
