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
| G01 | Young/Old, age, promotion | partial | `production/{collect,enums}.rs`: two Young semispaces, Old halves, age in `MarkRecord`, promotion on second survival (worker copies share one age-1 record, initialised at startup since 2026-12-06; before that they never aged) | `generational_promotes_long_lived_data_and_collects_old` (its roots are copied by the worker now, so it fails without that fix) | age is a fixed 2-survival rule; identity (`object_id`) is not preserved across moves |
| G02 | N mutators + GC workers | partial | `production/worker.rs`: one clone()d worker thread; `production/threads.rs` + `lib.rs` `emit_generational_thread_leaves` (Linux x86-64, 2026-12-07): `thread(...)` starts an OS thread with its own machine stack and RootCell array, up to 63 besides the main one; the relocation scan and the marker walk every thread's cells | `generational_worker_thread_relocates_concurrently` (+50 plain/50 stress/20 one-CPU runs); `tests/gc_generational/threads.rs`: `collections_see_the_roots_of_every_thread` (seven mutators, three levels of spawning, nine runs across plain/stress/log), `allocating_threads_agree_with_the_evaluator`, `captured_mutable_variables_are_shared_both_ways`, `nested_threads_share_along_the_chain_of_spawners`, `thread_records_are_reused_and_the_limit_is_reported` | mutators do not run in parallel: one holds the mutator lock (a ticket lock) and gives it up only at `sleep`, at its end and at the main program's join, so there is no preemption, no safepoint poll and no per-mutator TLAB or barrier buffer; one worker; Windows and Mach-O still queue thread bodies (Mach-O has no worker either); a recursive function that starts a thread is rejected at build time |
| G03 | Concurrent marking, both generations | partial | `production/mark.rs`: bitmap, worker trace, SATB mark of overwritten refs | `generational_worker_marks_concurrently_and_claims_copies_by_cas`; `satb_prebarrier_marks_the_overwritten_referent`, `without_the_prebarrier_the_same_overwrite_loses_the_object`, `overwriting_null_scalars_or_outside_a_cycle_marks_nothing` (harness) | marking does not drive evacuation (copy is reachability-driven); SATB is only exercised by the machine-code harness, never by a Klassic program; no per-generation marking |
| G04 | Concurrent relocation/compaction | partial | `production/{copy,scan}.rs`: CAS-claimed copies, worker-private to-space, load-barrier relocation + heal | same test; race loops 120/120 correct | pages are semispaces, not selected by liveness; the mark-start and relocation pauses remain but hold no heap-, remembered-set- or stack-proportional work (reclaiming from-space is a background job, `production/reclaim.rs`; `finishing_a_phase_does_not_reclaim_the_evacuated_space_in_a_pause`); a collection that arrives while a phase or its reclamation is still open finishes it synchronously; copy loser path lightly tested |
| G05 | Generational colored refs + load barrier | partial | raw payload addresses in RootCells with an inline root load barrier (`lib.rs` `load_value_slot`: cell, address, phase flag by `jrcxz`; `root_load` only while a phase is open); `field_load` barrier for from-space ranges | `generational_enums_survive_evacuation`, stress-default `cli_smoke` | no per-generation remap epochs; heap fields hold raw addresses (range rule), not colored refs |
| G06 | Generational store barrier | partial | `field_store` marks the overwritten value (SATB) and remembers Old->Young slots (`production/{enums,remset}.rs`) | harness: `satb_prebarrier_marks_the_overwritten_referent` (+ negative control `without_the_prebarrier...`), `only_old_to_young_stores_register_and_a_slot_registers_once` (Old<-Young registers; null, non-heap word, Old referent, Young holder do not); `generational_promotes_long_lived_data_and_collects_old` | tested only through a hand-written harness program, not Klassic source; no color/epoch check; no per-mutator buffers |
| G07 | Double remembered sets | partial | `production/remset.rs`: two arrays, flip at Young collection start, previous consumed as roots, kept entries re-registered, slot bitmap dedupe, full collection discards both | harness: `entries_flip_survive_while_young_and_are_dropped_when_old_or_dead`, `an_entry_of_a_dead_holder_is_dropped_by_a_complete_mark`, `a_full_collection_discards_both_sets_and_new_stores_use_the_moved_slot`, `stores_racing_with_the_worker_keep_the_sets_bounded_and_the_values_alive`; source level: `remembered_sets_flip_once_per_young_collection`, `remembered_sets_stay_bounded_under_stress_and_full_collections_discard_them` | the flip happens in the pause by the one mutator, so there are no per-mutator buffers or epochs; the previous set is consumed by the relocation scan concurrently with the mutator (`remset::scan_entries`, slot bits cleared by CAS) since 2026-12-06; Old->Old slot remap is not needed (Old moves only in a full collection, which discards the sets); AArch64/Mach-O keeps its own single set |
| G08 | Concurrent root processing | partial | `production/roots.rs`: the relocation pause records the live RootCells and the scan relocates their referents concurrently (CAS heal), with a root load barrier in `root_load` for cells it has not reached; `production/mark.rs`: the marker takes the root snapshot cell by cell and a cell that loses a reference first marks it (`satb_root`) | harness `gc_barrier_harness_tests::roots`: `the_relocation_pause_leaves_frame_roots_to_the_load_barrier`, `the_relocation_scan_moves_a_root_the_mutator_never_reads`, `a_root_cell_that_loses_a_reference_before_the_marker_visits_it_marks_it`; source level `a_deep_stack_does_not_stretch_pauses_and_its_roots_are_relocated_lazily`, `lazily_relocated_frame_roots_survive_a_collection_at_every_allocation` | collection-literal cells are still forwarded and marked inside the pauses (a static count); frames are one thread; the AArch64/Mach-O port keeps its shadow stack and forwards it in the pause; a root snapshot the worker has not finished when the next collection arrives is completed in that pause |
| G09 | Old mark vs Young collection | open | full collections are stop-the-world flips; the mutator assists an unfinished mark cycle at allocation (256 objects, last eighth of the semispace) and a cycle a Young collection still overtakes is abandoned, not finished in the pause (2026-12-07) | `a_burst_of_live_data_is_not_relocated_inside_a_pause` (`mark_drains == 0`) | no Old mark preserved across Young cycles |
| G10 | Heap/TLAB/metadata | partial | emitted `alloc_into` TLAB, 2^20 root cells, fixed 64+128 MiB heap | `generational_heap_exhaustion...`-class tests | fixed sizes; no hard/soft max, uncommit or pre-touch; allocation is a direct TLAB bump with shared age records (2026-12-07); a raw-bytes object above 128 KiB is allocated in Old (`generational_allocates_strings_larger_than_a_page_in_old`, `generational_collects_old_when_large_strings_fill_it`), a reference-bearing one is still an error |
| G11 | Exhaustion and progress | partial | a Young copy that finds the semispace full is promoted, so relocation cannot fail because the mutator allocated faster than the worker copied; honest OOM when live data exceeds Young plus an Old half | `generational_survivors_beyond_a_semispace_overflow_into_old`, `generational_live_data_beyond_old_is_an_honest_oom` | mutator allocation assist (one 64-object quantum per allocation while the phase is behind its backlog, promotion of copies made there; `a_burst_of_live_data_is_not_relocated_inside_a_pause`, 2026-12-07) but no time-bounded stall or pacing policy: a collection that arrives while a phase is open finishes it in the pause |
| G12 | Adaptive control, many workers | open | fixed quantum (64), fixed trigger (semispace full); one adaptive rule: the mutator assists relocation only while free to-space is below twice the unscanned backlog plus 8 pages (`worker::unless_behind`, 2026-12-07) | - | no scheduler, one worker (the spec says one worker / fixed age is not G12) |
| G13 | Native boundary | partial | print path copies out of the heap; a thread attaches (a record with its roots, `spawn`) and detaches (`exit` clears its cells and frees the record); `sleep` is a blocked state: the thread saves its root top, releases the mutator lock around the system call and takes a new ticket after it, and collections proceed meanwhile with its roots scanned (2026-12-07) | `generational_prints_multi_chunk_heap_strings`; `a_thread_runs_while_the_main_program_sleeps`, `collections_see_the_roots_of_every_thread` (collections run while other threads are blocked in `sleep`) | `sleep` is the only blocking call bracketed (reads of standard input and child processes hold the lock); no handles and no scoped pin: nothing hands a heap address to native code across a block |
| G14 | Runtime weak handles | partial | `production/weak.rs` (2026-12-07): a 4096-entry table of raw addresses with generations, not a root; cleared when a validated mark did not reach the referent (either generation) and when a relocation phase finishes without having forwarded it; `weak_get` relocates through `root_load` and marks during a mark cycle. Language surface `weakRef` / `weakGet` / `weakAlive`, type `Weak<a>` | `tests/gc_generational/weak.rs`: `a_referent_that_is_strongly_held_stays_reachable_through_its_handle`, `a_referent_nothing_else_holds_is_cleared_and_the_fallback_answers`, `an_old_referent_is_cleared_by_the_mark_without_a_full_collection`, `handles_stay_exact_while_referents_move_die_and_entries_are_reused`, `a_handle_made_on_one_thread_is_read_on_another`, `a_full_weak_table_is_a_runtime_error` | the table is processed inside the relocation pause and the phase finish (bounded by 4096 entries, not concurrent); fixed capacity; referents are enum values and nominal records only (no strings or collections); no finalizers, no reference queues, no phantom/soft strengths; Linux and Windows x86-64 only (Mach-O emits the table code but nothing was executed there); the evaluator never clears a handle |
| G15 | Backend parity and diagnostics | partial | Linux x86-64, Windows x86-64, AArch64 Mach-O (single-thread, no worker); `--gc-log` times every pause (`production/pause.rs`: count, min, max, total, decade histogram, per-kind maxima) | `generational_windows_build_matches_the_evaluator_when_runnable`, AArch64 emulator tests, `every_pause_is_timed_and_the_histogram_accounts_for_all_of_them` | C and LLVM backends unsupported; no real-hardware arm64; latency measured on one shared x86-64 machine only (Linux and native Windows), not the spec section 11 matrix; the Mach-O log prints the pause fields but they were not executed here |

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
