# Claude Code handoff: Generational ZGC (2026-12-08 JST)

> **Superseded (2026-12-10).** Kept as history. The current per-row
> status is `docs/gc/g01-g15-status.md` (15 of 15 met) and the section 12
> report, with what is not met, is `docs/gc/completion-report.md`.

Start from `main` after the merge of `gc/generational-pause-latency`.
The runtime described here is commit `56ecc2796cd4870c544f13f6671fd421ed87b88b`.
Read [CLAUDE.md](CLAUDE.md), [AGENTS.md](AGENTS.md), the
[capability contract](klassic-generational-zgc-instructions.md), and the
[G01-G15 status](docs/gc/g01-g15-status.md). Use the current source and CI
as the baseline.

Mutators run in parallel; there is no global interpreter lock. Do not
reintroduce any design that serializes mutators: parallel mutators are a
precondition of this collector, not an optional feature.

## Goal and verified behavior

Finish the Generational ZGC capability contract for normal `klassic build`.
Linux x86-64 is the first acceptance target. Run the same actual executable
with 1, 2, and 8 executing mutators. Verify parallel mutator progress, Young
and Old reclamation, Young reclamation during an Old mark, shared captures,
weak references, and a controlled OOM. Windows x86-64, Apple Silicon,
default-path parity, and performance qualification remain in scope.
The owner has GitHub-hosted runners available for verification.

Ordinary direct builds on Linux x86-64, Windows x86-64, and Apple Silicon
select the generational collector by default. The targets share the emitted
runtime in `crates/klassic-native/src/gc_codegen/production/`. Managed
threads run on separate OS threads with their own RootCells, stacks, and
TLABs. The registry gate covers lifecycle operations and allocator slow
paths. Shared mutable captures are GC-managed boxes. Linux parks at
safepoints on a futex, and Apple Silicon uses a pthread condition variable.

The primary worker and helper can relocate Young referents and indexed
Old referents. Old can move a sparse page while Young TLABs stay active.
Young relocation remaps the Young work of an active Old trace. The
helper can keep scanning Old and publish cross-generation discoveries;
phase close waits for its outstanding batch. After two Young flips in
one trace, a subsequent Young exhaustion with promotion headroom runs a
bounded Old-priority assist before stopping mutators. Ordinary background
marking retains its queue order. Stress-only flips skip that assist.

`production/mark_bits.rs` tags each bitmap word with its semispace's epoch.
A Young flip advances the destination epoch and retains the source and
Old marks. After weak processing, a swept mark can restart in one
rendezvous. The current worker graph trace still shares a SATB snapshot.
An independent Young mark start, termination, and weak cut are open.

## Reproduce and verify

```sh
cargo build
cargo fmt --check
cargo clippy --workspace --all-targets -- -D warnings
cargo test --workspace
cargo test --test gc_generational native_mutator_acceptance_runs_one_two_and_eight
cargo test --test gc_generational native_moves_sparse_old_objects_while_two_mutators_churn
cargo test --test gc_generational a_live_old_tree_is_traced_during_parallel_young_relocation
cargo test --test gc_generational native_allocating_child_reports_oom_for_live_old_data
cargo test -p klassic-native --lib gc_barrier_harness_tests
```

- [CI for the runtime commit](https://github.com/klassic/klassic/actions/runs/47997011671)
  passed all six jobs. Local workspace tests passed 1,027 cases. CI's
  `gc-acceptance-*` artifacts contain the 1/2/8 logs and the focused
  sparse Old and Young helper logs. A separate Linux combined executable
  matched output at all three counts, with one Old-only collection per
  run and zero unmarked copies. The checked-in CI currently exercises
  the isolated Old-only collection in a separate fixture.
- [Linux, Windows, and Apple Silicon load run](https://github.com/klassic/klassic/actions/runs/47997025708)
  passed. Every run completed 2,813 Young collections with zero unmarked
  copies. Inspect `mark_young_overlaps`, `old_fields_traced_during_young`,
  `mark_flip_assists`, and `old_marks_finished_independently`.
- [Same Apple Silicon runner comparison](https://github.com/klassic/klassic/actions/runs/47997025667)
  compares `02ccf3a` with `56ecc27`. The stopped p99.9 was 42.6 us
  before and 44.7 us after; wall times were about 11 seconds per trial.
  The shared runner measurements do not qualify dedicated-host performance.

Dispatch `.github/workflows/ci.yml` with `gc_performance=true` for the
three-platform workload. Supply a full `gc_baseline` SHA for the interleaved
macOS comparison. On Linux, `docs/gc/repro/mutator-scaling.sh` checks the
managed compute result and reports CPU utilization. Use `--gc-log-format=json`
with `--gc-verify` for an executable's collector summary, and add
`--gc-pause-samples` when individual stops and parks are needed.

## Next implementation

Updated 2026-12-10. The items this handoff listed are done: the Young
mark lane (`production/young_lane.rs`), dynamic mark colors, sparse Old
relocation sets, root processing without stack walks in a pause (G08),
direct heap bounds and delayed uncommit, strong handles and scoped pins
(step 4.3), and attach/detach of foreign threads on Linux x86-64
(step 4.4). The scoreboard is `docs/gc/g01-g15-status.md`; what remains
is in `docs/gc/completion-plan.md`:

1. Step 9 final audit: the memory-ordering review is done
   (`docs/gc/memory-ordering-review.md`), the stop-kind table is checked
   by `gc_stop_table_tests`, and the fast-path disassembly tests cover
   x86-64 (Linux FS, Windows TEB) and AArch64. The partial G rows
   (G01-G03, G09, G12-G14) and the section 12 completion report remain.
2. G13 gaps: attach/detach on AArch64 (Linux and Windows x86-64 are done), and a Mach-O harness for the AArch64 runtime.
3. Section 11 latency figures on the development host (the container
   figures are in `docs/gc/latency-report.md`).
