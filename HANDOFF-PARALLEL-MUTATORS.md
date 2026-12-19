# Claude Code handoff: Generational ZGC (2026-12-08 JST)

## 2026-12-13 continuation

The December 8 handoff below describes the merged baseline. The subsequent
collector work is on `origin/gc/generational-pause-latency` at `9edcb3ad`.
Fetch that branch and use its tip for further collector work. The December 13
commits are pending integration into `main`.

- Young allocation, scanning, and reclamation now resolve logical slots to
  physical page descriptors. Source membership uses the physical page epoch,
  and the root filter covers pages as they bind. Young mark domains follow
  the logical bank at bind time.
- Old relocation can evacuate up to 32 sparse pages, and promotion can use
  reclaimed Old extents. The allocator still has fixed Young and Old
  regions, and Full GC still copies between Old halves.
- The next step toward a shared page pool is to select Young relocation
  destinations from free physical descriptors. Keep bound source pages
  unavailable until relocation, scanning, and reclamation have finished.
  Check that the logical source walks stay within bound slots and that
  recommit and uncommit track the selected physical pages.
- The prototype is available as `0d2d3cee` on
  `origin/codex/gc-young-page-pool`. It maps free Young physical pages into
  the destination bank before the pause and checks live Young field
  referents by allocation epoch. Delayed uncommit still uses fixed banks.
  All 125 Linux barrier tests passed. In the 129-test GC integration
  suite, `dead_old_runs_take_promotions_that_would_have_forced_full_collections`
  hit a runtime invariant once under parallel load. The prototype passed
  all 129 tests on a rerun with 12 test threads. Separately, build
  `tests/gc_generational/old_run_promotions.kl.in` with normal `klassic build`
  using `--gc=generational --gc-log --gc-verify`. In 64 executions per
  revision with up to 12 processes in parallel, both `9edcb3ad` and
  `0d2d3cee` failed once with the same invariant diagnostic before program
  output. The failure predates the prototype. An instrumented copy of
  the baseline ELF identified two checks in 128 further executions:
  `roots::verify_reference` rejected a target missing from the exit
  object's start inventory, and `fields::field_offset` rejected a
  reference's remap color or reserved bits during a slow field load.
  These are two observed failure sites. Their relationship and the
  corrupting operation remain unknown.
  Register captures from 144 further executions confirmed two failures
  at the exit verifier. The holder header and target payload offsets
  were `0x05acdb00 -> 0x052da420` and `0x051605a0 -> 0x04738b30`.
  All four offsets are in the first Old half. Check same-half extent
  reuse and whether the verifier walked dead holders left resident.

### 2026-12-17 exit verifier

The merged baseline also failed once in 96 executions. A runtime snapshot
from the instrumented branch baseline caught the exit verifier during
`OLD_SCAN_STAGE`. The missing target at `0x080c2430` was behind the Old
page cursor at `0x09e60000`. Its holder at `0x09ea4260` was ahead of it.
The walk had removed the target's start before reaching the holder's
page to neutralize dead references.

Commit `3851f414` on `origin/codex/gc-exit-verifier-reclaim` drains pending
reclamation under the existing worker lock before `--gc-verify` walks the
exit heap. The separate invalid-color slow-load failure remains open.
See the [exit verifier CI run][ci-exit-verifier].

The Young page pool and exit verifier fix are combined in `b7b026f3` on
`origin/codex/gc-page-pool-integration`. All 125 Linux barrier tests and all
129 Linux GC integration tests passed locally on that revision, including
the native 1/2/8-mutator acceptance test and the Old extent reuse test.
The [platform matrix][ci-pool-integration] runs separately from the
[Linux C/LLVM acceptance and macOS comparison][ci-pool-dispatch].
The latter passed. On the same hosted Apple Silicon runner, `9edcb3ad`
and `b7b026f3` yielded 48,523 and 42,583 samples respectively. Global
stopped p99.9 was 40.292 and 40.000 us. Maximum time to safepoint fell
from 21.442 to 10.056 ms while maximum allocation stall rose from 88.885
to 159.240 ms. Each revision ran once. The separate macOS native test
and long performance sweep were cancelled and retried on December 19.

The Linux C/LLVM acceptance job passed all six backend and mutator-count
combinations. Each executable run emitted the expected checksums, recorded
18 Young and six Old collection completions, and recorded six Young
collections during Old marking. Every shutdown verifier reported zero
roots, objects, and active mutators.

The Linux x86-64 native CI job passed. Its 1/2/8-mutator artifact recorded
85 Young flips and one standalone Old collection in each run, with no
Full flips. The three runs recorded 54/56/58 Young collections overlapping
Old marking and reported 1/2/8 registered mutators at standalone Old
collection.

The Windows x86-64 acceptance job passed. Its 1/2/8-mutator artifact
recorded 87/89/87 Young flips, including 0/1/0 Full flips, and one
standalone Old collection in each run. It recorded 41/45/50 Young
collections overlapping Old marking. The maximum registered mutator
counts at standalone Old collection were 1/2/8.

The [three-platform performance run][ci-pool-performance] collects longer
traces on the GitHub-hosted Linux, Windows, and macOS runners.
The Linux x86-64 artifact from that run contains 112,548 samples on a
four-logical-CPU runner with five mutators. Global stopped time was
17.757 us at p99.9 and 221.403 us at maximum. Time to safepoint was
143.135 us at p99.9 and 2.391 ms at maximum, and the longest allocation
stall was 32.357 ms. The trace recorded 2,957 Young collections and 2,821
Young collections overlapping Old marking. The separate 1/2/8-mutator
sweep collected 10,360/10,202/10,003 samples with p99.9 stopped times of
17.767/17.416/18.498 us. These measurements characterize a shared CI
runner. Section 11 specifies a dedicated reference machine for qualification.

The Windows x86-64 artifact contains 70,518 samples with five mutators.
Global stopped time was 9.6 us at p99.9 and 62.2 us at maximum. Time to
safepoint was 124.9 us at p99.9 and 1.216 ms at maximum. The longest
allocation stall was 27.313 ms. The 1/2/8-mutator sweep collected
10,616/10,264/10,147 samples with p99.9 stopped times of
13.2/24.1/22.3 us. The eight-mutator run reached 47.253 ms in time to
safepoint on the shared runner.

The Old extent workload still exited with the generic invariant diagnostic
in one of 96 executions of `b7b026f3` at 12-way process parallelism. It
emitted no program output. The next 128 executions of an instrumented
copy completed without reaching a failure branch. The single failure's
site is unknown.

Commit `8d0dc137` on `origin/codex/gc-reference-diagnostics` adds distinct
errors for invalid references in the slow field load and missing targets
in the exit heap verifier. The barrier harness exercises both errors.
An Old extent workload run on this branch hit the slow field load error
under 12-way process parallelism. This confirms the load failure can
still occur after the exit verifier fix. The writer of the invalid word
remains unknown. See the [diagnostics CI run][ci-reference-diagnostics].

The [prototype CI run][ci-prototype] passed Linux, Windows, and macOS.
Canonical acceptance and performance jobs were skipped. The [base branch
CI run][ci-tip] identifies the exact pre-prototype revision.
[The root-filter revision passed hosted CI][ci-root-filter]. Use the native
acceptance and barrier commands below when changing page ownership.
Keep the default-target and performance gates in the capability contract.

[ci-prototype]: https://github.com/klassic/klassic/actions/runs/49089655818
[ci-exit-verifier]: https://github.com/klassic/klassic/actions/runs/50009690401
[ci-pool-integration]: https://github.com/klassic/klassic/actions/runs/50010105297
[ci-pool-dispatch]: https://github.com/klassic/klassic/actions/runs/50010311344
[ci-pool-performance]: https://github.com/klassic/klassic/actions/runs/50010773382
[ci-reference-diagnostics]: https://github.com/klassic/klassic/actions/runs/50013361550
[ci-tip]: https://github.com/klassic/klassic/actions/runs/49089063154
[ci-root-filter]: https://github.com/klassic/klassic/actions/runs/49055729594

## 2026-12-08 merged baseline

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

1. Add a separate Young mark lane with its own bitmap, work queue, root
   snapshot, and remembered-slot scan before relocation. Keep Old's
   Young visitation metadata alive during that lane. Walk bounded root
   and field batches, preserve overwritten Young references through
   SATB, and publish a complete Young cut only after draining producers
   and in-flight work. Reuse the canonical C driver's phase and test
   contracts in `runtime/gc/gc_native_driver.c` and
   `runtime/gc/klassic_gen_old_young_test.c` as references.
2. Validate the new lane on a generated Linux executable with Young
   reachability from Old slots, shared overwrites, promotion, and weak
   lookups during an active Old trace. Keep the live-Young overlap
   fixture in `tests/gc_generational/old_mark_with_live_young.kl` to
   exercise an actual relocation backlog.
3. Continue the contract audit in G01-G15. In particular, the direct
   backend still needs dynamic mark-good colors, broader Old relocation
   sets, bounded Mach-O shadow-root processing, direct heap bounds and
   delayed uncommit, native handles and pins, and the full runtime
   acceptance matrix. The hosted results give a repeatable baseline for
   continuing the performance work.
