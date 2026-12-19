# Claude Code handoff for Generational ZGC

## v0.10.0 release candidate

The release branch combines the main branch handoff with the runtime
through `8d0dc137`. Use this branch for the remaining field load investigation.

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
Old referents. Old can move up to 16 sparse pages in a phase while Young
TLABs stay active.
Young relocation remaps the Young work of an active Old trace. The
helper can keep scanning Old and publish cross-generation discoveries;
phase close waits for its outstanding batch. After two Young flips in
one trace, a subsequent Young exhaustion with promotion headroom runs a
bounded Old-priority assist before stopping mutators. Ordinary background
marking retains its queue order. Stress-only flips skip that assist.

`production/mark_bits.rs` tags each bitmap word with its semispace's epoch.
A Young flip advances the destination epoch and retains the source and
Old marks. Young and Old now have separate logical SATB lanes. Young
captures its own root and remembered-slot cut, and Old scans the Young
boundary for Old referents. See `production/young_lane.rs` and
`production/lane.rs` for the shared worker and cut state.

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
  run and zero unmarked copies. The acceptance test includes the same
  sparse Old prelude on Linux, Windows, and Apple Silicon. It requires an Old-only
  collection and a moved Old object in every run before accepting the
  aggregate counters. The prelude first ages its sparse fixture, then
  splits its allocation burst across the requested mutator count.
  `old_only_mutators_max` verifies the number of registered mutators at
  the opening rendezvous. The CPU probe independently checks simultaneous
  mutator execution.
- The shared sparse Old prelude ran on Windows x86-64 and Apple Silicon
  at each of 1, 2, and 8 mutators. Every run recorded one Old-only
  collection, two moved Old objects, concurrent Old marking across Young
  collections, and zero unmarked copies.
  [Native acceptance artifacts](https://github.com/klassic/klassic/actions/runs/49005363299)
- [Linux, Windows, and Apple Silicon load run](https://github.com/klassic/klassic/actions/runs/47997025708)
  passed. Every run completed 2,813 Young collections with zero unmarked
  copies. Inspect `mark_young_overlaps`, `old_fields_traced_during_young`,
  `mark_flip_assists`, and `old_marks_finished_independently`.
- The default-build OOM test runs one executable per heap size with 1,
  2, and 8 mutators. At each count it checks worker registration before
  allocation starts, the process exit code, and the Old-space OOM diagnostic.
- Direct weak loads publish into a registered empty RootCell. The emitted
  runtime harness verifies that this root alone retains and relocates a
  Young referent while the Old mark stays active. Explicit release
  recycles the weak entry and preserves already published strong roots.
  A second managed mutator also exercises load during release and
  verifies that the stale handle stays invalid after the slot is reused.
  That mutator's output cell is the only strong root during a real Young
  relocation, and still holds the original payload after weak slot reuse.
  Weak creation also accepts a registered source RootCell and heals its
  referent before publication, including during an open relocation.
  Linux CI runs the emitted-runtime barrier harness alongside the CLI tests.
- The uncommit tests exercise idle intervals followed by renewed allocation.
  `young_recommitted_pages` and `old_recommitted_pages` identify the
  generation that actually recommitted pages during reuse.
  The minimum-heap probe uses the startup idle halves and verifies the
  floor to one GC page. On return from sleep, standard input on x86-64,
  or a whole-descriptor read on Mach-O, a mutator can finish relocation
  if the worker has completed its scan. This allows reclamation and
  uncommit without a subsequent allocation. Builds with the mutator
  registry can also finish from the primary worker while every
  registered mutator is blocked. The worker tries the registry gate
  without waiting, publishes and fences a pause request, and checks
  all running words before using the TLS-free scan and retirement path.
  A harness checks that the phase has closed before the blocked
  mutator enters managed execution again. The host integration test
  builds a Klassic program with `--gc-stress --gc-verify` and checks
  that the GC summary reports a nonzero `worker_finished_phases`.
- [Same Apple Silicon runner comparison](https://github.com/klassic/klassic/actions/runs/47997025667)
  compares `02ccf3a` with `56ecc27`. The stopped p99.9 was 42.6 us
  before and 44.7 us after; wall times were about 11 seconds per trial.
  The shared runner measurements do not qualify dedicated-host performance.
- The December 13 hosted load passed on Linux, Windows, and Apple Silicon.
  Each trial recorded 2,866 to 2,975 Young collections and zero unmarked
  copies. Stopped p99.9 was 20.7 us on Linux, 31.2 us on Windows, and 56.6 us
  on Apple Silicon. [Hosted reports](https://github.com/klassic/klassic/actions/runs/49003254923)

Dispatch `.github/workflows/ci.yml` with `gc_performance=true` for the
three-platform workload. Supply a full `gc_baseline` SHA for the interleaved
macOS comparison. Native CI uses `docs/gc/repro/mutator-scaling.py` to run
one compute executable with 1, 2, and 8 mutators on each host. The probe
checks the output and absence of collection or marking, then compares
process user CPU time with elapsed time. Use `--gc-log-format=json`
with `--gc-verify` for an executable's collector summary, and add
`--gc-pause-samples` when individual stops and parks are needed.

## Next implementation

1. Complete the runtime acceptance matrix. Keep the Linux 1/2/8 fixture
   and extend coverage of weak lookups and controlled OOM under active
   concurrent traces. Verify the corresponding default builds natively
   on Windows and Apple Silicon.
2. Continue the G01-G15 audit. The direct collector still uses a fixed
   Young/Old partition. Adaptive generation sizing, foreign-thread
   support across targets, and dedicated-host performance qualification
   remain open. The registered-mutator strong handle
   leaves now create from a RootCell, load into an empty RootCell,
   and release with SATB publication. The shared table is scanned by
   the same budgeted cursors as mutator roots. It grows within reserved
   storage for 4096 entries and rejects stale handle generations.
   The Linux harness also drops the creator's root, relocates the
   referent, and checks that a second mutator can load the moved
   object and release the sole handle.
   The sparse Old relocation selector now consults per-page pin counts
   both during candidate discovery and when opening the set. The
   harness seeds a pin at each point and verifies that the protected
   page stays put while its two neighbors move. Old reclamation skips
   pinned pages during discard and stops forming runs at those pages.
   Large extent preparation checks the header page's count before
   zeroing or publishing the extent for reuse. The registered-mutator
   Old pin leaves count the complete object footprint under the
   collector lock. The caller keeps the source RootCell alive and
   runs no managed allocation in the scope. Full collection waits for
   Old pins before stopping mutators. While waiting, it publishes its
   blocked state and yields the registry gate, then rechecks pending
   work after acquiring it again. A two-mutator harness opens a Young
   collection during the wait, releases the pin, then checks the Full
   collection completes. Young pins also count the object's pages and
   defer the Young semispace flip outside its stop. Old-only moves may
   still proceed. The Linux, Windows, and macOS heap-string writers
   pin Young and Old strings for each write of up to 64 KiB to a regular
   file and release the pin before handling the result. Other
   descriptors use their rooted native-buffer paths.
   The Linux x86-64 direct runtime has internal attach/detach leaves
   for existing OS threads. The caller supplies its stack floor, uses
   runtime leaves during attachment, and returns to native TLS on
   detach. The raw-clone harness allocates, observes a relocated
   RootCell, detaches with the root live, and checks the restored FS
   base. Native library calls that require the caller's TLS and
   arbitrary generated-language entry points are outside this bracket.
   Windows x86-64 also exposes internal attach/detach leaves for
   GC runtime calls. A native CreateThread probe allocates, observes
   relocation through a RootCell, and verifies that detach clears the
   Klassic TLS slot. On arm64 Mach-O the caller saves its native x28,
   uses the returned mutator record as x28 for runtime calls, detaches,
   then restores x28 before returning to native code. The macOS pthread
   probe exercises root relocation and retirement on the native runner.
   The last validated Young cut reports `young_cut_age_0_bytes`
   through `young_cut_age_4_bytes`. These are the footprints found by
   the trace, grouped by source age. Objects allocated black during
   the trace are included in `young_cut_allocated_bytes`. Tenuring
   keeps as many younger cohorts as fit in the copy budget, after
   reserving room for post-snapshot allocations. The selected source
   age threshold (1 through 4) is reported as `young_promotion_age`.
   Fallback flips without a validated cut use Old occupancy; copy-time
   checks enforce the actual reserve in either case.
   Normal worker builds now sample `young_cycle_ewma_ns` from Young or
   Full flip through relocation close and compute
   `young_allocation_ewma_bytes_per_ms` from pages bound at the mutator
   frontier per flip interval, including unused tails. Worker copies
   occupy space at the other frontier and reduce the remaining capacity.
   `young_early_free_bytes` records the free bytes at the last predicted flip.
   With a soft max, the director subtracts the Old frontier span from
   the shared target to derive `young_soft_target_bytes`. The Young
   target is bounded by half and all of its semispace. In the other
   direction, occupied Young pages can advance an Old mark when the
   combined footprint reaches the soft max. These are scheduling
   targets within the statically partitioned heap.
   Direct builds can set `--gc-assume-live-bytes`,
   `--gc-assume-young-bytes-per-ms`, and
   `--gc-assume-allocation-bytes-per-ms`. The live bound applies to the
   traced footprint of each validated generation and to the combined
   source-object footprint evacuated by a Full collection. The Full
   sample counts forwarding winners from both generations and excludes
   fresh to-space allocations. The total allocation
   rate samples the managed allocation counter at Young flips and Old
   validation, including direct Old allocations and excluding GC copies.
   The Young refill rate instead measures page demand. GC logging reports the
   violation count and latest offending samples. JSON logging also emits
   one aggregate `assumption_violation` event at exit if a bound was exceeded.
   Direct JSON logs begin with the summary and include buffered
   `cycle` records at exit. Schema version 1 identifies each relocation
   by `cycle_id`, reports `timestamp_ns` on the monotonic clock, and uses
   generation values 0 (Young), 1 (Old-only), and 2 (Full). Phase 0 opens
   the relocation and phase 1 closes it. The summary reports any records
   beyond the 8192-entry buffer as `cycle_events_dropped`.
   The canonical C/LLVM adapter emits the same version 1 relocation
   records as the transitions occur. Its startup and verification records
   remain available.
   Direct builds can combine `--gc=generational --gc-poison --gc-stress
   --gc-verify`. Poison mode marks all remap colors slow, including in
   settled phases. CI runs the executable test on each direct backend,
   the deterministic schedule model, and the C GC suite in separate
   ASan+UBSan and TSan jobs.
   The director checks the prediction when binding a new mutator page
   in the final eighth of Young. It can open a Young flip before
   exhaustion if the previous phase and the Young trace are ready and
   the Old frontier has a semispace of headroom. The summary reports
   `young_early_collections`. Three Linux `latency-churn.kl` runs
   matched expected output, with 114-115 early flips out of 116-117
   collections and no unmarked copies. The generation partition is fixed.
   A build with GC workers slices the relocation closing pass and weak
   table sweep even when the program uses a single mutator. The macOS
   recursion-depth timing test reports per-phase maxima on failure.
3. Improve Old-mark scheduling for back-to-back live bursts. The
   `old_run_promotions.kl.in` test drives Young allocation after each
   previous Old tree becomes unreachable and verifies that the resulting
   runs take promotions. The original `latency-stall-burst.kl` remains
   the workload for measuring the policy on back-to-back bursts.
   Old-mark pressure includes traffic into reused extents
   (`old_reused_bytes`) and promotion windows below the bump frontier.
   The emitted runtime harness verifies that reusing an extent crosses the
   Old watermark and starts a mark while the frontier stays fixed.
   Full flip counts now identify the deciding condition in the GC summary.
   On the Linux back-to-back burst, all 11 Full flips were attributed to
   the conservative promotion bound. Relocation can still copy an unmarked
   object, so any future tighter bound needs to account for that path.
   The pre-stall estimate now excludes retired mutators' TLABs, whose
   occupied bytes were already counted on close. Before the collection
   pause, the allocator can trim successive prepared tail extents until
   the promotion estimate fits or there is no further extent to trim.
   During the stall, the collector checks prepared promotion windows under
   its lock before deciding whether it needs to finish an Old trace.
   When promotion needs a window to fit, the stall and flip both choose
   the largest eligible prepared run from the bounded extent pool.
   When the Old frontier leaves less than a Young semispace of headroom,
   the allocator also requests an Old mark in the next Young interval
   even if the regular Old byte watermark has yet to be crossed. This
   extra trigger is limited to one start per interval. Four local Linux
   runs of the back-to-back burst recorded 2, 4, 2, and 2 Full collections
   and zero unmarked copies.
   An interleaved local Linux comparison of `2672bbf4` and `57c718cd`
   used the same verified workload, four trials per build. Full flips fell
   from 8-11 to 1-3 and Old runs rose from 0-3 to 8-10. Wall times were
   1.53-1.63 s for both. Peak Young allocation stall ranged from 24.6-36.8
   ms before and 30.3-41.3 ms after. Every run matched the expected output
   with zero unmarked copies.
