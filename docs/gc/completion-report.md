# Completion report (section 12, completion plan Step 9)

Date: 2026-12-10, latency qualification 2026-12-11. Branch `main-q4fbkd`. This report covers the direct
generational collector (`crates/klassic-native/src/gc_codegen/production/`)
in the mandated layout: a Young semispace pair, two Old halves, the
`page_help` range claims and the Cheney relocation scan.

**Status in one line.** Every contract row G01-G15 is met in the sense of
`g01-g15-status.md` (an implementation path, named tests and passing
runs). The section 11 latency qualification ran on the reference
machine at `f3d1589`: the global stop and time to safepoint both meet
p99.9 <= 1 ms in every cell that runs, each with at least 10,000 stops.
The reference machine is the session's 4-CPU Linux container, which the
owner named on 2026-12-11 in place of the development host (owner
decision 2 as amended). Section 11 asks for dedicated machines; this one
is shared, which raises time to safepoint and park, not the stop, and
the pass target holds on it all the same. Because section 11 asks for
dedicated machines, this report does not call the result a full release:
it is "functionally implemented, global-stop target met on the
owner-named shared reference host"; a run on a dedicated host remains
the last step to a full release.

## Checklist

| Section 12 item | State | Evidence |
|---|---|---|
| G01-G15 each have an implementation path, test names and results | done | `g01-g15-status.md`: 15 met, 0 partial, 0 open. Each row names its files and tests. |
| The default direct ELF/PE/Mach-O build uses the generational collector | done | `g01-g15-status.md` (header); `--gc=legacy` selects the old collector. CI `test`, `test-windows`, `test-macos` run the generational suites on all three. |
| Young-only, Old cycle and Old-mark/Young overlap are shown running | done | `native_mutator_acceptance_runs_one_two_and_eight` asserts `young_marks_completed > 0`, `old_marks_finished_independently > 0` and `mark_young_overlaps > 0` with 1, 2 and 8 mutators, plus mutator allocation while relocation phases are open and Old marks run (`alloc_pages_phase_open`, `alloc_pages_mark_active`). |
| Races of store / promotion / remset flip / weak load / move | done | `tests/gc_generational/races.rs`; harness tests in `crates/klassic-native/src/gc_barrier_harness_tests/` (`store_fast.rs`, `remset_lease.rs`, `attach.rs`, `reloc_set.rs`); `gc_barrier_harness_tests::reloc_set::a_page_claimer_moves_sparse_sources_during_a_young_flip`. |
| No O(heap / roots / residual graph) work in stops | done | `pause-bound-argument.md` (structural argument, no open hole); `gc_stop_table_tests::every_stop_is_in_the_stop_kind_table`; flatness tables in `latency-report.md` (Step 8b). |
| Memory-ordering review of C, LLVM, x86 and ARM | done | `memory-ordering-review.md`, two rounds by a reviewer given only the code; every finding fixed or documented. |
| Allocation / relocation / metadata OOM and large-run reuse | done | `generational_live_data_beyond_old_is_an_honest_oom`, `tests/gc_generational/reserve.rs`, `gc_barrier_harness_tests::reserve::a_full_remembered_set_is_an_honest_metadata_oom`, `free_runs::large_object_churn_reuses_runs_below_max`. |
| Required sanitizer / verifier / cross-exec not skipped | done | CI runs the C runtime under ASan+UBSan and TSan, `--gc-verify` in the generational suites, and `cross-exec-windows` / `cross-exec-macos`. No test is skipped or quarantined; a cancelled hosted job is re-run, not ignored. |
| Latency / stall / throughput / memory and environment recorded | done | `latency-report.md` (section 11 matrix on the reference container, hosted runners on all three platforms, throughput against `--gc=legacy`); MMU and stalls in `pause-bound-argument.md` 8.4. |
| Old backend descriptions and completion claims updated | done | `HANDOFF-GENERATIONAL-ZGC.md` and `capabilities.md` carry dated supersession notes pointing to the status table and this report. |

## Commits of this round

From `9ef18e7` to the head of `main-q4fbkd`, among others:

- `5f823df` an Old mark completes from the seventh Young flip; `95a146f` also under `--gc-stress` (G09).
- `d433bf6`, `44ee926` scanner threads on Windows and Apple Silicon (G02, G12).
- `dad79e7` a Young flip returns to concurrent marking on late SATB work (G03).
- `479d108` page claimers help a Young flip that moves sparse Old pages (G02).
- `0d8edd9` allocation stalls report their waits for the collector lock.
- `c5872ab` mutator allocation is counted during background phases (G02).
- `34cc863` the Young capacity adapts to the soft max (G12).

## Commands and counts

Run on the 4-CPU Linux x86-64 container, release build, at `34cc863`:

| Command | Result |
|---|---|
| `cargo fmt --check` | ok |
| `cargo clippy --all-targets --all-features -- -D warnings` | ok |
| `cargo test --release -p klassic-native --lib` | 198 passed |
| `cargo test --release --test gc_generational` (twice) | 135 passed each (one run of an earlier build hit the known rare `reserve::a_full_relocation_past_old_capacity_finishes_in_the_reserve` failure; it passed on the repeat) |
| `cargo test --release --test gc_differential` | 2 passed |
| `cargo test --release --test cli_smoke` | 518 passed |
| `cargo test --release --test sample_programs` | 7 passed |
| `cargo test --release --test language_regressions` | 47 passed |

CI (GitHub-hosted): `c5872ab` passed `test`, `test-windows`, `test-macos`,
`gc-matrix`, `cross-build` and `cross-exec-windows`; its `cross-exec-macos`
job was cancelled without a runner and re-run.

## Backend matrix

| Target | Collector | Mutators | Scanners | Notes |
|---|---|---|---|---|
| Linux x86-64 ELF | generational (default) | OS threads | up to 2, from 4 CPUs (affinity mask) | section 11 matrix on the reference container |
| Windows x86-64 PE | generational (default) | OS threads | up to 2, from 4 CPUs (process affinity) | scanners park in `WaitOnAddress`; figures from hosted runners (decision 2 as amended) |
| macOS AArch64 Mach-O | generational (default) | OS threads | up to 2, from 4 online CPUs | figures from hosted runners only (owner decision 2) |
| `--backend c`, `--backend llvm` | C runtime collector (`runtime/gc/`) | - | - | outside this contract's direct path |

## Performance

The figures are in `latency-report.md`; in short:

- Global stop p99.9: 22-35 us in every reference cell (matrix at
  `f3d1589`); 22.8 / 23.5 / 24.3 us on the Linux / Windows / Apple Silicon
  hosted runners. One stop in the reference matrix exceeded 1 ms (1.56 ms,
  in `h32M-l15`).
- Time to safepoint p99.9: 48-946 us in every reference cell (the earlier
  matrix at `fb47a1f` missed 1 ms in eight cells); its maximum still
  exceeds 1 ms in most cells, and the worst mutator's park p99.9 exceeds
  1 ms in five cells. Every cell has at least 10,000 stops.
- Stop p99.9 is flat against heap (31 / 30 / 29 us), live size and stack
  depth (Step 8b); within the headroom the steady MMU at 10 ms is 0.92 or
  more (Step 8c, `pause-bound-argument.md` 8.4).
- Allocation stalls: up to 128 ms in the high-occupancy cells; of a stall,
  the wait for the collector lock is 4-6% (`stall_lock_waits`), the rest is
  the stalled mutator's copying.
- Throughput against `--gc=legacy` (single mutator): 3.1x faster on string
  churn, 1.4x on a deep stack, 0.85x on enum allocation, 0.68x with a large
  live set; more CPU and resident memory in every case.
- With `--gc-soft-max=40 MiB` and `--gc-uncommit-delay-ms=50`, the peak
  resident size of `latency-churn` / `latency-old-pressure` falls from about
  99 MB to 76-79 MB.

## Not met

- **Park p99.9** of the worst mutator above 1 ms in five reference cells
  (reported, as section 11 asks; the pass target is the global stop).
- **Dedicated reference machine.** The qualification ran on a shared
  4-CPU container that the owner named in place of the development host;
  a dedicated host with more CPUs than threads has not been measured.
- **Limits recorded in the status rows**: the primary worker's Cheney scan
  steps take the collector lock; an Old-only phase is scanned by the
  primary alone; Young relocation is the Cheney evacuation; the generations
  are the mandated fixed layout, not the shared page pool of section 7, and
  the Young capacity adapts only under a soft max.
