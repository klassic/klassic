# Pause latency of `--gc=generational` (2026-12-06)

This records what was measured, what was wrong, what changed, and what is
still not done. It does not complete any G01-G15 row; the scoreboard is
[g01-g15-status.md](g01-g15-status.md).

## What was wrong

`--gc-log` under `--gc=generational` printed counters but no times, so the
pauses had never been measured. Timing every interval in which the mutator
does collector work (`production/pause.rs`) showed, on the repro programs:

| Pause | Measured before | Cause |
|---|---:|---|
| phase finish | 70-157 ms | the mutator zeroed the whole evacuated semispace in the pause: payload (up to 32 MiB), 168 bytes of mark record per object, forward cells, start bits |
| mark start | 1.2-3.5 ms | the mutator cleared the 1.5 MiB mark bitmap and marked every root cell in the pause |
| relocation | up to 6.5 ms | every entry of the previous remembered set was forwarded (copied) in the pause |
| relocation, 5000 frames deep | 7.9 ms | every live RootCell's referent was copied in the pause, and cells were scanned up to the high-water mark rather than the live top |
| relocation, full collection | 4.0 ms | the 3 MiB remembered-slot bitmap was cleared in the pause |
| after a pause | up to 6.9 ms | the `futex` wake-up of the worker let the woken thread take the mutator's CPU (it was outside the timed interval until it was moved inside) |

## What changed

- **Reclamation is a background job** (`production/reclaim.rs`). `finish`
  only records what to reclaim; the worker zeroes it 64 KiB per lock hold,
  and without a worker (Windows, Mach-O, a failed spawn) allocation quanta
  zero eight bytes per allocated byte. The mark bitmap (when a cycle dirtied
  it) and, after a full collection, the abandoned Old half and its
  remembered-slot bits are part of the same job. The next flip completes
  whatever is left; mark start waits for the job.
- **The previous remembered set is consumed by the relocation scan**
  (`remset::scan_entries`), concurrently with the mutator, slot bits cleared
  by CAS.
- **Frame roots are lazy** (`production/roots.rs`). The relocation pause
  records `[1, cell_sp]`; the scan relocates the referents and heals each
  cell by CAS; `root_load` has a load barrier for cells the scan has not
  reached. Mark start records the same range; the marker visits the cells,
  and a cell that loses a reference before that marks it first
  (`satb_root`). The root entry points no longer go through the generic
  root step (journal entry and a division per store).
- **The mutator makes no system call for the collector.** The worker parks
  with a 1 ms timeout and sees the bumped work sequence; mark start and
  phase finish take the lock only if it is free (`try_lock`) and otherwise
  retry at a later allocation.

## Bugs found on the way

| Bug | Since | Fix |
|---|---|---|
| Worker copies never aged: the shared age-1 record was never initialised, so an object the worker copied stayed Young for ever | M-G6 | `startup.rs` sets the age |
| A relocation-scan heal that lost its CAS to the mutator's load barrier skipped the remembered-set registration (the barrier does not register), so an Old field holding a Young address went unrecorded and its referent was freed. Under `--gc-stress` 11 of 47 torture programs crashed or printed wrong output on free-running runs, none pinned to one CPU | M-G6 (promoted objects); also in the new concurrent remembered-set scan | both paths decide again from the field's current value (`tests/gc_generational/races.rs`) |
| Legacy collector: objects larger than a region always came from the tail of the reservation, so a loop with one large temporary per iteration leaked the 512-region reservation and died with `out of memory` | legacy | `emit_gc_reuse_free_run` takes a contiguous run from the free pool |
| Legacy collector: a live list of 132,000 cells overflowed the 262,144-entry mark worklist (fatal) | legacy | one entry per smallest block in the reservation |
| Codegen, every collector: `1 + length(f(i) + f(i))` added a heap address; the concatenation leaked its operand slots across the enclosing temporary | - | the slots have their own scope |
| Codegen, every collector: a closure returned by a lambda called with constant arguments lost its block-local capture (`f(1)` printed 2 for 21; a heap capture crashed) | - | the call scope's storage is kept when the result captures it |

The last four are covered by `tests/cli_smoke.rs`
(`native_gc_reuses_freed_regions_for_large_objects`,
`native_gc_marks_a_live_list_longer_than_the_former_worklist`,
`native_int_operand_survives_a_heap_string_concat_evaluated_after_it`,
`native_closure_returned_from_a_lambda_keeps_its_block_local_capture`).

## Measurement

Host: AMD Ryzen 9 5900X (24 threads), WSL2 kernel
`6.18.58.1-microsoft-standard-WSL2`, a shared development machine, otherwise
idle. Release compiler; Linux x86-64 executables with the GC worker thread.
`docs/gc/repro/pause-bench.sh 5`: five runs of each workload, every run's
stdout checked against the expected output, `objects == published` and
`unmarked_copied == 0`.

What a sample is: from before the collector lock is requested until after it
is released, for the mark-start pause, the relocation pause and the phase
finish (and, without a worker, each allocation quantum). The clock is a raw
`clock_gettime` system call (about 450 ns each on this host, about half of
which falls inside a sample), so the smallest samples are dominated by the
measurement itself. A relocation performed by the load barrier, and the wait
of an allocation that finds its semispace full while a phase is still open,
are collector work on the mutator too; the first is not a pause and is not
timed, the second is inside the relocation pause's sample.

| Workload | Collections (full) | Pauses | min | mean | max | <= 1 us | <= 10 us | <= 100 us | > 100 us |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-churn` | 560 (0) | 1685 | 640 ns | 1.76 us | 54.3 us | 382 | 1290 | 13 | 0 |
| `latency-deep-stack` (5000 frames) | 70 (0) | 215 | 690 ns | 2.47 us | 12.9 us | 18 | 196 | 1 | 0 |
| `latency-old-pressure` | 465 (10) | 1400 | 620 ns | 2.52 us | 75.9 us | 126 | 1244 | 30 | 0 |
| `promote-long-lived` | 10 (0) | 35 | 730 ns | 1.50 us | 6.7 us | 9 | 26 | 0 | 0 |
| `string-garbage-loop` | 5 (0) | 20 | 710 ns | 1.66 us | 5.9 us | 7 | 13 | 0 | 0 |
| `enum-equality-stress` | 5 (0) | 15 | 820 ns | 1.51 us | 3.6 us | 3 | 12 | 0 | 0 |
| all | 1115 (10) | 3370 | 620 ns | - | 75.9 us | 545 | 2781 | 44 | 0 |

The legacy collector on the same programs (one run each, its own
`max_pause_ns`): 2.4 ms, 1.4 ms, 6.0 ms, 0.12 ms, 0.07 ms, 0.26 ms.

Windows x86-64 (native run of the final PE executables on the same machine;
no GC worker there, so reclamation and relocation are allocation quanta, one
sample each; one run per workload, while the test suite was running on the
machine): `latency-deep-stack` 3.97 million samples, 99.6 % at most 1 us,
largest 126 us, relocation pauses at most 19 us; `latency-old-pressure` 27.3
million samples, 99.4 % at most 1 us, 30 above 1 ms (largest 8.4 ms),
relocation pauses at most 6 us. The quanta above 1 ms were not investigated
(a quantum relocates up to 64 objects, and the machine was busy). The clock
there ticks in 100 ns, so the smallest samples read 0.

## Update 2026-12-07: allocation path, overflow promotion, large strings, Windows worker

A sampling profile of `latency-churn` showed no single hot spot: about 30 %
of the time was the generic component path every allocation took
(`alloc_into`, the root step with its journal entry and division, source
access and deferred publication) and about 25 % the four root entry points.

- **Allocation is a TLAB bump** (`production/alloc.rs`): header (payload
  size, descriptor, shared age record, PUBLISHED) written before the page's
  `allocated_top` moves. Fresh objects share one age-0 mark record and Young
  copies one age-1 record, so there is no 168-byte record, forward cell or
  start bit per object, and the reclamation job has that much less to zero.
- **Root entry points save only what their common path uses**; the slow
  paths (cell reservation, root SATB, load-barrier relocation) save the rest.
- **A Young copy that finds the semispace full is promoted.** Before, a
  collection whose survivors were still being copied when the mutator
  filled to-space died with `live data exceeds a young semispace`, although
  Old had room: an out-of-memory error that depended on how fast the worker
  ran (seen once, under load, with 21 MB live). Old always has one
  semispace of headroom when a Young collection starts, so the overflow
  fits.
- **A raw-bytes object larger than a page is allocated in Old** (up to one
  Old half; a full collection is forced once if it does not fit).
  Reference-bearing objects stay limited to a page.
- **Windows has the GC worker thread** (`CreateThread`; it parks with
  `Sleep(1)`), so reclamation and relocation no longer run in allocation
  quanta there.

Same host and method, `pause-bench.sh 5`, final build:

| Workload | Collections (full) | Pauses | min | mean | max | <= 1 us | <= 10 us | <= 100 us | > 100 us | wall per run | legacy wall |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-churn` | 560 (0) | 1685 | 370 ns | 1.15 us | 19.1 us | 981 | 693 | 11 | 0 | 7.8 s | 3.1 s |
| `latency-deep-stack` | 70 (0) | 215 | 410 ns | 1.16 us | 3.6 us | 106 | 109 | 0 | 0 | 0.75 s | 0.34 s |
| `latency-old-pressure` | 465 (10) | 1400 | 420 ns | 1.21 us | 23.2 us | 757 | 634 | 9 | 0 | 4.8 s | 1.9 s |
| `promote-long-lived` | 10 (0) | 35 | 510 ns | 0.98 us | 2.0 us | 22 | 13 | 0 | 0 | 0.19 s | 0.05 s |
| `string-garbage-loop` | 5 (0) | 20 | 430 ns | 0.99 us | 3.5 us | 15 | 5 | 0 | 0 | 0.11 s | 0.03 s |
| `enum-equality-stress` | 5 (0) | 15 | 570 ns | 0.97 us | 1.6 us | 10 | 5 | 0 | 0 | 0.09 s | 0.02 s |
| all | 1115 (10) | 3370 | 370 ns | - | 23.2 us | 1891 | 1459 | 20 | 0 | | |

Wall time per run was 26 s, 3 s and 18 s for the first three workloads
before this update. The generational executables were built with `--gc-log`
(two clock system calls per pause, a heap walk at exit); the legacy ones too.

Windows x86-64, native, one run each, final PE executables with the worker
thread: `latency-churn` 337 pauses, 298 at most 1 us, largest 2.8 us;
`latency-deep-stack` 42 pauses, largest 5.4 us; `latency-old-pressure` 280
pauses, 278 at most 10 us, one of 224 us. No allocation quanta ran. This
replaces the earlier Windows paragraph.

## What this does not show

- It is one machine, a hypervisor guest, five runs, 3370 samples. The spec's
  section 11 asks for a dedicated machine, three platforms, 10,000-sample
  percentiles, stall, throughput and memory figures. None of that exists.
- **Throughput is still lower than the legacy collector's**, by a factor of
  about 2.5 on the larger workloads (see the update above; it was about 6).
  What is left is the four root entry points, called at every managed
  variable access and scope exit, against the legacy shadow-stack push.
- A collection that arrives while the previous phase, its reclamation job
  or a mark cycle is unfinished completes it inside the pause. None of the
  workloads above allocate fast enough to do that (`mark_drains` stayed 0);
  `--gc-stress` does it at every allocation, by design.
- Collection-literal cells are still forwarded and marked inside the pauses.
- The AArch64/Mach-O port forwards its shadow stack in the pause and was not
  executed for this work (no emulator on the host). Its log prints the pause
  fields.
- The workloads are enum trees and heap strings: the only values that reach
  this heap. Lists, maps, sets and records are not managed objects yet, and
  native `thread` bodies do not run concurrently, so there is one mutator.
- A reference-bearing object larger than one 128 KiB page is still a
  run-time error under `--gc=generational`, and a string larger than one
  64 MiB Old half cannot be allocated.
