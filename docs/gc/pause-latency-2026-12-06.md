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
- **The root load barrier is inline** (`lib.rs` `load_value_slot`): a
  RootCell holds the raw payload address, so a managed variable read is the
  cell pointer, the address, and a test of the phase flag with `jrcxz`
  (which leaves the flags alone, as the `mov` it replaces did); only while a
  relocation phase is open does it call `root_load`. A store is two moves
  unless a mark cycle is still taking its root snapshot. Before, every read
  and write was `pushfq`, a call into a routine that saved ten registers
  and decoded or encoded reference bits, and `popfq`.
- **Scope entry and exit** (`root_adopt`, `root_pop`) work on a cached
  top-of-stack cell pointer and limit instead of an index and two
  indirections through the root segment.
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
- **Windows has the GC worker thread** (`CreateThread`), so reclamation and
  relocation no longer run in allocation quanta there. `Sleep(1)` really
  sleeps about 15 ms, as long as a whole collection cycle of a fast
  program, so the worker stays awake (watching the work sequence) for some
  tens of milliseconds after its last work and only then sleeps.

Same host and method, `pause-bench.sh 5`, final build:

| Workload | Collections (full) | Pauses | min | mean | max | <= 1 us | <= 10 us | <= 100 us | > 100 us | wall per run | legacy wall |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-churn` | 560 (0) | 1685 | 410 ns | 0.99 us | 18.3 us | 1162 | 515 | 8 | 0 | 3.4 s | 3.1 s |
| `latency-deep-stack` | 70 (0) | 215 | 420 ns | 1.26 us | 3.5 us | 95 | 120 | 0 | 0 | 0.37 s | 0.35 s |
| `latency-old-pressure` | 465 (10) | 1400 | 420 ns | 1.23 us | 30.9 us | 761 | 627 | 12 | 0 | 2.3 s | 1.9 s |
| `promote-long-lived` | 10 (0) | 35 | 450 ns | 0.86 us | 2.2 us | 25 | 10 | 0 | 0 | 0.11 s | 0.05 s |
| `string-garbage-loop` | 5 (0) | 20 | 470 ns | 0.91 us | 1.7 us | 15 | 5 | 0 | 0 | 0.07 s | 0.03 s |
| `enum-equality-stress` | 5 (0) | 15 | 550 ns | 1.13 us | 2.0 us | 8 | 7 | 0 | 0 | 0.07 s | 0.02 s |
| all | 1115 (10) | 3370 | 410 ns | - | 30.9 us | 2066 | 1284 | 20 | 0 | | |

Wall time per run was 26 s, 3 s and 18 s for the first three workloads
before this update. The generational executables were built with `--gc-log`
(two clock system calls per pause, a heap walk at exit); the legacy ones too.
The three short programs are dominated by start-up (the runtime maps and
touches its tables).

Windows x86-64, native, three runs each of the final PE executables with the
worker thread: `latency-churn` 337 pauses per run, 320-328 at most 1 us,
largest 3.8 us, 3.2-3.3 s (legacy 3.3 s); `latency-deep-stack` 43 pauses,
largest 13.4 us; `latency-old-pressure` 280 pauses, largest 6.2 us, 2.2-2.3 s
(legacy 2.3 s). No pause above 100 us, no allocation quanta, `mark_drains`
0. This replaces the earlier Windows paragraph.

## Update 2026-12-07 (latest): allocation assist, no phase completed in a pause

A program that makes a large amount of live data in one go (the new
`latency-live-burst`: a tree of half a million nodes, then string churn)
showed what the limitation above meant: the first collection found a whole
semispace alive, the mutator filled the next one before the worker had
relocated the first, and the following relocation pause completed the phase
itself. That one pause was 44-71 ms on this host (in-pause phase finish
12-23 ms, reclamation 5-8 ms, the rest the remaining mark).

Three changes:

- **Allocation assist.** While a phase is open and less than half of
  to-space is free, every allocation that leaves the TLAB runs one bounded
  relocation quantum (64 objects) under the collector lock and, when that
  ends the phase, finishes it. Below a quarter it also takes a paced step
  of the reclamation job. Each assist is timed as a quantum pause.
- **Early promotion.** A Young copy made while less than half of to-space
  is free goes to Old, by either copier, so the assists' own copies do not
  consume the space the mutator is waiting for.
- **Marks are abandoned, not drained.** A mark cycle that is unfinished
  when a relocation pause arrives is discarded (the evacuation then runs
  without a mark, as a first collection does) instead of being completed
  in the pause.

`docs/gc/repro/pause-bench.sh 5`, release compiler, same host (busy: the
figures moved by a factor of two or more between two runs of the script,
the second run is shown):

| Workload | Collections (full) | Pauses | min | mean | max | <= 1 us | <= 10 us | <= 100 us | <= 1 ms | > 1 ms | wall per run |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-live-burst` | 10 (0) | 22226 | 550 ns | 12.9 us | 295 us | 1178 | 10877 | 10138 | 33 | 0 | 0.28 s |
| `latency-churn` | 560 (0) | 1700 | 290 ns | 3.3 us | 53.9 us | 82 | 1588 | 30 | 0 | 0 | 3.7 s |
| `latency-deep-stack` | 70 (0) | 294 | 340 ns | 12.7 us | 114 us | 3 | 207 | 82 | 2 | 0 | 0.41 s |
| `latency-old-pressure` | 465 (10) | 8514 | 260 ns | 18.0 us | 414 us | 72 | 1983 | 6428 | 31 | 0 | 2.6 s |

So the 44-71 ms pause is gone (relocation pauses of the burst workload are
6-11 us; its largest sample in separate runs was 0.45-1.4 ms, an assist),
and the price is on the other workloads: assists add pauses of tens of
microseconds where there were none (`latency-old-pressure` 1400 -> 8514
samples, total pause time about 31 ms per run; the first run of the script
in this session read 42255 samples with a 544 us maximum), and the largest
sample of every workload is now an assist, above the 100 us that the table
of the previous update never exceeded. This is a trade of the worst case
for the common case, and the common-case cost has not been tuned.
`a_burst_of_live_data_is_not_relocated_inside_a_pause`
(`tests/gc_generational/pauses.rs`) keeps the relocation pause of this
workload below 10 ms.

## Update 2026-12-07 (latest, second part): mark assist

Abandoning an overtaken mark cycle meant a program that keeps allocating
could never complete one. The mutator now helps the marker as well: while
a cycle is unfinished and the semispace is in its last eighth, every
allocation traces 256 objects under the collector lock
(`worker::mark_handoff`). On `latency-live-burst` the marker then reaches
1.1 million objects instead of 0.3 million and `mark_drains` is 0 (50 runs,
30 of them with every CPU busy); the test asserts it.

`docs/gc/repro/pause-bench.sh 5` again (the figures of one script run; a
run before this tuning, with a 64-object mark assist from the last quarter,
read 18329 samples and 3.8 s per run for `latency-old-pressure`):

| Workload | Pauses | mean | max | <= 10 us | <= 100 us | <= 1 ms | > 1 ms | wall per run |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-live-burst` | 34056 | 10.6 us | 260 us | 22648 | 11328 | 80 | 0 | 0.32 s |
| `latency-churn` | 1685 | 2.5 us | 66 us | 1658 | 27 | 0 | 0 | 3.9 s |
| `latency-deep-stack` | 890 | 24.4 us | 167 us | 209 | 677 | 4 | 0 | 0.46 s |
| `latency-old-pressure` | 6331 | 21.2 us | 332 us | 1914 | 4378 | 39 | 0 | 2.9 s |

`latency-old-pressure` is now about 25 % slower than before any assist
(2.3 s) and `latency-live-burst` spends about 70 ms of its 0.32 s in
assists. `latency-deep-stack` read 211 samples in one script run and 890 in
the next: whether the worker keeps up, and so whether the mutator assists
at all, depends on scheduling.

What the long assists are not: with the clock started after the lock is
held the 0.1-0.6 ms samples remain, so they are not lock waits; with an
8-object quantum the maximum is unchanged, so they are not the object
count; transparent huge pages are off (`madvise`). See the limitation
below about the jitter of this host.

## Update 2026-12-07 (latest, third part): assists paced by the backlog

The relocation assist started whenever less than half of to-space was
free, which is why `latency-old-pressure` paid for it although its worker
had always finished in time. It now starts only when the phase is falling
behind: when the free pages between the two copy chains are fewer than
twice the backlog still to scan (unscanned pages of both chains plus the
promoted bytes not yet scanned) plus 8 pages (`worker::unless_behind`).
The promotion of copies below half of to-space and the mark assist are
unchanged.

`docs/gc/repro/pause-bench.sh 5`, one script run:

| Workload | Pauses | mean | max | <= 1 us | <= 10 us | <= 100 us | > 100 us | wall per run |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-live-burst` | 32479 | 7.5 us | 151 us | 2317 | 23471 | 6685 | 6 | 0.28 s |
| `latency-churn` | 1685 | 1.8 us | 34.9 us | 500 | 1172 | 13 | 0 | 3.7 s |
| `latency-deep-stack` | 211 | 1.9 us | 13.4 us | 36 | 174 | 1 | 0 | 0.40 s |
| `latency-old-pressure` | 1706 | 3.8 us | 53.0 us | 131 | 1449 | 126 | 0 | 2.6 s |

The three older workloads are back to the sample counts they had before
any assist (1685, 215 and 1400 in the table further up) and to maxima below
100 us; only the burst workload, which needs them, is assisted. Its mark
is still completed (`mark_drains` 0 in 40 more runs, 20 of them with every
CPU busy, relocation pause at most 18.7 us there). Wall times on this busy
host do not resolve a difference from the pre-assist figures (2.3 s for
`latency-old-pressure` was read in a quieter session); no A/B was run.

## Update 2026-12-07: first pause times on arm64 hardware

`docs/gc/repro/pause-report.sh 3` ran in the `test-macos` job of CI run
47772065842 (GitHub `macos-26-arm64` runner, Darwin arm64, commit
`cda7c42`). It is a shared virtual machine and the Mach-O clock reads in
whole microseconds, so a sample below 1 us reads 0 or 1000 ns. The Mach-O
port has no worker thread: every allocation that leaves its TLAB while a
phase is open runs a mutator quantum, which is why the sample counts are in
the millions. Three runs each, every output correct, `objects == published`:

| Workload | Pauses per run | <= 1 us | <= 10 us | <= 100 us | <= 1 ms | > 1 ms | max (three runs) | relocation max | total per run |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-churn` | 7397738 | 99.97 % | 1074-1610 | 182-275 | 1-8 | 0, 4, 1 | 0.43, 9.5, 2.1 ms | 5-11 us | 509-535 ms |
| `latency-deep-stack` | 924796 | 99.99 % | 33-37 | 14-21 | 2 | 0 | 0.20-0.23 ms | 196-228 us | 58-62 ms |
| `latency-old-pressure` | 6342790 | 99.57 % | 26806-27005 | 245-344 | 4-15 | 0, 0, 3 | 0.23, 0.49, 3.7 ms | 7-44 us | 521-530 ms |

The largest samples are mutator quanta (`max_quantum_ns`); on
`latency-deep-stack` they are relocation pauses, which forward the shadow
stack of 5000 frames inside the pause on this port. Samples above 1 ms
appeared in some runs and not in others with identical work, the signature
of the host rather than of the collector, but nothing here separates the
two. This is a first reading, not the spec's section 11 measurement.

## Update 2026-12-07 (later): OS threads and weak handles

`thread` bodies are OS threads under `--gc=generational` on Linux x86-64,
each with its own stack and RootCell array, and `weakRef` / `weakGet` /
`weakAlive` add a weak-handle table (`docs/book/src/native/concurrency.md`).
One mutator runs at a time (a ticket lock handed over at `sleep`, thread
exit and join), so a pause still stops exactly one running thread; the
others are parked on the lock and their roots are read from their records.

| Workload | Runs | Pauses | min | max | > 100 us | Notes |
|---|---:|---:|---:|---:|---:|---|
| seven mutators (`collections_see_the_roots_of_every_thread` shape) | 20 | 420 | 550 ns | 18.9 us | 0 | output identical to the evaluator in every run |
| weak handles (6000 referents dropped) | 10 | 3750 | 570 ns | 36.6 us | 0 | `weak_cleared=6000`, `unmarked_copied=0` |

Cost for programs that start no thread: the collector now walks thread
records (one, for the main thread) instead of one fixed root array, and
`finish` and the mark drain visit the weak table's length word. Interleaved
A/B on this host, eight runs each, twice, `latency-churn`:

| Build | Pauses | mean | <= 1 us |
|---|---:|---:|---:|
| commit `656c009` | 2696 | 1.54 us, 1.58 us | 967, 1086 |
| this tree | 2696 | 1.74 us, 1.75 us | 726, 661 |

So about 0.2 us more per pause on average, and the share of pauses at most
1 us fell from roughly 38 % to 26 % in this session (the host was busier
than for the table above, where the same program read 0.99 us mean; only
the A/B difference is meaningful). Moving the 64-record thread table and
the weak table to different places in the runtime block did not change it
beyond noise (three more A/B rounds with the table behind the scalars read
1.54/1.71/1.64 us for the commit and 1.92/1.70/1.72 us for this tree); it
was not investigated further.
By kind, the median over runs of the largest mark-start pause rose from
3.7-4.0 us to 4.7-5.1 us; relocation and finish stayed within run-to-run
noise (15-18 us and 19-23 us in both builds).

## Update 2026-12-07 (latest, fourth part): allocation stall

A collection that arrives while the previous cycle still has work left
(an open relocation phase, its reclamation job, or an unfinished mark) no
longer does that work inside the relocation pause. The allocating thread
does it first, outside any pause, in steps of at most 1024 objects (or
one reclamation chunk), each a short hold of the collector lock, so the
worker keeps working in between (`production/stall.rs`). The wait is
timed as a stall (`stalls`, `total_stall_ns`, `max_stall_ns` in
`--gc-log`), as ZGC reports allocation stalls, and not as a pause. The
in-pause `finish`, `reclaim_all` and mark drain remain as a fallback that
the stall leaves nothing for.

In the four workloads of `pause-report.sh 3` on Linux x86-64 the stall
never ran (`stalls=0` in all twelve runs): the allocation assists already
finish the previous cycle in time, so their pause figures are those of the
section above. It is the worst case that changes. Under `--gc-stress`
every collection finds the previous phase open; there the stall runs at
nearly every collection (`latency-churn`: 70.4 million stalls, largest
21 ms; `latency-old-pressure`: 51.7 million, largest 20 ms), every output
is correct and no mark is abandoned (`mark_drains=0`). A relocation pause
under stress still forwards the roots and reads up to 2-4 ms on this host;
stress runs are a correctness tool, not a latency figure.

## Parallel mutator follow-up

On Linux x86-64, the allocation stall timers cover the allocating thread's
elapsed wait. A finish rendezvous that takes place during that wait also
appears in the pause histogram and in `max_finish_ns`. The two totals can
overlap. The relocation pause begins after the earlier cycle and its
reclamation have completed.

`bash docs/gc/repro/mutator-scaling.sh 80000000` checks the result of a fixed
amount of managed computation split among 1, 2 and 8 mutators. One run on
WSL with 24 logical CPUs available took 0.73 s, 0.39 s and 0.16 s
respectively. Process CPU use was 101%, 191% and 629%. This experiment
measures managed computation and does not report allocation throughput
or pause percentiles.

## Update 2026-12-09: barriers without the collector lock

The pause histogram did not contain the largest mutator stalls. On a 4-CPU
Linux x86-64 cloud VM, `latency-churn` reported a 98 us maximum pause while
its main thread slept in `futex` about 300,000 times in a 30 s run under
`strace` (13.6 s in total, 2,032 waits over 1 ms, up to 7.1 ms), and the run
took 22 s (sys 14 s) against 5.1 s for the legacy collector. Every wait was
on the collector's ticket lock, taken by `root_pop` (scope exit) while a
mark lane was still taking its root snapshot: `roots::satb_root`, and the
non-null branch of `field_store`, held the lock around `record_previous`
although on these mutators it only appends to the thread's own SATB
buffer. Marking is active for almost the whole run (113 mark cycles for 112
collections), so the barrier took the lock at almost every scope exit and
convoyed with the worker. None of that time was a pause sample.

- **Lock-free SATB** (`mark_satb::record_previous_unlocked`). Root and field
  barriers append to the private buffer without the lock; the field store
  replaces the recorded word by CAS and records again if another writer or
  a heal changed it. Only a full buffer (now 32 entries) takes the lock, in
  `flush_satb`, and that wait is reported (`barrier_waits`,
  `total_barrier_wait_ns`, `max_barrier_wait_ns`). Mutators without TLS
  (Windows builds without a current-mutator slot) keep the locked path.
- **Root SATB watermark** (`threads::TH_ROOT_WMARK`). The root snapshot sets
  it just above each thread's top; a pop below it records the cell and
  lowers it to the cell. Cells at or above it were pushed after the
  snapshot or popped since, so they need no record. Root records
  (`root_satb` in `--gc-log`) fell from 20.2 million to about 2,200 per
  `latency-churn` run.
- **Lock waiters spin longer** (16,384 polls instead of 128) before they
  sleep: a collector quantum is a few microseconds, a futex wake-up tens of
  microseconds to milliseconds.
- **Collector threads do not queue ahead of mutators** (`worker::gc_lock`).
  The worker, the reclaimer and the helpers claim a ticket only when the
  lock is free (`next == serving`), sleep on `serving` otherwise, and queue
  like a mutator only after four such sleeps. A pause therefore no longer
  waits behind a collector thread that took a ticket and was descheduled
  (`latency-live-burst` quantum pauses of 3-9 ms).

`docs/gc/repro/pause-bench.sh 5`, release compiler, 4-CPU cloud VM (Linux
6.18, KVM guest), otherwise idle:

| Workload | Pauses | mean | max | <= 10 us | <= 100 us | <= 1 ms | > 1 ms | wall per run | legacy wall |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `latency-churn` | 2815 | 3.4 us | 110 us | 2780 | 34 | 1 | 0 | 6.2 s | 5.0 s |
| `latency-deep-stack` | 350 | 2.7 us | 9.0 us | 350 | 0 | 0 | 0 | 0.60 s | 0.66 s |
| `latency-old-pressure` | 12310 | 6.0 us | 5.3 ms | 10659 | 1637 | 10 | 4 | 6.3 s | 4.4 s |
| `latency-live-burst` | 46763 | 17.3 us | 1.36 ms | 27407 | 19002 | 352 | 2 | 0.71 s | 0.15 s |

Before these changes, three runs each on the same VM: `latency-churn` 22 s
per run with 13.6 s of unmeasured lock sleep, `latency-old-pressure` 24 s
per run and a 12.5 ms maximum pause, `latency-live-burst` a 9.2 ms maximum
and 0.4 s of pauses per run. After them, a whole `latency-churn` run makes
52 `futex` calls on the main thread (48 of them wakes of a sleeping
collector thread) and the barrier waits total a few microseconds.

The remaining samples above 1 ms are lock waits behind a collector thread
that was descheduled while it held the lock: instrumenting the hold time
showed holds of 3-60 ms on every worker branch alike (mark quantum,
boundary walk, Cheney scan, reclamation chunk), which is the host, not the
work. A bare `clock_gettime` loop on this VM sees 17 gaps above 1 ms in 3 s
(largest 2.9 ms). A pause cannot be shorter than the longest interval for
which a collector thread holding the collector lock is off its CPU; only
collector work that runs without the lock removes that.

## What this does not show

- It is one machine, a hypervisor guest, five runs, 3370 samples. The spec's
  section 11 asks for a dedicated machine, three platforms, 10,000-sample
  percentiles, stall, throughput and memory figures. None of that exists.
- **Throughput is now within about 10-20 % of the legacy collector's** on
  the three larger workloads (see the update above; it was about six times
  lower). The workloads are few and all of one kind; this is not a
  benchmark suite.
- A collection that arrives while the previous phase is unfinished
  completes it, and the mark, in an allocation stall before its pause
  (section above). A stall is bounded by the live data, not by time: the
  allocating thread waits until the work is done, as in ZGC, but the
  allocation assists normally leave nothing for it (`stalls=0` in every
  run recorded here without `--gc-stress`).
- Allocation assists are pauses bounded by object count (64 relocated or
  256 traced), not by time. Each costs about 6 us before it does any work,
  and where they run (`latency-live-burst`) they are the largest samples
  (0.15-0.9 ms). Those
  maxima are at the scheduling jitter of this host (a bare timing loop sees
  1-3 gaps above 100 us per 100 ms of CPU, the largest 0.6-5 ms), so nothing
  below a millisecond can be claimed as a maximum from this machine; the
  number of samples above 100 us is several times that floor and is not
  explained.
- Collection-literal cells are still forwarded and marked inside the pauses.
- The AArch64/Mach-O port forwards its shadow stack in the pause. On arm64
  hardware it has only been checked for correctness: the three
  `aarch64_macho` tests (evaluator equality, `--gc-stress`, `--gc-log`
  invariants) run the image itself on the GitHub `macos-26-arm64` runner
  since 2026-12-07 and pass. Pause times there are in the arm64 update
  above: one CI run, a shared virtual machine, a 1 us clock. The unicorn
  emulator used on Linux (`tools/run-macho-aarch64.py`) has a synthetic
  clock, so its pause times are not measurements.
- `latency-live-burst` runs out of memory on the Mach-O port (it did so
  before the assist changes too), so the arm64 table lacks it.
- The workloads are enum trees and heap strings: the only values that reach
  this heap. Lists, maps, sets and records are not managed objects yet.
- Threads never run managed code in parallel: one holds the mutator lock at
  a time and gives it up only at `sleep`, exit and join. There are no
  safepoint polls, no handshakes and no per-thread TLABs, so nothing here
  measures time-to-safepoint for N running mutators. Threads exist on Linux
  x86-64 only.
- A reference-bearing object larger than one 128 KiB page is still a
  run-time error under `--gc=generational`, and a string larger than one
  64 MiB Old half cannot be allocated.

### Throughput follow-up (same day)

Cache-line padding in the `Runtime` block and a TLAB fast path for the
single-mutator allocation entry (no quantum when the object fits the bound
page) brought the generational build back to the legacy collector's
throughput on this 4-core host: `latency-old-pressure` 5.95 s -> 4.5 s
(legacy 4.4 s) and `latency-churn` about 5.1 s (legacy 5.0 s), with max
measured pause 18-90 us on clean runs. The churn now records `assists=0`:
the worker keeps up and allocations never reach the slow path's quantum.

## Update 2026-12-09: allocation stalls under a live burst

Pauses are not the only way a mutator waits. When Young is exhausted while
the previous relocation phase is still evacuating, the allocation stalls
(`stalls`, `max_stall_ns`, `max_young_stall_ns` in `--gc-log`) until that
phase finishes, because the next flip reuses its from-space. The new
[stall-burst workload](repro/latency-stall-burst.kl) keeps a 17-level tree
(262k nodes, about 17 MiB) live while 16 KiB strings churn, twelve times
over. On this 4-core host:

| heap (`--gc-hard-max`) | wall | stalls | total stall | max stall | max pause |
|---|---:|---:|---:|---:|---:|
| 192 MiB (default) | 3.4 s | 22 | 1.2 s | 114 ms | 2.1 ms |
| 512 MiB | 4.7 s | 13 | 0.22 s | 45 ms | 1.0 ms |
| 1 GiB | 2.3 s | 0 | 0 | 0 | 0.46 ms |

The legacy collector runs the default build in 2.5 s with a 35 ms worst
pause. Temporary per-branch counters in `stall.rs` put almost every
stalled lock hold (about 12.7k of 15.7k per run) in the open phase's
Cheney scan, the rest in reclamation and the Young lane; none waits for an
Old trace. The `linux-mutator-acceptance` fixture shows the same stalls
(about 100-150 ms max with 1, 2 or 8 mutators), and the compiler before
this session's changes stalled for 140-180 ms on the same programs.

So this is ZGC's allocation stall (the heap has too little headroom for the
allocation rate), reached early for two reasons that remain open:

- Generation sizes are fixed (G12). Young is two 32 MiB semispaces at the
  default heap, and a copy that finds half of to-space used is promoted, so
  a live burst above about 16 MiB leaves the mutator a short runway.
- Evacuation is one Cheney scan under the collector lock (G02, G03). The
  worker and a stalled mutator take turns in that lock, so a stall gains no
  parallelism, and the second worker copies only remembered and indexed Old
  targets. At about 380 ns and 65 bytes per object, copying the tree takes
  about 100 ms.

The fixes are a parallel evacuation (per-worker Cheney regions with page
stealing, outside the lock) and elastic Young sizing; neither is in this
change.

## Update 2026-12-09: what bounds the remaining stalls

With the second worker scanning claimed to-space pages (`page_help.rs`), `latency-stall-burst` on a 4-core host still stalls for about 1.0-1.1 s per run (max about 90-115 ms). Profiles taken by attaching to every thread show where that time goes:

- The second worker is mostly parked: once the claimable pages are gone it sleeps until the next work request.
- The primary worker spends most samples waiting for the collector lock, which the stalled mutator holds for its Cheney quanta; the mutator in turn spends a large share of its samples in futex waits and wake-ups for the same lock.

Three experiments did not help and were not kept:

- Keeping the second worker spinning while the phase is open (more claims, no shorter stalls).
- Letting the stalled mutator wait instead of scanning while a worker is alive (stalls grew to about 1.3 s: the mutator's quanta do add scanning throughput).
- Letting the stalled mutator and the second worker also claim runs of ready objects from the front of the promoted Old range, each in its own claim slot (no measurable change).

So the scan is not short of scanners; the hand-off of the one collector lock between the primary worker and the stalled mutator is the bound. The next step is to take the primary scan's cursors out from under that lock: per-chain cursors claimed by CAS, as the page claims already are, so the worker and a stalled mutator scan side by side instead of in turns.

## Update 2026-12-09: pause-bench on a 4-core host after the claim changes

`docs/gc/repro/pause-bench.sh 3` with the claimers of `page_help.rs` (both workers, to-space pages and promoted Old chunks), every output correct:

| workload | pauses | max pause | >1 ms | wall per run | legacy wall |
|---|---:|---:|---:|---:|---:|
| latency-churn | 1692 | 35 us | 0 | 5.0 s | 5.1 s |
| latency-deep-stack | 470 | 69 us | 0 | 0.57 s | 0.60 s |
| latency-old-pressure | 13470 | 10.0 ms | 1 | 3.8 s | 3.7 s |
| latency-live-burst | 14489 | 484 us | 0 | 0.48 s | 0.13 s |
| promote-long-lived | 41 | 44 us | 0 | 0.14 s | 0.10 s |
| string-garbage-loop | 24 | 15 us | 0 | 0.08 s | 0.04 s |
| enum-equality-stress | 15 | 13 us | 0 | 0.08 s | 0.02 s |

latency-churn, which took about 22 s per run when the barrier still took the collector lock, now runs at the legacy collector's speed with a 35 us worst pause (legacy: 2.9 ms). Global stops stay under about 85 us in every workload.

The pauses above 1 ms in latency-old-pressure are always `max_quantum_ns`, one mutator's bounded assist step, never a global stop. Over ten idle runs the worst quantum was 0.1-0.6 ms in nine and 4.8 ms in one; with two busy-loop processes competing for the four cores, four of ten runs went above 1 ms (up to 7.6 ms). Shrinking the pacer's chunks (32 to 8 units, 2048 to 512 for reclamation) did not change the maxima. The outliers therefore follow CPU contention, not the size of a unit of collector work: the assisting thread is preempted inside its quantum, or waits there for a collector thread that was. A build whose timing clock was switched to the thread's CPU clock (a local experiment, not kept) settles the first question: under the same two-process load no quantum used more than 0.62 ms of CPU, so every outlier is time the assisting thread spent off the CPU. Two variants of the promotion stripes (`copy.rs`, 64 spin locks that keep two promoters of one source from both reserving Old space) were tried against it. Waiting on a busy stripe with a pure spin instead of `sched_yield` made the outliers worse (2-8 ms in most loaded runs), which shows the stripes are contended while a holder is descheduled. Copying without the stripe after 2048 polls, and letting the forwarding CAS turn the losing copy into a filler, timed out 500-2700 times per run but did not remove the outliers either, so neither change was kept. What remains is ordinary preemption of an assisting mutator inside a bounded quantum on an oversubscribed 4-core host; the global stops are unaffected.

`latency-stall-burst` still stalls for about 1.1 s per run (see the previous section); its worst pause is about 0.3-2.7 ms, again an assist quantum.

Letting the claims take the page each chain's cursor stands on (when the primary is not paused inside an object there) brought `latency-stall-burst`'s total stall time from about 1.1 s to about 0.8 s per run: the scan chases the copy frontier closely, so that page held most of the unscanned objects and the claimers had been idle.

## Update 2026-12-09: where the remaining 0.8 s of stall goes

With a stalled mutator also claiming bounded 8 KiB ranges, `latency-stall-burst` still stalls for about 0.8 s per run. Temporary timers around each step of the stall loop (not kept) split that time as follows, two runs:

| part of the stall | time per run |
|---|---:|
| Cheney quanta of the open relocation phase (including the Old boundary walk) | 480-500 ms |
| reclamation steps (zeroing the evacuated space) | 115-120 ms |
| waiting for the collector lock | 75-80 ms |
| Young mark steps | 10-30 ms |
| the mutator's own bounded claims | 7-8 ms |

The mutator's claims rarely find a range: the two workers claim first. Roots and the remembered set are each scanned once per phase through their own cursors, so the Cheney time is scanning volume, not repeated passes: each tree node is copied once within Young and once more on promotion. The reclamation share is the from-space payload, forward cells and mark records that must be zeroed before the space serves as to-space again; zeroing a page when it is next bound, instead of before the flip, would take it out of the stall.

## Update 2026-12-09: root-cell traffic in compiled code

An instruction-level profile (callgrind, tree workload with six 2^17-leaf trees) puts the RootCell routines at about 17% of all instructions: about 12.2 million pushes and as many pops for 786k nodes, roughly 15 of each per node. The program code of `total(tree) = tree match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }` pushes six root cells per call: the parameter, a second cell for the match scrutinee (a copy of the already rooted parameter), and one cell per bound field and temporary, including values that are not live across any call. While a mark is active every store into a root cell also calls the SATB path, and every pop takes the SATB branch (about 2.5 million `root_store` calls with SATB in that run). Liveness-based root elision in the direct backend (no cell for a scrutinee that is already a rooted variable, none for a binding that is not live across a safepoint) would remove most of this traffic; it is compiler work in `lib.rs`, not collector work, and is not part of this change.

In the same period, the gc_generational suite failed once in 14 full runs, in `reserve::a_full_relocation_past_old_capacity_finishes_in_the_reserve`; it passed 8 of 8 runs on its own under three busy-loop processes and in the other 13 full runs. That test searches for a tree size whose full collection reaches the Old reserve, an outcome the status table (G11) documents as timing-dependent.

## Update 2026-12-09: the stall follows the Young semispace size

Two levers that move work out of the stall were tried on `latency-stall-burst` (4 cores, default 192 MiB heap, about 0.7 s of stall per run) and neither helps:

- Promoting on the first survival instead of the second: the stall stays at about 0.7 s, because the tree that causes it already overflows half of to-space and is promoted on its first copy.
- Discarding the evacuated payload with `madvise` instead of zeroing it (`--gc-uncommit-delay-ms=0`): the stall grows to about 1.3 s, because the mutator then takes a page fault on every first touch of the reused pages.

The size of the heap decides the stall:

| `--gc-hard-max` | Young semispace | full collections | total stall | wall |
|---|---:|---:|---:|---:|
| 192 MiB (default) | 32 MiB | 11 | 0.70 s | 2.5 s |
| 256 MiB | 32 MiB | 5 | 0.85-0.95 s | 2.9-3.0 s |
| 384 MiB | 64 MiB | 2-3 | 0.17-0.18 s | 2.4 s |
| 512 MiB | 64 MiB | 1 | 0.21 s | 2.3 s |

The live burst (a 17 MiB tree) is larger than the half of a 32 MiB semispace that the mutator keeps for allocation while the phase runs, so the mutator runs out of that half before the Cheney scan finishes. A larger Old alone does not help (256 MiB); a 64 MiB semispace does. The Young/Old split is fixed by the hard max at build time (G10, G12). Sizing Young from a shared pool by demand, as ZGC does, is the change that would remove this stall. Neither zeroing nor scan tuning would.

## Update 2026-12-09: more scanners and lock-free claims do not shorten the stall

On the same 4-core machine, with the stall measured by interleaved A/B runs of `latency-stall-burst` (the baseline now measures 0.9-1.05 s of stall, noisier than the earlier 0.7 s), three changes to the Cheney scan were tried and reverted:

- A third scanner thread (started only with at least four CPUs) that claims pages through its own `page_help` slot: the stall went from 0.92 s to 0.96 s and the wall time from 3.06 s to 3.48 s.
- Claiming Young scan ranges and pages with a CAS on the frontier word instead of under the collector lock: about 8% slower.
- Claiming the promoted Old range with a CAS on a private cursor, outside the lock: 1.05 s (baseline) against 1.23 s.

A cycle-count breakdown of the mutator's Cheney work in the stall puts roots at about 8M ticks, the remembered set at 9M, chain A at 200M, chain B at 300M and the promoted Old range at 1.1-1.5G (about 65%); inside the Old range, copying the forwarded children takes about 1.0G and recording Old-to-Young edges 0.18G. The workers use about 2.3 of the 4 cores and sleep 25-45% of the time. The scan is therefore bounded by the copying of one deep tree, not by lock hand-offs, and more claimants only add contention. This matches the earlier finding that the stall follows the Young semispace size.

## Update 2026-12-09: the stall is the full collections' Old copy

Timing the stall's Cheney quanta by phase kind (temporary counters, not kept) shows that about 90% of them run in full collections: 0.44-0.49 s per run against 0.04 s in plain Young flips. Within a full collection's quanta almost all of the time is the promoted Old range (about 0.4 s), that is, copying the live Old tree into the other Old half. Every round of `latency-stall-burst` leaves its tree dead in Old, the Old half fills in about two rounds, and the 11 full collections each copy the current live tree (about 25 MB).

Three changes that let more threads do that copy were measured with interleaved A/B runs and reverted:

| change | stall (base / change) | wall (base / change) |
|---|---|---|
| `page_help` claims during full collections too (Old referents forwarded through the same copiers) | 0.74 / 0.91 s | 2.59 / 3.05 s |
| the same, with the stalled mutator also claiming 8 KiB chunks of the Old range | 0.80 / 0.85 s | 2.88 / 3.39 s |
| the same, claiming only the Old range during full collections | 0.78 / 1.02 s | 2.85 / 3.09 s |
| only the stalled mutator's 8 KiB Old-range claims | 0.83 / 0.80 s | 2.97 / 2.90 s |
| assist pacing that counts the previous mark's live Old objects as backlog in a full collection | 0.76 / 0.78 s | 2.73 / 2.89 s |

With claims in full collections the helpers took only about 30% of the Old range (75-85 MB of about 275 MB per run). The stalled mutator held the collector lock for most of the phase, and the extra claimers added about 2 s of CPU per run, about 0.5 s of it on the mutator thread, without shortening the phase. The mutator exhausts its half of the 32 MiB semispace in a few milliseconds of `churn`, while a full collection needs tens of milliseconds to copy the tree, so no assist schedule can hide it.

The way out within the current layout is not to copy the dead trees' pages at all. The Old page walk after a validated mark does not offer pages with no marked object as relocation candidates. Offering them (tried, not kept) does not help either: the tree's 48-byte nodes cross the 128 KiB page boundaries, so `sparse_old::recyclable` rejects nearly every dead page and the candidate stays a diagnostic entry. This is the policy limit recorded under G04 (a page whose first or last object crosses the boundary waits for a full collection) and G10 (only dead RawBytes become reusable extents). Reclaiming runs of dead pointer-object pages without a full collection, including dropping their stale remembered slots, is the step that would remove this stall.

## Update 2026-12-09: Old promotion buffers let the workers help full collections

A cycle-count breakdown of one worker promotion in a full collection put the stripe lock at about 58 ticks, the payload copy at 61, the object-start bit at 75, the forwarding CAS at 48, the mark preservation at 46 and the state publish at 28: most of the cost is shared metadata, which every copier wrote for neighbouring objects at the shared Old frontier. In a full collection each GC worker now fills a private 8 KiB chunk of Old (`old_lab.rs`), so the workers' copies no longer interleave. Plain Young flips keep placing each promotion at the frontier: the sparse page moves of the next Old mark select pages by that layout (the `old_lane` and sparse-move tests failed when Young flips used the buffers too).

The buffers alone do not shorten the stall (0.98 / 0.96 s). They make the reverted `page_help` claims of full collections (the first row of the previous table) pay off: the claimers forward the Old from-half's referents through their own copiers into their own buffers. Interleaved A/B runs against the previous build (8 runs per side for `latency-stall-burst`, 6 for the others; max pause is the largest of the runs and varies widely between runs on both sides):

| workload | stall (base / new) | wall (base / new) | max pause (base / new) |
|---|---|---|---|
| `latency-stall-burst` | 0.97 / 0.80 s | 3.37 / 3.39 s | 6.5 / 5.1 ms |
| `latency-old-pressure` | 0 / 0 s | 4.34 / 4.57 s | 132 / 53 us |
| `latency-live-burst` | 0 / 0 s | 0.49 / 0.56 s | 3.4 / 5.6 ms |
| `latency-churn` | 0 / 0 s | 6.18 / 6.34 s | 142 / 154 us |

The remaining stall is still the full collections' copy of the live tree; reclaiming the dead trees' pages without a full collection (previous update) remains the step that would remove it.

## Update 2026-12-09: Young payload is zeroed when its page is bound

The reclamation steps that zeroed the evacuated Young space (115-120 ms of the 0.8 s stall above) no longer zero its payload. The job records each page's used extent (`Runtime::young_dirty`) and clears only the page metadata, forward cells and mark records; the thread that next binds the page as a mutator TLAB or a worker or helper copy page zeroes the recorded extent right after its claim (`reclaim::emit_clean_young_page`). Builds that discard retired payload (`--gc-discard-retired`) keep the eager path, and the second worker's independent payload clearing is unchanged. `young_bind_zeroed_bytes` in `--gc-log` counts the deferred zeroing (about 1 GB per `latency-stall-burst` run).

`latency-stall-burst`, same 4-core host, six runs each, compiler before and after this change:

| | before | after |
|---|---:|---:|
| total stall per run | 0.89-0.99 s | 0.73-0.85 s |
| max stall | 84-97 ms | 74-103 ms |
| `retire_latency_total_ns` per run | 0.47-0.52 s | 0.23-0.31 s |
| wall | 2.4-2.8 s | 2.3-2.5 s |

The stall falls by about 150 ms on average, the zeroing share measured above; the longest single stall does not change, because it is the open phase's Cheney scan. `docs/gc/repro/pause-bench.sh 3` gives the same output and pause counts as before for every workload. In `latency-old-pressure` two of the three runs with the change had a quantum above 1 ms (up to 5.8 ms) and the three before it none; in thirteen further runs of each build only one quantum went above 1 ms, also with the change (4.2 ms; the worst otherwise 105 us after, 222 us before). A bound page is zeroed in a few microseconds, so preemption of the assisting thread (see the previous sections) is the likelier cause, but the samples are too few to exclude the change.

## Update 2026-12-09: what avoiding the full collections requires

One `latency-stall-burst` run with `--gc-log-format=json` reports 52 collections, 11 of them full, 20 completed Old marks, 433 MB of promoted bytes into a 64 MiB Old half, `old_page_candidates=0` and `old_sparse_cycles=0`. Two limits make the sparse page moves irrelevant here:

- The Old page walk (`reclaim_old.rs`) runs only in the reclamation job of a plain Young flip that adopted a validated Old mark. It does run here: the new `--gc-log` counters `old_page_walks` and `old_dead_pages` report 20 completed walks that found 511 pages without a marked object, about 25 pages (3 MiB) per walk. Every page of this workload is either wholly live or wholly dead, and a wholly dead page is never offered as a candidate, hence `old_page_candidates=0`. A round promotes a 17 MiB tree that dies in the next round, so the dead space a walk finds is about a seventh of what the rounds promote between two full collections.
- Even when it runs, one sparse move retires at most 16 pages (2 MiB) per Old mark, against about 60 MiB of dead tree per round.

Avoiding these full collections therefore needs, within the two-half Old layout: an Old mark that starts early enough to finish while one round's dead tree is still a minority of the half; reuse of whole runs of dead Old pages by promotion (the bump allocator taking a run instead of the frontier, cut at object starts, with a dead object that crosses a cut truncated or covered by a filler); a scan list for those promotions below the Cheney frontier that is not bounded at 128 entries (`old_holes.rs`); and dropping the remembered slots in a run before it is reused (the slot bitmap `rbits` shows whether any remain). These are the next steps for G04, G10 and G12.

## Update 2026-12-09: dead Old page runs and promotion windows

The first of the steps listed above is in place for the direct backends (`old_runs.rs`, `old_window.rs`). The Old page walk of a reclamation job that rebuilds the extent pool now does three more things:

- It makes every unmarked pointer object on a walked page RawBytes (`old_neutralized`), so no dead object can later read through a field into reused space.
- It joins consecutive pages without a marked header into a run, cut at published object starts. It ends a run at an open promotion window, at a page of the sparse list or the open relocation set, and at a remembered slot (`rbits`; `old_runs_rejected`). A run made only of dead large RawBytes is left to the existing extent path.
- It rewrites the run as a head filler, a page-aligned core and a tail filler, drops the inbound entries of the core's pages, and tags the core in the large-extent directory with a new run bit. `old_reuse::step` then zeroes it and offers it like a dead large extent (`old_runs_formed`, `old_run_bytes`).

The opening pause of a plain Young relocation takes the last run-derived extent of the pool as a promotion window. The worker bump-allocates its promotions there before its Old buffer or the frontier, the Cheney pass scans the window like the promoted range, and the finish turns the unused rest into a filler, which returns to the pool when it is still wider than a page (`old_windows_opened`, `old_window_promoted_bytes`, `old_windows_returned`). A copy of a pointer object into the window is not put on the 128-entry hole list, so that bound no longer applies to these promotions.

A bug found on the way: a full flip left the sparse page list (`old_sparse_pages`) in place. Its entries named pages of the half being left, and after the next flip they named live space again. The walk treated such a page as owned by the list and cut a run in the middle of a dead large string; promotions then overwrote the string's tail. The flip now empties the list unless reclamation still indexes it (`collect.rs`). `large_object_churn_reuses_runs_below_max` had failed in about 5% of runs before this fix and in none of 500 runs after it.

Measured on the same 4-core host, three interleaved runs per side:

| workload | | previous HEAD | runs and windows |
|---|---|---:|---:|
| `latency-old-pressure` | promoted into windows | 0 | 61-64 MB per run |
| | collections / full | 95 / 0 | 93 / 0 |
| | max pause | 58 us-3.3 ms | 77-149 us |
| `latency-stall-burst` | full collections | 11 | 11 |
| | total stall | 0.49-0.56 s | 0.48-0.67 s |

In `latency-old-pressure` about 62 MB of each run's promotions now land in dead space below the frontier. `latency-stall-burst` does not change: its Old marks complete in mark jobs, which keep the pool of the last flip and therefore form no runs (`old_runs_formed=0`), so its full collections remain. The remaining steps are runs formed by mark jobs when the pool is empty, and an earlier Old mark start. All four latency workloads gave their expected output under `--gc-verify` (5 runs each).

## Update 2026-12-09: runs from mark jobs avert full collections

In `latency-stall-burst` every Old mark ends in a standalone mark finish, and the reclamation job that follows it did not rebuild the extent pool, so it formed no runs. That job now rebuilds the pool from the directory when physical discard is off (`reclaim::open_mark_job`, `old_reuse::open_after_mark`). It is safe for the same reasons a flip job is: the finish rendezvous swept the weak handles, every parked mutator has published its remembered slots, no relocation phase is open, so nothing is promoted below the mark limit, and the job ends before the next flip.

The collection decision of a Young flip used to flip Old as soon as the Old frontier could not absorb a whole Young semispace of promotions. Now, when it cannot, the decision counts the room of the run-derived extent a window would take, less a page for the tail a copy may not fit. If that is enough, it opens the window right away and stays a Young flip (`old_window_full_averted`). Every copier, not only the worker, now tries the window before its Old buffer or the frontier. A window opened this way keeps the phase from opening a sparse move. The Cheney scan already waited for a reservation another thread has not yet published, as it does above the frontier.

Interleaved runs on the same 4-core host, four per side:

| `latency-stall-burst` | previous HEAD | this change |
|---|---:|---:|
| full collections | 11 | 7-8 |
| promoted into windows | 0 | 100-134 MB |
| total stall | 0.43-0.63 s | 0.50-0.61 s |
| max stall | 46-103 ms | 68-99 ms |

The full collections drop by about a third, but the stall does not: its longest intervals are Young stalls (`max_young_stall_ns`), the mutator waiting for an open phase's Cheney scan when to-space runs out, which the earlier sections traced to the Young semispace size. `latency-old-pressure` is unchanged (no full collections, 73-75 MB into windows), and all four workloads gave their expected output under `--gc-verify` (5 runs each). `dead_old_runs_take_promotions_that_would_have_forced_full_collections` checks the counters.

## Update 2026-12-09: the Old mark trigger counts window promotions

Counting why the remaining full collections of `latency-stall-burst` happened showed that most came at a flip with no run-derived extent in the pool: the Old mark that would have found the dead tree had not finished. The Old pressure trigger (`mark::old_usage`) measured only the bump frontier, and promotions into windows do not move it, so after a window had taken a round the next mark started a round late. The trigger now adds the bytes promoted into windows since the last full collection (`old_trigger_window_base`).

The walk also charged its fixed 32 budget units per page while `neutralize_page` visits every header on it, so one reclamation quantum could walk most of Old: the largest quantum grew to 8-11 ms and 22-25 pauses per run exceeded 1 ms. `neutralize_page` now charges 4 units per header and `close` 32 per core page it retires.

Eight runs on the same 4-core host:

| `latency-stall-burst` | previous HEAD (11 full) | this change |
|---|---:|---:|
| full collections | 11 | 2-5 |
| pauses over 1 ms | 7-9 | 2-7 |
| max pause | 2.6-22.8 ms | 2.7-10.0 ms |
| total stall | 0.43-0.63 s | 0.58-0.69 s |

The stall did not fall with the full collections. The earlier section that blamed the full collections' copy of the live tree is therefore not the whole story: with two to five full collections the Young stalls (`max_young_stall_ns` 67-93 ms) remain, and they are the next thing to explain.

## Update 2026-12-09: 1,024 promotion stripes and a third collector thread

Sampling every thread's program counter during `latency-stall-burst` (gdb attaches, about 90 samples per thread) put 15-25% of each collector thread's and some of the mutator's samples in `sched_yield`, called from the retry loop of the promotion stripe lock (`copy.rs`, `promotion_lock_address`). The stripe is chosen by `(address >> 4) ^ (address >> 17)`, and with 64 stripes concurrent promoters collided often enough that each collision cost a yield. `Runtime::promote_locks` now has 1,024 stripes (`runtime::PROMOTE_LOCKS`), which halved those samples.

With the Old promotion buffers in place the third collector thread that was tried and reverted earlier pays off. On Linux, when `sched_getaffinity` reports at least four CPUs, the runtime starts a scanner thread (`scanner.rs`). It parks on the work sequence like the primary worker, and when woken it claims to-space pages and chunks of the promoted Old range through its own `page_help` slot, copying with its own copier (`CopierKind::Scanner`), Young copy page and Old promotion buffer. Collection start and finish reset its page and close its buffer like the others'; the stall accounting counts its bound page. Windows and Mach-O builds do not start it. `--gc-log` reports `scanner_started`, `scanner_copies` and `scanner_survivors`; in one run the scanner made about a third of the collector copies.

Interleaved A/B runs of `latency-stall-burst`, 8 runs per side, on the same 4-core host (max pause is the largest of the runs; single runs reach 10-13 ms on every side, from preemption of a pausing thread):

| compiler | stall per run | wall |
|---|---:|---:|
| previous HEAD | 0.605 s | 3.00 s |
| 1,024 stripes, no scanner | 0.505 s | 2.86 s |
| 1,024 stripes and the scanner | 0.445-0.464 s | 2.92-2.98 s |

The other latency workloads were unchanged within noise (stall 0 for `latency-old-pressure` and `latency-churn`, under 10 ms for `latency-live-burst`), and all four gave the same output as the baseline under `--gc-verify`. The remaining stall is still the full collections' copy of the live tree.

## Update 2026-12-09: what the Young stalls of `latency-stall-burst` wait for

With two to five full collections left, temporary timers in `stall.rs` (not kept) split the stall by the kind of flip that ends it and by the step of the stall loop, three runs on the same 4-core host:

| part of the stall | time per run |
|---|---:|
| stalls ended by a plain Young flip | 0.48-0.55 s of 0.55-0.65 s |
| stalls ended by a full collection | 0.04-0.09 s |
| Cheney quanta of the open relocation phase | 0.37-0.39 s |
| Young lane and Old mark steps | 0.09-0.10 s |
| reclamation steps | 0.05-0.07 s |
| the mutator's own claims and loop overhead | 0.07-0.08 s |
| waiting for the collector lock | 0.03 s |

So the remaining stall is the plain Young flips' relocation phase, not the full collections. While the mutator stalls, the claimers do take a large share of the promoted range: about 45-100 MB of the Old range per run in 256 KiB claims, out of about 290 MB promoted. Thread samples taken only while the stall flag was set show the collector threads mostly parked or waiting for the collector lock, but counting the claims shows few failed attempts, so the ranges they could take are taken.

Three changes were measured and reverted:

- Letting promotions into the open window (`old_window.rs`), which take most of this workload's promotions, be claimed like the Old range (`page_help.rs`, a second `claim_old` over `[old_window::SCAN, TOP)`): the claimers took 30-65 MB of window per run, but over eight interleaved A/B runs the stall was 0.68 s against 0.65 s and the wall time 4.28 s against 3.96 s.
- Waking the parked collector threads (`RT_WORK_SEQ` and a futex wake) from every stalled lock hold of the phase: the woken claimers mostly found nothing ready, and the stall did not change.
- Promotion age 0 or always 1 at plain Young flips, and keeping three quarters instead of half of to-space for the mutator's allocation: no shorter stall (0.56-0.75 s), and age 0 brought back 10-11 full collections.

The stall therefore follows the copying throughput of the burst: each plain Young flip relocates the 17 MiB tree while the mutator's half of the 32 MiB semispace lasts only a few milliseconds of `churn`, as the earlier section on the semispace size found.

## Update 2026-12-09: survival-driven tenuring and the relocation director

Step 5.1 replaced the 50%/75% Old occupancy rule with survival-driven tenuring (ages 1-4, `collect::choose_promotion_age`). Step 5.2 added the relocation director (`director.rs`). Three to eight runs per workload on the same 4-core host, before (`base`), with tenuring, and with both:

| workload | measure | base | tenuring | tenuring + director |
|---|---|---:|---:|---:|
| `latency-old-pressure` | promoted bytes per run | about 22.7 MB | 0-5 KB | 0-5 KB |
| `promote-long-lived` | promoted bytes per run | about 50 KB | 0 | 0 |
| `latency-stall-burst` | full collections per run | 0-8 | 8-10 | 9-10 |
| `latency-stall-burst` | total stall per run | 0.67-1.18 s | 0.71-0.97 s | 0.73-0.79 s |
| `latency-stall-burst` | longest stall | 84-100 ms | 88-147 ms | 83-116 ms |
| `latency-stall-burst` | phases predicted late | - | - | 7-9 |

Tenuring keeps data that dies within four Young cycles out of Old. On the burst it raises the full collections, because survivors kept Young enlarge the Young footprint that the collection decision reserves for promotion. The director predicts the burst's phases late (average phase about 15-22 ms against an average time to exhaustion of about 42-48 ms, with single phases far longer), and the assists of those phases start at the opening. The stall does not shrink: the mutator's room after a flip is fixed by the semispace, so the same copying work is only moved earlier, as the sections above on the semispace size found.

## Update 2026-12-09: a second scanner (step 5.3)

Step 5.3 turned the scanner thread into an array of two. The second claims relocation ranges only while the relocation director is engaged, after two phases in a row predicted late. Three runs of `latency-stall-burst` each on the same 4-core host:

| measure | director only | two scanners |
|---|---:|---:|
| total stall per run | 0.83-1.04 s | 0.87-1.30 s |
| longest stall | 90-140 ms | 104-145 ms |
| phases predicted late | 7-8 | 4-10 |
| phases with the second scanner engaged | - | 0-4 |
| copies by the second scanner | - | 0-116 K |

On four CPUs the mutator, the primary worker, the reclamation worker and the first scanner already occupy every core, so the second scanner rarely finds a range and adds no copying throughput. It parks outside engaged phases and leaves the other workloads unchanged; it can only help on hosts with more cores than collector threads.

## Update 2026-12-09: admission control (step 5.4)

Step 5.4 reports runs beyond the Step 8c assumptions instead of degrading silently. `--gc-live-bound=L` compares the marked Old bytes of each completed page walk with L, and `--gc-alloc-rate-bound=R` compares each time to exhaustion with the time the mutator's half of a Young semispace (16 MiB at the default geometry) lasts at R. Two runs per workload on the same 4-core host:

| workload | L = 16 MiB, R = 100 MB/s | L = 100 MB, R = 2 GB/s |
|---|---|---|
| `latency-churn` | 112 violations, shortest interval 43 ms | none |
| `latency-old-pressure` | 95 violations, shortest interval 36-38 ms | none |
| `latency-live-burst` | none (average interval 160-200 ms) | none |
| `latency-stall-burst` | 66-70 violations, live set 33.5 MB, shortest interval 18-20 ms | none |

At R = 100 MB/s a half semispace must last at least 168 ms, which only `latency-live-burst` allocates slowly enough for; the burst's live tree of about 33.5 MB exceeds a 16 MiB live bound. The pause and stall figures of the sections above are therefore conditional on L and R of about these sizes on this host; the detection is how a run shows that it left them.

## Update 2026-12-10: dropping a dead run's remembered slots

The last of the steps listed for G04, G10 and G12 was to drop the remembered slots in a run before it is reused. A run was rejected whenever a slot bit (`rbits`) inside it was set, and a dead holder's slot can stay remembered for many cycles: when its Young referent is still reachable through another path, every relocation scan forwards the slot and keeps the entry. In `latency-stall-burst` a run of such rejections (`old_runs_rejected` 8-11 in a run) left no run to take promotions, and that run had 11 full collections. `dead_old_runs_take_promotions_that_would_have_forced_full_collections` failed in about one run of eight.

`old_runs::close` now drops those entries itself (`purge_entries`). When the previous set is consumed (`remset_prev_len` 0) and the current set has at most 4,096 entries, it walks the current set. Each entry of the current epoch whose slot lies in the run is replaced by a CAS with a tombstone, the epoch tag with slot offset 0. Offset 0 is in Young page 0 and is never an Old slot. Then the entry's slot bit is cleared, and the run is checked again. Mutators append concurrently, but only slots of live holders, and a mutator that writes a reserved index after the read makes the CAS fail. Every consumer (`remset::checked_entry`: the relocation scan, the Young lane's remembered roots, `--gc-verify`) skips a tombstone. The bit check now masks the neighbours' slots in the first and last bit word instead of rejecting the run for them. `--gc-log` reports `old_run_entries_purged`.

Thirty runs per side of `latency-stall-burst` under `--gc-verify` on the same 4-core host:

| measure | previous HEAD | this change |
|---|---:|---:|
| `old_runs_rejected` per run | 0-10 | 0 |
| `old_run_entries_purged` per run | - | 0-26 |
| full collections per run | 6-11 (median 8) | 5-11 (median 8) |
| runs with no run formed (11 full collections) | 4 | 1 |

The change removes the runs that formed nothing. The median does not move: in most runs some run of every round was already free of remembered slots.

The one remaining run with 11 full collections had no rejection: its page walks found no dead page at all (`old_dead_pages=0`), so its cause is not the remembered slots.

Temporary counters at the flip's collection decision (not kept) showed where the remaining full collections come from: in twelve runs, 81 of 86 full flips were decided while an Old mark was active, four while a validated mark had not yet been consumed, and one with an Old mark start pending. Each round's first Old mark starts while the round's new tree is being promoted, when the previous tree is still referenced, so it finds no dead page. The second mark, which would find the dead tree, is still running when the next round's promotions no longer fit, and the full flip abandons it.

One change was measured and reverted: when the stall before such a flip had drained the Old mark, finish it in its own rendezvous and run the reclamation job it opens inside the stall, so the decision sees the new runs. Six interleaved runs per side without `--gc-verify`:

| measure | previous HEAD | finish in the stall |
|---|---:|---:|
| full collections | 7-8 | 3-5 |
| total stall | 0.88-1.08 s | 1.12-1.38 s |
| max stall | 82-119 ms | 92-127 ms |
| wall | 3.56-4.09 s | 3.78-4.28 s |

The full collections fall, but the stall grows by about a fifth: the page walk that forms the runs, which makes about a million dead pointer objects RawBytes, then runs while the mutator waits. On this workload a full collection costs the mutator less stall than that walk.
