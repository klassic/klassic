# Latency report (completion plan Step 8, section 11)

This report covers the section 11 matrix run by
`docs/gc/repro/hosted-gc-report.py --matrix`, with every cell that misses
p99.9 <= 1 ms named as a miss.

**Where these figures come from.** They were measured in a Linux x86-64
container with 4 logical CPUs, not on the section 11 reference machine
(the development host, owner decision 2). The container is shared and has
fewer CPUs than the collector and the mutators together can use, so
time-to-safepoint and park figures here are worse than a dedicated host
would show. The figures are useful for comparing cells with each other.
They do not replace the reference-host run, which is still to do.

- Collector: the direct ELF backend at `fb47a1f` (release build), with
  `--gc=generational --gc-log-format=json --gc-pause-samples`.
- Each cell repeats runs until it has 10,000 global stops after warmup, or
  until its wall-time budget (240 s) is spent.
- Warmup drops the first 200 stops of each run, or a tenth of the smallest
  run's stops when that is less. The 2 GiB cell collects rarely, so it
  drops 18.

## How to reproduce

```
cargo build --release
python3 docs/gc/repro/hosted-gc-report.py target/release/klassic out \
    --matrix --rounds 1200000 --max-runs 30 --cell-seconds 240
```

`out/matrix.json` holds every figure below. `--cells` runs a subset by cell
name or axis.

## The workload

Each cell is one generated Klassic program (`matrix_program`):

- It holds a live graph for the whole run: a balanced `Tree` of depth `l`
  (2^(l+1) - 1 nodes) or, for `chain`, a linked list of 2^(l+1) nodes.
- `m` mutators (the main thread and `m - 1` threads) each recurse `s`
  frames deep, keeping a heap string alive per frame, then allocate in a
  loop:
  - `string`: a 2 KiB string per round;
  - `enum`: a 31-node tree per round.
- The `-w` cells add a writer thread that stores a fresh Young tree into an
  Old box until the churn ends. This keeps Old->Young stores, and so
  mark/Young overlap, going all the time.
- The program prints the totals, and the runner checks them against values
  computed in Python, so every run is also a correctness check.

The base cell is a 256 MiB heap, live depth 14 (about 1.5 MiB of tree),
2 mutators, stack depth 100, `tree`, `string`, and no writer. Each axis
varies one factor from it:

- heap 32 MiB / 256 MiB / 2 GiB;
- live depth 10 / 14 / 18;
- occupancy (the 32 MiB heap with live depth 12 / 15 / 16);
- mutators 1 / 2 / 8;
- stack depth 100 / 1000 / 5000;
- graph `tree` / `chain`;
- allocation `string` / `enum`;
- writer off / on.

## Results

A *stop* is the global stop from request to release. *Stopped* is the time
after every mutator acknowledged. *To safepoint* is the time from the
request until the last mutator acknowledged. *Park* is the time one
mutator spent parked in a stop, the worst mutator slot per cell.
*Stalls* are allocation stalls: waits for the previous cycle's work when
Young is exhausted (Step 8c). *Assist max* is the longest collector-lock
hold by a mutator quantum.

| Axis | Cell | Runs | Stops | Stopped p50 / p99 / p99.9 / max (us) | To safepoint p99 / p99.9 / max (us) | Park p99.9 / max (us) | Stalls, max (ms) | Assist max (us) | Wall s / CPU s per run | Peak RSS MiB | Stop p99.9 <= 1 ms | Safepoint p99.9 <= 1 ms |
|---|---|---:|---:|---|---|---|---|---:|---|---:|---|---|
| heap | `h32M-l14-m2-s100-tree-string` | 3 | 14,095 | 1.7 / 16.3 / 48.6 / 303.3 | 18.9 / 736.9 / 5,812.9 | 2,216.4 / 3,331.7 | 536, 2.55 | 658.1 | 6.79 / 15.24 | 45 | met | met |
| heap | `h256M-l14-m2-s100-tree-string` | 18 | 12,438 | 1.5 / 18.0 / 46.9 / 459.9 | 56.3 / 1,457.5 / 4,140.5 | 258.6 / 3,892.6 | 1, 0.07 | 494.3 | 3.96 / 9.04 | 102 | met | MISS |
| heap | `h2048M-l14-m2-s100-tree-string` | 30 | 5,555 (below 10k) | 1.6 / 15.2 / 74.4 / 476.9 | 30.5 / 717.0 / 2,860.3 | 486.1 / 486.1 | 0, 0.00 | 31.3 | 3.51 / 7.27 | 300 | met | met |
| live_depth | `h256M-l10-m2-s100-tree-string` | 18 | 12,312 | 1.3 / 14.3 / 30.1 / 176.7 | 19.7 / 934.5 / 7,135.9 | 1,082.4 / 1,730.3 | 0, 0.00 | 19.1 | 3.07 / 5.95 | 99 | met | met |
| live_depth | `h256M-l18-m2-s100-tree-string` | 2 | 13,489 | 0.3 / 8.7 / 26.6 / 84.4 | 8.0 / 46.9 / 4,587.0 | 1,156.3 / 5,434.6 | 308, 143.11 | 10,171.5 | 32.11 / 84.61 | 236 | met | met |
| occupancy | `h32M-l12-m2-s100-tree-string` | 2 | 10,186 | 1.4 / 14.1 / 33.4 / 456.3 | 26.8 / 1,333.6 / 5,274.0 | 258.4 / 1,052.1 | 97, 1.02 | 1,166.3 | 5.05 / 9.42 | 42 | met | MISS |
| occupancy | `h32M-l15-m2-s100-tree-string` | 2 | 16,647 | 0.8 / 10.8 / 31.4 / 68.6 | 9.3 / 85.2 / 3,270.9 | 2,860.3 / 3,781.5 | 2420, 24.87 | 7,035.8 | 33.37 / 81.08 | 62 | met | met |
| occupancy | `h32M-l16-m2-s100-tree-string` | - | - | out of memory: the live tree does not fit an Old half | | | | | | | n/a | n/a |
| mutators | `h256M-l14-m1-s100-tree-string` | 18 | 12,714 | 1.6 / 15.9 / 30.3 / 1,046.8 | 0.0 / 0.0 / 0.0 | 0.0 / 0.0 | 1, 13.01 | 109.4 | 4.75 / 6.84 | 102 | met | met |
| mutators | `h256M-l14-m8-s100-tree-string` | 18 | 12,402 | 1.6 / 17.5 / 40.5 / 513.1 | 64.9 / 1,663.4 / 6,665.4 | 2,541.2 / 2,710.0 | 14, 2.22 | 276.0 | 3.66 / 8.40 | 103 | met | MISS |
| stack | `h256M-l14-m2-s1000-tree-string` | 18 | 12,636 | 1.3 / 16.1 / 46.8 / 789.8 | 119.0 / 1,994.4 / 11,783.6 | 2,095.1 / 4,108.6 | 4, 3.22 | 1,227.3 | 3.33 / 7.68 | 105 | met | MISS |
| stack | `h256M-l14-m2-s5000-tree-string` | 18 | 12,811 | 1.4 / 16.8 / 45.8 / 288.9 | 50.8 / 2,096.5 / 6,444.4 | 602.6 / 1,269.8 | 6, 2.57 | 707.5 | 3.72 / 8.98 | 114 | met | MISS |
| graph | `h256M-l14-m2-s100-chain-string` | 18 | 12,537 | 1.5 / 16.8 / 50.3 / 223.8 | 65.4 / 1,931.6 / 25,419.3 | 3,121.0 / 17,658.7 | 4, 5.13 | 1,667.5 | 3.66 / 8.36 | 105 | met | MISS |
| alloc | `h256M-l14-m2-s100-tree-enum` | 20 | 12,962 | 1.7 / 17.4 / 42.0 / 390.7 | 69.9 / 2,280.4 / 44,419.5 | 190.9 / 290.0 | 0, 0.00 | 86.8 | 8.14 / 18.62 | 103 | met | MISS |
| writer | `h256M-l14-m2-s100-tree-string-w` | 10 | 11,435 | 1.3 / 16.6 / 48.2 / 203.0 | 49.4 / 1,193.7 / 13,824.1 | 3,317.9 / 13,852.4 | 31, 3.62 | 485.0 | 4.52 / 12.60 | 103 | met | MISS |

`h32M-l16` does not run: about 6 MiB of live tree, plus promoted garbage,
does not fit a 32 MiB heap's Old half. The program stops with `klassic gc:
out of memory (--gc=generational live data exceeds an Old semispace)`.
This is a capacity limit, not a latency result.

## Misses

The stop itself meets p99.9 <= 1 ms in every cell that runs, with p99.9
between 27 and 75 us. One stop in the whole matrix exceeded 1 ms: 1.05 ms,
in the single-mutator cell.

These cells miss the target when time to safepoint is counted, which is
what a mutator waits for:

| Cell | To-safepoint p99.9 | Park p99.9 (worst slot) |
|---|---:|---:|
| `h256M-l14-m2-s100-tree-string` (base) | 1.46 ms | 0.26 ms |
| `h256M-l14-m8-s100-tree-string` | 1.66 ms | 2.54 ms |
| `h256M-l14-m2-s1000-tree-string` | 1.99 ms | 2.10 ms |
| `h256M-l14-m2-s5000-tree-string` | 2.10 ms | 0.60 ms |
| `h256M-l14-m2-s100-chain-string` | 1.93 ms | 3.12 ms |
| `h256M-l14-m2-s100-tree-enum` | 2.28 ms | 0.19 ms |
| `h256M-l14-m2-s100-tree-string-w` | 1.19 ms | 3.32 ms |
| `h32M-l12-m2-s100-tree-string` | 1.33 ms | 0.26 ms |

In the remaining cells the park p99.9 of one mutator slot also exceeds
1 ms (`h32M-l14` 2.2 ms, `h256M-l10` 1.1 ms, `h256M-l18` 1.2 ms, `h32M-l15`
2.9 ms), although their to-safepoint p99.9 is below 1 ms.

The 2 GiB cell has only 5,555 samples: its 128 MiB Young semispace
collects about 37 times per 5 GiB allocated. It is listed as below the
10,000-sample target, not as a pass.

## What the misses come from

- **Time to safepoint.** The stopping mutator waits for each other
  mutator to reach a poll (`pause-bound-argument.md` section 5). On this
  4-CPU container the mutators share CPUs with up to four collector
  threads. A mutator that is descheduled, or that waits for the collector
  lock in an assist or an SATB flush, answers late.
  - With the GC threads reniced to +10, the base cell's to-safepoint
    p99.9 fell from 1.64 ms to 0.78 ms (three runs each, on the build
    before `fb47a1f`).
  - Restricting the process to 2 CPUs raised assist overruns four- to
    fivefold in `h256M-l18`.
  This is scheduling pressure that a host with more CPUs than threads
  would not show. A dedicated-host run is needed to separate it from
  collector delay.
- **Long collector-lock holds.** Assist max reaches 1.2-1.7 ms in the
  256 MiB cells and 7-10 ms in the high-occupancy cells (`h256M-l18`,
  `h32M-l15`). Every assist work loop checks its 50 us deadline every
  32 units. The overruns grow when the process has fewer CPUs, which points
  at lock-holder preemption rather than unbounded work.
  - Attribution (2026-12-10). `--gc-log` now splits the longest hold and
    the overruns by quantum kind (`assist_max_ns_<kind>`,
    `assist_overruns_<kind>`). In `h32M-l15` and `h256M-l18` almost all
    overruns are allocation relocation quanta, and inside them the scan
    of the Old objects promoted during the collection. Measured with the
    thread CPU clock instead of the monotonic clock, about 93% of those
    overruns vanish: the holder was descheduled. The rest spun under the
    collector lock on a promotion stripe that another copier held
    (`sched_yield` in a loop, about 650,000 yields in 35,000 waits per
    run), because that copier had been descheduled.
  - Fix: a scan that holds the collector lock checks the referent's
    promotion stripe first and, if it is held, ends its quantum and
    resumes at the same field later (`copy::if_promotion_busy`), as it
    already did at an unpublished promotion. Overruns per run fell from
    470-542 to 97-137 in `h32M-l15` and from 246-390 to 92-177 in
    `h256M-l18` (four runs each, A/B against the previous build, wall
    and CPU time within noise). What remains is the lock holder's own
    descheduling, up to a scheduler slice (3-9 ms) on this 4-CPU
    container.
- **Allocation stalls.** `h256M-l18` and `h32M-l15` run a full collection
  on nearly every Young flip (303 and 2,417 full collections). Their
  stalls reach 143 ms and 25 ms, because the mutator must finish the Old
  trace before a Full flip. This is the allocation-stall regime of
  Step 8c: the live set is close to what the heap can hold, and the bound
  there is conditional on the headroom.
  - Attribution (2026-12-10). `--gc-log` now times each stall step's
    wait for the collector lock (`stall_lock_waits`,
    `total_stall_lock_wait_ns`, `max_stall_lock_wait_ns`). On
    `latency-stall-burst` it is 58-97 ms of a 1.4-1.6 s stall total
    (4-6%), at most 0.27 ms at a time; on `latency-live-burst`, 1.3-1.5 ms
    of 14-16 ms. Taking the lock off the primary's scan steps could
    remove at most that share: the stall is the stalled mutator's own
    copying.

## Flatness against heap, live size and stack depth (Step 8b)

The stop does not grow with any of the three:

| Variable | Values | Stopped p99.9 (us) | Stopped max (us) |
|---|---|---|---|
| heap | 32 MiB / 256 MiB / 2 GiB | 48.6 / 46.9 / 74.4 | 303 / 460 / 477 |
| live depth (2^(l+1) nodes) | 10 / 14 / 18 | 30.1 / 46.9 / 26.6 | 177 / 460 / 84 |
| stack depth | 100 / 1000 / 5000 | 46.9 / 46.8 / 45.8 | 460 / 790 / 289 |

The variation is within run-to-run noise: a second matrix run on the same
build gave a base p99.9 of 113 us with fewer samples. No column rises with
its variable. Time to safepoint is not flat against stack depth (1.46 /
1.99 / 2.10 ms), but that is mutator wait, not stop work. The stop does no
per-frame work (`pause-bound-argument.md` 3.1).

## Throughput and memory against `--gc=legacy`

`--gc=legacy` did not finish any multi-mutator cell: a 2-mutator program
with 200 rounds per mutator and a depth-4 tree was still running after
120 s, mostly in the kernel (0.4 s user, 2.0 s system). Only single-mutator
programs can be compared. Each figure below is the best of three runs:

| Program | Generational wall / CPU s, RSS MiB | Legacy wall / CPU s, RSS MiB | Legacy / generational wall |
|---|---|---|---:|
| `m1-string` (2,400,000 rounds) | 4.37 / 6.33, 102 | 13.53 / 13.41, 16 | 3.10 |
| `m1-enum` (1,200,000 rounds) | 7.98 / 11.2, 102 | 6.81 / 6.75, 16 | 0.85 |
| `m1-s5000` (2,400,000 rounds) | 4.73 / 7.31, 108 | 6.53 / 6.48, 16 | 1.38 |
| `m1-l18` (2,400,000 rounds) | 29.15 / 80.91, 236 | 19.84 / 19.71, 72 | 0.68 |

The generational collector is faster than legacy on the string churn and
the deep stack (3.1x and 1.4x), and slower on enum allocation (0.85x) and
with a large live set (0.68x). It uses more CPU in every case, because
its workers run beside the mutator, and its resident size is set by the
heap it reserves (192 MiB by default; `--gc-min-heap` and the uncommit
delay return idle pages).

## Hosted runners (2026-12-10, `e5bf54f`)

The `gc-performance` CI job (`workflow_dispatch` with `gc_performance`)
runs `hosted-gc-report.py` without `--matrix`: `mark-young-overlap.kl` with
60 times the churn (five mutators and a writer thread over a 262,143-node
Old tree, default 192 MiB heap), repeated until 10,000 global stops after
warmup. These are shared runners, so they show trend, not the section 11
reference figures. Apple Silicon figures come only from here (owner
decision 2).

| Runner | CPUs | Runs | Stops | Stop p50 / p99 / p99.9 / max | Time to safepoint p99.9 / max | Max stall |
|---|---:|---:|---:|---|---|---:|
| Linux x86-64 (ubuntu-latest) | 4 | 1 | 11,073 | 2.5 / 15.0 / 22.8 / 137 us | 127 us / 1.9 ms | 59 ms |
| Windows x86-64 (windows-latest) | 4 | 2 | 18,490 | 2.0 / 9.9 / 23.5 / 43.9 us | 107 us / 0.21 ms | 121-170 ms |
| Apple Silicon (macos-latest) | 3 | 1 | 13,594 | 1.3 / 8.7 / 24.3 / 428 us | 235 us / 10.0 ms | 99 ms |

Every runner meets p99.9 <= 1 ms for the global stop. The tails are time to
safepoint (macOS: six managed threads on three CPUs) and allocation stalls,
which this workload provokes on purpose (about 1,900-2,600 a run; Step 8c
treats them). One earlier dispatch of the same commit range failed on
Windows when `global-pause-samples.py` found the pause samples incomplete in
the first run; the message did not say which count disagreed, so it now
names `global_stops`, the pause events read and the dropped samples. The
likely cause is a stop that ran while one of the exit report's writes
blocked, between the summary and the sample list; the report now prints
both from counts it copies before its first write (`report_snapshot`). The
repeat dispatch passed on all three runners.

## Not covered yet

- The reference-host run (owner decision 2). The hosted runners are above.
- MMU curves and per-mutator time stopped (stop + park + stall + assist)
  are measured on the container in `pause-bound-argument.md` 8.4
  (`step8c.py`, `mmu.py`); the development-host repeat is open.
- Lock-holder descheduling inside assists: the remaining overruns need a
  host with more CPUs than threads to separate from collector work.
