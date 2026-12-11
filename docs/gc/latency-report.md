# Latency report (completion plan Step 8, section 11)

This report covers the section 11 matrix run by
`docs/gc/repro/hosted-gc-report.py --matrix`, with every cell that misses
p99.9 <= 1 ms named as a miss.

**Where these figures come from.** They were measured in a Linux x86-64
container with 4 logical CPUs. Owner decision 2 named the development
host as the section 11 reference machine; that host cannot be reached
from the cloud sessions that do this work, and on 2026-12-11 the owner
asked for the qualification to be run in this container instead. These
are therefore the reference figures. The container is shared and has
fewer CPUs than the collector and the mutators together can use, so
time-to-safepoint and park figures are worse than a dedicated host would
show: they are an upper side, not a best case.

- Collector: the direct ELF backend at `f3d1589` (release build; the
  collector code is the same as at `d16d164`, whose matrix gave the same
  verdicts; the first matrix, at `fb47a1f`, is summarized under "Earlier
  matrix"), with
  `--gc=generational --gc-log-format=json --gc-pause-samples`.
- Each cell repeats runs until it has 10,000 global stops after warmup, or
  until its wall-time budget (900 s, at most 70 runs) is spent. Every cell
  that runs reached 10,000.
- Warmup drops the first 200 stops of each run, or a tenth of the smallest
  run's stops when that is less: 71-91 in most 256 MiB cells, whose runs
  are short, 46 in `h256M-l18` and 18 in the 2 GiB cell, which collects
  rarely.

## How to reproduce

```
cargo build --release
python3 docs/gc/repro/hosted-gc-report.py target/release/klassic out \
    --matrix --rounds 1200000 --max-runs 70 --cell-seconds 900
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
| heap | `h32M-l14-m2-s100-tree-string` | 3 | 14,156 | 1.4 / 13.9 / 31.3 / 437.5 | 6.3 / 287.4 / 3,257.6 | 139.6 / 383.6 | 61, 1.78 | 1,303.5 | 6.25 / 12.15 | 45 | met | met |
| heap | `h256M-l14-m2-s100-tree-string` | 18 | 12,314 | 1.3 / 11.3 / 29.6 / 203.2 | 10.9 / 626.2 / 1,419.2 | 410.4 / 410.4 | 5, 0.71 | 132.9 | 2.42 / 5.47 | 102 | met | met |
| heap | `h2048M-l14-m2-s100-tree-string` | 70 | 11,954 | 1.5 / 7.8 / 29.0 / 56.3 | 6.8 / 310.6 / 1,717.2 | 173.2 / 173.2 | 0, 0.00 | 72.1 | 2.02 / 4.23 | 300 | met | met |
| live_depth | `h256M-l10-m2-s100-tree-string` | 18 | 12,294 | 1.2 / 12.6 / 24.8 / 41.8 | 4.6 / 161.0 / 1,225.3 | 165.3 / 165.3 | 0, 0.00 | 78.7 | 2.12 / 3.97 | 98 | met | met |
| live_depth | `h256M-l18-m2-s100-tree-string` | 20 | 13,409 | 1.5 / 15.3 / 34.4 / 92.7 | 10.4 / 48.0 / 1,107.4 | 1,110.5 / 1,110.5 | 3066, 128.07 | 3,769.5 | 27.88 / 88.31 | 244 | met | met |
| occupancy | `h32M-l12-m2-s100-tree-string` | 3 | 14,091 | 1.2 / 7.3 / 25.3 / 96.2 | 3.7 / 377.6 / 1,811.1 | 86.0 / 182.5 | 125, 0.65 | 98.5 | 4.08 / 6.46 | 42 | met | met |
| occupancy | `h32M-l15-m2-s100-tree-string` | 2 | 11,038 | 1.2 / 5.4 / 24.9 / 1,558.8 | 13.0 / 51.6 / 1,323.0 | 2,326.5 / 2,326.5 | 2427, 9.22 | 3,811.5 | 26.18 / 70.52 | 67 | met | met |
| occupancy | `h32M-l16-m2-s100-tree-string` | - | - | out of memory: the live tree does not fit an Old half | | | | | | | n/a | n/a |
| mutators | `h256M-l14-m1-s100-tree-string` | 18 | 12,326 | 1.4 / 11.8 / 34.9 / 53.1 | 0.0 / 0.0 / 0.0 | 0.0 / 0.0 | 6, 0.49 | 164.3 | 2.57 / 3.98 | 102 | met | met |
| mutators | `h256M-l14-m8-s100-tree-string` | 18 | 12,371 | 1.4 / 12.8 / 28.4 / 54.5 | 22.4 / 250.7 / 2,335.2 | 659.1 / 659.1 | 17, 0.81 | 342.9 | 2.46 / 5.63 | 103 | met | met |
| stack | `h256M-l14-m2-s1000-tree-string` | 18 | 12,358 | 1.2 / 12.3 / 28.8 / 449.5 | 7.9 / 532.2 / 2,004.5 | 1,151.7 / 1,151.7 | 6, 0.03 | 612.3 | 2.37 / 5.38 | 104 | met | met |
| stack | `h256M-l14-m2-s5000-tree-string` | 19 | 12,967 | 1.2 / 8.3 / 22.0 / 154.0 | 10.8 / 946.2 / 3,146.2 | 699.4 / 699.4 | 23, 4.72 | 375.9 | 2.38 / 5.62 | 114 | met | met |
| graph | `h256M-l14-m2-s100-chain-string` | 18 | 12,346 | 1.2 / 11.7 / 30.1 / 68.8 | 5.7 / 341.7 / 899.8 | 133.8 / 133.8 | 0, 0.00 | 120.0 | 2.26 / 4.89 | 104 | met | met |
| alloc | `h256M-l14-m2-s100-tree-enum` | 20 | 12,941 | 1.5 / 14.1 / 25.9 / 198.0 | 22.0 / 922.9 / 3,019.6 | 1,332.7 / 1,332.7 | 0, 0.00 | 1,881.9 | 8.52 / 18.22 | 102 | met | met |
| writer | `h256M-l14-m2-s100-tree-string-w` | 14 | 11,832 | 1.2 / 8.8 / 25.2 / 72.2 | 29.0 / 890.3 / 2,010.5 | 1,193.0 / 2,041.4 | 33, 3.30 | 88.0 | 2.60 / 6.72 | 102 | met | met |

`h32M-l16` does not run: its live tree is 131,071 nodes of 128 bytes
each (measured: a depth-14 tree allocates 4,194,192 bytes for 32,767
nodes), about 16 MiB, and a 32 MiB heap's Old half is 12 MiB, of which
11.6 MiB is usable outside the relocation reserve. The tree cannot fit. The program stops with
`klassic gc: out of memory (--gc=generational live data exceeds an Old semispace)`.
This is a capacity limit, not a latency result.

`h32M-l15` (about 8 MiB) fits, but then less than one 4 MiB Young
footprint is left for promotion, so 201 of its 205 collections flip Old
too (`collect.rs` flips Old when Old use plus the Young footprint reaches
the capacity).

## Misses

None among the cells that run. The stop meets p99.9 <= 1 ms everywhere
(p99.9 22-35 us). One stop in the whole matrix exceeded 1 ms: 1.56 ms in
`h32M-l15`, where nearly every collection is full. Time to safepoint,
what a mutator waits for, also meets it everywhere: p99.9 from 48 us
(`h256M-l18`) to 946 us (`h256M-l14-m2-s5000`, the closest to the
target, as in the two matrices before). Its maximum still exceeds 1 ms in
every multi-mutator cell but `chain` (up to 3.3 ms).

The worst mutator slot's park p99.9 exceeds 1 ms in five cells
(`h32M-l15` 2.3 ms, `enum` 1.3 ms, `writer` 1.2 ms, `s1000` 1.2 ms,
`h256M-l18` 1.1 ms). A park includes the stop and the time that mutator
waited for the others. Section 11's pass target is the global stop; park
is reported beside it.

Every cell has at least 10,000 stops after warmup. The 2 GiB heap (its
128 MiB Young semispace collects rarely) and `h256M-l18` (each run takes
about 28 s) need the 900 s budget for it (70 and 20 runs).

### Matrix at `d16d164`

The same collector code, run with a 240 s budget and then with 900 s for
the two cells that fell short, gave the same verdicts: every cell that
runs met both targets, stop p99.9 22-41 us, time to safepoint p99.9
53-967 us, two stops above 1 ms (1.28 ms in `m1`, 3.3 ms in
`h256M-l18`), and park p99.9 above 1 ms in six cells.

### Earlier matrix (`fb47a1f`)

The first matrix met the stop target everywhere too, but time to
safepoint missed it in eight cells (1.19-2.28 ms at p99.9: the base cell,
`m8`, `s1000`, `s5000`, `chain`, `enum`, `writer` and `h32M-l12`). The
changes since then that bear on it are the lock-free SATB and root
barriers, the end of collector-lock waits inside scans on promotion
stripes, and the scanner threads.

### Lowering the collector threads' priority (tried, not kept)

Giving the collector threads nice +10 at spawn (Linux `setpriority`) was
measured against the same build on six cells, twice for four of them.
Time to safepoint p99.9 fell in the base cell (0.32-0.55 to 0.21-0.26
ms), `m8` (0.37 to 0.08 ms) and `chain` (0.91 to 0.20 ms), but rose in
`s5000` both times (0.50 / 0.87 to 1.13 / 1.78 ms), past the target. A
collector thread that holds the collector lock at the lower priority can
keep a mutator waiting for that lock from its poll. It was not kept.

## What the earlier misses came from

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
| heap | 32 MiB / 256 MiB / 2 GiB | 31.3 / 29.6 / 29.0 | 438 / 203 / 56 |
| live depth (2^(l+1) nodes) | 10 / 14 / 18 | 24.8 / 29.6 / 34.4 | 42 / 203 / 93 |
| stack depth | 100 / 1000 / 5000 | 29.6 / 28.8 / 22.0 | 203 / 450 / 154 |

The variation is within run-to-run noise: the `d16d164` matrix gave
38.5 / 26.5 / 27.9, 22.5 / 26.5 / 37.8 and 26.5 / 26.6 / 24.8 us for the
same rows, and its maxima moved between cells in the same way. No column
rises with its variable. Time to safepoint p99.9 against stack depth is
626 / 532 / 946 us here (306 / 209 / 967 us at `d16d164`); that is
mutator wait, not stop work. The stop does no per-frame work
(`pause-bound-argument.md` 3.1).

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

- A dedicated host with more CPUs than threads. The owner moved the
  reference run to this container (2026-12-11); such a host would show
  lower time-to-safepoint and park tails, not different stop figures.
- Lock-holder descheduling inside assists: the remaining overruns need a
  host with more CPUs than threads to separate from collector work.
