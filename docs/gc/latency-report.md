# Generational GC latency report

The [0.16.0 report](release-0.16.0.md) covers the reference machine and
three hosted systems. It includes wait distributions and throughput.

## Hosted cross-platform overlap workload, 2026-12-13 JST

The [GitHub Actions run](https://github.com/klassic/klassic/actions/runs/49041889846)
built commit `3ab2a832` and ran the five-mutator direct workload once per
platform at the default 192 MiB hard limit. The collector completed
2,930, 2,896, and 2,911 Young collections on Linux, Windows, and macOS,
respectively. Each trial verified the output and reported zero unmarked
copies and zero dropped stop or park samples. Stop percentiles omit the
first 200 stops. The linked run retains the raw logs and reports.

| Runner | Logical CPUs | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Linux x86-64 | 4 | 70,674 | 0.320 | 6.180 | 23.877 | 113.540 |
| Windows x86-64 | 4 | 29,882 | 0.200 | 5.500 | 18.000 | 37.400 |
| macOS arm64 | 3 | 39,915 | 0.167 | 12.083 | 40.000 | 1,025.166 |

| Runner | Safepoint p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Largest mutator park p99.9 (us) | Park samples in that slot |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Linux x86-64 | 37.475 | 87.074 | 163.711 | 2,980.332 | 2,590.966 | 671 |
| Windows x86-64 | 0.200 | 79.800 | 102.200 | 11,160.900 | 11,182.200 | 884 |
| macOS arm64 | 0.209 | 126.875 | 1,944.500 | 12,716.000 | 7,219.292 | 4,095 |

All three hosted stopped p99.9 values are below 1 ms. The macOS
safepoint p99.9 and the highest per-mutator park p99.9 on each runner
exceeded 1 ms. These trials cover one hosted workload with five mutators.
The dedicated-host matrix, throughput versus the legacy collector,
collector CPU, and resident bytes remain pending.

## Hosted mutator-count sweep, 2026-12-13 JST

The [hosted sweep](https://github.com/klassic/klassic/actions/runs/49042493598)
used a release compiler at `77fad944` with the same workload and limits
as the WSL2 sweep below. The Linux x86-64 job passed output and trace
validation for all trials. None of its trials recorded a Young flip
during Old marking.

| Mutators | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Safepoint p99.9 (us) | Largest mutator park p99.9 (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 29 | 10,193 | 0.903 | 3.353 | 15.464 | 24.125 | 0 | n/a |
| 2 | 30 | 10,201 | 0.692 | 9.381 | 16.864 | 31.348 | 10.745 | 44.039 |
| 8 | 29 | 10,026 | 0.808 | 3.356 | 16.806 | 26.500 | 11.474 | 95.478 |

Windows x86-64 also passed the output and trace checks in every cell.
The one-mutator cell recorded 21 Young flips during Old marking across
its trials. The other two cells recorded zero.

| Mutators | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Safepoint p99.9 (us) | Largest mutator park p99.9 (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 16 | 10,781 | 0.300 | 3.000 | 17.600 | 48.000 | 0 | n/a |
| 2 | 30 | 10,325 | 0.900 | 5.400 | 26.700 | 39.800 | 34.600 | 6,784.100 |
| 8 | 29 | 10,003 | 1.100 | 5.400 | 27.200 | 45.600 | 30.900 | 5,301.900 |

The macOS arm64 sweep failed validation on control trial 28. It
reported 2,008,248 global stops for 67 Young collections and dropped
1,483,960 stop samples. The saved trace cannot establish a percentile
for that trial. The cause of the excess stops remains to be determined.
In the [follow-up run with finish deferral](https://github.com/klassic/klassic/actions/runs/49043057515),
Linux passed all three cells again. With 1, 2, and 8 mutators it
recorded 10,297, 10,200, and 10,323 stops, with stopped p99.9 of
19.439, 18.859, and 19.229 us, respectively.
Windows also passed, with 10,041, 10,247, and 10,318 stops and stopped
p99.9 of 15.300, 27.700, and 27.700 us. The largest per-mutator park
p99.9 for 2 and 8 mutators was 4,328.700 and 2,029.800 us.

The macOS follow-up still overflowed in control trial 11. Its summary
reported 10,146,638 global stops, 343 timed allocator or GC pauses,
69 Young collections, and zero allocation stalls. The trace dropped
9,622,350 stops. The exit-time verifier can issue a global stop without
recording one of those timed pauses. Commit `1583c340` moves pending Old
boundary work out of its closing rendezvous and waits for in-flight
helper work before stopping. The Linux machine-code harness at
`2f8cc4e2` exercises that exit path with a pending Old boundary walk.
In the [cross-platform follow-up](https://github.com/klassic/klassic/actions/runs/49043847836),
Linux recorded 10,349, 10,201, and 10,004 stops with 1, 2, and 8
mutators. Their stopped p99.9 values were 18.568, 17.937, and 18.849 us,
respectively. All three cells passed trace and output validation with
zero allocation stalls and zero Young flips during Old marking.
The macOS arm64 job also passed trace and output validation. With 1, 2,
and 8 mutators it recorded 10,464, 10,250, and 10,285 stops, and stopped
p99.9 was 24.792, 48.208, and 69.708 us. There were 171, 418, and zero
Young flips during Old marking. The 2- and 8-mutator safepoint p99.9
values were 1,603.500 and 1,678.750 us, and their largest per-mutator
park p99.9 values were 16,184.000 and 2,685.583 us.
Windows x86-64 likewise passed all three cells. It recorded 10,558,
10,254, and 10,340 stops at 1, 2, and 8 mutators, with stopped p99.9
of 10.500, 16.600, and 21.800 us. The 2- and 8-mutator safepoint
p99.9 values were 42.800 and 36.800 us, and their largest per-mutator
park p99.9 values were 495.000 and 2,357.600 us.

An independent [macOS diagnostic run](https://github.com/klassic/klassic/actions/runs/49043729716)
used finish-attempt counters and preceded the exit-path fix. It passed
all three cells, with 10,007, 10,212, and 10,334 stops and stopped p99.9
of 8.750, 38.625, and 31.792 us at 1, 2, and 8 mutators. Safepoint
p99.9 was 1,252.125 and 1,056.292 us at 2 and 8 mutators, respectively.
The largest per-mutator park p99.9 was 21,479.167 and 26,298.584 us.
The earlier overflow did not reproduce in this diagnostic run.

## Direct Linux mutator-count sweep, 2026-12-13 JST

The WSL2 development host used a debug build of the compiler at
`d29a5211`, which has the same compiler and runtime code as `3ab2a832`.
Each cell used a 192 MiB hard limit, a 16 MiB soft limit, a retained
511-node tree, and 100 recursive frames per mutator. The parallel cells
start managed workers together and split the 500,000 allocation-loop
iterations evenly among them. Every trial checked the program output and
recorded zero unmarked copies and zero dropped samples. Eight warmup
stops per trial are excluded.

| Mutators | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Safepoint p99.9 (us) | Largest mutator park p99.9 (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 28 | 10,057 | 0.740 | 3.830 | 17.730 | 40.179 | 0 | n/a |
| 2 | 30 | 10,200 | 0.750 | 5.339 | 28.210 | 55.689 | 50.900 | 99.329 |
| 8 | 29 | 10,150 | 1.130 | 9.120 | 31.070 | 70.640 | 79.199 | 358.387 |

Both parallel cells recorded zero Young collections during Old marking.
The raw logs are in `~/.cache/klassic-parallel-pause-sweep.9tURXQ` on
the development WSL host. Reproduce the three cells with:

```sh
cargo build
python3 docs/gc/repro/pause-bound-sweep.py --klassic target/debug/klassic \
  --output /tmp/klassic-parallel-sweep --cell control --cell mutators-2 --cell mutators-8
```

## WSL2 heap limits after the exit rendezvous fix, 2026-12-13 JST

The one-mutator sweep on WSL2 used the debug compiler with the exit
rendezvous fix. Each trial ran 500,000 iterations with a 16 MiB soft
limit, a retained 511-node tree, and 100 recursive frames. Outputs and
traces passed validation in all three cells.

| Hard limit | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Allocation stalls | Max stall (us) | Young flips during Old marking |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 MiB | 14 | 10,261 | 1.230 | 6.400 | 14.140 | 39.060 | 33 | 4.540 | 37 |
| 256 MiB | 29 | 10,261 | 0.780 | 4.260 | 17.350 | 49.139 | 0 | 0 | 0 |
| 2 GiB | 134 | 10,013 | 1.010 | 5.540 | 16.409 | 98.219 | 0 | 0 | 0 |

Raw traces are in `~/.cache/klassic-section11-heap.jKnLyB` on the
development host. The same hard limits are selected in the
[hosted heap sweep](https://github.com/klassic/klassic/actions/runs/49044477907).
Its Linux x86-64 release compiler passed all three cells with these
results. The 256 MiB and 2 GiB cells recorded no allocation stalls or
Young flips during Old marking.

| Hard limit | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Allocation stalls | Max stall (us) | Young flips during Old marking |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 MiB | 12 | 10,259 | 1.159 | 6.826 | 12.912 | 22.315 | 136 | 2.228 | 20 |
| 256 MiB | 28 | 10,034 | 1.094 | 2.457 | 15.754 | 21.303 | 0 | 0 | 0 |
| 2 GiB | 117 | 10,051 | 1.076 | 3.008 | 11.597 | 14.073 | 0 | 0 | 0 |

The Windows x86-64 release compiler also passed all three cells.

| Hard limit | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Allocation stalls | Max stall (us) | Young flips during Old marking |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 MiB | 5 | 10,676 | 0.200 | 1.100 | 7.300 | 27.000 | 4 | 3.600 | 4 |
| 256 MiB | 17 | 10,383 | 0.300 | 2.300 | 10.200 | 181.100 | 0 | 0 | 76 |
| 2 GiB | 65 | 10,075 | 0.100 | 6.700 | 13.800 | 52.300 | 0 | 0 | 0 |

The macOS arm64 release compiler passed all three cells. The largest
recorded stop in the 32 MiB cell was 4.55 ms, with p99.9 below 1 ms.

| Hard limit | Trials | Stops | Stopped p50 (us) | p99 (us) | p99.9 (us) | Max (us) | Allocation stalls | Max stall (us) | Young flips during Old marking |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 MiB | 11 | 10,608 | 3.125 | 18.083 | 156.625 | 4,549.583 | 26 | 67.708 | 15 |
| 256 MiB | 9 | 11,988 | 0.042 | 9.083 | 28.458 | 392.750 | 0 | 0 | 507 |
| 2 GiB | 107 | 10,084 | 1.125 | 9.458 | 29.792 | 57.000 | 0 | 0 | 0 |

## Hosted live-tree and stack sweep, 2026-12-13 JST

The [three-platform sweep](https://github.com/klassic/klassic/actions/runs/49046023377)
kept the 192 MiB hard limit, 16 MiB soft limit and one mutator. The
control retained 511 tree nodes through 100 recursive frames. The live
cell retained 262,143 nodes, and the stack cell used 5,000 frames.
Every cell passed the output and trace checks.

| Runner | Cell | Stops | Stopped p99.9 (us) | Stopped max (us) |
| --- | --- | ---: | ---: | ---: |
| Linux x86-64 | Control | 10,296 | 16.357 | 27.377 |
| Linux x86-64 | Live tree | 11,147 | 7.313 | 16.958 |
| Linux x86-64 | Deep stack | 10,023 | 17.130 | 34.651 |
| Windows x86-64 | Control | 10,166 | 16.700 | 23.000 |
| Windows x86-64 | Live tree | 12,620 | 6.100 | 31.000 |
| Windows x86-64 | Deep stack | 12,167 | 8.900 | 28.500 |
| macOS arm64 | Control | 10,192 | 22.583 | 111.292 |
| macOS arm64 | Live tree | 55,550 | 3.125 | 436.666 |
| macOS arm64 | Deep stack | 10,791 | 17.125 | 31,411.459 |

The macOS deep-stack maximum exceeded 31 ms despite a p99.9 of
17.125 us. Hosted runs do not establish the cause of the outlier or
prove that maximum stop time is independent of stack depth.

## WSL2 legacy baseline for the mutator sweep, 2026-12-13 JST

The sweep's one-mutator source was built with `--gc=generational` and
`--gc=legacy` using the same debug build of the compiler. Both binaries
used default heap settings and ran without GC logging. Three alternating
trials per collector checked the same output and completed 500,000
allocation-loop iterations.

| Collector | Median wall time (s) | Median iterations/s | User CPU range (s) | System CPU range (s) | Peak RSS range (KiB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Generational | 0.87 | 574,713 | 0.91-0.97 | 0.05-0.07 | 100,032 |
| Legacy | 0.69 | 724,638 | 0.66-0.69 | 0.00 | 7,836-7,920 |

GNU time measures CPU and RSS for the whole executable. These figures
do not isolate GC CPU. The parallel source waits for workers at a startup
barrier. On the legacy direct backend, queued thread bodies execute after
the top-level body, so that source cannot provide a parallel legacy baseline.

## Direct Linux pause-bound sweep, 2026-12-13 JST

Measured the release compiler at commit `99a0d28b` on the development
host, an AMD Ryzen 9 5900X running WSL2 Linux 6.18.58.1 with 24 logical
CPUs visible. Each generated program used one mutator and 500,000
allocation-loop iterations, with a fixed 16 MiB soft heap limit. The
sweeps vary the hard limit, retained tree size, or recursion depth
independently. The same 192 MiB, 511-node, 100-frame run is the control for
all three tables. Each trial has its own process and output validation.
The first eight global stops of each trial are excluded. Percentiles use
nearest rank over the remaining pooled stopped intervals.

### Hard heap limit

| Hard limit | Trials | Stops | p50 (us) | p99 (us) | p99.9 (us) | Max (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 32 MiB | 14 | 10,387 | 1.220 | 6.590 | 14.380 | 32.460 |
| 192 MiB | 27 | 10,008 | 0.740 | 3.869 | 17.239 | 32.960 |
| 2 GiB | 129 | 10,014 | 1.000 | 4.990 | 16.880 | 46.719 |

The section 11 matrix also specifies a 256 MiB hard limit. A follow-up
on the same WSL2 host using the debug compiler from the mutator-count
sweep measured 10,232 stops across 29 trials at that limit. The stopped
p50, p99, p99.9, and maximum were 0.960, 5.360, 28.290, and 75.829 us.
The 16 MiB soft limit, 511-node tree, 100 frames, and 500,000 iterations
were held constant, and each trial passed the output and trace checks.
Select `--cell heap-256m` to reproduce it. The raw traces are in
`~/.cache/klassic-heap256.eAmvxU` on the development host.

### Retained tree

| Nodes | Trials | Stops | p50 (us) | p99 (us) | p99.9 (us) | Max (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 511 | 27 | 10,008 | 0.740 | 3.869 | 17.239 | 32.960 |
| 262,143 | 14 | 10,562 | 0.240 | 4.300 | 38.910 | 49.620 |

### Recursion depth

| Frames retaining strings | Trials | Stops | p50 (us) | p99 (us) | p99.9 (us) | Max (us) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 100 | 27 | 10,008 | 0.740 | 3.869 | 17.239 | 32.960 |
| 5,000 | 29 | 10,119 | 0.810 | 4.010 | 16.890 | 82.509 |

All five cells met the 10,000-sample minimum and measured p99.9 below
1 ms. The larger live tree had a 2.26x higher p99.9 than the control.
The deep-stack cell had a 2.50x higher maximum. The sweep does not
establish flat tails within run-to-run noise. The 2 GiB setting is the
configured heap limit, and the program does not keep 2 GiB resident.
The single-mutator runs recorded zero safepoint wait and no mutator
parks. The mutator-count sweep above measures parallel stops separately.

Reproduce with a release compiler and an empty output directory. The
script preserves the generated sources, raw JSON Lines and summaries.
The raw logs for this run are in
`~/.cache/klassic-pause-bound.StZxJk` on the development WSL host.

```sh
cargo build --release
python3 docs/gc/repro/pause-bound-sweep.py --output /tmp/klassic-pause-sweep
```
