# Generational GC latency report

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
parks. Parallel stop behavior, dedicated-host results, throughput,
collector CPU, resident bytes, and the cross-platform matrix remain
to be measured.

Reproduce with a release compiler and an empty output directory. The
script preserves the generated sources, raw JSON Lines and summaries.
The raw logs for this run are in
`~/.cache/klassic-pause-bound.StZxJk` on the development WSL host.

```sh
cargo build --release
python3 docs/gc/repro/pause-bound-sweep.py --output /tmp/klassic-pause-sweep
```
