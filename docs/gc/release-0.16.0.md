# GC qualification for Klassic 0.16.0

On 29 December 2026 all 60 measured cases met the 1 ms objective for
**p99.9 of global stopped time**. The slowest p99.9 was 142.708 us (Hosted macOS, heap-256m).
The 785,499 post-warmup stops include individual outliers. The longest
stop was 16929.5 us (Ryzen, Windows, overlap). The longest allocation stall in
the distributions was 215148.083 us (Hosted macOS, stall-burst). The percentile
objective does not bound individual stops, waits or application latency.

## Workloads and provenance

The [reference host](baseline-2026-12.md) is a Ryzen 9 5900X with 24 logical CPUs
running Windows 11 and Ubuntu on WSL2. The local sweeps used `6ffc7931`.
The local overlap runs used the worker accounting from `b3901710`.
Builds and other tests shared this machine. The hosted runs use GitHub
runners with variable scheduling and no CPU isolation. These figures describe
release development builds, with no assurance of the same results on a dedicated server.

- [One, two and eight mutators](https://github.com/klassic/klassic/actions/runs/52459011778) and [live set and stack](https://github.com/klassic/klassic/actions/runs/52459007823) used `1cabf2b9`. The one-mutator row uses the control from the mutator run.
- [Heap sweep](https://github.com/klassic/klassic/actions/runs/52459745051) used `3ff994cb`. The [first Linux run](https://github.com/klassic/klassic/actions/runs/52459003796) reached 8,122 stops at 2 GiB. The retry raised the trial cap from 300 to 720 with the same sample floor.
- [Cyclic graph, allocation bursts, medium tree, throughput and five-mutator overlap](https://github.com/klassic/klassic/actions/runs/52461227189) used `b3901710`. This run includes the adaptive policy and worker instrumentation. Earlier measurements predate those changes.

The [sweep](repro/pause-bound-sweep.py) starts with a 192 MiB heap, tree depth 8,
stack depth 100, one mutator and 500,000 rounds. Each variant changes one
parameter. Medium and large trees have depths 14 and 17. The two graph
fixtures replace that workload. Each process discards its first eight stops.
The separate [overlap test](repro/hosted-gc-report.py) uses the default heap,
five mutators and a warmup of 200 samples. Both programs check the workload
output and collector counters before counting samples.

## Pause and wait distributions

All times below are microseconds. Stop time starts once mutators reach the
safepoint. Reach is the time to get there. Park is the highest p99.9 across
mutator slots. Stalls are allocation waits. A dash means no retained samples
of that type. Small stall counts make their tail estimates noisy.

### Ryzen, WSL2

| Case | Stops | Stop p50 | p99 | p99.9 | Max | Reach p99.9 | Park p99.9 | Stalls | Stall p99.9 | Stall max |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| control | 10,451 | 1.13 | 22.85 | 74.739 | 1888.255 | 0 | - | 0 | - | - |
| heap-32m | 10,317 | 1.9 | 9.3 | 43.53 | 241.958 | 0 | - | 56 | 36.18 | 36.18 |
| heap-256m | 10,008 | 1.19 | 19.66 | 47.34 | 144.659 | 0 | - | 0 | - | - |
| heap-2g | 10,119 | 0.37 | 20.41 | 81.139 | 7265.234 | 0 | - | 0 | - | - |
| live-medium | 10,011 | 0.36 | 14.65 | 45.329 | 576.365 | 0 | - | 2 | 11.91 | 11.91 |
| live-large | 10,051 | 0.41 | 25.11 | 117.739 | 392.426 | 0 | - | 298 | 6905.154 | 6905.154 |
| stack-5000 | 10,386 | 0.4 | 23.57 | 74.259 | 544.776 | 0 | - | 0 | - | - |
| mutators-2 | 10,114 | 2.35 | 40.97 | 131.448 | 340.867 | 3814.179 | 9336.515 | 0 | - | - |
| mutators-8 | 10,091 | 2.08 | 34.17 | 130.008 | 2371.022 | 1009.592 | 10370.716 | 2 | 7.5 | 7.5 |
| shared | 10,519 | 0.76 | 28.079 | 127.019 | 1861.294 | 0 | - | 2,561 | 5935.068 | 10380.312 |
| stall-burst | 10,128 | 1.82 | 36.848 | 87.299 | 639.625 | 0 | - | 1,624 | 72661.71 | 76140.427 |
| overlap | 17,922 | 0.8 | 20 | 70.59 | 11092.314 | 11803.551 | 19822.299 | 0 | - | - |

### Ryzen, Windows

| Case | Stops | Stop p50 | p99 | p99.9 | Max | Reach p99.9 | Park p99.9 | Stalls | Stall p99.9 | Stall max |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| control | 10,005 | 0.4 | 8.5 | 20.7 | 102.9 | 0 | - | 0 | - | - |
| heap-32m | 10,812 | 0.4 | 5.3 | 17.5 | 42.7 | 0 | - | 0 | - | - |
| heap-256m | 10,028 | 0.6 | 10.9 | 37 | 178.8 | 0 | - | 0 | - | - |
| heap-2g | 10,021 | 0.7 | 26.2 | 97.1 | 277.4 | 0 | - | 0 | - | - |
| live-medium | 10,287 | 0.1 | 5.3 | 16.3 | 82 | 0 | - | 0 | - | - |
| live-large | 10,063 | 0.1 | 3.8 | 13 | 25.4 | 0 | - | 9 | 157.8 | 157.8 |
| stack-5000 | 10,748 | 0.1 | 3.1 | 8.9 | 155.1 | 0 | - | 0 | - | - |
| mutators-2 | 10,039 | 1.3 | 13.8 | 31.5 | 192.5 | 1501.4 | 2907.9 | 0 | - | - |
| mutators-8 | 10,489 | 0.3 | 4.7 | 10.6 | 33.4 | 309.9 | 2685.1 | 2 | 11.5 | 11.5 |
| shared | 10,781 | 0.2 | 14.3 | 28.1 | 57.7 | 0 | - | 1,988 | 2968.6 | 3137.9 |
| stall-burst | 10,683 | 0.1 | 3.9 | 10.2 | 123.6 | 0 | - | 159 | 35920.8 | 35920.8 |
| overlap | 47,091 | 0.3 | 14.6 | 52.4 | 16929.5 | 5434.5 | 62384.5 | 0 | - | - |

### Hosted Linux

| Case | Stops | Stop p50 | p99 | p99.9 | Max | Reach p99.9 | Park p99.9 | Stalls | Stall p99.9 | Stall max |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| control | 10,110 | 0.762 | 2.503 | 5.484 | 20.62 | 0 | - | 0 | - | - |
| heap-32m | 10,195 | 1.115 | 3.617 | 13.514 | 19.534 | 0 | - | 85 | 2.864 | 2.864 |
| heap-256m | 10,086 | 0.696 | 2.54 | 10.424 | 23.091 | 0 | - | 0 | - | - |
| heap-2g | 10,020 | 0.691 | 6.027 | 13.243 | 485.565 | 0 | - | 0 | - | - |
| live-medium | 10,056 | 1.192 | 4.186 | 13.701 | 18.177 | 0 | - | 1 | 2.514 | 2.514 |
| live-large | 10,012 | 1.132 | 6.209 | 13.681 | 20.12 | 0 | - | 735 | 2315.689 | 2315.689 |
| stack-5000 | 10,013 | 0.962 | 4.316 | 11.928 | 126.521 | 0 | - | 0 | - | - |
| mutators-2 | 10,052 | 0.62 | 3.083 | 9.075 | 16.569 | 14.833 | 456.682 | 24 | 4.679 | 4.679 |
| mutators-8 | 10,109 | 0.804 | 4.219 | 14.774 | 59.585 | 859.849 | 4566.828 | 0 | - | - |
| shared | 10,238 | 0.751 | 7.912 | 76.575 | 89.475 | 0 | - | 3,237 | 1721.615 | 1786.011 |
| stall-burst | 10,296 | 0.661 | 4.747 | 20.902 | 116.575 | 0 | - | 858 | 24944.106 | 24944.106 |
| overlap | 13,412 | 1.071 | 5.178 | 14.162 | 594.947 | 1225.687 | 3567.807 | 208 | 1016.202 | 1016.202 |

### Hosted Windows

| Case | Stops | Stop p50 | p99 | p99.9 | Max | Reach p99.9 | Park p99.9 | Stalls | Stall p99.9 | Stall max |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| control | 10,117 | 0.2 | 2.1 | 8.5 | 42.6 | 0 | - | 0 | - | - |
| heap-32m | 10,161 | 0.2 | 0.9 | 5.7 | 20.7 | 0 | - | 10 | 3.8 | 3.8 |
| heap-256m | 10,280 | 0.3 | 2.5 | 8.1 | 17.2 | 0 | - | 0 | - | - |
| heap-2g | 10,004 | 0.5 | 9.4 | 17.3 | 40.7 | 0 | - | 0 | - | - |
| live-medium | 10,274 | 0.1 | 1.9 | 10 | 30.4 | 0 | - | 0 | - | - |
| live-large | 10,531 | 0.1 | 2.6 | 5.7 | 9.6 | 0 | - | 4 | 6.2 | 6.2 |
| stack-5000 | 11,366 | 0.1 | 1 | 2.8 | 15.1 | 0 | - | 0 | - | - |
| mutators-2 | 10,012 | 0.7 | 4 | 16.9 | 31.9 | 298.9 | 30561.5 | 8 | 4.3 | 4.3 |
| mutators-8 | 10,099 | 0.7 | 3.9 | 10.2 | 31.8 | 1093.3 | 61022.8 | 2 | 25.2 | 25.2 |
| shared | 11,250 | 0.1 | 2.1 | 32.8 | 107.8 | 0 | - | 1,702 | 7879.9 | 8968.2 |
| stall-burst | 10,671 | 0.1 | 3.1 | 11.7 | 25.3 | 0 | - | 122 | 37577.1 | 37577.1 |
| overlap | 100,781 | 0.1 | 1.4 | 3.2 | 148.4 | 31.3 | 13230.8 | 0 | - | - |

### Hosted macOS

| Case | Stops | Stop p50 | p99 | p99.9 | Max | Reach p99.9 | Park p99.9 | Stalls | Stall p99.9 | Stall max |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| control | 10,073 | 1.833 | 9.916 | 78.541 | 1587.958 | 0 | - | 1 | 1.959 | 1.959 |
| heap-32m | 10,109 | 3.167 | 20.541 | 86 | 727.083 | 0 | - | 62 | 3083.084 | 3083.084 |
| heap-256m | 10,120 | 1.916 | 10.875 | 142.708 | 2061.042 | 0 | - | 4 | 3.542 | 3.542 |
| heap-2g | 10,405 | 2 | 11.667 | 96 | 392.042 | 0 | - | 0 | - | - |
| live-medium | 10,041 | 0.458 | 9.25 | 48.709 | 2673.667 | 0 | - | 0 | - | - |
| live-large | 35,148 | 0.042 | 0.417 | 7 | 136.917 | 0 | - | 11 | 10023.958 | 10023.958 |
| stack-5000 | 10,076 | 1.083 | 13.375 | 57.667 | 10052.583 | 0 | - | 8 | 3.084 | 3.084 |
| mutators-2 | 10,029 | 0.959 | 11.416 | 33.833 | 382.417 | 10427.416 | 27049.5 | 29 | 40.167 | 40.167 |
| mutators-8 | 10,000 | 1.666 | 13 | 34.875 | 1550.166 | 10043.875 | 28284.583 | 497 | 164.083 | 164.083 |
| shared | 10,161 | 0.083 | 6.459 | 87.583 | 180.833 | 0 | - | 1,472 | 21927.042 | 27238.292 |
| stall-burst | 10,033 | 0.083 | 11.875 | 34.083 | 86.292 | 0 | - | 359 | 215148.083 | 215148.083 |
| overlap | 17,995 | 0.167 | 14.125 | 53.916 | 10055.084 | 10027.625 | 23071.542 | 58 | 5140.667 | 5140.667 |

## Five-mutator overlap and memory

Wall and CPU seconds sum all trials per row. Process CPU includes workers and
mutators. Worker CPU is the sum of sampled thread CPU clocks through each
worker's last observation, a lower bound. Mutator assists are outside that
value. The two worker columns count successful and failed observations by
worker across runs. RSS and committed memory use the largest reported value
across trials in MiB. Linux can commit virtual memory before touching it.

| Host | CPUs | Trials | Wall s | Process CPU s | Worker CPU s | Sampled | Failed | Peak RSS | Committed | Young overlaps | Most per mark |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Ryzen, WSL2 | 24 | 1 | 35.09 | 140.17 | 37.05 | 4 | 0 | 340.5 | 4096.0 | 627 | 4 |
| Ryzen, Windows | 24 | 1 | 54.65 | 204.02 | 99.59 | 4 | 0 | 264.6 | 248.8 | 899 | 4 |
| Hosted Linux | 4 | 2 | 16.83 | 48.42 | 19.04 | 6 | 0 | 371.0 | 4096.0 | 1,875 | 5 |
| Hosted Windows | 4 | 1 | 27.27 | 102.34 | 74.64 | 3 | 0 | 257.2 | 247.0 | 191 | 3 |
| Hosted macOS | 3 | 2 | 48.22 | 54.51 | 24.81 | 4 | 0 | 399.7 | 4096.0 | 1,328 | 6 |

## Throughput

The timed control omits tracing. The legacy scheduler defers thread bodies, so
the comparison uses one mutator. The harness alternates the two collectors,
discards a warmup and takes the median of three trials. Rates are iterations
per second including process startup. Delta uses legacy as the denominator.

| Host | Generational | Legacy | Delta |
| --- | ---: | ---: | ---: |
| Ryzen, WSL2 | 1,713,627 | 1,417,302 | +20.9% |
| Ryzen, Windows | 1,289,306 | 1,209,914 | +6.6% |
| Hosted Linux | 3,077,774 | 1,824,879 | +68.7% |
| Hosted Windows | 1,340,261 | 1,425,654 | -6.0% |
| Hosted macOS | 508,949 | 808,591 | -37.1% |

On macOS the generational build handled 37.1% fewer iterations per second
than legacy in this control. The control exercises a short-lived allocation loop. The concurrent collector
pays for worker startup, barriers and coordination even with a single mutator.
This comparison cannot separate those costs from scheduler variation or
establish a change relative to the previous Klassic release.

## Reproduction

Use a fresh output directory for each sweep. The [CI workflow](../../.github/workflows/ci.yml)
selects subsets of the same cells and saves raw traces as workflow artifacts.

```sh
cargo build --release --locked
python3 -B docs/gc/repro/pause-bound-sweep.py --klassic target/release/klassic --output target/sweep --compare-legacy
python3 -B docs/gc/repro/hosted-gc-report.py target/release/klassic target/overlap
```
