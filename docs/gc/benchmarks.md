# GC timing evidence and remaining performance gates

The full performance contract is section 11 of the original G01-G15
specification (see [README.md](README.md)). No dedicated-machine, three-platform generational latency result
is available. Direct ELF, PE and Mach-O builds default to the generational
collector. Use `--gc=legacy` for the legacy baseline.

## 2026-12-06 direct-backend `--gc=generational` pauses

`--gc-log` now times every pause of the direct generational path. On one
shared x86-64 machine, 3370 pauses over five runs of six workloads: none
above 100 us (largest 75.9 us), 99 % at most 10 us, smallest 620 ns. Method,
table, the six causes of the earlier 1-157 ms pauses and everything this does
not show (throughput is several times below the legacy collector's) are in
[pause-latency-2026-12-06.md](pause-latency-2026-12-06.md). Reproduce with
`docs/gc/repro/pause-bench.sh`.

`--gc-log-format=json` enables generational GC logging on stderr. The direct
Linux, Windows and macOS executables emit one `summary` object at exit with
the same counters as the text report. All objects identify `collector` as `generational` and carry an `event` field.

The direct summary counts the Old pages that own object starts reached by
the most recent mark in `old_mark_start_pages`. `old_mark_footprint_bytes`
includes object headers and padding. Both counters can include work from
an in-progress mark. An object spanning multiple pages charges its full
footprint to the page containing its header. `old_mark_covered_pages`
counts each physical page touched by marked Old objects once, including
pages occupied only by a large object's continuation.

`old_candidate_page` is the heap-relative byte offset of the Old page
selected by reclamation after a validated mark. The selector prefers
pages that can be retired and then minimizes the marked footprint.
`old_candidate_live_bytes` counts its marked object footprints including
headers and padding. Both counters are zero if there is no eligible page
or the selection was invalidated. A page must be fully inside the snapshot,
at most 25% occupied by marked objects, and have no live object crossing
either boundary. The source plan retains the marked object starts from the
page after the general mark bitmap is cleared. `old_sparse_cycles` counts
completed relocations of one page within the active Old half.
`old_only_collections` counts the subset that leaves Young in its current
space. These count separately from `collections`, which counts Young flips
including Full collections.
`old_sparse_moved_objects` counts successful Old-to-Old copies in those
phases. `old_sparse_reuses` counts RawBytes promotions allocated from
sparsely retired pages.
`old_sparse_indexed_cycles` counts sparse phases that use the bounded
inbound slot index. `old_sparse_indexed_slots` counts visited entries
whose holder pages still have the recorded incarnation and lie outside
the source page. A saturated target row uses the linear Old walk.

The direct summary includes `global_stops`, plus total and maximum times for
two intervals. `safepoint` runs from the request probe until all mutators have
acknowledged the request. `stopped` runs from acknowledgment to just before
release. Single-mutator builds without a rendezvous report zero for
`safepoint`. The legacy `pauses` counters still include local collector assist.

At exit the direct collector copies the summary counters while holding the
worker lock, after outstanding payload clearing has finished. Text, JSON and
assumption events read the saved values. A slow stderr reader therefore
cannot mix progress from later Old mark batches into the summary.

For exact percentiles, build with `--gc=generational --gc-log-format=json
--gc-pause-samples`, then capture each program run's stderr. The direct
collector emits up to 524,288 `pause` records, 262,144 `park` records and
262,144 `stall` records at exit. These three buffers reserve 16 MiB of
metadata space only when sampling is enabled.

At a safepoint poll, park timing starts after the mutator flushes its
buffers, just before it publishes its blocked state, and ends when it
reenters managed execution.
It includes the scheduler's wakeup delay. Threads
already blocked in I/O or waiting for the registry gate emit no park record
for those waits.

A `stall` measures the allocating mutator's delay when the collector still
has work pending before a flip. It includes that mutator's assistance and
excludes the separately timed relocation finish pause. The value in
`stall_ns` contributes to `total_stall_ns`. Adding stall and assist times
would count some work twice. Park and stall records identify the registry
slot, which can be reused after a thread exits.

The percentile tool rejects truncated runs and
reports post-warmup sample counts and the nearest-rank p50, p99, p99.9 and
maximum in nanoseconds. Use `--warmup-parks` and `--warmup-stalls` to discard
initial events of each type. Before warmup it checks the count, sum and
maximum for stalls against the summary. Logs from older releases have no
stall samples. The tool reports how many logs include this measurement
and returns `null` for the distribution when there are no observations.

```sh
python3 docs/gc/repro/global-pause-samples.py --warmup-samples 200 run-*.jsonl
```

Each native CI test job uploads a `gc-acceptance-<OS>-<arch>` artifact with
the JSON summary and pause, park and stall records for the same 1-, 2- and
8-mutator acceptance workload. These shared-runner traces provide functional
evidence and timing samples. The acceptance workload is shorter than the
10,000-stop performance runs in section 11.

### Shared WSL measurement, 2026-12-07

The `mark-young-overlap.kl` workload was run with 180,000 allocations per
mutator on four mutators. Each run printed `47185920000` and `3342336`.
(Step 1.6 later added a fifth, writer thread to the workload; these
figures predate it.) The
host had a Ryzen 9 5900X with 24 logical CPUs. Workspace tests ran on the
same shared host. The first 200 global stops per run were excluded from
the pause percentiles. The table pools two runs for each implementation.

| Metric | Fixed semispace reservation (`ec98ea7`) | Published Young footprint |
| --- | ---: | ---: |
| Global stop samples | 10,856 | 12,340 |
| Stopped p99.9 / max | 105.4 / 703.4 us | 86.8 / 190.8 us |
| Time to safepoint p99.9 / max | 20.4 / 151.1 us | 702.5 / 1,244.9 us |
| Young or full collections per run | 2,813 | 2,813 |
| Full collections per run | 2,809 | 0 |
| Allocation stalls per run | 2,810 | 1 |
| Longest allocation stall | 271.9 ms | 134.9 ms |
| Wall time per run | 131.90–142.00 s | 24.58–28.32 s |
| Peak RSS per run | 151,872 KiB | 118,656–119,232 KiB |

The shorter 15,000-allocation-per-mutator legacy run timed out at 90 seconds,
so it yields no comparable legacy throughput. These are shared Linux
measurements. The section 11 dedicated-machine matrix remains open.

### Shared WSL measurement with mutator park samples, 2026-12-08

Commit `362ad6c`, same four-mutator workload and expected output. Two
runs pooled after dropping 200 global stops and 200 park events from each
run. These runs used WSL on the shared Ryzen 9 5900X host.

| Metric | Result |
| --- | ---: |
| Global stops sampled | 11,775 |
| Stopped p99.9 / max | 62.55 / 417.53 us |
| Time to safepoint p99.9 / max | 504.53 / 2,690.24 us |
| Mutator park samples | 17,343 |
| Mutator park p99.9 by slot | 375.99–569.83 us |
| Longest mutator park | 2,736.63 us |
| Young or full collections per run | 2,813 |
| Full collections per run | 0 |
| Young collections overlapping marking per run | 2,351–2,361 |
| Allocation stalls per run | 1 |
| Longest allocation stall | 167.65 ms |
| Wall time per run | 34.95–38.23 s |
| Peak RSS per run | 119,040–119,232 KiB |

The wall times include sample collection and output. For a serial
comparison on the same host, the four calls to `churn` ran one after the
other, each with 10,000 allocations. Three runs per collector printed
`2621440000` and `3342336`. Neither collector emitted GC logs.

| Collector | Wall time | Peak RSS |
| --- | ---: | ---: |
| Generational | 2.00–2.20 s | 120,000–120,192 KiB |
| Legacy | 9.06–16.07 s | 37,824 KiB |

A dedicated-host comparison and a completed legacy run of the parallel
workload remain open.

With `--gc-verify`, direct executables validate headers and published extents
in both generations at exit. A second walk checks colored pointer fields and
remembered slots against an object-start bitmap built by the first walk.
Untracked Old-to-Young slots can belong to dead Old objects and may still
hold retired Young addresses. Verification does not require logging.

For the direct Linux x86-64 heap, `--gc-large-pages=try` requests a 2 MiB
HugeTLB mapping and falls back to the ordinary mapping if Linux refuses it.
`required` exits before running Klassic code if the mapping fails. `off` uses
the ordinary mapping and is the default. `hugetlb_bytes` reports the size of
the explicit HugeTLB mapping, including the unused prefix and alignment tail.
The option leaves metadata and collector stacks on their ordinary mappings.

`--gc-hard-max=<bytes>` sizes the direct generational heap of every target
(ELF, PE and Mach-O) at build time. The default is 4 GiB: two 256 MiB Young
semispaces, of which a program uses what it needs (`production/young_size.rs`), and two
1792 MiB Old halves. Delayed uncommit keeps the 4 GiB default and uses
two fixed 128 MiB Young semispaces and two 1920 MiB Old halves. On Windows,
`--gc-uncommit-delay-ms` commits the whole heap at startup before it can
return idle pages. Use an explicit hard max to limit this commitment.
Pre-touch and huge pages default to 1 GiB with Old halves of 384 MiB. Accepted values run from 33554432 (32 MiB) to
17179869184 (16 GiB); others are build errors. A Young semispace
is the largest power of two up to a sixth of the value, capped at 128 MiB, or 256 MiB from 4 GiB on,
and the Old halves take the rest in 2 MiB steps, so the heap never exceeds
the hard max (`production/geometry.rs`). The page tables, bitmaps,
remembered sets and work stacks are sized from the same geometry, the
remembered sets and the Old mark stack for the worst case: every word of an
Old half. Linux and macOS back all of it only where it is used. Windows
commits the heap and most metadata at startup, so a large hard max needs
that much commit charge there, and the sets and the stack as they grow
(`production/on_demand.rs`).

A program starts with 32 MiB of a Young semispace, or with all of it if that is
less. Each Young flip chooses how much of the next one to use, from the bytes the
mark found alive and from what is allocated while a collection runs
(`production/young_size.rs`): few survivors keep the size small, so that the same
memory is used again, and many let it grow to the whole semispace. With
`--gc-soft-max` or `--gc-uncommit-delay-ms` the whole semispace is used from the
start.

Direct builds on every target also take the other heap bounds
(`production/bounds.rs`, `production/uncommit.rs`):

- `--gc-soft-max=<bytes>` (at most the hard max) scales the concurrent-mark
  triggers by soft max / hard max: the first Young trigger, the cap of its
  adaptive tuning, and the Old trigger and its headroom after each start.
  Marking starts at a smaller footprint; the hard max still bounds the heap.
- `--gc-uncommit-delay-ms=<ms>` lets the reclamation worker return idle free
  pages to the OS: the Young semispace that is not allocated from and the
  Old half that is not in use, once relocation has left them and the
  reclamation job has zeroed them, after they stayed idle that long. It
  releases at most 8 pages (1 MiB) per collector-lock hold, with
  `madvise(MADV_DONTNEED)` on Linux, `VirtualFree(MEM_DECOMMIT)` on Windows
  and `madvise(MADV_FREE_REUSABLE)` on macOS. The flip that makes such a
  space the allocation space again recommits its pages first
  (`VirtualAlloc(MEM_COMMIT)` on Windows, `MADV_FREE_REUSE` on macOS) and
  exits with an out-of-memory message if Windows refuses.
- `--gc-min-heap=<bytes>` (at most the soft max, or the hard max) is the
  committed size uncommit never goes below.
- `--gc-pre-touch` writes every heap page before the program starts, on
  ELF, PE and Mach-O alike (`pretouched_bytes`).

The `--gc-log` summary reports `committed_bytes` (the heap less the pages
currently released), `uncommitted_pages` and `recommitted_pages` (running
totals), `uncommit_failures`, and, for marks the Young trigger started,
`young_trigger_mark_starts` with the Young pages in use at those starts
(`mark_start_young_pages`). Large pages and a positive uncommit delay are
not combined.

On the direct Linux x86-64 build, `--gc-uncommit-delay-ms=0` without a min
heap also returns whole OS pages of retired payload as soon as reclamation
reaches them. The collector keeps the virtual reservation so those pages
fault in zero-filled on reuse. `discarded_payload_bytes` counts successful
physical discards. After a completed mark and
Young collection, the same option can return pages in the active Old half
that contain only dead continuation payload. The bounded reclamation job
checks live spans and preserves object headers. `discarded_dead_old_bytes`
counts these bytes once per Old-half incarnation.

### GitHub-hosted measurements

Run the `CI` workflow with `gc_performance=true` to collect longer traces on
Linux x86-64, Windows x86-64, and Apple Silicon. The `gc-performance-*`
artifacts contain the workload, the raw traces, and `report.json`. The script
checks the workload output and trace counters, then records global stops,
mutator parks, and allocation stalls. It targets 10,000 stops after warmup and
reports if the sample count is short. These shared-runner measurements do not
evaluate the dedicated-machine thresholds in section 11.

The hosted report discards 200 events of each type per run before pooling
the distributions. Run-level counters still cover the whole process.
The throughput numerator is the bytes of string churn checked by the
workload. Wall time includes startup and writing the log. The report also
records aggregate assist, barrier wait and allocation stall times.

`heap_reserved_bytes` includes the unused page at heap offset zero.
`metadata_reserved_bytes` covers the runtime and metadata mapping.
`committed_bytes` counts heap bytes held by the collector at exit.
The OS reports peak resident memory (peak working set on Windows), user
and system CPU time, and page faults for the workload process as a whole,
including mutators and GC workers. Linux and macOS split page faults into
minor and major faults. These counters exclude the compiler process.

With `--gc-pause-samples`, each dedicated GC worker samples its own
cumulative user and system CPU time on the first iteration, every 128
iterations thereafter and just before parking. The OS calls run outside
the collector lock. Linux and macOS use `CLOCK_THREAD_CPUTIME_ID`.
Windows adds kernel and user time from `GetThreadTimes`. Short Windows
runs may report zero because the OS clock accounts CPU time in ticks.

`gc_worker_cpu_ns` sums the last available observations of the primary,
reclamation, scanner and extra marking threads. It excludes mutator
assists and the profiler. This is a lower bound because workers can
continue after their last poll. `gc_worker_cpu_sampled` counts workers
whose last clock read succeeded, including valid zero readings.
`gc_worker_cpu_failed` counts workers whose last read failed. Compare
their sum with `primary_worker_started`, `reclaim_worker_started`,
`scanner_started` and `mark_extra_started` to identify workers that
never reached the first poll. Without sampling these CPU counters are
zero. A hosted baseline predating the counters reports them as `null`.

The [first hosted run](https://github.com/klassic/klassic/actions/runs/47861801347)
used four mutators. The long workload completed on Linux and Windows and timed
out on Apple Silicon. The separate Apple Silicon functional job passed.
After changing Mach-O string copies to use qwords and removing per-qword
fences from private reclamation ranges, the
[follow-up](https://github.com/klassic/klassic/actions/runs/47864616311) completed
two workloads on each platform. Apple Silicon took 94.2 s and 64.6 s per run.

| Runner | Post-warmup stops | Stopped p99.9 | Stopped max | Safepoint p99.9 | Longest allocation stall |
| --- | ---: | ---: | ---: | ---: | ---: |
| Linux x86-64 | 11,697 | 19.159 us | 83.934 us | 339.984 us | 48.942 ms |
| Windows x86-64 | 10,999 | 24.800 us | 57.800 us | 83.100 us | 158.675 ms |
| Apple Silicon | 12,026 | 650.000 us | 20.160 ms | 10.029 ms | 189.384 ms |

Each platform recorded 5,626 Young collections. Young collections during Old
marking numbered 4,785 on Linux, 5,481 on Windows, and 4,541 on Apple Silicon.
This long benchmark keeps a single tree live. The native 1/2/8-mutator
acceptance workload exercises Full collection separately.

The [hosted run after Old-tail reuse](https://github.com/klassic/klassic/actions/runs/47914602594)
also completed two workloads per platform on commit `845cea0`.

| Runner | Post-warmup stops | Stopped p99.9 | Stopped max | Safepoint p99.9 | Longest allocation stall |
| --- | ---: | ---: | ---: | ---: | ---: |
| Linux x86-64 | 11,591 | 18.938 us | 109.195 us | 173.953 us | 55.956 ms |
| Windows x86-64 | 11,131 | 23.700 us | 41.000 us | 108.600 us | 250.465 ms |
| Apple Silicon | 11,800 | 322.667 us | 10.404 ms | 10.022 ms | 118.031 ms |

