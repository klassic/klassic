# Klassic garbage collection docs

## Current state (v0.10.0)

Direct native builds (ELF on Linux x86-64, PE on Windows x86-64, Mach-O on
macOS ARM64) use the generational collector by default. `--gc=legacy`
selects the older single-generation ZGC-style collector, and
`--gc=generational` selects the generational one explicitly (also for the
canonical `--backend c` / `--backend llvm` subsets on Linux x86-64).

The generational collector has Young and Old generations, runs managed
code on several OS threads, marks concurrently, can reclaim Young objects
while an Old mark is running, and can evacuate sparse Old pages while
mutators allocate. Full collections can still occur under allocation
pressure. None of the fifteen G01-G15 capabilities is certified complete
yet.

The original G01-G15 specification, `klassic-generational-zgc-instructions.md`,
was removed from the tree on 2026-12-21. When a document here cites "the
spec" or "section 11" (latency matrix) or "section 12" (completion report),
it means that file; read it from history with
`git show 7277165:klassic-generational-zgc-instructions.md`.

Useful flags: `--gc-log` / `--gc-log-format=json`, `--gc-verify`,
`--gc-pause-samples`, `--gc-hard-max=<bytes>`, `--gc-soft-max=<bytes>`.
The full list is in the usage text (`usage()` in `src/cli.rs`).

## Where to read next

| Document | What it covers |
| --- | --- |
| [g01-g15-status.md](g01-g15-status.md) | Per-capability status of the production path, with evidence and gaps. The scoreboard. |
| [completion-plan.md](completion-plan.md) | The step plan for finishing G01-G15. |
| [latency-report.md](latency-report.md) | Hosted cross-platform latency results. |
| [pause-bound-argument.md](pause-bound-argument.md) | Source audit of what stopped intervals may do. |
| [pause-latency-2026-12-06.md](pause-latency-2026-12-06.md) | How pause timing was added and what it found. |
| [benchmarks.md](benchmarks.md) | Timing evidence and the remaining performance gates. |
| [baseline-2026-12.md](baseline-2026-12.md) | Reference numbers later steps compare against. |
| [shared-pool-plan.md](shared-pool-plan.md) | Plan for a page pool shared by Young and Old. |
| [access-inventory.md](access-inventory.md) | How to regenerate and check the GC memory-access index. |
| [canonical-cli-source.md](canonical-cli-source.md), [canonical-c-emitter.md](canonical-c-emitter.md), [canonical-llvm-emitter.md](canonical-llvm-emitter.md), [canonical-linker.md](canonical-linker.md) | The generational C and LLVM paths. |

`repro/` holds the workloads and scripts that CI and the reports above run.

The Klassic Book's GC chapter is the user-facing description.
