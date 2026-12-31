# Module reuse and compiler performance

For the current checks and measurements see the [0.17 verification report](separate-verification.md).
The results below predate published version 4 modules.

This report follows [the initial WebAssembly and incremental build report](verification.md).
It uses the same projects, hardware and thresholds. The compiler is built
with Cargo's release profile. [Host requirements and limitations](wasm-compatibility.md)
apply to the programs below.

## What changed

* The checked unit records referenced schemas, enum constructor choices,
  receiver dispatch and inferred numeric constraints. Generic parameters
  use positions, so changing an earlier declaration cannot redirect them.
  An inferred private function can restore its entire binding with fresh
  variables. Forward inference, ambiguous methods, open rows and unsupported
  expressions still go through normal checking.
* Wasm code refers to constructor tags and field reads symbolically. The
  linker supplies current tag numbers and field offsets. A new record
  with a previously used field name no longer forces an unrelated reader
  to compile again. Constructor arguments and callable fields still depend
  on the selected schema and method set.
* Native code can retain scalar bodies with branches, comparisons and
  direct reads from immutable records containing scalar fields. The linker
  rebinds local labels, runtime load helpers and error sites. A field order
  change invalidates the corresponding object. Code requiring independent
  root-cell or capture analysis follows the full path.
* Target-specific object archives survive alternating native, WASI, Core
  and web builds. They share syntax and checked facts. Standard library
  artifacts remain reusable across entry points. A successful partial
  native relink also saves the resulting image under the new full input
  key. The next identical build does no compilation. The driver joins
  concurrent image publication and cache writes before reporting its time.

## Verification

The audit generates independent modules of 100 lines each plus an entry
file. It changes one module in a fresh graph for each of five edits.

| Edit | Expected dependency |
|---|---|
| Add an optional parameter | Exported signature and callers |
| Add an enum | Type surface and layout table |
| Apply both changes | Both dependencies |
| Change an integer inside a private function | Private body and its link patch |
| Change the exported forwarding expression | Public body and inlined callers |

For each size and target the audit requires reuse messages for every
unaffected syntax tree, checked function and emitted object, and rejects
a check or emission for another module. The native forwarding call is
inlined. On a successful native layout patch the compiler reuses the
previous linked image and compiles just the replacement body. In that
case there are no per-object lookups to count. Each test also requires a
whole-image hit on the next request and compares the edited image with
a fresh `--no-cache` build byte for byte.

The [Linux](modules-linux-audit.jsonl) and [Windows](modules-windows-audit.jsonl)
runs cover 100 and 1,000 modules on native, WASI and Core Wasm. All 60
cases produced identical images and **zero unrelated recompilations**.
The audit runs in CI alongside the language and browser suites. These
counts describe the generated graphs. Shared name resolution, lowering,
specialization and link work can still run after an edit. A changed
dependency outside the supported object formats can require a fresh check
or generation pass.

The build-cache tests also change the meaning of existing programs.
Adding a new enum case must invalidate exhaustiveness
checks. Changing a field type, extension return type or generic bound
must give the same diagnostic with and without caching. Other cases
exercise switching among all seven targets, layout shifts, corruption,
concurrent publication and source positions.

The Windows Cargo release regression passed 834 tests. The two Unix
process tests, Redis integration and GTK widget test ran on Linux with
Redis 8.0.5 and Xvfb. All four passed. The 22 cache tests passed on both
hosts, including removal and relocation of an import. Rust formatting,
Linux Clippy with warnings denied, the Book check and the GC inventory
check passed.

## Compatibility checks

The same 244 programs passed on Windows and Linux on the native host,
Node 24 WASI Preview 1 and Core Wasm. This includes all portable cases in
the two shared fixture directories. New fixtures run by default. The
[runner](../../tools/test_wasm.py) names the platform-dependent exclusions
and checks diagnostics for unsupported host operations. Separate tests
exercise repeated collections and early wakeups from WASI sleep.

Chrome 159.0.8154.113, Firefox 162.0.1 and WebKit 27.2 each passed the
interactive progress tracker, widget editor, browser callback and static
publication checks. The test servers used the generated JavaScript.
The [CLI](../../examples/everywhere/cli.kl) also uses the shared logic.
The KPaint rendering test produced identical RGBA bytes on all three
targets (64 by 48 pixels, 12,288 bytes, CRC32 1782289891). This tests the
real compositor. The full desktop editor still needs its native host.

## Timing protocol

Ryzen 9 5900X, Windows 11 and Ubuntu under WSL 2. Each size uses 11
independent temporary graphs with a new cache. Times are milliseconds,
**median / nearest-rank p95**. Here the p95 is the slowest trial.
Ratios use unrounded medians. The project generator, edits and execution
checks are the same as in [the baseline](wasm-and-modules.md). Each
private edit changes one integer in an otherwise unchanged function and
qualifies for native relinking. The raw data also includes exported
body and signature edits. Full rebuilds of arbitrary bodies need not
have the latency of a layout-preserving edit.

Build time ends when the final output has been published. It includes
compiler initialization, discovery, reading and validating the inputs,
linking, cache writes, file synchronization when replacing an image and
publication. The separate process measurements retain shutdown and the
parent wait as well.

On Windows the harness uses QueryPerformanceCounter in the parent
immediately before CPython calls CreateProcess and on entry to the Rust
driver, before parsing arguments or starting a compiler thread. Only
that interval is charged to process launch. It includes the OS loader
and runtime startup. Pipe and argument preparation in the parent stays
in the adjusted result. No timing from a different invocation is
subtracted. Linux rows include process launch.

### Build start through publication

The median limits are 5% for unchanged and 10% for private edits at
100 and 1,000 modules. The 10-module graph is diagnostic.

| Platform | Modules | Clean | Unchanged | Private | Unchanged / clean | Private / clean |
|---|---:|---:|---:|---:|---:|---:|
| Linux | 10 | 28.43 / 105.67 | 3.62 / 4.73 | 10.96 / 14.87 | 12.73% | 38.55% |
| Linux | 100 | 181.27 / 280.10 | 8.12 / 10.97 | 16.69 / 26.58 | 4.48% | 9.20% |
| Linux | 1000 | 2859.13 / 3110.04 | 38.57 / 46.40 | 85.11 / 98.66 | 1.35% | 2.98% |
| Windows | 10 | 40.31 / 71.29 | 3.21 / 4.79 | 11.47 / 14.42 | 7.95% | 28.44% |
| Windows | 100 | 214.21 / 253.73 | 7.77 / 12.28 | 15.77 / 19.02 | 3.63% | 7.36% |
| Windows | 1000 | 3469.24 / 4162.42 | 58.10 / 71.90 | 99.15 / 126.26 | 1.67% | 2.86% |

[Windows samples](modules-windows-phases.jsonl) and
[Linux samples](modules-linux-phases.jsonl) include every trial, with
the components recorded before aggregation.

### Windows process launch

Time from CreateProcess to driver entry, measured in the same invocation.

| Modules | Clean | Unchanged | Private |
|---|---:|---:|---:|
| 10 | 17.26 / 21.60 | 13.49 / 19.47 | 14.51 / 18.81 |
| 100 | 16.49 / 30.61 | 13.93 / 18.56 | 13.78 / 17.36 |
| 1000 | 15.60 / 23.72 | 14.65 / 20.05 | 12.67 / 15.74 |

Including launch through publication gives the following results.

| Platform | Modules | Clean | Unchanged | Private | Unchanged / clean | Private / clean |
|---|---:|---:|---:|---:|---:|---:|
| Windows | 10 | 58.28 / 91.61 | 16.61 / 24.26 | 25.42 / 33.23 | 28.50% | 43.62% |
| Windows | 100 | 228.87 / 284.34 | 21.62 / 30.84 | 29.89 / 34.46 | 9.44% | 13.06% |
| Windows | 1000 | 3484.84 / 4183.91 | 72.28 / 86.73 | 113.03 / 139.88 | 2.07% | 3.24% |

For 100 modules the 5% allowance is 11.44 ms. Starting the process alone
took 13.93 ms for a warm request. Both fresh-process ratios exceed their
budgets at that size. This is why the separate launch measurement matters.

The following includes shutdown and the parent wait, excluding only the
measured launch interval. The 100-module warm ratio is 5.02% at this
later endpoint.

| Platform | Modules | Clean | Unchanged | Private | Unchanged / clean | Private / clean |
|---|---:|---:|---:|---:|---:|---:|
| Windows | 10 | 45.70 / 107.92 | 6.47 / 9.09 | 15.80 / 19.17 | 14.16% | 34.58% |
| Windows | 100 | 219.53 / 261.73 | 11.01 / 16.17 | 20.50 / 22.61 | 5.02% | 9.34% |
| Windows | 1000 | 3489.20 / 4181.30 | 61.78 / 76.34 | 104.09 / 130.77 | 1.77% | 2.98% |

### Editor session

Each of [seven trials](modules-windows-session.jsonl) starts a new
compiler. Clean includes process launch. Subsequent requests include
pipe traffic through the reply confirming output publication. The
compiler reopens inputs and verifies the output on every request.

| Platform | Modules | Clean | Unchanged | Private | Unchanged / clean | Private / clean |
|---|---:|---:|---:|---:|---:|---:|
| Windows | 100 | 200.39 / 227.65 | 6.52 / 23.69 | 13.12 / 19.03 | 3.25% | 6.55% |
| Windows | 1000 | 3559.60 / 3925.91 | 61.99 / 67.77 | 95.90 / 113.86 | 1.74% | 2.69% |

### Full process wall time

These figures include parent setup, process launch, the complete build,
shutdown and the parent wait. Component medians need not sum to the
median of the totals.

| Platform | Modules | Clean | Unchanged | Private | Unchanged / clean | Private / clean |
|---|---:|---:|---:|---:|---:|---:|
| Linux | 10 | 30.62 / 107.36 | 4.22 / 5.40 | 12.45 / 17.02 | 13.80% | 40.67% |
| Linux | 100 | 185.44 / 285.46 | 8.59 / 11.38 | 17.29 / 27.01 | 4.63% | 9.33% |
| Linux | 1000 | 2882.37 / 3134.59 | 39.04 / 46.94 | 86.69 / 100.12 | 1.35% | 3.01% |
| Windows | 10 | 63.25 / 128.24 | 19.58 / 28.56 | 30.67 / 37.98 | 30.96% | 48.49% |
| Windows | 100 | 234.19 / 292.34 | 24.96 / 34.73 | 34.07 / 38.45 | 10.66% | 14.55% |
| Windows | 1000 | 3504.80 / 4202.78 | 75.77 / 91.17 | 117.97 / 144.39 | 2.16% | 3.37% |

### Comparison with c45f8c60

Clean builds use full process time in both revisions. The limit is a
10% regression. The [Linux baseline](baseline-linux.jsonl) and
[Windows baseline](baseline-windows.jsonl) used five trials each.

| Platform | Modules | Reference | Current | Change |
|---|---:|---:|---:|---:|
| Linux | 100 | 188.30 / 222.95 | 185.44 / 285.46 | -1.52% |
| Linux | 1000 | 3112.97 / 3350.55 | 2882.37 / 3134.59 | -7.41% |
| Windows | 100 | 267.03 / 274.00 | 234.19 / 292.34 | -12.30% |
| Windows | 1000 | 5164.30 / 8300.17 | 3504.80 / 4202.78 | -32.13% |

The executable comparison builds both versions in the same source
directory. All four pairs of native images were byte-identical. Execution
uses fresh copies, includes process launch, alternates order and checks
the result of every run. The regression limit is 5%. These small changes
in wall time do not indicate changes to the generated machine code.

| Platform | Modules | Pairs | Reference | Current | Change |
|---|---:|---:|---:|---:|---:|
| Linux | 100 | 256 | 2.88 / 4.81 | 2.90 / 4.77 | +0.39% |
| Linux | 1000 | 256 | 11.04 / 13.64 | 10.95 / 14.43 | -0.84% |
| Windows | 100 | 128 | 45.54 / 51.73 | 46.16 / 52.70 | +1.38% |
| Windows | 1000 | 128 | 53.72 / 63.34 | 53.71 / 63.78 | -0.02% |

Raw pairs are available for [Linux](modules-linux-execution.jsonl) and
[Windows](modules-windows-execution.jsonl).

The [KPaint CLI](modules-kpaint.jsonl) on Windows took
3553.44 / 3639.38 clean and 45.81 / 53.10 unchanged over five
trials, including launch and exit. Each trial checked clean and warm
output bytes against each other. The same migrated application at
baseline took 3623.6 / 3954.5 clean and 65.7 / 73.2 unchanged.

## Reproduction

Use a Cargo release binary and the reference build from c45f8c60 on
the same host. Replace the example paths as appropriate. Use 128
execution pairs on Windows and 256 on Linux. The application path
refers to [the migrated KPaint tree](verification.md#kpaint).

~~~sh
cargo build --locked --release
cargo test --locked --release --test build_cache
python tools/benchmark_modules.py klassic --verify-api --verify-layout --verify-bodies --sizes 100 1000
python tools/benchmark_modules.py klassic --phases --sizes 10 100 1000 --trials 11
python tools/benchmark_modules.py klassic --session --sizes 100 1000 --trials 7
python tools/benchmark_modules.py klassic --compare-images baseline/klassic --fresh-images --sizes 100 1000 --trials 128
python tools/benchmark_modules.py klassic --app kpaint/src/cli.kl --trials 5
python tools/test_wasm.py klassic
node tools/test_browser.cjs klassic
python tools/test_kpaint.py klassic kpaint/src
~~~
