# Compiler verification report

Results are relative to c45f8c60. See [the Windows follow-up](#windows-follow-up)
for the latest measurements. Both project sizes meet the rebuild budgets
when process launch is accounted for separately. A fresh Windows process
still exceeds both budgets at 100 modules when launch is included.
The [design](wasm-and-modules.md) and [porting guide](wasm-compatibility.md)
describe the architecture and platform requirements.

## What ran

The initial Windows release regression passed 826 tests, with no failures.
The run used Cargo with GDB, Clang and the Git Unix tools on PATH.
An earlier run failed to create the temporary self-update ZIP. That test
passed on a separate rerun and in the final suite. The cause is unknown.
The three ignored cases and one filtered GUI test ran separately on
Ubuntu under WSL 2. Both process tests, the
integration test with a temporary Redis 8.0.5 server and the GTK widget
test under Xvfb passed.

The extended 17-test build-cache suite passed on Windows and Linux.
It also covers polymorphic signatures, a hard-link conflict during a wide
build and recovery after a failed request on the same pipe.

On Linux, 571 CLI and the original 14 build-cache tests passed. The initial run
stalled on the UDP fixture. A separate pair of Python sockets on WSL's
default loopback also lost a 9,000-byte datagram. In an isolated network
namespace with loopback and local multicast enabled, the same datagram
arrived and the unmodified suites passed. No host network settings were
changed.

Rust formatting, the Book and the GC access inventory passed local checks.
See the [pull request checks](https://github.com/klassic/klassic/pull/1013/checks)
for GitHub Actions results on the latest revision.

### Language and hosts

* On Windows and Linux, all 244 programs produced matching stdout on
  native, Node 24 WASI Preview 1 and standalone Core Wasm. The runners call
  `WebAssembly.validate` before instantiation. The Core runner checks
  the name and source-location sections. Both use the same V8 engine.
* This includes 45 of 53 existing cross-execution fixtures and 194 of 228
  native golden programs. The remaining five exercise numbers,
  `finally` and `using`, single-agent queues, the shared CLI and GC.
  Each native transcript with a golden file was checked against it.
  New fixtures run by default. The host-dependent exceptions are listed
  by capability in `tools/test_wasm.py`. File access, sockets, terminals
  and thread scheduling remain host-specific.
* The native and Wasm programs used the same application sources. The
  allocation check requires multiple collections and less than 1 MiB of
  additional linear memory for 100,000 successive records. Tests include
  embedded binary files, 200,000-element recursive values, null versus
  empty list patterns and cleanup after stack exhaustion.
* Chrome 159.0.8154.113, Firefox 162.0.1 and WebKit 27.2 each passed
  the progress tracker, widget editor and callback tests. Checks included
  storage across reloads, canvas pixels, input editing, timers, a successful
  request, a 404 and a closure retained over allocation pressure.
  Each engine also ran the generated HTML, JavaScript and Wasm files
  under a subdirectory on an independent static HTTP server. The build
  rejected a conflicting handwritten script without modifying it.
* A deterministic WASI clock test wakes a 3 ms sleep after 1 ms and
  requires another poll for exactly 2 ms. The real host still runs
  the original metrics program and checks its full transcript.
* Five negative builds checked the error location and the absence of
  output for a blocking browser delay, unsupported WASI imports of
  `std.gui` and `std.browser`, a thread and a host file write. The delay
  first compiled for standalone Core Wasm. Reusing its cache for the
  browser still diagnosed the call in the user's file.

The [example measurements](wasm-examples.jsonl) are five Windows trials
during other checks. Times are milliseconds and include process startup.
The executable measurements include Node startup, validation and execution.

| Example | Wasm bytes | Clean | Warm | Execute |
|---|---:|---:|---:|---:|
| wasm32-wasip1 | 20,066 | 37.0 / 39.5 | 24.2 / 27.4 | 95.3 / 116.9 |
| wasm32-unknown-unknown | 18,778 | 36.5 / 48.7 | 21.3 / 39.1 | 99.1 / 150.2 |
| web | 20,316 | 41.7 / 51.9 | 24.3 / 29.2 | — |

The browser bundle adds a 720-byte HTML page and an 8,340-byte loader.

### KPaint

`tools/test_kpaint.py` uses a temporary copy of KPaint's source tree.
It creates two RGBA images, applies a fractional translation, inserts
the overlay into a document and composites the layers. The code calls
the KPaint implementation of those operations. All 12,288 output bytes
matched across the three targets, with CRC32 1782289891. This exercise
covers a 64 by 48 pixel rendering path. The full desktop editor, file
I/O and native window APIs were outside that test. The project used for
both rendering and compilation was a temporary migration of a6bf2dc to
explicit exports, with panel constants annotated and clipboard image
imports narrowed. The original application checkout was left intact.

### Reproduction

Use a release build, Node 24 and Playwright with installed engines.
Replace `klassic` with the path to the release binary.

```sh
python tools/test_wasm.py klassic
KLASSIC_CHROME=1 node tools/test_browser.cjs klassic
python tools/test_kpaint.py klassic path/to/migrated/kpaint/src
python tools/benchmark_modules.py klassic --verify-api --sizes 100 1000
python tools/benchmark_modules.py klassic --sizes 10 100 1000 --trials 5
python tools/benchmark_modules.py klassic --startup --trials 15
python tools/benchmark_modules.py klassic --compare-images original-klassic --sizes 100 1000 --trials 16
python tools/benchmark_modules.py klassic --app path/to/migrated/kpaint/src/cli.kl
```

## Performance

The generator in `tools/benchmark_modules.py` creates independent modules of
100 lines, plus one entry that uses each export. Each trial starts with
an empty project cache. The timer spans process creation, reading sources,
compilation, linking and publishing the output. Each edit starts from a
restored source. A separate process executes a copy of each image and checks
the sum. The execution column includes process startup and refers to the
clean image. Times below are milliseconds, median / nearest-rank p95 of
five trials. The p95 is the largest observation. Ratios use unrounded medians.

The private edit changes an arithmetic operation in a large closed function
without changing its layout. It exercises incremental linking. Adding a
parameter or changing the length of a function exercises the full linker.
The private column does not predict arbitrary changes to closures, generic
definitions or initializers. The API edit adds a parameter with a default.
The entry still compiles. All trials use the same Ryzen 9 5900X host.
The final timed runs were sequential, after completing the test workloads.
Other activity on the host was uncontrolled. The timed measurements
precede a diagnostic change that locates host errors at their import or
call and distinguishes browser and Core Wasm object keys.

### Windows 11

| Modules | Clean | Unchanged | Private | Exported body | API | Execute | Warm ratio | Private ratio |
|---|---|---|---|---|---|---|---|---|
| 10 | 58.3 / 77.5 | 20.6 / 23.5 | 26.8 / 32.5 | 49.8 / 67.6 | 51.0 / 61.3 | 42.6 / 49.7 | 35.39% | 45.94% |
| 100 | 228.6 / 248.3 | 26.1 / 29.5 | 35.6 / 39.1 | 171.6 / 188.6 | 166.5 / 175.6 | 45.9 / 52.6 | 11.44% | 15.60% |
| 1000 | 3728.0 / 4004.9 | 104.2 / 112.7 | 126.8 / 137.0 | 3081.9 / 3110.8 | 2926.6 / 2952.5 | 55.9 / 68.7 | 2.80% | 3.40% |
| KPaint | 3548.1 / 3814.4 | 48.5 / 69.4 | — | — | — | — | 1.37% | — |

See the [original Windows measurements](baseline-windows.jsonl),
[development samples](incremental-windows.jsonl) and
[KPaint samples](kpaint-windows.jsonl). The harness compared KPaint CLI images
without launching the editor. Clean and unchanged medians before
the compiler changes were 3623.6 and 65.7 ms respectively.

### Linux under WSL 2

Both toolchains ran in the same WSL distribution and used the Linux
filesystem for source and output. The reference is a fresh build from
the c45f8c60 tree. Timing was collected after the original Windows
baseline. See [reference samples](baseline-linux.jsonl) and
[development samples](incremental-linux.jsonl).

#### Reference

| Modules | Clean | Unchanged | Private | Exported body | API | Execute | Warm ratio | Private ratio |
|---|---|---|---|---|---|---|---|---|
| 10 | 31.2 / 33.2 | 8.0 / 10.8 | 28.4 / 28.8 | 31.1 / 38.1 | 30.0 / 33.5 | 3.9 / 7.7 | 25.64% | 91.15% |
| 100 | 188.3 / 222.9 | 19.8 / 21.2 | 209.6 / 229.9 | 184.3 / 221.2 | 198.8 / 252.7 | 3.7 / 5.7 | 10.53% | 111.30% |
| 1000 | 3113.0 / 3350.6 | 155.9 / 167.1 | 3150.1 / 3245.8 | 3316.9 / 3599.9 | 3164.3 / 3557.8 | 9.9 / 10.8 | 5.01% | 101.19% |

#### Development build

| Modules | Clean | Unchanged | Private | Exported body | API | Execute | Warm ratio | Private ratio |
|---|---|---|---|---|---|---|---|---|
| 10 | 27.8 / 31.4 | 3.2 / 3.4 | 9.7 / 10.1 | 24.7 / 27.7 | 24.4 / 24.6 | 4.1 / 6.8 | 11.58% | 34.92% |
| 100 | 183.9 / 197.8 | 7.2 / 8.0 | 15.2 / 17.7 | 134.4 / 151.8 | 144.0 / 162.7 | 3.4 / 7.1 | 3.94% | 8.29% |
| 1000 | 2898.5 / 2991.3 | 43.3 / 48.9 | 77.7 / 90.8 | 2600.0 / 2663.1 | 2643.5 / 2875.0 | 8.5 / 9.2 | 1.49% | 2.68% |

### Invalidation

The public signature edit changed `part0` and its consumer. The
[Windows](api-windows.jsonl) and [Linux](api-linux.jsonl) audits verified
zero unrelated recompiles at both sizes on native, WASI and Core Wasm.
The harness checked every other module for syntax and checked-function
hits, required reuse of the out-of-line machine body or both Wasm objects,
and rejected any fresh check or object emission reported for them.
The native forwarding call is inlined into the affected entry. All 12
incremental artifacts matched a fresh `--no-cache` build byte for byte.
This is evidence for the generated dependency graph. A change to an enum
layout, an instance or an inlined body can have a different impact.

### Initial performance gates

The limits apply independently at 100 and 1,000 modules. Warm and private
ratios use the current clean build. Changes in clean and run time use the
c45f8c60 median on the same system. Negative changes indicate lower times.

| System | Modules | Warm ≤5% | Private ≤10% | Clean change <10% | Run change ≤5% |
|---|---:|---:|---:|---:|---:|
| Windows | 100 | 11.44% **miss** | 15.60% **miss** | -14.41% | 11.43% **miss** |
| Windows | 1000 | 2.80% | 3.40% | -27.81% | 0.56% |
| Linux | 100 | 3.94% | 8.29% | -2.35% | -8.64% |
| Linux | 1000 | 1.49% | 2.68% | -6.89% | -14.03% |

On Windows at 100 modules, the warm budget is 11.43 ms and the
private-edit budget is 22.85 ms. The measurements are 26.14 and 35.65 ms.
The [Windows startup probe](startup-windows.jsonl) measured the same
binary running `--version` at 15.87 / 18.75 ms over 15 runs. The command
does no module discovery, validation, compilation or linking. The
[Linux probe](startup-linux.jsonl) was 1.65 / 21.89 ms. None of these
values were deducted. A different process model or host would need its
own evidence. Making the clean build slower would defeat the purpose.

On Linux at 100 modules the private edit took 18.52 ms before the final
linker change. The compiler now borrows unchanged object bytes and
overlaps loading the reference image with compiling the edited function.
The median fell to 15.24 ms. Windows at 1,000 modules improved from
154.40 to 126.83 ms for this edit. Snapshot numbers are wall times on
the same machine and include filesystem synchronization.

The original Windows 100-module execution comparison went from 41.21 ms
to 45.92 ms. It misses the 5% limit. As a control, the two compilers
built programs in the same input directory. The complete executables
were byte-identical at both 100 and 1,000 modules. A separate
[paired run](paired-windows.jsonl) alternated launch order for 16 trials
and reused each file. Median / p95 was 18.23 / 36.77 ms before and
18.21 / 37.36 ms after at 100 modules. At 1,000 modules the figures were
20.78 / 42.15 and 20.38 / 43.74 ms. Process and file startup explain
why these short runs are sensitive to the measurement protocol. The
control did not replace the original five-trial result.

A [five-trial recheck](recheck-windows.jsonl) of the 100-module
Windows project after the diagnostic change measured clean builds at
246.54 / 280.07 ms, unchanged builds at 28.82 / 31.79 ms (11.69%),
private edits at 40.20 / 41.60 ms (16.31%) and execution at
40.70 / 48.67 ms. Both rebuild limits still failed. The execution
regression did not repeat. With a console attached, 15 invocations
of `--version` took 15.51 / 18.38 ms. Even that startup median
exceeds the recheck's unchanged budget of 12.33 ms. The version
probe also parses arguments, starts a thread, prints and exits. It
cannot isolate the cost of process launch.

### Windows follow-up

These [fresh process samples](phases-windows-pr.jsonl) measure each
invocation directly. The parent records the wall time immediately
before the subprocess call and the compiler records it on entering
Rust main. This interval includes parent launch overhead, the OS loader
and runtime initialization. It is not a kernel-only measurement.
The driver uses a monotonic clock from main through publication, including
argument parsing, thread creation, source discovery, checking, linking,
output validation and writing. A second timer starts before source reading.
The parent measures total elapsed time with a monotonic clock through
process exit. No version-command time is subtracted.

The original Windows samples linked above used wall timestamps at the two
entry points. To avoid a mismatch in clock resolution on Windows CI,
the current harness reads QueryPerformanceCounter in both processes
at those same points. The interval definitions and checks are unchanged.
The [five-trial counter recheck](phases-windows-qpc.jsonl) below
ran under a different host load. Compare rebuilds within the same
series. Use the paired runs below for execution comparisons.

| Modules | Interval | Clean | Unchanged | Private | Warm ratio | Private ratio |
|---|---|---:|---:|---:|---:|---:|
| 100 | Before main | 24.96 / 473.38 | 18.60 / 23.92 | 18.93 / 22.35 | — | — |
| 100 | Launch to publication | 319.97 / 824.86 | 28.33 / 35.57 | 37.77 / 45.61 | 8.85% | 11.80% |
| 100 | Main to exit | 304.15 / 358.74 | 14.29 / 15.72 | 24.89 / 28.97 | 4.70% | 8.18% |
| 100 | Main to publication | 296.76 / 351.48 | 9.47 / 11.65 | 18.84 / 23.26 | 3.19% | 6.35% |
| 1000 | Before main | 19.41 / 27.83 | 15.44 / 16.05 | 13.26 / 14.59 | — | — |
| 1000 | Launch to publication | 4213.08 / 4857.76 | 74.05 / 85.19 | 97.24 / 115.76 | 1.76% | 2.31% |
| 1000 | Main to exit | 4207.93 / 4853.36 | 64.05 / 73.71 | 86.86 / 107.38 | 1.52% | 2.06% |
| 1000 | Main to publication | 4193.75 / 4829.52 | 60.09 / 69.95 | 83.15 / 103.25 | 1.43% | 1.98% |

The original series follows.

Each cell shows median / p95 in milliseconds across five trials.
For the main-to-exit row, subtract the measured pre-main interval from
each corresponding total **before** computing the median. This retains
shutdown and parent wait overhead. Ratios use unrounded medians within
each row. Component medians need not add up to the total median.

| Modules | Interval | Clean | Unchanged | Private | Warm ratio | Private ratio |
|---|---|---:|---:|---:|---:|---:|
| 100 | Before main | 16.52 / 383.69 | 13.66 / 16.39 | 13.07 / 14.68 | — | — |
| 100 | Launch to exit | 237.59 / 684.27 | 24.44 / 28.66 | 33.13 / 38.35 | 10.29% | 13.94% |
| 100 | Launch to publication | 229.42 / 679.12 | 21.74 / 25.92 | 28.87 / 34.69 | 9.48% | 12.58% |
| 100 | Main to exit | 221.06 / 300.58 | 10.77 / 13.97 | 20.02 / 25.28 | 4.87% | 9.05% |
| 100 | Main to publication | 212.90 / 295.43 | 8.08 / 11.25 | 15.98 / 21.61 | 3.79% | 7.51% |
| 1000 | Before main | 16.93 / 20.73 | 15.16 / 19.09 | 14.25 / 15.11 | — | — |
| 1000 | Launch to exit | 3645.15 / 4501.25 | 74.20 / 101.97 | 108.09 / 122.17 | 2.04% | 2.97% |
| 1000 | Launch to publication | 3632.17 / 4483.03 | 70.46 / 97.55 | 102.96 / 118.07 | 1.94% | 2.83% |
| 1000 | Main to exit | 3628.21 / 4486.72 | 57.61 / 82.88 | 92.98 / 107.36 | 1.59% | 2.56% |
| 1000 | Main to publication | 3615.24 / 4468.49 | 53.87 / 78.46 | 87.85 / 103.26 | 1.49% | 2.43% |

For [editor sessions](session-windows-pr.jsonl), clean includes process
creation and the first request. Rebuilds include the entire round trip
from sending a request to receiving the publication acknowledgement.
Each request still starts a fresh compiler thread. No file-watching
assumptions or timestamp-only shortcuts are involved.

| Modules | Clean | Unchanged | Private | Warm ratio | Private ratio |
|---|---:|---:|---:|---:|---:|
| 100 | 197.90 / 261.17 | 8.26 / 9.02 | 13.12 / 18.69 | 4.17% | 6.63% |
| 1000 | 3367.75 / 3548.99 | 50.60 / 72.03 | 74.84 / 104.16 | 1.50% | 2.22% |

The five fresh-process trials measured execution at 44.66 / 47.72 ms
and 54.13 / 65.24 ms. The first still exceeds the historical limit.
To reduce sensitivity to launch order and a changing system load, the
[paired comparison](paired-windows-pr.jsonl) ran a fresh copy of each
compiler's output in alternating order 32 times per size. The complete
images were identical. At 100 modules the old and new results were
42.93 / 51.62 and 44.24 / 54.96 ms (+3.06%). At 1,000 they were
50.66 / 59.94 and 52.31 / 64.22 ms (+3.25%). Both paired median
changes are below 5%. The comparison includes executable launch time.

Reproduce with a release compiler and a matching baseline compiler.

~~~sh
python tools/benchmark_modules.py klassic --phases --sizes 100 1000 --trials 5
python tools/benchmark_modules.py klassic --session --sizes 100 1000 --trials 5
python tools/benchmark_modules.py klassic --compare-images original-klassic --fresh-images --sizes 100 1000 --trials 32
~~~

### Linux follow-up

The [five-trial recheck](phases-linux-pr.jsonl) includes process launch
through exit on WSL 2. All times are median / p95 in milliseconds.

| Modules | Clean | Unchanged | Private | Warm ratio | Private ratio |
|---|---:|---:|---:|---:|---:|
| 100 | 169.06 / 304.03 | 7.03 / 16.67 | 14.82 / 14.86 | 4.16% | 8.76% |
| 1000 | 2922.58 / 3352.42 | 36.96 / 42.79 | 65.52 / 114.80 | 1.26% | 2.24% |

Fresh copies of byte-identical native images still showed a difference
above 5% at 1,000 modules in the [32-pair run](paired-linux-pr.jsonl).
We repeated the comparison with [256 pairs](paired-linux-256.jsonl)
per size. Execution includes launch. The sign changed at both sizes,
so these measurements do not establish a speedup.

| Modules | Pairs | Reference | Current | Median change |
|---|---:|---:|---:|---:|
| 100 | 32 | 2.967 / 4.000 | 3.052 / 8.659 | +2.87% |
| 1000 | 32 | 3.783 / 12.021 | 4.100 / 11.464 | +8.39% |
| 100 | 256 | 2.297 / 3.416 | 2.213 / 3.498 | -3.65% |
| 1000 | 256 | 10.652 / 15.438 | 10.384 / 15.526 | -2.52% |

## Independent compilation and linking

* Discovery follows imports and checks paths and packages. The driver
  re-reads sources to validate content. When a graph changes, the frontend
  restores unchanged syntax trees and module-local spans from a versioned
  archive. Its serialized interface includes exported signatures, types,
  constraints, extensions and instances. It also retains implementation
  trees for specialization.
* The checked-unit key includes a function body and referenced
  signatures. Quantified variables use positions in that signature.
  The checker binds them to fresh inference variables on reuse.
  It restores numeric facts and binding uses, including explicit
  parametric functions over lists and functions with written numeric
  constraints. A different inferred constraint, an open method, a row
  variable or a dependency on a concrete nominal layout can require a
  fresh check. Tests shift the preceding declaration's type variables,
  compare fresh output and then check an invalid generic body.
* Native integer bodies retain machine text, local symbols, branches,
  control-flow events and relative debug records. The linker rebinds
  overflow exits to the current source. A single eligible change can
  also reuse the complete code layout when frame, report, debug and
  relocation records agree. A mismatch falls back to normal generation.
  macOS page signatures are recomputed after incremental linking.
* Wasm uses symbolic object code, data addresses, table slots and imports.
  Independent reachable functions compile in waves. The linker resolves
  references and emits results in deterministic order. A changed layout
  can presently invalidate more Wasm objects than necessary.
* The standard-unit archive is shared across entry files in the selected
  cache. The driver checks full keys and checksums. Writes publish by
  rename. Parallel writers can lose reuse opportunities. A whole-image
  hit skips checking and generation. Cache directories must be trusted.

On a source miss, the driver compares the last exported surface of the
module and reports a signature, layout or source change. That comparison
is diagnostic. The compiler still checks the actual body keys before
reusing code. For a native layout hit, decoding borrows the archive's
unchanged machine bodies. With more than one worker the loader can read
the linked image while the compiler builds the replacement object.
The object-only pass omits runtime and executable container emission.

The full program still participates in name resolution, generic
specialization, some checking and lowering after a layout-changing edit.
The native backend regenerates frames, runtime code and functions outside
the eligible subset. Zero recompilation of every unaffected dependent on
every public change is not established.
