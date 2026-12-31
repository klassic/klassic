# WebAssembly and separate compilation

See the [verification report](separate-verification.md) for measurements and
acceptance checks, and [host and library compatibility](wasm-compatibility.md)
for current features.

Design proposal against c45f8c60. The milestones below describe intended
behaviour. They do not describe features shipped in 0.16.0.

[Published modules](compiled-modules.md) describes the executable build
path for independent libraries. The [acceptance ledger](separate-compilation-checklist.md)
records implementation coverage and verification against the original goals.

## Existing path and separation points

1. The CLI reads the entry and calls `modules::find_modules` before
   `src/main.rs::compile_or_find`. Keep the syntax crate as the sole grammar.
   Cache imports alongside local byte spans so an unchanged file need not be
   tokenized to discover its edges. Revalidate the package search paths too.
2. `klassic-native/src/lib.rs::parse_modules` already schedules independent
   parses on up to eight threads. Its source offsets depend on the whole
   bundle. Change persisted coordinates to (module identity, local range).
   Name resolution must import symbols from explicit exports. Include negative
   lookup dependencies for wildcards and extension candidates.
3. `resolve_program` feeds a combined expression to `CheckedProgram::check_written`.
   `compile_internal` may retry with additional implicit imports. Record those
   edges and resolve them before looking up a checked unit. Infer each private
   definition locally. Load annotated signatures for imported definitions.
4. Freeze checked bindings into a typed, versioned unit. Use logical package,
   module and declaration identifiers, independent of arena addresses. Store
   local source ranges, generic bodies, dictionaries, capture layouts and
   explicit cleanup edges for normal and nonlocal exits.
5. Today `compile_new_program` prunes definitions, shares late bindings,
   specializes generics, lowers numeric types, helpers and extensions, then
   checks proofs. Separate the checked boundary from specialization. Cache
   generic instantiations by definition, type arguments, selected instances
   and ABI. Record body dependencies for specialization and inlining.
6. Native emission selects X64Linux, X64Windows or Arm64 at the end of that
   function. Keep native instruction selection. Feed both it and Wasm the
   same resolved operations. Separate target capabilities from the choice
   of executable writer. Reject unsupported operations at their source span.
7. Persist three independent records per unit (interface, typed body and
   target object). Include format version, compiler and runtime identities,
   feature flags, embedded inputs, integrity checks, diagnostics and edges.
   Separate source, public signature, layout/calling convention and body
   digests. An ordinary implementation edit must leave caller objects intact.
8. The internal linker resolves definitions, rejects missing and duplicate
   symbols, visits initializers in source import order, traces from entry,
   exports and effectful initializers, deduplicates specializations, assigns
   addresses or Wasm indices, applies relocations and writes the image.
   Preserve existing cyclic-import diagnostics. Include runtime helpers and
   precompiled standard modules in this process.

## Cache and scheduling

The current `src/cache.rs` stores complete images and diagnostics keyed by
all input text. A hit avoids code generation but still discovers modules.
Retain the whole-image fast path. Validate per-unit dependencies on a miss.
Use immutable content-addressed records and publish the graph last via an
atomic rename. Reject truncated records, unknown versions and invalid
references as misses. Never execute bytes from an untrusted project cache.
After a move, deletion or package change, rediscover affected resolutions.
Sort ready work by module identity and diagnostics by source position.
Compare one worker against multiple workers byte for byte. Expose decisions
and phase durations on stderr. Clean only compiler-owned entries.

## Wasm runtime decision

| Strategy | Hosts | Time and memory | Size and implementation | Sharing |
| --- | --- | --- | --- | --- |
| Linear memory, precise tracing | Core Wasm including WASI Preview 1 | Explicit root writes and heap metadata, predictable object layout | Collector adds code and root maps | Shares native lifetime rules and layout logic |
| Wasm GC | Requires GC reference types in every engine | Host tracing, less explicit bookkeeping, host-dependent pauses | Smaller collector, new reference lowering and FFI bridges | Limited representation reuse |
| Both | Requires two tested configurations | Conversions and two root domains when mixed | Largest validation and maintenance cost | Can select by host later |

Start with precise nonmoving mark and sweep in linear memory. Keep live
references in shadow frames across allocation and host calls, pin exported
handles until release, and trace closure environments and cycles. Reclaim
unreachable memory independently of deterministic `finally` and `using`.
Measure pause time, peak pages, emitted bytes and throughput before revisiting
Wasm GC. Do not port native pointer coloring or assume a 64-bit address.

The initial design aimed at core Wasm 1.0. The implementation uses
bulk memory, multiple results, tail calls and exception handling in
addition to a single unshared 32-bit memory. Emit a name section and a PC-to-source map. Use direct binary emission
and independent validation. WASI uses preview1 imports and an exported
`_start`. The browser host uses generated glue with length-delimited UTF-8,
checked buffers and handle tables for callbacks. Keep DOM, events, Canvas,
fetch, asynchronous completion and storage in the browser adapter. Share
GUI control state and event semantics. Diagnose OS handles, arbitrary native
FFI and thread requirements before emission.

## Dependency order and gates

1. Capture end-to-end release baselines for 10, 100 and 1,000 modules and
   actual apps. Include process startup, linking, output and runtime checks.
2. Extract the checked boundary and common lowering. Check native output,
   source positions, proofs and diagnostics before enabling a new backend.
3. Introduce interfaces and persistent typed units, then target objects and
   the native linker. Cover private changes, wildcard resolution, embedded
   files, generics, instances, parallel writers and interrupted builds.
4. Add Wasm object emission and linking for both hosts, memory management,
   WASI CLI and cross-target language conformance. Validate binaries
   independently and compare output and failures with native execution.
5. Generate browser bundles and serve them locally. Run a real GUI and
   shared logic in Chrome, Firefox and WebKit. Publish a standard module
   compatibility table and exercise packaged standard units.
6. Validate worker controls, clean, timings and explanations. Require no
   unaffected recompiles on API changes, warm builds at most 5% of clean,
   private edits at most 10%, clean regression under 10% and execution
   regression under 5% on both larger sizes. Publish medians and p95s.

Every stage requires regressions, CI, performance comparison and Book updates.
A passing example alone cannot qualify a target.

## Windows baseline before compiler changes

Release c45f8c60 on Windows 11, Ryzen 9 5900X, 24 logical processors.
Run `python tools/benchmark_modules.py target/release/klassic.exe`.
Each project imports N modules of 100 lines each from one extra entry file.
Five independent temporary projects per size, wall time from process launch
through linking and output, in milliseconds, median / nearest-rank p95.
With five trials the p95 is the maximum. See baseline-windows.jsonl for
the raw observations. Background CPU and filesystem activity were uncontrolled.

| N | clean | unchanged | private edit | exported body | API edit | execute |
|---|---|---|---|---|---|---|
| 10 | 50.8 / 65.0 | 25.6 / 30.3 | 56.3 / 57.5 | 50.0 / 54.2 | 47.6 / 92.4 | 42.0 / 51.1 |
| 100 | 267.0 / 274.0 | 46.3 / 49.8 | 199.8 / 226.7 | 204.8 / 266.6 | 195.1 / 229.3 | 41.2 / 45.2 |
| 1000 | 5164.3 / 8300.2 | 296.8 / 346.8 | 3330.7 / 3580.0 | 3140.6 / 3443.9 | 3364.6 / 3378.2 | 55.6 / 76.3 |

Each edit starts from restored source. The harness runs a copy of each
executable and checks the sum outside the build timer. Execution includes
process startup. Warm medians are 17.3% and 5.75% of clean for the two
larger sizes. Private edits cost 74.8% and 64.5%. Both miss the goals.
The driver discovers and reads the graph even on hits. Any source change
invalidates the whole executable. These measurements do not isolate phase costs.

KPaint CLI (a6bf2dc, temporary explicit-export migration, panel constants
annotated and clipboard image imports narrowed) took 3623.6 / 3954.5 clean
and 65.7 / 73.2 warm. Use the same command with `--app path/to/src/cli.kl`.
The application check compares clean and warm bytes without launching the GUI.
