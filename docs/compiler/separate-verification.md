# Separate compilation after 0.17.0

[PR #1016](https://github.com/klassic/klassic/pull/1016) shipped in
[0.17.0](https://github.com/klassic/klassic/releases/tag/v0.17.0).
This follow-up uses 2a9d80f8 as its base. It fixes three problems exposed by
building the portable language suite as separate libraries. It also
checks that a client can relink when its cached executable is unavailable.
See the [acceptance ledger](separate-compilation-checklist.md),
[format and link contract](compiled-modules.md) and
[host compatibility table](wasm-compatibility.md).

## What failed in the release

Of the 194 portable golden programs, six failed the source-free comparison
on each Wasm target. These tests use three separate compiler invocations
with the build cache off. Each test builds a source client, publishes its
dependency and removes the dependency source and embedded files before
building the binary client.

* Four programs had different Wasm name sections. A fifth, `tuples.kl`,
  also had different global indices in the code section. Top-level
  destructuring names depended on the length of earlier modules. The
  parser now measures these names from the beginning of their own file.
* Publishing `type_class_instances.kl` attempted to resolve `show` inside
  a generic instance before its element type was known. The Wasm linker
  now distinguishes a checked template from a callable implementation
  with a selected instance. A separate regression publishes a constrained
  function before any client exists, then invokes it on a list of integers.
* After the byte comparison passed, the compilation plan for
  `practical_lru.kl` still selected a generated record copy and a default
  argument. These definitions have synthetic locations beyond the last
  file. Registering them in the shared symbol directory lets the client
  find both objects by name and ABI.

## Verification

The native test covers all 228 golden programs. For WASI and Core the
same test uses the portable set from `tools/test_wasm.py`. It checks
for a new type check, compilation decisions for the imported module,
and differences in the complete output. The independent execution test
also covers shared CLI, cross-execution, numeric, resource and GC cases.
The [release run](https://github.com/klassic/klassic/actions/runs/52769690510)
ran all four native hosts and all twelve browser cases. The CI workflow
repeats these checks for this change.

The standard library inventory is derived from the embedded module table.
For each target every available library is published and loaded in
another process. The unavailable combinations require diagnostics.
A second test links the byte and GUI clients, removes the output and
evicts any cached copy of that image. It requires a whole-program cache
miss, object reuse, no new compilation decisions for the imported library,
and equality with a fresh source build. This includes a threaded GUI on
each native target. The ordinary GUI client and its threaded variant can
require distinct runtime conventions. A first use can create a new
specialization from checked IR.

The dependency audit edits a private body, a public body, a signature,
a layout and both public properties together. It runs at 100 and 1,000
modules on native, Core and WASI. It checks planned work before emission,
compares the incremental output with a fresh build and verifies a cache
hit on the next invocation. The application tests change an independent
caption module with private and signature edits. They check both Notes
and the KPaint drawing modules. The KPaint pixel test also removes the
sources of `paintbase`, `kvpath` and `composite` before linking.

| Check | Result |
|---|---|
| Source-free programs | 228 native, 194 WASI and 194 Core passed. |
| Libraries | 554 target and module pairs linked. Four native targets rejected std.browser. WASI rejected std.browser and std.gui. |
| Relinking after removing final images | Seven byte clients, six GUI clients and four threaded GUI clients passed. |
| Dependency edits | All 30 matched a clean build. There were 72,468 required reuse records and no unrelated compilations. |
| Application edits | 12 Notes and 14 KPaint checks passed. |
| Execution | 244 common programs matched on native Linux, WASI and Core. |
| KPaint | Windows and Linux matched WASI and Core for all 12,288 bytes of the 64 by 48 RGBA image, CRC32 1782289891, with both source and binary inputs. |

On Ubuntu under WSL 2, formatting and Clippy with warnings denied passed.
The first full Cargo run passed 1,475 tests, failed one and left the
five service or display tests to their dedicated CI steps. The failure
was the native UDP fixture. The host accepted a 9,000-byte loopback
datagram but the receiver waited indefinitely. The same executable from
0.17.0 and a Python socket test reproduced the issue. The CLI suite
passed all 571 tests in a private network namespace, including that
fixture with its original inputs and assertions. This brought the total
to 1,476 distinct passing tests. No host network settings were changed.
After the DWARF adjustment, all 90 cache and five debugger tests passed
again, along with formatting and strict Clippy.

## Native debug information

The first Linux measurements on the corrected module implementation
exceeded the clean-build limit. At 100 modules the reference and new
medians were 168.03 and 190.20 ms over 11 pairs. Across those pairs and
40 more they were 165.63 and 180.40 ms (108.92%, p95 212.65 and 239.78 ms).
The equivalent 51-pair Windows medians were 235.27 and 234.09 ms
(99.50%, p95 349.12 and 291.61 ms). At 1,000 modules Linux took
2,939.81 / 3,250.51 ms on the reference and 3,275.58 / 3,465.36 ms
on the candidate (111.42%, 11 pairs).

Sampling a 1,000-module Linux build placed 266 of 604 compiler worker
samples in ELF debug section construction. Building and querying the
DWARF file table used a linear scan for each source location. The native
backends now assign a file number on first use, keep that order in the
output and look up the number by file name. This preserves the full
line table and debugger information. The measurements below include
this change. Each paired test checked the computed answer and compared
the executable bytes.

## Performance protocol

The reference is c45f8c60. Both compiler binaries use Cargo's locked
release profile on the same Ryzen 9 5900X. Windows 11 uses rustc 1.100.1.
Linux under WSL 2 uses rustc 1.99.1 and Linux temporary storage.
[Individual samples](separate-verification.jsonl) are in milliseconds.
Each time below is the median followed by the nearest-rank p95.
Ratios use unrounded medians. At 11 trials the p95 is the maximum.

Each generated module has 100 lines. A separate entry imports the modules
and checks the result. Each trial starts with an empty cache. Each build
gets a new process. Execution and checking happen outside the build timer.
The harness restores the original source and builds it again between
independent edits.

| Host | Modules | Clean | Unchanged | Private body | Public body | API |
|---|---:|---:|---:|---:|---:|---:|
| Windows | 10 | 63.77 / 72.33 | 19.12 / 28.76 | 26.72 / 34.15 | 55.02 / 66.69 | 52.87 / 61.34 |
| Windows | 100 | 218.62 / 272.43 | 23.24 / 44.62 | 33.08 / 39.19 | 173.84 / 224.01 | 172.08 / 260.99 |
| Windows | 1000 | 2206.31 / 2429.56 | 67.54 / 78.19 | 88.00 / 104.17 | 1553.72 / 1769.58 | 1532.81 / 1645.31 |
| Linux | 10 | 26.26 / 30.75 | 3.56 / 3.87 | 7.69 / 10.11 | 22.60 / 30.98 | 22.77 / 25.65 |
| Linux | 100 | 167.30 / 253.17 | 8.43 / 11.80 | 13.50 / 20.95 | 148.18 / 214.05 | 150.66 / 187.72 |
| Linux | 1000 | 1798.73 / 1907.69 | 42.39 / 47.78 | 63.93 / 133.93 | 1544.45 / 1637.89 | 1505.47 / 1734.47 |

The first pair of ratios includes launch through exit. For the second pair,
each sample subtracts only the measured interval from process creation
to entry into the compiler's main function. It still includes preparation,
dependency discovery, checking, compilation, linking, output publication
and process teardown. The targets at both sizes are 5% unchanged and
10% after a private change.

| Host | Modules | Unchanged | Private | Unchanged excluding launch | Private excluding launch |
|---|---:|---:|---:|---:|---:|
| Windows | 100 | 10.63% | 15.13% | 4.84% | 8.96% |
| Windows | 1000 | 3.06% | 3.99% | 2.47% | 3.31% |
| Linux | 100 | 5.04% | 8.07% | 4.20% | 7.30% |
| Linux | 1000 | 2.36% | 3.55% | 2.29% | 3.47% |

The paired tests alternate the order of old and new binaries on the same
input path. Clean builds have independent empty caches for 11 pairs at
1,000 modules and 51 pairs at 100 modules (11 followed by 40).
Each runtime sample starts a fresh copy of the executable and checks its
answer. Windows uses 128 pairs and Linux uses 256. The maximum ratios are
110% for clean compilation and 105% for execution.

| Host | Modules | Old clean | New clean | Ratio | Old run | New run | Ratio |
|---|---:|---:|---:|---:|---:|---:|---:|
| Windows | 100 | 238.02 / 314.81 | 214.72 / 265.66 | 90.21% | 47.42 / 57.75 | 47.49 / 56.12 | 100.15% |
| Windows | 1000 | 4677.59 / 6164.44 | 1993.95 / 2647.92 | 42.63% | 55.20 / 69.43 | 55.22 / 67.99 | 100.03% |
| Linux | 100 | 162.98 / 266.58 | 168.13 / 218.95 | 103.16% | 2.55 / 5.00 | 2.55 / 3.99 | 99.90% |
| Linux | 1000 | 2928.58 / 3484.67 | 1831.97 / 2016.12 | 62.56% | 8.16 / 12.62 | 8.25 / 11.96 | 101.03% |

The KPaint CLI at 4fcdaf564530420ab23c23a8b123f6cd took 5144.06 / 5247.40 ms clean and 45.14 / 51.88 ms
on Windows across five trials. Each trial compared the complete images.

All clean and execution comparisons meet the 110% and 105% limits.
The paired images were byte-identical to the reference. Windows at
100 modules exceeds both incremental thresholds with launch included.
Linux at 100 modules exceeds 5% unchanged by 0.04 percentage points.
At 1,000 modules both systems pass with launch included. When measured
process launch is accounted for separately, all four comparisons pass.
No constant startup estimate or time for linking or writing the result
was removed.

## Reproduction

Build the reference and this revision in separate directories with
`cargo build --locked --release`. Set `K` and `OLD` to their respective
current and reference compiler paths and `PAINT` to KPaint's `src`
directory. Use Node with WASI Preview 1 and the Wasm features listed in
the host contract.

```sh
cargo fmt --check
cargo clippy --all-targets --all-features -- -D warnings
cargo test --locked --no-fail-fast
native="linux-x86_64 aarch64-unknown-linux-gnu aarch64-apple-darwin x86_64-pc-windows-msvc"
browser="wasm32-unknown-unknown web"
for target in native wasm32-wasip1 wasm32-unknown-unknown; do
    python3 tools/test_module_programs.py "$K" --target "$target"
done
python3 tools/test_stdlib_modules.py "$K" $native $browser wasm32-wasip1
python3 tools/test_wasm.py "$K"
python3 tools/test_gui_incremental.py "$K" $native $browser
python3 tools/test_gui_incremental.py "$K" $native $browser wasm32-wasip1 --kpaint "$PAINT"
python3 tools/test_kpaint.py "$K" "$PAINT"
python3 tools/benchmark_modules.py "$K" --verify-api --verify-layout --verify-bodies --sizes 100 1000
python3 tools/benchmark_modules.py "$K" --phases --sizes 10 100 1000 --trials 11
python3 tools/benchmark_modules.py "$K" --compare-builds "$OLD" --sizes 100 1000 --trials 11
python3 tools/benchmark_modules.py "$K" --compare-builds "$OLD" --sizes 100 --trials 40
python3 tools/benchmark_modules.py "$K" --compare-images "$OLD" --fresh-images --sizes 100 1000 --trials 256
python3 tools/benchmark_modules.py "$K" --app "$PAINT/cli.kl" --trials 5
```

The browser step in [CI](../../.github/workflows/ci.yml) provisions
Playwright and runs Chrome, Firefox and WebKit. Native host services
such as desktop window handles and OS threads still require the
appropriate host. WASI and browser capabilities are checked at link
time for reachable operations. Keep the same target, compiler and
runtime settings when distributing libraries. Rebuild modules after
a toolchain change.
