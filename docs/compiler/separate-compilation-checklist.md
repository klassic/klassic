# Separate compilation acceptance ledger

This checklist covers One Language, Everywhere sections 2 through 10.
The [0.17 verification report](separate-verification.md) includes the
commands, performance criteria and measurements. The
[release CI run](https://github.com/klassic/klassic/actions/runs/52769690510)
tested 1ee6b58a, including [#1016](https://github.com/klassic/klassic/pull/1016).
The follow-up uses 2a9d80f8 as its base. It corrects generated names, derived
method ownership and Wasm template publication, and indexes native
debug file numbers. See the report for the
distinction between the release and the new checks.

- [x] Shared compiler and phase boundaries. See the [phase contracts](module-boundary.md),
  [published artifacts](compiled-modules.md) and [design and roadmap](wasm-and-modules.md).
  The Rust CLI builds both backends without an external compiler or linker.
- [x] Core Wasm, WASI Preview 1 and web. The [host contract](wasm-compatibility.md)
  describes validation, GC, platform capabilities and unsupported operations.
  The browser tests exercise the generated bindings and shared application logic.

## Compilation and linking

| Gate | Implementation and scope | Verification and result |
|---|---|---|
| [x] Independent module build | Build --emit-module creates a library with no program entry | Seven-target standalone module tests passed |
| [x] Binary dependencies | Search project paths and explicit module roots for .klo | Seven-target build_cache tests passed with deleted sources, embedded file, no cache and separate compiler processes |
| [x] Exported API | ModuleMetadata::read reads the version 4 prefix independently of implementation and code | Windows metadata tests read values, aliases, constrained generics, classes, instances, extensions, records and enums. Truncated, corrupt and incompatible modules fail before linking |
| [x] ABI and toolchain | The build fingerprint covers compiler sources, runtime, standard library and locked dependencies. The prefix also checks options and the target. Code objects compare calling conventions and layouts | The toolchain/option unit test changes the encoded version and flags. The artifact test rejects a target mismatch. Both collector conventions, hidden slots and record edits passed on four native targets |
| [x] Typed IR | Serialized node types, numeric flags, methods, overload selections, local type variables, class bounds and declaration schemes. The checked tree supplies generic templates independently of native specialization order. | Checked operators, shifted inference variables, open rows, class resolution and the independent interface reader passed. Publication and import validate every declaration against the checked section in format 4. |
| [x] Relocatable code | Native fragments carry symbol, data, root, debug, trace, error, dispatch, runtime import and callback relocations. Wasm uses symbolic functions and initializers. | Seven-target binary links and source builds match. The native corpus checks compilation decisions, including callbacks and shared runtime calls. The Wasm tests move function indices, initializers, fields and constructors. |
| [x] Link semantics | Graph resolution orders and deduplicates initializers, roots reachable definitions, resolves specialization requests and links a single runtime. | Seven-target source-free diamond tests verify one initializer, clean bytes, missing and cyclic imports. Duplicate library roots, unreachable host operations, inline relocation and reordered specializations have separate tests. |
| [x] Language coverage | Reused checked definitions and target code for constrained generics, classes, instances, extensions, nested callbacks, recursion, records, enums, matching, inlining, collections, state, errors and GC. | Three-process comparison passed all 228 native, 194 WASI and 194 Core fixtures. The constrained list instance test passed with a new specialization and no provider source on all three Wasm targets. |
| [x] Standard library | The inventory reads all 80 names from the runtime bundle. Each publication checks the declaration and typed definition correspondence. | Seven targets published and imported 554 libraries. All six unavailable pairs produced the expected diagnostics. No imported function was rechecked during inventory. |
| [x] Native targets | CI builds and runs on Linux x86-64, Linux arm64, macOS arm64 and Windows x86-64. Four-target fixtures compare binary-only links with clean bytes. | All four host jobs passed the 89 build_cache tests and native regression suites in the release run. |
| [x] Wasm targets | Core, WASI Preview 1 and web link relocatable symbols and module initializers. | The release run passed 244 shared cases, host diagnostics, library publication, linkage and browser execution. |

## Incremental builds

| Gate | Implementation and scope | Verification and result |
|---|---|---|
| [x] Unchanged | The application can reuse compiled definitions when the output and any cached executable are gone. Independent syntax and checked-function hits are also required in the dependency audit. | 17 forced relinks passed. They cover bytes on seven targets, widgets on six and threaded widgets on four. No imported function was selected again and the images matched the clean builds. |
| [x] Private edits | The linker can patch stable layouts. Otherwise a dependency walk loads unaffected definitions and links them into the new image. | Both private and signature changes in a separate module preserved application code. All 12 Notes and 14 KPaint checks passed, including fresh output comparisons. |
| [x] Public body edits | Keys include selected inline bodies and concrete generic dependencies. Ordinary callers use the callee ABI. | All 30 edit scenarios in release CI preserved unrelated definitions. Four native backends also distinguish inlined from ordinary calls. |
| [x] API and ABI edits | Reverse signature and instance edges distinguish the visible binding at each reader. Method resolution validates receiver and signature. Layout dependencies follow fields and cases. | The 100 and 1,000 module tests checked 72,468 reuse records across the five edit classes. Additional tests cover shadowing, negative lookups, instances and layout changes. |
| [x] Graph edits | Source removal and rename, relocation to an explicit binary root and cyclic mixed imports | All seven targets diagnosed the missing binary and import cycle with the same cached and fresh error, preserved the previous output and linked identical bytes after relocation |
| [x] External dependencies | The cache includes embedded files, directory contents, toolchain fingerprint and compilation options. A published library contains its embedded data. | The embedded file, moved binary, target mismatch, toolchain, option, and missing-resource tests pass. Published dependencies still load after removal of the source and resource. |
| [x] Integrity | Streaming writes, chunked key comparison, checksums and atomic publication. Broken patches and bases fall back to validated inputs | build_cache covers concurrent writers, abandoned staging, damaged and truncated .klo inputs, duplicate roots, cache eviction and preservation of the last good output |
| [x] Equivalence | Source-free chains and composite feature programs byte-identical to clean on seven targets | The source-free corpus, library clients, 30 dependency edits, 26 application edits and shared execution checks match. Diagnostics and stale outputs are checked in the 90 build_cache regressions. |
| [x] Jobs | Concurrent native and Wasm library compilation, parallel parsing, native image validation and Wasm waves | Seven targets passed the 1/4-worker comparisons including diagnostics and failed multi-root publication at 76ca0878 |
| [x] Visibility | Timings, explain, no-cache, clean | The build_controls, explicit_artifacts and compiled_modules tests passed on both hosts. They check reported reuse, cache removal, binary-only loads and preservation of published files |

## Delivery and verification

| Gate | Implementation and scope | Verification and result |
|---|---|---|
| [x] Rebuild latency | The report includes total wall time, median and p95, with launch also broken out separately. The maximum ratios excluding launch are 4.84% unchanged and 8.96% private. | Including launch, both 1,000-module measurements pass. At 100 modules Windows exceeds both thresholds and Linux exceeds the unchanged threshold. Excluding only the measured pre-main launch interval, all four combinations meet both thresholds. |
| [x] Thresholds | 100 and 1,000 modules against c45f8c60. Limits are 110% for clean time, 105% for execution, 5% unchanged and 10% private, with no unrelated rebuilds. | Across both systems and sizes, clean time was at most 103.16% of baseline and execution at most 101.03%. All dependency edits preserved unrelated code. See the preceding row for launch accounting. |
| [x] Language and hosts | Shared language suite, explicit platform diagnostics and generated web hosts. | 244 portable programs matched across native, Core and WASI. All four browser scenarios passed on Chrome, Firefox and WebKit. |
| [x] Applications | CLI, Notes GUI, shared browser logic, 1,000 modules and KPaint. | 244 shared execution cases, 26 application edits and KPaint source-free pixels passed. The Windows CLI benchmark checks identical images on every warm build. |
| [x] Engineering | Rust regression, CI corpus and the reproducible verification report. | 1,476 distinct tests passed, including the CLI suite rerun in a private network namespace. Formatting, strict Clippy, 90 cache cases and five debugger cases passed again after the file index change. |
| [x] Delivery | PR #1016 merged as f0597d0f before the v0.17.0 tag at 1ee6b58a. | The release CI run passed. The follow-up PR checklist records the separate CI result for the additional regression tests and debug index. |

## Historical results

The rest of this file records the implementation work leading up to
0.17.0. Open questions and measurements below refer to the indicated
revisions. Use the checklist above for the current status.

## PR #1016 review checkpoint

At 92284a30 the source-free example run matched all 228 native images.
The seven-target inventory published and consumed 554 supported libraries.
The remaining six target and library pairs produced the expected platform
diagnostics. The subsequent client object selection fix passed 89 Linux
cache tests and strict Clippy. Its regression removes the provider source,
the application executable and its cached image. A string comparison then
links from the existing client object and matches the source build.

Extra compilation of some GUI functions after pruning remains a performance
follow-up. The timing tables below are historical. Repeating the full
performance study is outside this review checkpoint. The open rows track
the broader goal, independently of readiness to review this PR.

## Module boundary redesign

See the [phase contracts and verification order](module-boundary.md).
Revision 2132c27e still combined the dependency syntax trees before
checking. The interface-only tests for version 4 passed on Linux.
The first checks three independent units from serialized contracts.
The second reads only the public prefix of an actual CLI output, then
checks positive calls and rejects private names, invalid arguments
and unsatisfied constraints. The 84 build cache tests passed on Linux.
The three-process test replaces A without access to B source on all
seven targets. Changes to private code and an unused signature link,
but changing a used signature rejects B and preserves the last image.
The checker now serializes all named module bindings after solving.
A native library test removes checked code before compiling a client.
It verifies that wrong arguments, private access and invalid instance and
method calls are rejected at the client. A valid client reaches the missing
code diagnostic. The declaration section contains no function or variable
bodies in that fixture. Linux passed all 84 build cache tests after this
split, including byte comparisons with the source path.

Revision 62724a88 introduced immutable checked inputs to lowering and
symbolic runtime edges. The first hosted inventory found two concrete
specializations of std.http with equal lookup keys and distinct relocation
data. The revised directory preserves those variants by provider and
definition. Linux x86-64 and arm64 each published and imported 79
libraries. A local Linux run passed 87 cache tests, seven FFI tests,
89 language regressions and strict Clippy with the new instance and
member requirements. Additional validation is in progress.

Run python3 tools/test_module_programs.py with the compiler path for
the source-free native corpus. Each example is placed in a module.
Three processes build the source client, the module and the binary client
without a cache. The last process has no access to the provider source
or its embedded resources. The first audit found differences involving
forward declarations, mixed method groups and open receivers. With declaration reads, receiver-specific
selection and lexical evidence in the checked program, all 228 examples
matched at 5302dd4b. CI repeats the entire directory. Byte equality alone
does not prove object reuse. A separate test imports an array of different
closures on four native targets and rejects any new native body or object
emission. It passed on Linux along with the other 87 build cache tests.
The next runtime sharing audit found four mismatched binaries out of 228
in programs using the HTTP or concurrent runtime. Shared runtime objects
now keep the concrete variants and their individual adapter requests.
The full corpus matched again after the directory change. The callback
test now also checks dictionaries and captured fields from records of
functions. The expanded test passed for all four native targets on Linux.
The next audit tracks body generation separately from binary equality.

- [x] Check clients against physical interface bytes alone.
- [x] Keep imported function, variable, extension and instance bodies outside ordinary source inference.
- [x] Load checked IR with stable definitions for shared lowering.
- [x] Emit symbolic references directly from the backend operations.
See the current checklist above for the subsequent verification.

## Verification before the client object fix

At 1643cd1d the Linux standard library job detected a difference in the
widgets executable with precompiled dependencies. The isolated fixture
had 26 incorrect segment prefixes in shared array code. Recording the
mutator operands and binding them at link time restored exact equality.
A Linux run with all 79 supported libraries passed, with the expected
diagnostic for std.browser. A worker calling a local callback now carries
the transitive parent slots. The four-target callback test passed for
arrays, function records and this worker. All 228 binary client images
matched in that run.

The next check asks which imported functions the compiler plans to
compile before emitting code. The first comparison found changes to
destructuring names inside inlined dependencies after a preceding module
moved. Generated names now use the offset within the enclosing definition.
The dependency graph test covers distinct users of the same generic,
a reader with two specializations, reverse traversal and a changed reader.

The next Linux x86-64 run matched all 228 examples without selecting
any corpus function for compilation from the binary import. The test now
rejects such decisions. It covers a source-free provider with standard
library dependencies still supplied as source. A separate GUI test with
precompiled standard library dependencies still selects functions for
compilation. The current Linux run passed 88 cache tests and strict Clippy.

## Format revision and verification

The new symbol directory groups the checked declarations and code by
definition. The native link validates a per-object manifest of additional
symbols and source sections observed while lowering. Each definition can
have multiple materializations. The supplied-lambda graph retains sharing
and binds captures separately from local code addresses. Version 2
libraries require rebuilding. The Windows cache suite passed 83 tests
on this revision. The Linux debug run of the new stop-handler test passed
on all four native output targets. It covers both a small library wrapper
and a recursive function whose source is removed before linking.

At 71982d9b the native/WASI/Core suite matched 244 programs. The seven
inventories published 554 libraries. KPaint produced 12,288 equal bytes
with and without precompiled dependencies. The 30 dependency comparisons
and the 26 application comparisons passed. Windows ran out of memory
building rows_as_records under GC verification in the full suite.
Recheck with bounded local concurrency. Hosted CI and Docs passed for
979d10bb. Repeat the release suite, seven-target inventory, application
comparisons, timings and CI for the new format before signing off.

## Closure prerequisites and complete library inventory

The 979d10bb inventory published 554 libraries. The four native targets
each rejected std.browser and WASI rejected std.browser and std.gui.
Both remaining targets published all 80. The 30 dependency edits, the
26 Notes and KPaint edits, Docs and the Wasm CI job passed. On the
closure prerequisite change the Windows and Linux cache suites passed
78 tests, including two independent callbacks under a lock, structural
record returns from std.time and a comparison with fresh images on all
four native targets.

## Full checked-library inventory and shared native data

At 430b1dd3, publication of all 554 supported target/library pairs
reported zero omitted checked bodies. The four native targets and WASI
rejected std.browser. WASI rejected std.gui. The generated clients
matched clean images in all seven inventories. The temporary-layout
revision passed the 26 Notes and KPaint private/signature edits and
both host cache suites. The shared-cell revision passed the same 81
cache tests on Windows and Linux. Its native object inventory is separate
from the checked-body count.

## Thread entries and local callbacks

The Windows debug and Linux release suites passed 82 cache tests.
The new test publishes a thread-spawning function, removes its source,
and checks for native object reuse with identical linked bytes for Linux
x86-64 and arm64, macOS arm64 and Windows x86-64. Both local hosts also
executed the result and checked the string captured by the child thread.
Clippy, formatting and the GC inventory checks passed. The preceding full
Windows run at 430b1dd3 failed once in the installer ZIP setup. Both
installer tests passed on immediate rerun. Repeat the full suite.

## Temporary layouts and measured thresholds

The Windows debug and Linux release suites passed 81 cache tests. All four
native targets imported a binary-only Map iteration into a client that
creates a different tuple first. Each reused the tally function and
matched the fresh image. The test also checks the printed sum on a matching
host. The Linux release passed Clippy with warnings denied.

For the 979d10bb CI run, Linux at 100 modules took 3.96% unchanged and
13.36% for a private edit (2.71% and 12.52% after measuring process launch
separately). Windows took 6.80% and 10.16% (4.13% and 7.60% after launch).
Keep the original 10% private-edit target in the report. The project
owner accepts approximately 13% on this measurement and prioritizes
complete separate compilation. This does not waive correctness, unrelated
rebuilds, or the other measurement requirements.

## Deferred constraints and forward declarations

The next revision stores the equations for a forward use, the binding's
deferred operator requirements with relative origins, and the original
receiver observation separately from its final dispatch key. The Windows
debug and Linux release suites each passed 80 build-cache tests. The new
test compares fresh and reused images and exercises an incompatible
comparison method on a new type. The library inventory now fails if a
checked definition is skipped during publication.

The Windows release suite on 979d10bb passed 892 tests with three ignored
and one GUI test scheduled separately. Chrome, Firefox and WebKit passed
the 12 browser runs. Windows and Linux produced identical KPaint output
across native, Core, WASI and binary imports (12,288 bytes, CRC32
1782289891). Linux also passed all 244 portable programs.

## Operator and implicit dependency verification

Windows release at 9f12a02c passed 889 tests. Three were ignored and
one foreground display test was filtered. Linux passed the display test
under Xvfb. Both systems matched all 244 shared programs across native,
WASI and Core. All twelve browser scenarios passed on Chrome, Firefox
and WebKit. Both KPaint runs matched 12,288 bytes with CRC32 1782289891.
GitHub run 52725817998 passed the Linux x86-64 test and Wasm jobs.
The macOS native test was cancelled before acquiring a hosted runner.

The 78707922 build passed 76 cache tests on Windows and Linux, including
a binary-only test for implicit generic calls from list operators.
Both Notes and KPaint passed the 26 unrelated-edit comparisons. Linux
x86-64 stored all but 102 of the std.gui native emission events.
The operator change passed 77 Windows cache tests. The addition of two
records and an unrelated integer calculation both reused their checks.
Changing the operand type of the selected extension produced identical
fresh and cached diagnostics on Linux x86-64, Core Wasm and WASI and
preserved the previous executable.

## Nested callback and C record verification

The nested callback change passed 75 cache tests on Windows debug and
Linux release and passed Clippy. Both a private edit and an API change
in a separate caption library produced clean bytes without rechecking
or re-emitting any GUI definitions in Notes. Counts of GUI reuse events
per edit were 3,991 on each Linux target, 3,435 on Windows, 3,129 on
macOS and 54 each on Core Wasm and web. The KPaint renderer passed the
same test on all seven targets, including WASI. See the commands in
[Compiled modules](compiled-modules.md#verification).

The complete Linux x86-64 std.gui publisher stored 12,576 of 12,792
native emission events, counting both collector conventions. This
includes code outside Notes. The remaining 216 events are under review.

## Callback registration and graph changes

The Windows release suite at 3687f7c3 passed 886 tests with three ignored
and the foreground widget case filtered. The threaded PE relocation test
at 6dded690 passed with the dependency source removed. The compiler at
c3ec9ecc also resolves calls between methods in a single extension when
reloading a published library. The list extension test exercised a sibling
call on Linux x86-64, Core and WASI.

The next Windows debug build passed 73 cache tests and a new seven-target diamond test. Windows execution printed 11, 12, 13 and 42 in order, with the shared initializer running once. The callback test
compares bytes on all four native targets and runs the executable on
the matching host. In the Notes experiment a private edit to the window
title reused all 2,605 checked GUI records and 1,386 native GUI records
on Linux x86-64. Only the label module's private function was checked.
This is a count of events across compiler passes, not distinct functions.

## Parallel publication and callback verification

At 76ca0878, all seven targets produced identical compiled libraries
with one and four jobs. Two independent roots imported a common binary
dependency. The test also checked serial and parallel rebuild traces,
failure order, duplicate outputs and preservation of the earlier
libraries if one root fails. Loading both libraries after deleting all
three sources produced the same image as the original source build.

A second application put the Notes window title in its own module.
Reusing an event handler used to lose the module variables needed
by a call inside the handler. At 3687f7c3 the initial build succeeded
and both a private implementation edit and a signature edit matched
fresh Linux x86-64 builds byte for byte. A smaller four-target callback
test verified the same capture on the first build and after reloading
from disk. Windows debug and Linux release passed 71 cache tests.
The Linux GUI audit still observed 24 extra native writes and 57
uncached GUI generation events after each unrelated edit.

On the earlier 458a3951 compiler, Windows release passed 884 tests
with three ignored and the foreground widget case filtered. The
widget case passed under Xvfb. The shared suite passed on Windows
and Linux and all 12 browser cases ran on Chrome, Firefox and WebKit.
The Windows KPaint render matched the Linux render.

## Dependency and target verification after #1018

The compiler at 458a3951 (also used by 7294aefc) passed 69 cache tests
on both Windows debug and Linux release. Clippy passed. With the shared
source removed, each reader before and after a shadowing declaration
reused the binding visible at its own position. The Windows widget
application reused the checked records of 1,881 GUI functions. Linux
reused all 2,053. Of the Linux GUI generation events, 729 reused an
object, 588 wrote a new object and 69 could not yet be stored. The
Windows counts were 448, 486 and 66 respectively.

The library test covered 80 modules on seven targets. It published
554 libraries. Four native targets rejected std.browser. WASI rejected
std.browser and std.gui. Both Wasm browser targets published all 80.
All client images, including the single-threaded and threaded widget
applications on each native target, matched clean builds byte for byte.
The API audit at 100 and 1,000 modules tried five edits on each of
Linux x86-64, Core Wasm and WASI. All 30 comparisons produced identical
bytes with zero unrelated compilations. Linux matched all 244 common
programs on native, WASI and Core. The KPaint renderer produced 12,288
matching bytes with CRC32 1782289891 using precompiled libraries.

On macOS the previous run at 2ef4b086 had a correct result with no
non-promoted survivors claimed by the extra worker. At 7294aefc the
test increases the shared batch on retry, keeping all checks. Windows
observed the helper in nine trials across three batch sizes. CI run
52718993535 tracks the rebased changes.

## Relocation and reuse after #1018

The 2b9ec996 tree differs from the tested 61d51dd0 tree only in the
README update from #1018. All 68 cache tests passed on a fresh Windows
debug build and Linux release. The Linux Clippy run passed. A second
project combined class dispatch, a generic extension with inferred
types, recursion, records, enum matching, safe access and a returned
lambda. Growing the private implementation of a sibling and then
changing its public signature caused no new checks or emissions in the
unchanged module. Linux x86-64, WASI and Core Wasm each produced
byte-identical images to fresh builds. The test for the returned
lambda also requires reuse of the native caller on all four targets.

## Validation after the collector and archive changes

Windows release tests at 11e7846d passed 878 cases. Three were ignored
and one foreground widget case was excluded from this run. Linux release
tests at dfe01980 passed all 64 build_cache cases. The API audit checked
30 combinations of target, size and edit for each revision. The three
backends emitted identical bytes to fresh builds with zero unrelated
compilations. The Linux comparison at dfe01980 matched all 244 programs
across native, WASI and Core. KPaint produced 12,288 identical RGBA bytes
with CRC32 1782289891, including the compiled-library path.

The seven-target standard library run at dfe01980 published 554 of
560 inputs. All six rejections had the expected host capability diagnostic.
The threaded Linux widget client reused 702 native GUI fragments. It
rechecked 21 of 2,053 GUI functions and compiled 81 GUI fragments without
persisting them. Of the other 603 emitted fragments, some correspond
to different code after removing unreachable branches and changing
hidden global arguments. The audit still needs to distinguish these
changes from avoidable cache misses.

## Dependency audit

The checked format now replays the type relationships of monomorphic
inputs. On Linux x86-64 the three remaining context-dependent checks
during std.gui publication fell to zero. A binary-only shelf module test
shares an array element type across functions, reloads the checked bodies
and compares the resulting program to a clean build. Changing a later
reader to an incompatible result type gives the same diagnostic as a
fresh check on Linux x86-64, WASI and Core Wasm.

In the native file test the consumer writes, appends and reads a file.
It also catches a missing-file error through a cleanup clause after
removal of the source. Both bodies must be reused and the entire binary
must match. Linux x86-64 saved all 44 generation events for std.bytes.
The independent 6638d542 verification matched 244 programs on each of
Windows and Linux, twelve browser runs, and the 12,288-byte KPaint
image on each host (CRC32 1782289891). A Windows install_script test
could not find its archive on the first run. Both cases passed on a
serial rerun. The macOS job in CI run 52701997061 was cancelled before
receiving a hosted runner. Full CI verification remains open.

Interning layout roots within a single native object reduced the combined
size of 79 Linux x86-64 standard libraries from 128,302,444 bytes on
bc98e741 to 108,534,050. The number of cached std.gui generation events
was unchanged at 5,394. Both Windows debug and Linux release passed all
57 build_cache tests. The nested record case now shares a layout between
two parameters and a hidden capture, then changes the order of the inner
fields. Four native targets reused unrelated layouts and rebuilt the
affected callers, with byte equality against fresh compilation.

After 6638d542, including hidden parameters in generic imports increased
the Linux std.gui publication count from 5,283 to 5,394 native writes
out of 6,396 generation events. Both Windows debug and Linux release
passed the 57 build_cache cases, including a mutable module binding
updated by a generic callee and read by the caller. On all four native
targets, a binary-only link after adding a different specialization
reused both the caller and its two specializations and matched clean bytes.

Windows CI run 52701997061 on 6638d542 measured warm/private ratios of
6.22%/9.51% end to end at 100 modules and 1.13%/4.94% at 1,000.
Subtracting only measured time before main gives 3.59%/7.06% and
0.97%/4.79%. The paired clean comparison of fe250281 against c45f8c60
on Linux still needs work (117.84% at 100 and 110.35% at 1,000).
Windows measured 88.11% and 76.95%. Running fresh copies of the binaries
gave identical outputs. Runtime ratios at 100 and 1,000 modules were
98.89% and 100.88% on Linux, 99.91% and 100.53% on Windows.

The native Linux publication trace for std.list recorded ten object writes
across the two generation passes, with no uncached bodies. Use
`klassic build --emit-module std.list --explain-rebuild -o list.klo`
and compare against a client importing the library after pruning. The
same trace after structural ABI tracking recorded all 26 objects for
std.math. After linking table specializations and nested inline calls,
std.gui recorded 963 objects and 5,433 uncached generation events.
With named dynamic imports it recorded 2,463 objects and 3,933 uncached events.
With open dispatcher imports it recorded 2,541 objects and 3,855 uncached
events. The 1,200 previous global capture failures no longer occur.
Many of those bodies still have other unsatisfied call dependencies. These include calls, captured closures and frames. Complete coverage remains open.

Linux 1a24af68, 91ed1fab and de66e9c3 passed the 30 public API, layout and implementation edit
checks at 100 and 1,000 modules. The audit counts uncached code generation
and context-dependent type checks as rebuilds. The Windows CI benchmark
on 96df4c91 missed the latency gates. Even subtracting only measured
startup through publication, private edits took 19.07% and 14.88% at the two sizes.
On 91ed1fab Windows CI end-to-end warm/private medians were 6.13%/17.10%
at 100 and 1.46%/8.60% at 1,000. Removing only launch time and including
process shutdown gives 3.72%/14.76% and 1.30%/8.46% respectively.

The same Linux std.gui publication trace recorded 63 context-dependent
function checks after local type variable relocation, down from 479 on
91ed1fab. Generic receiver validation further reduced this to 57. The remaining cases include ambiguous declarations and methods.
Source-free default helpers, recursive generic calls, early exits and
inference variable shifts passed on all seven targets.

The specialization-order regression inserts a different lambda before
the original call, verifies reuse, edits the captured code and verifies
invalidation. All 49 build_cache tests passed on Windows and Linux.
The Linux diagnostic build stored 20 of 44 native bodies in std.bytes
and 24 of 174 in std.json. Remaining call dependencies and effects need
relocation. Published libraries and project entries now share the compiler
source and runtime fingerprint.

With lambda call edges, array method lowering and scalar interpolation,
the Linux publication stored 3,051 of 6,396 std.gui emission events,
28 of 44 in std.bytes and 26 of 174 in std.json. All seven standard
library publication and link comparisons passed, along with the 49
Windows debug and 49 Linux release build_cache tests.

The shadowing regression reused both the reader of a function and the
reader of a later array with the same name in a source-free WASI build.
Resolved signatures reduced the 57 context-dependent checks during Linux
std.gui publication to eight (four in the GUI and four in the prelude).
All 50 build_cache tests passed on Windows and Linux. On 58893b10 the
Linux Xvfb GUI equivalence test passed, including GC stress and verification.
The Windows release regression on de66e9c3 passed 861 tests, with three
ignored tests and that display case filtered.

The resolved-signature build (23d79727 after rebase) passed all 30 Linux, WASI and Core edit comparisons
with zero unrelated recompilations. Its seven-target standard library
test also passed. A new native test moves a concrete generic instance
by inserting a second generic before it. Both the importing caller and
the instance were reused on all four native targets.

Release 7609d932 passed 864 Windows regression tests with three ignored
and the display case filtered. Four concurrent publishers produced a
complete executable and subsequent cache hits agreed with clean builds.
In a separate 11-trial 100-module run, Windows clean, warm and private
medians were 197.91, 21.69 and 28.49 ms. The corresponding p95s were
684.70, 25.91 and 37.43 ms. Removing only launch yielded 5.42% and 9.02%.

The shared storage relocation build passed 52 build_cache tests on both
hosts, including the four-target foreign text and number test. It emitted
4,005 reusable std.gui fragments and 88 in std.json. Pending cases include
compiler-generated calls and the remaining captured and local calls.

Shared cells passed all seven standard library checks and the 30 edit
comparisons, with no unrelated compilations. A follow-up map test
compared clients with and without an earlier table and verified caller
reuse on all four native targets. Windows and Linux passed 53
build_cache tests, and Linux Clippy passed.

The Windows and Linux cache suites on the two changes leading to
8f19ba41 passed 54 tests each. After combining them, the Linux Redis
and Xvfb widget tests passed, and the four generated web clients ran in
Chrome, Firefox and WebKit on Windows. The closure change increased
the Linux std.gui count to 4,446 stored events. After enum singleton
relocation, it reached 4,548 of 6,396 events. The same change increased
std.json from 88 to 108 of 174. The enum test exercises a direct
constructor, a recursive constructor wrapper and a new case used before
them. It checks native object hits and compares the results with fresh
builds. A host execution test compares the entire error trace after
deleting a module containing an inlined failure.

At 8f19ba41 the full Windows release run passed 869 tests with three
ignored and one display test filtered. Linux passed the display test
under Xvfb. Both systems matched 244 shared programs on native, WASI
and Core. The KPaint native, WASI and Core runs on each host produced
12,288 matching pixel bytes (CRC32 1782289891) from both source and
compiled module inputs.

After late failure relocation, std.gui recorded 4,713 stored events.
At 9c1f1aa4 the count rose to 5,004 of 6,396, with four remaining
context-dependent type checks. The same trace for std.bytes stored
34 of 44 events and std.json stored 118 of 174. All 57 cache tests
passed in Windows debug and Linux release. The four native targets,
WASI, Core and web reused an inferred recursive definition when two
callers instantiated it with different element types.

Callback construction now relocates the ordinal and replays membership in
the client dispatcher. The callback array test requires hits for the
constructor, body and caller after adding a lambda to an earlier module.
It compares all four native targets with fresh bytes and checks for 165 on
the host. Windows debug and Linux release passed all 57 tests. The Linux
std.gui trace shows 5,283 stored events of 6,396, and three remaining
context-dependent checks. In particular a function hidden by a later
array declaration can be loaded before that array enters scope.
std.json stored 130 of 174 events.

## Intermediate performance results

Use `python3 tools/benchmark_modules.py CURRENT --compare-builds BASELINE
--sizes 100 1000 --trials 11` to alternate the two compilers on the same
input path with a new empty cache for each build. The measurements
include process launch, linking, publication and exit. After the timer
stops, the harness runs each image, checks the value and compares the
bytes. Use `--compare-images BASELINE --fresh-images` for the separate
execution benchmark.

Linux x86-64 on WSL2, release build 91ed1fab. Run
`python3 tools/benchmark_modules.py target/release/klassic --phases --sizes 10 100 1000 --trials 11`
using a temporary directory on the Linux filesystem. Times in milliseconds
are median / p95 for the entire process including startup, link, file
publication and shutdown. Each trial uses a new directory and runs the
resulting programs to verify their answers.

| Modules | Clean | No changes | Private body | Public body | Signature |
|---:|---:|---:|---:|---:|---:|
| 10 | 27.76 / 30.56 | 3.42 / 3.68 | 9.18 / 9.80 | 24.92 / 27.88 | 24.79 / 27.98 |
| 100 | 169.22 / 216.67 | 7.46 / 10.68 | 14.50 / 21.53 | 150.71 / 176.01 | 142.22 / 203.18 |
| 1000 | 3045.86 / 3183.17 | 40.98 / 47.76 | 73.10 / 80.19 | 2699.56 / 3073.20 | 2734.83 / 2846.39 |

A separate run on 91ed1fab with rebuild explanations verified 3,996
reuse records for a combined signature and layout edit at 1,000 modules
on native Linux. None of the unrelated modules were recompiled. Shared
lowering and linking still take most of the time for public edits. The
private edit keeps the same layout. Additional private edits, paired
measurements against the original compiler and final host runs remain open.

### Windows x86-64

[Raw measurements](separate-windows.jsonl) for release 91ed1fab, using
the same options and 11 isolated trials. The harness additionally reports
module discovery, compile/link/cache work and publication. Each phase is
an independent median. Times below include launch, publication and exit.

| Modules | Clean | No changes | Private body | Public body | Signature |
|---:|---:|---:|---:|---:|---:|
| 10 | 54.38 / 70.81 | 17.59 / 21.23 | 24.24 / 31.06 | 47.72 / 57.65 | 50.10 / 61.01 |
| 100 | 195.73 / 263.23 | 21.43 / 27.91 | 29.82 / 34.23 | 160.11 / 188.06 | 162.94 / 190.43 |
| 1000 | 3310.88 / 3556.14 | 85.76 / 126.18 | 109.87 / 133.63 | 2640.94 / 2787.48 | 2666.48 / 2888.55 |

The 100-module warm and private medians were 10.95% and 15.23% of clean.
Subtracting only measured time from process creation to entry in main,
and retaining exit, yields 5.24% and 9.80%. The warm gate remains open
even with that exclusion. At 1,000 modules the corresponding end-to-end
ratios were 2.59% and 3.32%. These are separate from the hosted runner.

On hosted Windows run 52696472682 at 66fd22e2, 100-module clean, warm
and private medians were 160.44, 10.15 and 15.09 ms end to end (6.33%
and 9.40%). Retaining shutdown and removing only time before main gave
150.92, 5.89 and 10.72 ms (3.90% and 7.10%). At 1,000 modules, end-to-end
ratios were 1.34% and 5.81%. The hosted machine is a separate data point.
The parallel reader regression switches versions of an imported module,
then removes it. Successful outputs must match a fresh build and a
missing dependency must still fail.

## Dependency and object audit

The Windows release run on 9ce94200 passed 873 tests, with three
ignored and the foreground widget test filtered. The Xvfb run on Linux
and the native CI jobs cover widgets separately. The Windows CI benchmark
on [this run](https://github.com/klassic/klassic/actions/runs/52705491644)
reported 142.06 ms clean, 9.68 ms unchanged and 15.88 ms after a private
edit at 100 modules. The end-to-end ratios were 6.82% and 11.18%.
Subtracting only the measured pre-main interval gave 3.84% and 8.20%.
At 1,000 modules the end-to-end ratios were 1.26% and 7.75%.

On ed735689, 61 cache tests passed on Windows and Linux. The Linux
release passed the seven-target library matrix and 30 dependency checks
covering public signatures, layout, private bodies and public bodies.
The std.gui publisher stored 5,646 out of 6,396 native generation
events. Counts include multiple code generation passes and imported
modules. They measure object availability, not client hits or elapsed
time. All 44 std.bytes events were stored. Six std.json events were
still missing out of 174.

At 019fbb93 the Linux publisher stored 174/174 std.json events, with
zero JSON body emissions when a client parsed and rendered a document
from the library. Windows and Linux passed 62 cache tests. KPaint
produced 12,288 matching pixel bytes on Linux, WASI and Core with CRC32
1782289891 and all 244 shared programs matched. At bda04e0e the Linux
std.gui trace stored 5,901 of 6,396 events. Both revisions passed 30
dependency edits and the seven-target matrix including native widgets.

A second check of the widgets client with a thread exposed a difference
in both code and debug information. The optimizer was consulting the
mutability and cross-thread use of names outside the defining function.
Recording these queries made the executable code and data agree.
The remaining debug difference involved unused slots from another frame.
The native matrix now exercises both versions of the application.
The ordinary widgets client originally reused zero native objects because
pruning removed all thread users. Verify hits as well as byte equality
for both collector conventions.

At 70db5271 the entire 3,636,064-byte threaded Linux widgets application
agreed including debug scopes. The client used 771 native records, 702
of them from std.gui. Both widgets variants passed on all four native
targets in the seven-target library matrix. The total Linux x64 archive
size for all libraries went from 134,448,949 bytes at bda04e0e to
81,444,183 bytes after key compression. Record the size again after
publishing both collector conventions. The matrix tests now require
observed native GUI hits after pruning in addition to matching images.

## Repeated measurement on fe250281

The test inputs contain about 100 lines per module. Each cell is a median
and p95 in milliseconds over 11 isolated builds including launch, link,
publication and shutdown. The private edit preserves instruction layout.
The public signature and body edits exercise a slower path even when
unrelated modules are reused.

### [Windows samples](separate-windows-fe250281.jsonl)

| Modules | Clean | No changes | Private body | Public body | Signature |
|---:|---:|---:|---:|---:|---:|
| 10 | 58.02 / 429.57 | 18.09 / 23.84 | 25.61 / 31.80 | 51.74 / 64.37 | 52.15 / 67.24 |
| 100 | 204.05 / 237.93 | 22.20 / 27.79 | 29.96 / 37.41 | 173.03 / 210.71 | 174.96 / 215.74 |
| 1000 | 3611.50 / 3979.67 | 64.75 / 78.30 | 78.54 / 100.89 | 2942.59 / 3143.54 | 2834.88 / 3085.01 |

The second pair of ratios subtracts only the interval before entry
in main from every sample. Preparation and shutdown remain included.

| Modules | Warm | Private | Warm after entry | Private after entry |
|---:|---:|---:|---:|---:|
| 100 | 10.88% | 14.68% | 4.87% | 8.95% |
| 1000 | 1.79% | 2.17% | 1.46% | 1.86% |

### [Linux samples](separate-linux-fe250281.jsonl)

| Modules | Clean | No changes | Private body | Public body | Signature |
|---:|---:|---:|---:|---:|---:|
| 10 | 28.02 / 60.16 | 3.52 / 5.52 | 10.32 / 13.10 | 26.80 / 36.36 | 25.79 / 27.55 |
| 100 | 172.03 / 212.71 | 7.77 / 9.11 | 16.57 / 20.86 | 143.18 / 195.29 | 141.77 / 162.00 |
| 1000 | 2989.06 / 3122.09 | 42.57 / 58.45 | 70.19 / 87.13 | 2780.32 / 2932.93 | 2774.26 / 2884.91 |

The second pair of ratios subtracts only the interval before entry
in main from every sample. Preparation and shutdown remain included.

| Modules | Warm | Private | Warm after entry | Private after entry |
|---:|---:|---:|---:|---:|
| 100 | 4.51% | 9.63% | 3.82% | 8.95% |
| 1000 | 1.42% | 2.35% | 1.38% | 2.31% |

## Paired measurements at 11e7846d

The following tables report median / p95 in milliseconds. Both builds
run on the same host against c45f8c60. Clean builds use empty, separate
caches. Trial order alternates. Each output must compare byte for byte
before reporting times. Runtime trials execute fresh copies and check
the computed result. Ratios use medians before rounding.

| System | Modules | Old clean | New clean | Ratio | Old run | New run | Ratio |
|---|---:|---:|---:|---:|---:|---:|---:|
| Windows | 100 | 225.67 / 1311.82 | 215.14 / 577.60 | 95.34% | 53.32 / 82.01 | 53.48 / 67.01 | 100.30% |
| Windows | 1000 | 4720.95 / 7938.70 | 3406.39 / 3689.84 | 72.15% | 58.87 / 78.85 | 59.26 / 77.46 | 100.66% |
| Linux (WSL) | 100 | 195.68 / 543.86 | 201.47 / 563.03 | 102.96% | 2.29 / 3.16 | 2.39 / 3.23 | 104.36% |
| Linux (WSL) | 1000 | 2916.02 / 3754.28 | 3021.68 / 3161.90 | 103.62% | 11.14 / 16.32 | 10.94 / 16.04 | 98.21% |

There were 11 clean comparisons per size, 128 pairs of executions on
Windows and 256 pairs on Linux. In a separate series, each build phase
was measured 11 times in a new process. The first table includes launch.
The second removes only the measured time before entering main from
each sample, keeping setup, linking, publication and process teardown.

| System | Modules | Clean | Warm | Private | Public body | Public API |
|---|---:|---:|---:|---:|---:|---:|
| Windows | 10 | 56.04 / 82.10 | 18.81 / 21.05 | 23.79 / 60.78 | 53.38 / 128.55 | 48.14 / 92.50 |
| Windows | 100 | 225.60 / 282.20 | 21.23 / 27.85 | 28.89 / 33.81 | 164.74 / 177.40 | 165.08 / 307.00 |
| Windows | 1000 | 3517.81 / 3941.78 | 67.82 / 120.09 | 86.87 / 107.48 | 2937.05 / 3385.32 | 2854.44 / 3608.68 |
| Linux (WSL) | 10 | 36.50 / 56.68 | 3.66 / 5.31 | 11.17 / 14.54 | 28.54 / 39.61 | 28.66 / 43.40 |
| Linux (WSL) | 100 | 207.98 / 243.45 | 8.78 / 12.84 | 17.80 / 20.43 | 156.15 / 202.88 | 149.77 / 193.37 |
| Linux (WSL) | 1000 | 3128.70 / 3327.29 | 43.89 / 55.53 | 80.99 / 101.56 | 2926.53 / 3460.73 | 2848.94 / 3093.88 |

| System | Modules | Warm / clean | Private / clean | Warm after entry | Private after entry |
|---|---:|---:|---:|---:|---:|
| Windows | 100 | 9.41% | 12.81% | 4.21% | 7.72% |
| Windows | 1000 | 1.93% | 2.47% | 1.57% | 2.09% |
| Linux (WSL) | 100 | 4.22% | 8.56% | 3.62% | 7.88% |
| Linux (WSL) | 1000 | 1.40% | 2.59% | 1.36% | 2.54% |

At 100 modules the Windows totals exceed both thresholds with launch
included. The other three comparisons pass with launch included.
All four meet the thresholds when only the measured launch is separate.
The Windows KPaint CLI took 4570.35 / 4725.10 ms clean and
45.06 / 53.03 ms unchanged over five trials. The CLI test compares
the complete images and measures only these two cases.
