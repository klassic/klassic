# Building Executables

The native compiler emits the executable container itself — no `cc`,
`as`, `ld`, or `codesign` involvement. The result is one static file;
a hello-world is about 200 KiB, most of it the garbage collector.

## Workflow

```bash
klassic build path/to/program.kl -o program
./program
```

Choose a separate output file. `build` refuses to overwrite the main source,
an imported module, an embedded file or the input icon, even through a hard
link. It also protects `klassic.toml` and `klassic.lock` in the projects
these sources belong to, even when you name the main file explicitly.
An existing output must be a regular file. Symbolic links are rejected.

Klassic writes the new executable to a temporary file in the destination
directory and sets its permissions before renaming it into place. If the
build fails, the previous executable stays in place. For a macOS application,
Klassic installs the resources before replacing the executable.

On Linux and Windows the compiler closes a completed native image before
publication and lets the operating system schedule disk writes. Stopping
the compiler cannot publish a partially written image. A sudden loss of
power may require rebuilding the executable. Set `KLASSIC_SYNC_OUTPUT=1`
to flush newly written executables to disk before renaming them. This
option does not sync the parent directory. Compiled libraries and Wasm
outputs always use an explicit file sync.

A target-less `build` compiles for the **detected host**:

| Host | Backend | Output |
| --- | --- | --- |
| Linux x86_64 | direct ELF writer | ELF64 talking to the kernel via raw syscalls |
| Linux arm64 | direct ELF writer | ELF64 talking to the kernel via raw syscalls |
| macOS arm64 | direct Mach-O writer | ad-hoc-signed Mach-O arm64 via `svc #0x80` |
| Windows x86_64 | direct PE64 writer | PE64 talking to the kernel via Win64 `kernel32.dll` import calls |

To pick a target explicitly, pass `--target` with a canonical name or
triple — `linux-x86_64` / `x86_64-unknown-linux-gnu` (or `-musl`),
`linux-aarch64` / `aarch64-unknown-linux-gnu` (or `-musl`),
`macos-aarch64` / `aarch64-apple-darwin`, and `windows-x86_64` /
`x86_64-pc-windows-msvc` are the implemented direct targets, and
`--target native` selects the host's. Every target
cross-builds from any host (the Mach-O writer embeds the code signature
itself; the PE64 writer needs no signature at all).
`klassic targets` prints the full matrix alongside planned targets.

Klassic has no C or LLVM backend: every executable is written by
Klassic's own backends. On a host without one (for example an Intel
Mac), a target-less `build` is an error; pass `--target` to
cross-build for one of the implemented targets.

That's the whole flow. The compiler runs the same parse → rewrite →
type-check → proof-check pipeline for every command, then lowers a
supported subset to machine code and writes the executable.
`klassic file.kl` and `klassic -e` do the same for the host and run the
result immediately.

## Limiting garbage collection workers

Use `klassic --gc-workers=2 build main.kl -o main` to limit a generational
build to two collector threads. The limit is 1 through 4 and defaults to 4.
It leaves the program's own threads alone. At 1 the primary worker also
reclaims pages. At 2 a second worker can help with marking and reclamation.
If this second worker cannot start, the primary worker still returns idle
pages to the OS when `--gc-uncommit-delay-ms` is set.
The third and fourth workers require at least four and five visible CPUs
respectively. They help mark Old objects when the queue stays busy.

Use `--gc-log-format=json` to check `primary_worker_started`, `reclaim_worker_started`,
`scanner_started` and `mark_extra_started`. The `mark_helper_fields`
counter records field visits by all helpers combined. The scanner and
extra marker also report their contributions in `mark_scanner_fields`
and `mark_extra_fields`.

## Programs with windows

A program that uses [`std.gui`](../reference/gui.md) is better off without a
console:

```bash
klassic build --icon notes.png notes.kl -o Notes
```

- On Windows, `--windowed` makes a `.exe` that opens no console window when it is
  started from the desktop. `println` goes nowhere then.
- On macOS it makes the application `Notes.app` around the executable.
- On Linux it changes nothing by itself; with `--icon` the windows of the program
  have the icon.

`--icon` implies `--windowed` and takes a square PNG picture, best of 256 by 256
pixels or more, or an ICO file, of which it uses the largest picture. The icon is
part of what is built. Windows and macOS show it for the file as well, Linux for the
windows only, and under Wayland not even there: desktops take it from the `.desktop`
file. What is written depends on `--target`, not on where it is built.

A macOS application is signed ad hoc, which is enough for the Mac it was built on.
One that others download needs a signature with a Developer ID and notarization
by Apple, or they have to allow it in the system settings. On Linux, a menu entry
is a `.desktop` file, which the package of the program brings along.

### Windows file properties

For the **Details** tab in Explorer, pass a UTF-8 JSON file to a Windows build.
This works on any build host, with or without a console.

```bash
klassic build --target x86_64-pc-windows-msvc --version-info setup.json --icon notes.png setup.kl -o Setup.exe
```

For example, `setup.json` could contain

```json
{
  "FileDescription": "Notes インストーラー",
  "CompanyName": "Example",
  "ProductName": "Notes",
  "OriginalFilename": "Setup.exe",
  "FileVersionNumber": "1.2.0.34",
  "ProductVersionNumber": "1.2.0.0",
  "FileVersion": "1.2 preview 34",
  "ProductVersion": "1.2 preview"
}
```

All entries are optional strings. The two `Number` fields set the fixed
versions. Each takes four decimal components from 0 to 65535 and defaults
to `0.0.0.0`. The two display versions default to those numbers.
`Comments`, `InternalName`, `LegalCopyright` and `LegalTrademarks` are
also accepted. Avoid duplicate keys, NUL characters and version resources
larger than 65535 bytes. Invalid metadata fails the build before replacing
the executable. This embeds `VERSIONINFO` alongside the manifest, icon
and embedded files. Signing the resulting file is a separate step.

## WebAssembly preview

The compiler can also write a WebAssembly module. The preview shares the
parser, import resolver, type checker and numeric lowering with native builds.
Language coverage is incomplete. Test a program on its intended host before
depending on it.

```bash
klassic build --target wasm32-wasip1 examples/everywhere/cli.kl -o progress.wasm
node --no-warnings tools/run_wasi.mjs progress.wasm Reading 8 0 3 8
klassic build --target wasm32-unknown-unknown examples/everywhere/cli.kl -o core.wasm
node tools/run_core.mjs core.wasm Reading 8 0 3 8
klassic build --target web examples/everywhere/main.kl -o tracker.wasm
klassic serve examples/everywhere/main.kl
```

The Node scripts in the repository are test hosts. The first uses WASI
Preview 1. The second supplies the core module's output, command-line
arguments, clocks, random bytes, environment and exit functions as needed. Both call
`_start`. In the example, the last three arguments are readings out of eight.
The tool prints 0%, 37% and 100%. The browser tracker imports the same
percentage function from `score.kl` as this command-line program.

The module needs bulk memory, mutable globals, multiple results,
indirect calls, tail calls and exception handling with `try_table`.
JavaScript hosts need BigInt for i64 values. There is one unshared
32-bit memory. The compiler includes function names and a custom
`klassic.locations` section with source locations for named functions.
No separate assembler, C compiler or system linker is needed.

Shared programs can embed files at compile time, but runtime access to
native directories and sockets is unavailable. Use browser storage and
asynchronous HTTP through `std.browser`. Prefer a timer to `sleep` on a page.
A Wasm instance runs on one agent. You can queue values in a channel and
poll with `receiveWithin(0)`. Calls that would wait for another agent
report an error. See the [compatibility table](https://github.com/klassic/klassic/blob/main/docs/compiler/wasm-compatibility.md)
for the supported host operations.

Without `-o`, the compiler changes the
input suffix to `.wasm`. For `web` it also generates an HTML page and a
JavaScript module with the same stem. Serve all three files over HTTP.

For development, `klassic serve` builds the main file specified by the
project or uses `main.kl`. Visit `http://127.0.0.1:8080/`. The server only
serves the three generated resources. Restart it to rebuild after edits.

Use `std.browser` for browser controls, canvas drawing, timers, local storage
and HTTP callbacks. The browser implementation of `std.gui` supports
windows as page sections, row and column layouts, labels, buttons, single
and multiline text inputs. See `examples/everywhere/widgets.kl` for an app
that builds for both native and browser hosts. Put `run()` at the end of
the program. It shows the windows and returns to the browser event loop.
Desktop menus, native dialogs, printing and the full desktop widget API
are unavailable on the web. WASI has no window system.

The runtime traces live values in linear memory and reuses unreachable
blocks. An outstanding callback keeps its captured values alive. A
collection never moves a live object. Linear memory can grow to 32,767
pages. The runtime reserves 1 MiB for temporary roots. The host's call
stack also limits recursion. Use `using` and `finally` to release resources
on time. The collector does not run application cleanup code.

Some numeric conversions, library calls, dynamic dispatch and runtime
diagnostics still differ from native builds. Unsupported operations can
produce compile errors or trap at run time. Native code that opens files,
creates threads or calls a system library needs a different host adapter.

## Building a library

Give the source a module header and export the public definitions.
For example, put this in `metrics.kl`.

```klassic,norun
module metrics
export def total(n: Int): Int = if (n <= 0) 0 else n + total(n - 1)
```

Build the library for the same target as its consumers.

```sh
klassic build --emit-module metrics.kl -o binary/metrics.klo
```

Create the output directory first. Without `-o`, the compiler writes
`metrics.klo` next to `metrics.kl`. Copy the binary directory to the
consumer project. Its `main.kl` can use ordinary imports.

```klassic,norun
import metrics
println(total(10))
```

```sh
klassic build --module-dir binary main.kl -o app
```

The same option works when compiling another library. Distribute the
dependencies alongside it. Place `charts.axes` at `charts/axes.klo` under
the search directory. A local source takes precedence over its adjacent
binary.

To compile a bundled library, give its module name instead of a file.
The compiler combines the source files for the selected target, including
its platform adapter. For example, create `binary/std` and run

```sh
klassic build --emit-module std.math -o binary/std/math.klo
```

Use `--module-dir binary` to load that version. You can also publish to a
flat directory as `std.math.klo`. Standard libraries are only loaded from
explicit search directories. For Wasm, a library may contain functions
that use native services. Linking a program that calls one of those
functions reports the missing host service. Other functions in the same
module remain usable.

Use the same compiler revision, target and runtime settings throughout
the project. Rebuild existing libraries when switching to module format
version 4. Each definition can carry several compiled versions, for
example for different type arguments. The linker checks the actual
imports of a compiled function before reusing its code. A new generic
specialization can be built from the library without its sources.
For WebAssembly, pass the same `--target` to both commands. Only the final
web build writes the HTML and JavaScript files.

Treat a compiled module like other executable code. Load it only from a
trusted producer. It contains implementation data and embedded resources.
Keep the original sources for editing and source-level diagnostics.
`--no-cache` still reads compiled dependencies and `klassic clean` leaves
published libraries in place.

### Compiling libraries in parallel

Build shared dependencies first. Then give the compiler the paths of
the independent modules together.

```sh
klassic build --emit-module --jobs 4 left.kl right.kl
```

This writes `left.klo` and `right.klo` beside their sources. Each worker
can use source files and previously published libraries. Diagnostics
follow the order of the input files. If either module fails to compile,
both previous libraries stay in place. Use separate commands to choose
custom output names with `-o`.

## Building again

Use `klassic build --timings --explain-rebuild main.kl -o app` to report
elapsed time through output writing and cache decisions on
standard error. The build interval starts before reading the entry file.
The driver interval starts on entry to the compiler, before argument
parsing and thread creation. Both stop after publication. The driver
entry timestamp lets a parent process measure startup separately. It
uses QueryPerformanceCounter ticks on Windows and nanoseconds since
the Unix epoch elsewhere. The benchmark keeps argument and pipe setup
in the Windows time even when it reports process launch separately.
On a source change the report compares the previous and current exported declarations.
A signature change requires checking type dependencies. A record or enum
change can also affect data layout. In either case, the report lists
individual decisions to reuse or generate code. A whole-image
miss can still reuse parsed modules, checked functions and relocatable
functions. Switching between targets keeps a separate object archive
for each. The checker can restore generic signatures, inferred private
bindings, arithmetic constraints and method selections. It validates
the types, constructors and receiver methods used by the body. For
example, adding a case to an enum requires checking matches on that
enum again. Adding an unrelated record does not invalidate a match.

The project cache records which functions use each symbol. For example,
suppose a module exports both read and write. A change to the type of
read can require another check of a function that calls it. A function
that only calls write can keep its checked body. Further callers depend
on the type exposed by their direct callee. Native code also depends on
the body of an inlined call. The rebuild report identifies these decisions
by the compiler's qualified symbol names.

Wasm resolves constructor tags and field offsets during linking. Native
targets can reuse calls between functions, recursive branches, immutable
captures, enum matches and nested record fields. A call can reuse the
same code if another module adds a type and the layouts used by the
call and its hidden arguments remain the same. Array checks can also
reuse the code for loading an element and reporting a bad index.
Native calls to external functions with numeric or string arguments
and results can reuse code even if the client imports other symbols first. A call
through an array of callbacks can use the client's dispatcher when the
array element has a declared function type. Adding a second call with a
different lambda can change the order of generic specializations. The
linker still looks up the original call by its types and captured code.
Calls to a generic function such as an identity function can also import
a specialization by its argument and result types. Two calls with the
same concrete types share one copy.
A change to an inlined function also invalidates the caller that contains
it. For some edits within an integer function the
compiler can reuse the previous link layout if the frame, branches,
debug locations and code size still match. It can cache the changed
code alongside a reference to the original image. Deleting either cache
entry is safe. The output executable remains self-contained. Other edits go through shared
lowering and linking again. Use `--jobs N` with 1 to
64 workers to limit parallel module compilation, parsing, native image loading
and Wasm function generation. With more than one worker a native
build can read the previous link image while it resolves imports.
The compiler still checks the current dependency graph and the full
input key before accepting an image. Add `--no-cache` to bypass
both reads and writes for this invocation. Run `klassic clean` to evict
recognized build entries for all projects in the selected cache directory.
It leaves the executables you built in place.

### Repeated builds from an editor

Start `klassic build --session main.kl -o app` with pipes for standard
input and output. Send `build` followed by a newline for each build,
including the first. Read one reply line before running the program.
`ok` means the output is ready, `error` means the build failed and
`invalid` means the request was unknown. Drain diagnostics on standard
error concurrently. Send `quit` or close the input pipe to stop.
The process exit status describes the session. Check each reply for the build result.

Each request starts a new compiler thread. It reopens the project and
the source files and validates the cache. A failed build leaves the
session available for the next edit. Start a new session to change the
compiler, its options, working directory or environment. Source code
cannot come from standard input in this mode.

Klassic keeps what it built. `klassic program.kl`, `build`, `check` and `test`
compile a program again only if something changed: its text, a module it
imports, the options, or the compiler. Warnings are shown each time. The same
program always gives the same file, byte by byte.

These files are in `~/.cache/klassic` (or `$XDG_CACHE_HOME/klassic`) on Linux,
`~/Library/Caches/klassic` on macOS and `%LOCALAPPDATA%\klassic\cache` on
Windows. When the entries take more than 512 MiB, Klassic removes the least
recently used ones first. You can delete these entries at any time.

`KLASSIC_CACHE` names another directory. Choose a private directory that only
you can write to, since Klassic runs the programs in it. Cleanup checks the
file name and cache contents before counting or removing an entry. It skips
symbolic links and leaves other files alone, even those ending in `.built` or
`.new`. A lock protects a temporary file while Klassic writes it. If a build
stops partway through, a later build can remove the abandoned file.

Set `KLASSIC_CACHE=off` to build everything again.

```bash
KLASSIC_CACHE=off klassic build program.kl -o program
```

`-e`, the REPL, `--coverage` and `--warn-trust` always compile.

## What gets compiled

One code generator serves Linux, Windows and macOS, so a program that builds
for one of them builds for all: the whole language of this book, the standard
library, and access to files, processes, the environment and standard input.
On Windows, paths, arguments and environment variables with characters outside
ASCII need version 1903 (2019) or later.

See [Native Compiler Coverage](../reference/native-coverage.md) for the known
gaps.

## Debugging

`klassic debug` builds a program and starts it in `gdb`, or in `lldb` on macOS
and where there is no `gdb`. `--with gdb` or `--with lldb` chooses one. What
follows the file goes to the program.

```bash
klassic debug rates.kl 2026
```

```text
(gdb) break rate
(gdb) run
Breakpoint 2, rate (day=Day { date = 24; month = 12 }, table=%["EUR": 1.08, "JPY": 0.0064]) at rates.kl:2
(gdb) next
(gdb) info locals
found = 1.08
(gdb) backtrace
#0  rate (day=Day { date = 24; month = 12 }, table=%["EUR": 1.08, "JPY": 0.0064]) at rates.kl:3
#1  0x0000000000402a19 in total (days=[Day { date = 24; month = 12 }]) at rates.kl:9
#2  0x0000000000401e51 in main () at rates.kl:13
```

Values are shown the way Klassic writes them. `main` is the code outside of
functions. The program stops at every run-time error, where it happened and
with its variables, also at one that `attempt` receives; `delete 1` turns that
off. The expressions that `print` takes are those of C: `print count * 2` works
and `print names.size()` does not.

Not everything is a variable to the debugger:

- `val f = (x) => ...` and other names that always mean the same function, whose
  calls the compiler replaces by the body.
- Variables of the standard library.
- A record of numbers in a loop that only computes. Its fields are variables
  there: `info locals` lists `p.x` and `p.y` instead of `p`.
- Numbers are 64 bits wide whatever their type is, so a `UInt64` above 2^63
  appears as a negative number.
- A program built with `--gc=legacy` shows numbers and Booleans only.

### In an editor

`klassic dap` lets an editor debug through the Debug Adapter Protocol. The editor
names a `.kl` file as the program to launch, which is built first. It needs `gdb`
14 or later with Python, or `lldb-dap`, which comes with LLVM and Xcode.
[Editors](../getting-started/editors.md#debugging) shows how to set it up.

### Other ways to start it

Every executable carries the names of its functions, the source line of each
instruction, and the places and types of its variables. There is no option for
it, and it takes space in the file but no time. So any debugger that reads DWARF
can start a program or join one that runs. A script teaches it Klassic's values,
which it would otherwise show as addresses; `klassic debug --script` prints
where that is:

```text
(gdb) source /home/me/.cache/klassic/0.18.0/klassic_debugger.py
(lldb) command script import /home/me/.cache/klassic/0.18.0/klassic_debugger.py
```

`break klassic.error` stops at run-time errors. For an editor that shows values
as trees, tell `gdb` to `set klassic-trees on`.

On Windows the `gdb` of MinGW and `lldb` read all of this. WinDbg and Visual
Studio do not: they want a `.pdb` file, which Klassic does not write.

`strip rates` removes it. On macOS a stripped program needs a new signature,
`codesign --force --sign - rates`.

## Profiling

`klassic profile` runs a program and then says where its time and its memory
went. What follows the file goes to the program.

```bash
klassic profile report.kl 2026
```

```text
Time: 1.56 s (looked 1442 times)

    self   total  function
   36.2%   36.2%  checksum
   24.3%   45.6%  squares
   21.3%   21.3%  rangeOnto
   13.8%  100.0%  main

    line
   45.6%  report.kl:6  range(0, n).map((x) => x % 100 * 7)
   33.5%  report.kl:13  total = (total * 31 + i) % 1000003

Allocated: 618.5 MiB

    self   total  function
   36.7%   69.1%  squares
...
```

`self` is what was spent in the function itself, `total` includes the functions
it called. `main` is the code outside of functions. The work of the standard
library counts for the line of your program that called it.

- About a thousand times in a second the program notes where it is, so a time
  below some ten milliseconds says little. A program runs about as fast as
  without it.
- Time is what passes on the clock, also while the program waits for input or
  sleeps. When several threads run, each moment belongs to one of them.
- Every 256 KiB of new objects belong to the statement that filled them up. How
  much of it is still in use is a question for `--gc-log`.
- A function called in tail position has taken the place of its caller, which
  then does not appear.
- On Linux and macOS Control-C ends the program and not the report, so a server
  can be measured too. On Windows it ends both.

The report goes to standard error. `--stacks FILE` also writes every chain of
calls with its microseconds, `--stacks-memory FILE` with its bytes, one in a
line. [speedscope](https://www.speedscope.app) and `flamegraph.pl` draw them.

Other profilers, such as `perf`, read the names in every executable.
`klassic.gc` stands for the allocation of memory and the garbage collector,
`klassic.library` for other code the compiler adds.

## Unsupported constructs

If you hit something the native compilers do not yet handle, the build
emits a source-located diagnostic and exits non-zero. Klassic has no
interpreter, so the same applies to `klassic file.kl`, `-e`, and the
REPL.

```bash
klassic build unsupported.kl -o out
# unsupported.kl:5:3: error: native: <feature>
```

Workarounds:

1. Re-shape the program to avoid the unsupported feature.
2. Open an issue on GitHub if you think the feature should be added.

## Trust diagnostics

`--warn-trust` and `--deny-trust` work for `build` too:

```bash
klassic build --deny-trust proofs.kl -o proofs
```
