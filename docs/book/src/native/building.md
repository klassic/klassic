# Building Executables

The native compiler emits the executable container itself — no `cc`,
`as`, `ld`, or `codesign` involvement. The result is one static file;
a hello-world is about 200 KiB, most of it the garbage collector.

## Workflow

```bash
klassic build path/to/program.kl -o program
./program
```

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

## Building again

Klassic keeps what it built. `klassic program.kl`, `build`, `check` and `test`
compile a program again only if something changed: its text, a module it
imports, the options, or the compiler. Warnings are shown each time. The same
program always gives the same file, byte by byte.

These files are in `~/.cache/klassic` (or `$XDG_CACHE_HOME/klassic`) on Linux,
`~/Library/Caches/klassic` on macOS and `%LOCALAPPDATA%\klassic\cache` on
Windows. They take up to 512 MiB, then those not used for the longest time go.
Deleting the directory does no harm.

`KLASSIC_CACHE` names another directory, which only you should be able to write
to, since Klassic runs the programs in it. `KLASSIC_CACHE=off` builds everything
again:

```bash
KLASSIC_CACHE=off klassic build program.kl -o program
```

`-e`, the REPL, `--coverage` and `--warn-trust` always compile.

## What gets compiled

One code generator serves Linux, Windows and macOS, so a program that builds
for one of them builds for all: the whole language of this book, the standard
library, and access to files, processes, the environment and standard input.
On Windows the operating system is reached through the ANSI functions of
`kernel32.dll`, so paths and environment variables outside ASCII are not
supported there.

See [Native Compiler Coverage](../reference/native-coverage.md) for the known
gaps.

## Debugging and profiling

An executable carries the names of its functions, the source line of
each instruction and what a debugger needs to go from a call to its caller.
There is no option for it, and it costs no time, only space in the file.

```bash
klassic build rates.kl -o rates
gdb ./rates
```

```text
(gdb) break rate
(gdb) run
Thread 1 "rates" hit Breakpoint 1, rate () at rates.kl:2
(gdb) next
(gdb) backtrace
#0  rate () at rates.kl:3
#1  0x0000000000402a19 in total () at rates.kl:9
#2  0x0000000000401e51 in main () at rates.kl:13
```

`main` is the code outside of functions. A breakpoint on `klassic.error` stops
at every run-time error, with the calls that led there still on the stack; its
message is already printed. Debuggers do not know the variables of a program.

Profilers such as `perf` read the same names. `klassic.gc` stands for the
allocation of memory and the garbage collector, `klassic.library` for other
code the compiler adds.

On macOS `lldb` reads all of this, and on Windows the `gdb` of MinGW and `lldb`
do. WinDbg and Visual Studio do not: they want a `.pdb` file, which Klassic does
not write.

`strip rates` removes it. On macOS a stripped program needs a new signature,
`codesign --force --sign - rates`.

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
