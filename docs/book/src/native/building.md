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

## What gets compiled

One code generator serves Linux, Windows and macOS, so a program that builds
for one of them builds for all: the whole language of this book, the standard
library, and access to files, processes, the environment and standard input.
On Windows the operating system is reached through the ANSI functions of
`kernel32.dll`, so paths and environment variables outside ASCII are not
supported there.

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
Breakpoint 2, rate (day=#Day(24, 12), table=%["EUR": 1.08, "JPY": 0.0064]) at rates.kl:2
(gdb) next
(gdb) info locals
found = 1.08
(gdb) backtrace
#0  rate (day=#Day(24, 12), table=%["EUR": 1.08, "JPY": 0.0064]) at rates.kl:3
#1  0x0000000000402a19 in total (days=[#Day(24, 12)]) at rates.kl:9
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
- Numbers are 64 bits wide whatever their type is, so a `UInt64` above 2^63
  appears as a negative number.
- A program built with `--gc=legacy` shows numbers and Booleans only.

### Other ways to start it

Every executable carries the names of its functions, the source line of each
instruction, and the places and types of its variables. There is no option for
it, and it takes space in the file but no time. So any debugger that reads DWARF
can start a program or join one that runs. A script teaches it Klassic's values,
which it would otherwise show as addresses; `klassic debug --script` prints
where that is:

```text
(gdb) source /home/me/.cache/klassic/0.10.0/klassic_debugger.py
(lldb) command script import /home/me/.cache/klassic/0.10.0/klassic_debugger.py
```

`break klassic.error` stops at run-time errors. For an editor that shows values
as trees, tell `gdb` to `set klassic-trees on`.

On Windows the `gdb` of MinGW and `lldb` read all of this. WinDbg and Visual
Studio do not: they want a `.pdb` file, which Klassic does not write.

`strip rates` removes it. On macOS a stripped program needs a new signature,
`codesign --force --sign - rates`.

## Profiling

Profilers such as `perf` read the same names. `klassic.gc` stands for the
allocation of memory and the garbage collector, `klassic.library` for other
code the compiler adds.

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
