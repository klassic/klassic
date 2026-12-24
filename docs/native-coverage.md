# Native Compiler Coverage

All targets share one code generator, so a program that builds for one builds
for all of them. What the compiler cannot build it refuses at build time, with
a message at the place in the source. It never falls back to anything else, and
an executable that prints something the language does not define is a bug.

## What builds

- All numeric types with their conversions and checked arithmetic, `Boolean`,
  `String`, `null` and unit.
- Functions of any number of arguments, recursion, mutual recursion, nested
  functions, partial application by lambdas, and functions as values: in
  variables, lists, maps, records and `if` results.
- `val`, `mutable`, `if`, `while`, `foreach`, `cleanup`,
  interpolation.
- Structural and nominal records, enums (generic and recursive), `match` with
  nested patterns, literals and guards.
- `List`, `Map` and `Set` with elements of any type, including each other,
  compared and printed by content.
- Extension methods, type classes with constraints, higher-kinded classes.
- The proof surface (`theorem`, `axiom`, `--warn-trust`, `--deny-trust`).
- The whole standard library: files, directories, processes, environment,
  command line, standard input, time, random numbers, JSON, CSV.
- Threads, each an operating-system thread with its own allocation area.

Every program in `test-programs/` and every example in the Book is built and
run by the tests.

## What does not

- A list whose elements mix `Int` and `Double`. Convert them first.
- A `List<List<Int>>` where a `List<List<Int>?>` is expected, and the like: a
  collection that may be null is kept in an object of its own. Give the list
  its type where it is made.
- About 500 variables in one function, or outside of functions: a frame holds
  4 KiB. Bigger ones need the stack to be probed on Windows.
- Expressions nested more than 1,000 levels deep, types more than 100.
- With `--gc=legacy`, a `thread` inside another construct. That collector knows
  one thread, so a thread's body runs after the main program.
- On Windows before version 1903, paths, arguments and environment variables
  with characters outside the code page of the system. From that version on they
  are UTF-8, as the manifest in each executable asks.
- On Windows, a batch file started with arguments through `Process#run`,
  because its interpreter could read an argument as a command.

This list names known gaps only. When a build reports `... is not supported by
the native compiler yet` for something else, that is worth an issue.

## Target Matrix

`klassic targets` prints this table for the installed compiler.

| Target triple | Artifact | Tier | Status |
| --- | --- | --- | --- |
| `x86_64-unknown-linux-gnu` | ELF64 executable | 0 | supported |
| `x86_64-pc-windows-msvc` | PE64 executable | 0 | supported |
| `aarch64-unknown-linux-gnu` | ELF64 executable | 1 | supported |
| `aarch64-apple-darwin` | ad-hoc-signed Mach-O executable | 1 | supported |
| `wasm32-wasi` | WebAssembly module | 2 | planned |

- The two Linux targets are also the `-musl` ones: an executable uses no C
  library.
- A supported target keeps working at every commit, and CI runs its executables on the
  system they are for.
- A new target gets a `Machine` implementation and, if needed, a file writer.
  No target may need an external assembler, linker or code signer.
- There is no target for Macs with an Intel processor: macOS 27 no longer runs
  on them.
- Naming a planned or unknown target gives a message, not a crash.
