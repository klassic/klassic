# Native Compiler Coverage

One code generator writes machine code for four targets: ELF64 for Linux on
x86-64 (`linux-x86_64`) and arm64 (`linux-aarch64`), PE64 for Windows x86-64 (`windows-x86_64`) and
ad-hoc-signed Mach-O for Apple Silicon (`macos-aarch64`). Without `--target`,
`build` compiles for the host. `klassic targets` lists these and the planned
ones. A program that builds for one target builds for all of them.

Anything not supported fails at build time with a message at its place in the
source, never with wrong code. A program that compiles, runs and prints
something other than what the language defines is a bug, and worth reporting.

## What builds

The language described in this book: numbers of every size, strings, functions
as values, records, enums and `match`, lists, maps and sets of any type, type
classes, extension methods, proofs, threads and the standard library. Every
example in the book is built and run by Klassic's own tests.

## Known gaps

- A list whose elements mix `Int` and `Double`.
- With `--gc=legacy`, a `thread` inside another construct.
- On Windows, arguments for a batch file started through `Process#run`, and before
  version 1903 paths, arguments and environment variables outside ASCII.

The list is kept in
[`docs/native-coverage.md`](https://github.com/klassic/klassic/blob/main/docs/native-coverage.md).

## Run-time errors

A failure while the program runs (`assert`, `assertResult`, `head([])`, a file
that cannot be opened) prints its place and a message to standard error and
ends the program with status 1. A failure inside a standard library function
names that module's source.
