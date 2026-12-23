# Roadmap

What Klassic still needs before one can reach for it to do real work, in the
order it is being done. The list comes from writing ordinary programs (reading
large files, counting words, sorting, talking JSON) and noting where they
failed, crawled or could not be written. An item leaves this file when it is
done; what exists is described in the [Book](book/src/SUMMARY.md) and in
[native-coverage.md](native-coverage.md).

## For professional work

What someone who has to answer for a program needs from its language, most
useful first.

1. **Failures that can be traced.** A run-time error lists the calls that led to
   it. Executables carry function names and line numbers, so that `gdb`,
   `perf` and their like on macOS work on them.
2. **Warnings.** Unused bindings and imports, code that cannot be reached; a flag
   that turns warnings into errors, for CI.
3. **`null` in the types.** `m[key]` and `m.get(key)` can give `null`, and the
   checker does not say so; a declared `String` can hold `null`.
4. **Speed of plain loops.** Integer loops take about 5 times, loops over arrays
   of `Double` about 15 times as long as C compiled with `-O1`: every variable
   lives in memory.
5. **Private definitions** in modules.
6. **Tools**: documentation from comments, choosing tests by name, coverage.
7. **A compatibility policy**: what may change in which release, and a changelog
   that names each incompatible change.

## Language and library

- A function in a field of a record without a declared type, `record { act: (n)
  => n * 2 }`, cannot be called through a parameter of a function whose result
  type is not written.

## Reach

- `std.gui`: date pickers, toolbars; dragging and keys on a canvas; editing
  and sorting in tables; removing single nodes of a tree;
  menus within menus and keys for menu items; dark themes; moving a window to a screen of another density on
  Windows; a Windows program without a console window; a macOS application
  bundle.
- The planned targets in
  [native-coverage.md](native-coverage.md#target-matrix).

## Rules that hold throughout

- One implementation of the language: programs are compiled by Klassic's own
  code generator and file writers. No external compiler, assembler, linker or
  code signer.
- A feature exists on every supported target or on none. A program that cannot
  be built is refused at build time with its place in the source.
- The standard library is written in Klassic. Something becomes a builtin only
  when Klassic cannot express it or not fast enough.
- A renamed library function keeps its old name, marked `@deprecated`, for at
  least one release.
