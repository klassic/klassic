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

1. **Speed of plain loops.** Loops that only compute keep their variables in
   registers: integer loops take about 1.5 times, loops over arrays of `Double`
   about 3 times as long as C compiled with `-O1`. A loop that calls a function
   of the program, or stands inside `attempt` or `cleanup`, still has every
   variable in memory.
2. **Debuggers and profilers** on macOS and Windows, and the values of
   variables in them: programs for Linux carry the names of functions and the
   lines of the source.

## Language and library

- Maps and sets of 100,000s of items: adding one takes several microseconds,
  since every step makes a new version of the table. Functions that build a
  whole table, such as `mapValues` and `filter`, could fill it in place.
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
