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

1. **Speed next to Go and Rust.** `python3 benchmarks/run.py` compares them.
   Against Go, integer loops and calls take 1.2 to 1.8 times as long, loops over
   arrays and `Double`s 2 to 3 times, trees of small objects 6 times, lists
   that lambdas go through 12 times, counting in a `Map` 16 times, and
   replacing a record by a changed one 20 times.
2. **Speed of plain loops.** Loops that only compute keep their variables in
   registers: integer loops take about 1.5 times, loops over arrays of `Double`
   about 3 times as long as C compiled with `-O1`. Small functions called
   in them are written out. A loop that calls a recursive function, a method, a
   lambda or a function that changes a variable of the program, or stands
   inside `attempt` or `cleanup`, still has every variable in memory.
3. **What WinDbg and Visual Studio read**: programs carry debug information as
   DWARF on every system, which `gdb` and `lldb` understand.
4. **Many small objects that stay.** A program that builds millions of tuples,
   records or texts spends most of its time in the collector, about 300 ns for
   each. Numbers in a list or a map cost less, since they take no object.

## Language and library

- Adding to or removing from a map or a set of 100,000s of items takes several
  microseconds, since every step makes a new version of the table. Tables that
  are built as a whole are filled in place.
- A function in a field of a record without a declared type, `record { act: (n)
  => n * 2 }`, cannot be called through a parameter of a function whose result
  type is not written.

## Missing from the library

What programs in Go and Rust take from the standard library or from a package
that nearly everyone uses, most useful first.

1. **Web services**: thousands of connections at once, where a program has 64
   threads now and a WebSocket takes one; HTTP/2; a client that keeps cookies and
   takes compressed answers.
2. **Data formats**: reading CSV and rows of a database into records, as
   `decode` does for JSON.
3. **Compression**: Zstandard and Brotli.
4. **Numbers and time**: statistics, random numbers with
   other distributions; dates written and read by a pattern, calendar arithmetic.
5. **Text**: templates, comparing two texts line by line, Unicode normal forms,
   the width of characters in a terminal; colors and progress in a terminal.
6. **Other servers**: Redis, MySQL, mail (SMTP); UDP and names (DNS).
7. **Watching programs**: metrics and traces in the usual formats.
8. **Tests**: values made at random that shrink when a test fails, measuring
   speed.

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
