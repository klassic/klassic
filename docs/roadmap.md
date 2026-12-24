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
   about 3 times as long as C compiled with `-O1`. Small functions called
   in them are written out. A loop that calls a recursive function, a method, a
   lambda or a function that changes a variable of the program, or stands
   inside `attempt` or `cleanup`, still has every variable in memory.
2. **What WinDbg and Visual Studio read**: programs carry debug information as
   DWARF on every system, which `gdb` and `lldb` understand.
3. **Many small objects that stay.** A program that builds millions of tuples,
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

1. **Files and the command line**: size, times and permissions of a file;
   walking a directory tree, patterns like `**/*.kl`; temporary files; reading
   and writing piece by piece; commands with subcommands, typed options and
   `--help`.
2. **Web services**: taking URLs apart, routes with parameters, cookies, forms,
   redirects, compressed answers, files from a directory, WebSocket.
3. **Data formats**: JSON from and to records without writing the conversion,
   TOML, YAML, XML.
4. **Names and secrets**: UUIDs, storing passwords, signed tokens (JWT), SHA-1
   and MD5 for old protocols.
5. **Archives**: tar and zip; Zstandard and Brotli.
6. **Numbers and time**: integers of any size, statistics, random numbers with
   other distributions; dates written and read by a pattern, calendar arithmetic.
7. **Text**: templates, comparing two texts line by line, Unicode normal forms,
   the width of characters in a terminal; colors and progress in a terminal.
8. **Other servers**: Redis, MySQL, mail (SMTP); UDP and names (DNS).
9. **Watching programs**: metrics and traces in the usual formats.
10. **Tests**: values made at random that shrink when a test fails, measuring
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
