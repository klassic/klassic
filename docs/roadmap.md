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
   Against Go, loops and calls take 1.2 to 1.8 times as long, recursion with
   lists and arrays of `Boolean`s, which take 8 bytes each, 2 to 3 times, trees of small objects 6 times, lists
   that lambdas go through 7 times, counting in a `Map` 16 times, and
   replacing a record by a changed one 13 times.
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

1. **Web services**: answers that are sent piece by piece, for events and for large
   downloads, which are in memory as a whole today; the client of `std.http` speaks
   HTTP/1.1 only.
2. **Encryption**: `std.tls` moves some 50 megabytes a second with ChaCha20-Poly1305 and
   with TLS 1.2; it is AES in TLS 1.3 that the processor helps with.

## Reach

- `std.gui`: dragging between widgets and from other programs; pictures in
  tables, trees and lists; printing; notifications and an icon in the
  notification area; rich text; right-to-left layouts; a Wayland build without
  XWayland has not been tried.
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
