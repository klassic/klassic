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
   Against Go, loops, calls and arrays take 1.1 to 1.9 times as long, also with
   records of numbers and with `map`, `filter` and a fold of numbers in a row,
   recursion with lists 2.5 times, trees of small objects 2.8 times (a node takes
   64 bytes, half of it the header, and 16 in Go) and counting in a `Map` 4.5
   times.
   A record that a loop replaces by a changed one is an object each time if it
   has a text or a list in it, or if the loop does more than compute.
2. **Speed of plain loops.** Loops that only compute keep their variables in
   registers: integer loops take about 1.5 times, loops over arrays of `Double`
   about 3 times as long as C compiled with `-O1`. Small functions called
   in them are written out. A loop that calls a recursive function, a method, a
   lambda kept in a data structure or a function that changes a variable of the program, or stands
   inside `attempt` or `cleanup`, still has every variable in memory.
3. **What WinDbg and Visual Studio read**: programs carry debug information as
   DWARF on every system, which `gdb` and `lldb` understand.
4. **Many small objects that stay.** A program that builds millions of tuples,
   records or texts spends most of its time in the collector, about 300 ns for
   each. Numbers in a list or a map cost less, since they take no object.

## Language and library

- Adding to or removing from a map or a set of 100,000s of items takes several
  microseconds where every step makes a new version of the table: in a fold or a
  recursion, or in a variable that a lambda uses. `m = m.put(k, v)` changes a
  table in place that only `m` can reach, and tables that are built as a whole
  are filled in place.

## Missing from the library

What programs in Go and Rust take from the standard library or from a package
that nearly everyone uses, most useful first.

1. **Web services**: the client of `std.http` speaks HTTP/1.1 only, and has answers in
   memory as a whole.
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
