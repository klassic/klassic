# Roadmap

What Klassic still needs before one can reach for it to do real work, in the
order it is being done. The list comes from writing ordinary programs (reading
large files, counting words, sorting, talking JSON) and noting where they
failed, crawled or could not be written. An item leaves this file when it is
done; what exists is described in the [Book](book/src/SUMMARY.md) and in
[native-coverage.md](native-coverage.md).

## 1. Programs of ordinary size

- `Map` and `Set` are linked lists: putting 20,000 keys takes many seconds. They
  need logarithmic operations while keeping insertion order and value
  semantics.
- The default heap holds about 64 MiB of live data. It should be large enough
  that a script never needs `--gc-hard-max`.
- Reading a string character by character costs time proportional to the
  position, so a scanner written in Klassic is quadratic.

## 2. Failures a program can handle

- A missing file, a denied directory or malformed text stops the program.
  Each such operation needs a form that answers a `Result`.
- `std.json` reads integers only and has no `\uXXXX`. Its arrays and objects
  should be ordinary lists and maps.

## 3. Writing programs

- `break`, `continue` and `return`.
- Tuples, with patterns that take them apart in `val`.
- Default arguments.
- A growable array with constant-time access, and a string builder.
- Bytes: reading and writing files that are not text.
- A generic function used before its definition with two different types is
  refused; only its definition's position should not matter.
- `Double`s of extreme size print all their digits instead of an exponent
  (issue 626).

## 4. Tools around the compiler

- `klassic check`: report errors without building, and more than one at a time.
- `klassic test`: find and run test functions.
- A formatter and a language server.
- Dependencies between projects.

## 5. Reach

- Regular expressions beyond the few patterns `matches` knows.
- Dates in local time; hashing and encoding helpers.
- Sockets, then HTTP.
- `aarch64-unknown-linux-gnu`, then the other planned targets in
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
