# Roadmap

What Klassic still needs before one can reach for it to do real work, in the
order it is being done. The list comes from writing ordinary programs (reading
large files, counting words, sorting, talking JSON) and noting where they
failed, crawled or could not be written. An item leaves this file when it is
done; what exists is described in the [Book](book/src/SUMMARY.md) and in
[native-coverage.md](native-coverage.md).

## 1. Writing programs

- Bytes: reading and writing files that are not text.

- `std.gui`: multi-line text, lists, menus, file and message dialogs, images,
  timers; resizing on macOS; high-density displays on Windows; a Windows
  program without a console window; a macOS application bundle.
- Foreign functions: callbacks from C, variadic functions, structures by value.

## 2. Tools around the compiler

- A formatter and a language server.
- Dependencies between projects.

## 3. Reach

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
