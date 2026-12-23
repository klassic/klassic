# Roadmap

What Klassic still needs before one can reach for it to do real work, in the
order it is being done. The list comes from writing ordinary programs (reading
large files, counting words, sorting, talking JSON) and noting where they
failed, crawled or could not be written. An item leaves this file when it is
done; what exists is described in the [Book](book/src/SUMMARY.md) and in
[native-coverage.md](native-coverage.md).

## Language and library

- An unannotated parameter that a method is called on, `def show(xs) =
  xs.toList()`, is taken for a record with such a field. It should take what
  has the method.
- `std.math`'s `min`, `max` and `clamp` for every type of number.

## Reach

- `std.gui`: images and drawing; trees, number and date pickers, toolbars;
  placing widgets at positions of one's own; editing and sorting in tables;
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
