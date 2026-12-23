# Compatibility

What a program can rely on when a new version of Klassic comes out.

## Versions

Klassic has versions like `0.11.2`. Until 1.0:

- A new **last** number only fixes defects. A program that built keeps building
  and does the same, except where it relied on the defect.
- A new **middle** number can change the language and the library. The
  [release notes](https://github.com/klassic/klassic/tree/main/docs/release-notes)
  begin with every incompatible change and what to write instead.

From 1.0 on, only a new first number may do that.

## How something changes

- A change should be noticed when the program is built. If a program would still
  build but do something else, the release notes say so at that change.
- A function of the standard library that is to go is first
  [deprecated](./deprecation.md): it works for at least one middle number, and
  using it gives a warning that names the replacement.
- A defect that makes programs compute wrong results, or lets a type error
  through, is fixed at once, also if a program no longer builds because of it.

## What this covers

- the language and the modules as this Book describes them,
- the commands and options of `klassic`, and what `klassic.toml` can say.

These can change at any time:

- names that begin with `__`, and what the standard library declares but this Book
  does not describe,
- the texts of errors and warnings, and which warnings there are: with
  `--deny-warnings`, a new version can reject a program,
- the options that begin with `--gc-`, apart from `--gc=`, and the layout of values
  in memory,
- the layout that `klassic fmt` produces.

Executables stay as they are: they contain everything they need from Klassic, so
a new version does not affect them. Modules are always built from their
sources, by the version that builds the program.
