## Added

- Klassic works with AI assistants: there are plugins for Claude Code, Codex and
  Antigravity, and `klassic mcp` serves every other assistant that speaks the Model
  Context Protocol. It checks, fixes, runs and tests programs, renames, and looks
  the library up. See "AI Assistants" in the Book.
- `klassic check --fix` adds missing imports, corrects misspelled names and removes
  unused imports. `klassic check --json` prints problems, and how to fix them, as
  data.
- `klassic rename main.kl:3 old new` gives a name another one in the whole project.
- `Result` with `Ok` and `Err` needs no import any more, as `Option` did not.
  `std.result` still has `attempt` and the methods. An
  `import std.result` only for `Ok` and `Err` now gets the warning of an unused
  import, which `klassic check --fix` removes.
- `xs.sliding(n)` and `xss.flatten()` in `std.list`; `filter`, `indexOf` and
  `contains` for arrays in `std.array`.
- `klassic guide` prints the language in one page. `klassic doc` lists the modules
  of the standard library, `doc --brief std.list` shows one with types, and
  `doc --search "sort by"` finds functions by words.

## Changed

- **Can break a program:** `string`, `int`, `bool` and other names that types have in
  other languages are errors in annotations. They were taken for type parameters,
  so `def f(x: string)` accepted everything. Declared, as in `def f<text>(x: text)`,
  they still work.
- Errors say what to write instead of what other languages have: `let x = 1`,
  `for x in xs`, `c ? a : b`, `x => x + 1`, `List[Int]`, `len(xs)` and many
  more. A mismatch of numeric types names the conversion.
- New warnings: `"${x}"` where `x` is a variable, a `main` that nothing calls, and
  patterns such as `"[^a-z]"` or `"\\s+"` given to `replaceAll` or `split`, which take
  text as it stands.
- Numbers, booleans and characters in lists, maps, sets, tuples, records and
  enums no longer take an object each: a list of 6 million `Int`s is built in
  0.8 seconds instead of 2, and a map of 1.2 million items in 1.5 instead of
  3.6, with less memory. Making a map or a set from a list takes about half the
  time besides.
- Programs that build large data take up to a third less time and half the
  processor time, because helping the collector no longer wakes its threads each
  time.
- `push` and `pop` of arrays take a third of the time, and with them `gunzip`
  less than half.
- Programs that work with records, trees and strings take 15 to 30% less time:
  a reference is made known to the collector only if the collector may run
  before it is used again.

## Fixed

- `return x` in a method of an `extension` or an `instance` that answers a `T?`, or
  another type wider than that of `x`, was refused with a type mismatch.
- `"12".isInteger()` and `"1.5".isDouble()` were refused unless `std.string` was
  imported.
- `klassic doc` gave the types in methods the names of the type parameters of the
  receiver, as in `flatMap: ((a) => List<'a>) => List<'a>`.
- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it. The default heap is as large there as on
  the other systems, so a program can keep about 1.9 GB of data alive instead of
  380 MB.
