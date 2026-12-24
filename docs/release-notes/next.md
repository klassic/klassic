## Added

- The installers put Klassic on your `PATH`: `install.sh` in the file of your
  shell, `install.ps1` in the `PATH` of the user. `KLASSIC_NO_MODIFY_PATH=1`
  leaves both alone.
- `klassic upgrade` replaces the compiler by the latest release, or by the one
  that is named.
- `klassic vscode` installs the extension of the release into Visual Studio
  Code, VSCodium, Cursor, Windsurf and Antigravity.
- The extension offers to install Klassic when it finds none, and also looks
  where the installer puts it.
- Klassic works with AI assistants: there are plugins for Claude Code, Codex and
  Antigravity, and `klassic mcp` serves every other assistant that speaks the Model
  Context Protocol. It checks, fixes, runs and tests programs, renames, and looks
  the library up. See "AI Assistants" in the Book.
- `klassic check --fix` adds missing imports, corrects misspelled names and removes
  unused imports. `klassic check --json` prints problems, and how to fix them, as
  data.
- `klassic rename main.kl:3 old new` gives a name another one in the whole project.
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
- New warnings: `"${x}"` where `x` is a variable, and a `main` that nothing calls.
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

- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it. The default heap is as large there as on
  the other systems, so a program can keep about 1.9 GB of data alive instead of
  380 MB.
