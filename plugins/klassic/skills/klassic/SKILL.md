---
name: klassic
description: Use when writing, reading, fixing, running or testing Klassic code (.kl files, klassic.toml), or when asked about the Klassic language or its standard library.
---

# Working with Klassic

Klassic changes faster than what you remember of it. The installed compiler knows
the language and the library as they are; ask it.

1. Before you write the first line, read the guide: the tool `docs` with topic
   `guide`, or `klassic guide`. It is short and has a table of what is written
   differently from other languages.
2. Look functions up instead of guessing: `docs` with `search` and a few ordinary
   words for what it should do, or with a module such as `std.list` as the topic. On
   the command line `klassic doc --search "unique elements"` and `klassic doc --brief std.list`.
3. After each edit call `fix` (`klassic check --fix FILE`). It adds missing imports,
   corrects misspelled names and reports what is left with positions. A syntax
   error hides all others, so go on until nothing is reported.
4. Run it: `run` with a file or a piece of source, `test` for the `@test`
   functions. Try a doubtful expression with `run` rather than reasoning about it.
5. To change a name use `rename`, not a text replacement.

Without the tools of this plugin the commands of `klassic` do the same; `klassic
check --json` gives problems and their fixes as data.

If `klassic` is not found, https://klassic.github.io/klassic/llms.txt has the guide and the
library as text. To check and run programs it has to be installed. Ask the user before you do that:

- Linux and macOS: `curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh`
- Windows: `irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex`
