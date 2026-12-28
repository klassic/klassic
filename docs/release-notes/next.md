More for `std.gui`:

- Tables show only the rows with certain words (`filterRows`, `filterRowsBy`), put
  them in groups that open and close (`groupRows`), and have a line with totals
  below (`setTotals`). `shownRows` lists the rows that are shown. Trees can be searched
  in the same way, and `setTotals` works on tables of nodes too.
- `setFrozenColumns(table, 1)` keeps the first columns of a wide table in view while the
  others are scrolled to the side; `examples/gui_budget.kl` shows it. On Windows the
  wheel scrolls tables to the side with the Shift key.
- Pictures can be part of the program: `embeddedPicture(FileInput#embedded("logo.png"))`
  goes wherever the path of a picture does. `setIcon(window, picture)` gives a window
  an icon.
- `schedule` shows days with appointments that the user drags to other times, and `board`
  columns with cards that go from one to the other.
- New small widgets: `spinner`, `gauge`, `rating`, `badge`, `avatar`, `breadcrumbs`, `steps`,
  `statistic`, `sparkline` and `tagField`. `examples/gui_dashboard.kl` shows most of them.
- `dragAt` does in a test what a user does who drags something.
- `isVisible` and `isExpanded` tell what `setVisible` and `setExpanded` set, and
  `setPlaceholder` works on trees. What asks for a state begins with `is` everywhere now:
  `columnVisible` is `isColumnVisible`, `trayShown` is `isTrayVisible`. The old names still
  work, with a warning.
- On macOS the text of a chosen row is white in tables with groups or colored cells.

Faster programs:

- Small functions are written out where they are called in loops and recursions,
  and a function that calls itself does half of its calls: Fibonacci numbers take
  a third less time.
- A tuple, a record or a value of an `enum` that a function makes only to take
  apart again needs no object: `val (q, r) = divide(a, b)` in a loop is 3 to 10
  times as fast. The collector never sees such values.
- Values that are in a register already are not read from memory again.

Faster builds:

- A program of 30,000 lines builds in less than half the time, and `klassic check` of it
  takes half. Finding a function, a record or a case by its name no longer takes longer
  the more of them there are, and the syntax tree takes much less memory.
- A program that imports `std.http` builds in a third less time.

Also new:

- `klassic build --icon` takes ICO files too, and on Linux the windows of the program
  have the icon.
- `favicon` of a router of `std.web` gives the pages an icon.
- The names of `std.list`, `std.string`, `std.map`, `std.set`, `std.array`, `std.option`,
  `std.result`, `std.math` and `std.format` need no import: `range(0, 9).sum()` works in every
  program. What a program declares or imports itself comes first, so nothing changes for
  programs that compiled before.
- `"42".toIntOrNull()`, `toLongOrNull` and `toDoubleOrNull` answer null for text that is no number.
- Messages say more to those who do not know the library: an unknown name lists what an
  imported module has, a record of the library names its page of `klassic doc`, and mistakes
  that only follow from another one are left out.
- https://klassic.github.io/klassic/llms.txt has the language and the library as plain text, for
  AI assistants that cannot run `klassic`.
- The collector stops a program for much shorter times when much data is alive. With a tree
  of a million nodes, the longest wait fell from about 15 ms to 1 ms, and one turn in a
  thousand waits 0.3 ms instead of 3 ms. Such programs use up to a third more memory.
