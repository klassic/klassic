## Incompatible changes

- `std.gui`: a `row` gives its widgets the width they need instead of equal
  widths; `.grow()` shares what is left. Windows are laid out anew and have a look
  of their own, light or dark like the system; `setTheme("light")` keeps them
  light. *Changes how programs look.*
- `std.gui`: a run-time error in a handler of a program that was not started from
  a terminal shows a dialog, in which the user can go on.

## Windows and widgets

`std.gui` is written anew on all three systems, for
[programs that people use](https://github.com/klassic/klassic/blob/main/docs/book/src/reference/gui.md):

- Layouts that follow the text and the window: `grid`, `card`, `splitPane`,
  `scrollPane`, `toolbar`, and `.grow()`, `.align()`, `.minWidth()` and more behind
  any widget.
- `toggle`, `datePicker`, `link`, `paragraph`, `icon` with fifty built-in icons,
  `image`; `setError` marks a field.
- Tables that the user sorts and edits, with several chosen rows; trees that lose
  single nodes and are filled in when opened.
- Menus in menus, context menus, icons, marks and keys for menu items, `shortcut`.
- Dialogs with details and words of your own on the buttons, dialogs you build
  yourself, `popup`, the clipboard, kinds of files, folders.
- Icons and small pictures in tables, lists and trees: `setRowIcon`,
  `setNodeIcon`; check boxes before their rows with `setCheckable`, and colors for
  rows and cells with `setRowStyle`.
- `comboBox` is a field with a list of answers, `colorPicker` and `askColor` let
  the user choose a color, and `flow` lays widgets out on as many lines as they
  need.
- Tables and lists copy the chosen rows with Ctrl+C, go to the row whose beginning
  is typed, and say something when they are empty (`setPlaceholder`);
  `fitColumns`, or a double click on the edge of a title, fits the columns to
  their contents, and `columnWidths` tells their widths.
- `searchField` has a cross that empties it; `messageBar` tells something along
  the top of a window, with a button such as "Undo" if you like.
- `timePicker`; `setLimit` and `setAllowed` for what may be written in a field;
  `setColumnChoices` for tables whose cells take one of a few texts; Alt and a
  letter open menus on Windows and Linux.
- Screen readers name fields by the labels in front of them and buttons with only
  an icon by their tooltips; `setAccessibleName` names a canvas.
- `dragRows` lets the user drag rows and nodes, to sort them or to take them to
  another list, table or tree; `moveRow`, `moveNode`, and a place for `addRow`.
- `onFilesDropped` for files dragged onto a window, `notify` for messages in a
  corner of the screen.
- Fields take back as many changes as were made, on every system; `undo`, `redo`,
  `selection`, `setSelection` and `insertText` for menus and buttons.
- `richText` is a text area whose words can have colors, sizes and other looks, for
  logs, colored sources and editors: `setStyle`, `styleSelection`, `styledParts`.
  It has lists, paragraphs in the middle or at the right, and links as well:
  `setParagraphs`, `styleParagraphs`, `onLink`. `appendText` adds to any text
  area, `setChecked` keeps a button pressed.
- `trayIcon` puts an icon beside the clock, with a menu, and `hide` takes a window
  away, so that a program can go on in the background.
- `rememberWindow` lets a window appear where the user left it, `setBusy` shows
  work of unknown length, `openLink` and `openDocument` open what other programs
  show.
- Charts: `columnChart`, `barChart`, `lineChart` and `pieChart` draw themselves in
  the colors of the theme and show the numbers under the mouse.
- `printPages` prints: pages are drawn like canvases.
- Dark and light themes, an accent color, tones that follow the theme.
- Canvases: the mouse with dragging and the wheel, keys, round corners, polygons,
  parts of rings, smooth edges on every system.
- `inBackground` for work that takes long, `onFailure` for errors.
- Sharp on Windows screens of any density, also when a window moves between them.

`klassic build --windowed` and `--icon picture.png`, or `windowed` and `icon` in
`klassic.toml`, make a program without a console window on Windows and an
application on macOS.

## Language and library

- A function value can use top-level variables that are made after it, through a
  function: a button can be told to call a function that uses widgets further
  down. This was refused.
- A program can have about 4,000 variables outside of its functions, and a
  function as many. It was 500, which a window with 200 widgets reached.
- On arm64, a function that read more than 250 variables of the program could
  crash it.
- `std.array`: `insertAt`, `removeAt`, `clear`.
- `extern` functions without a library call the address they are given.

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
- `Result` with `Ok` and `Err` needs no import any more, as `Option` did not.
  `std.result` still has `attempt` and the methods. An
  `import std.result` only for `Ok` and `Err` now gets the warning of an unused
  import, which `klassic check --fix` removes.
- `xs.sliding(n)` and `xss.flatten()` in `std.list`; `filter`, `indexOf` and
  `contains` for arrays in `std.array`.
- `klassic guide` prints the language in one page. `klassic doc` lists the modules
  of the standard library, `doc --brief std.list` shows one with types, and
  `doc --search "sort by"` finds functions by words.
- **Library:** `std.sqlite`, databases in a file, by the SQLite of the system.

## Changed

- **Can break a program:** a server of `std.http` answers a request of HTTP/1.1
  that names no host, or two, with 400, as the standard demands. It took them.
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
- `map` and `filter` of `std.list` make each element of the result once instead
  of twice, and take about a third less time.
- Loops that pass `Double`s from one variable to another take up to 45% less
  time.
- Making records and enum values that hold numbers, and reading the numbers,
  takes a third less time.
- Reading a long string by places, as `text[i]` and `substring` in a loop do,
  no longer starts from its beginning each time: 300,000 reads from 2 MB of text
  take 0.02 seconds instead of 46.
- Executables are up to a third smaller on Linux and Windows, those with windows
  above all (3.2 MB instead of 4.8, and 5.5 instead of 7.7), and are built in
  less time.
- A program that waits, for its user or the network, uses hardly any processor
  time: the threads of the collector no longer wake 1000 times a second, and
  `sleep` in a program without threads of its own sleeps instead of watching the
  clock.
- Windows loads programs at another address each time (ASLR), which makes them
  harder to attack.
- `foreach` over an array whose body changes an array copies the elements in one
  piece, in a tenth of the time or less. It made a linked list of them.
- `sortBy` calls the function for the key once for each element.
- `String#parseInt` and its like name the text that is not a number, and an
  unknown type the import that brings it.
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
- The collector could overwrite the end of an object in old memory when a
  program freed and reused many scattered pages there. It was found by the check
  at exit (`--gc-verify`), in one of ten runs of a test; a program without the
  check could have read wrong data or crashed. v0.10.0 and v0.11.0 have the
  defect.
- A program whose live data came near half of its heap limit could end with "out
  of memory" although the data fitted: a full collection could leave tens of
  megabytes unused between the objects.
- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it. The default heap is as large there as on
  the other systems, so a program can keep about 1.9 GB of data alive instead of
  380 MB.
- On Windows, a program read its arguments, paths and environment variables in
  the code page of the system, where other characters turned into `?`. They are
  UTF-8 now, from Windows 10 version 1903 on.
- A Windows console shows text beyond ASCII as it is, and gives a program what is
  typed there, whatever its code page: `println("日本語")` came out garbled. Files
  and pipes hold UTF-8, as before.
