## Windows and widgets

More for `std.gui`:

- Menu items have icons.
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

## Language and library

- A program can have about 4,000 variables outside of its functions, and a
  function as many. It was 500, which a window with 200 widgets reached.
- On arm64, a function that read more than 250 variables of the program could
  crash it.
- Where the system allows a stack of more than 8 MB, a recursion without end over
  functions with many texts, lists or records ended the program with "runtime
  invariant violated". It is a "stack overflow" as elsewhere, which `attempt`
  receives.
- `xs.foldLeft(0)(f)` is answered with how to write it: both arguments go into one
  pair of parentheses.

## Speed and size

- Threads that make objects at the same time no longer slow each other down: with
  four threads, making records, arrays, strings or lists is 3.8 to 5.7 times as
  fast. A `mutable` that no function uses costs no more in a program with
  threads than in one without.
- Making small objects takes less time: a program that does little but make
  records is 14% faster.
- Executables are up to a third smaller on Linux and Windows, those with windows
  above all (3.2 MB instead of 4.8, and 5.5 instead of 7.7), and are built in
  less time.
- A program that waits, for its user or the network, uses hardly any processor
  time: the threads of the collector no longer wake 1000 times a second, and
  `sleep` in a program without threads of its own sleeps instead of watching the
  clock.
- Windows loads programs at another address each time (ASLR), which makes them
  harder to attack.

## Fixed

- A function that was handed on by the name of a parameter or variable, to `map`,
  `foldLeft`, `filter`, `thread` or `stopwatch`, could read variables of the place
  that handed it on instead of those of the place it was written in, if they had
  the same name. The program then went on with a wrong value. This is so in
  v0.11.0, v0.11.1 and v0.12.0. In the same way `val f = g` could stand for a
  `g` further in.
- Many programs that use one name for several variables and functions can be
  built that were refused before.
- A function whose parameter is a record of functions, as in
  `def go(r, x) = r.act(x)`, needs no written result type to be built, and the
  functions in the record may read variables of the function they were written
  in.
- `sumBy` with a function that answers a `Long`, and generic functions that call a
  method declared for lists of several numeric types, as `def total(xs) = xs.sum()`
  at a `List<Long>`, can be built.
