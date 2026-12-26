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
  `setParagraphs`, `styleParagraphs`, `onLink`, and pictures between its words:
  `insertPicture`. `appendText` adds to any text area, `setChecked` keeps a button
  pressed.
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
- Executables are smaller on Linux and Windows for x86-64: 5 to 20% without
  windows, and a window with a few buttons takes 2.6 MB instead of 3.2 on Linux and
  3.8 instead of 5.1 on Windows. On macOS it takes 4.3 instead of 3.9, since
  `std.gui` does more. Of its widgets only the kinds that a program makes are put
  into it.
- A program that waits, for its user or the network, uses hardly any processor
  time: the threads of the collector no longer wake 1000 times a second, and
  `sleep` in a program without threads of its own sleeps instead of watching the
  clock.
- Windows loads programs at another address each time (ASLR), which makes them
  harder to attack.
- `m = m.put(k, v)`, `s = s.add(x)` and `m = m.remove(k)` change the map or set in
  place when nothing else has got hold of it. Filling and counting that way takes
  a third to a fifth of the time. What a program prints stays the same.
- `getOrElse` of `std.map` looks for the key once instead of twice, and lookups
  no longer note what they work with for the collector: half the time.
- `m = m.put(k, m.getOrElse(k, 0) + 1)`, also with `get` or `m[k]`, looks for the
  key once: counting words takes 20% less time.
- Making an object takes up to 20% less time in programs without threads.
- A loop that only computes no longer makes an object for each record of numbers in
  it: `p = step(p)` with a `Point` of two `Double`s takes a tenth of the time. A
  debugger shows the fields as variables `p.x` and `p.y` in such a loop.
- `xs.map(f).filter(p).sum()` and the like, with `foldLeft`, `count`, `product` or
  `sumBy` at the end, make no lists in between when the functions only compute
  with numbers: a tenth of the time. Loops over lists of numbers and loops that
  call a lambda by its name are faster, too.
- Strings are compared eight bytes at a time.
- An array of numbers or `Boolean`s takes as many bytes for each element as its
  type has instead of eight: one for a `Byte` or a `Boolean`, four for an `Int` or
  a `Float`. A sieve of five million numbers takes a third of the time.
- An enum case without fields, as `None` or the leaf of a tree, is one object for
  the whole program instead of a new one at each use. Building and walking binary
  trees takes 40% less time.

## Fixed

- On Windows a tree chose its first node, and called `onSelect` for it, as soon as
  it got the keyboard.
- On Linux, GTK complained on standard error about tables and scrolled areas in
  windows that were smaller than their contents.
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
