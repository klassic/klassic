# Windows and Widgets (`std.gui`)

`std.gui` makes desktop programs for Windows, macOS and Linux from one source.
It uses the widgets of the system (Win32, AppKit and GTK 3), so typing,
selecting, screen readers and input methods work as they do in other programs,
and gives them one modern look, light and dark.

```klassic,norun
import std.gui

val win = window("Counter", 280)
mutable count = 0
val shown = label(win, "0").font(32, true).align("center")
val buttons = row(win).align("center")
button(buttons, "Less", () => change(-1)).minWidth(90)
button(buttons, "More", () => change(1)).minWidth(90).primary()

def change(by: Int): Unit = {
  count += by
  shown.setText("#{count}")
}

run()
```

The [examples](https://github.com/klassic/klassic/tree/main/examples) are whole
programs:

| Program | Shows |
| --- | --- |
| `gui_counter.kl` | the one above |
| `gui_gallery.kl` | every kind of widget, in the theme and the color you choose |
| `gui_expenses.kl` | an application: a table with search and sorting, a dialog that checks what is typed, a chart, files, unsaved changes |
| `gui_budget.kl` | a year on one sheet: groups, totals, and names that stay in view while the months are scrolled |
| `gui_dashboard.kl` | a project at a glance: numbers, a week with appointments and a board with cards |
| `gui_files.kl` | a file browser: tiles, a tree with columns that is filled as it is opened, a search in both |
| `gui_notes.kl` | a list and an editor that saves by itself |
| `gui_editor.kl` | a word processor: texts in tabs, colors and sizes, buttons that follow the cursor |
| `gui_sketch.kl` | drawing with the mouse, undo and redo |

On Linux the program needs GTK 3 (`libgtk-3-0`) when it runs. Windows and macOS
need nothing installed.

## How a program is put together

Make a window, put widgets into it, and call `run()`, which shows the windows
and returns when all of them are closed. The first argument of a widget is what
it is in, the last one a function that is called when the user does something:

```klassic,norun
val name = textField(win, "", (text) => say("Hello, " + text))
```

That handler can be left out and set later: `onClick(button, handler)`,
`onEdit(field, handler)`, `onChange` for amounts, `onToggle` for marks,
`onSelect` for lists. Only what the user does calls it, not what the program
changes.

A function can use widgets that are made after the one that calls it, but it is
written below them:

```klassic,norun
button(win, "Clear", () => clearAll())
val list = listBox(win, ["one", "two"])
def clearAll(): Unit = setItems(list, [])
```

What describes a widget can follow it as methods, which return the widget:
`button(bar, "Save").icon("save").tooltip("Save the file").primary()`. The
functions `setText`, `setEnabled` and so on change a widget later.

## Laying out

Widgets take the size that they need, for their text in the font of the system,
and are placed again when a text or the window changes. Nothing has to be
measured in pixels.

| Function | Holds its widgets |
| --- | --- |
| `window(title, width, height)` | from top to bottom; without sizes it is as large as its widgets need |
| `column(parent)` | from top to bottom |
| `row(parent)` | side by side |
| `flow(parent)` | side by side, on as many lines as the width asks for |
| `grid(parent, columns)` | in columns that line up, such as labels and fields |
| `card(parent)` | from top to bottom on a surface of its own |
| `group(parent, title)` | from top to bottom in a frame with a title |
| `tabs(parent, onSelect)`, `page(tabs, title)` | on pages, one of which is seen |
| `documents(parent, onSelect)`, `page(documents, title)` | on pages whose tabs the user closes, adds and moves, as in an editor |
| `navigation(parent, onSelect, width)`, `page(navigation, title)` | on pages as well, with their titles in a list at the side: for the main parts of a program |
| `expander(parent, title, open, onToggle)` | below a title that opens and closes them |
| `splitPane(parent, share, stacked)` | two parts with a divider that the user moves; `share` is the percentage of the first |
| `scrollPane(parent)` | in a part that scrolls |
| `toolbar(window)`, `footer(window)` | along the top and the bottom of the window |
| `statusBar(window, text)` | none: it is a line of text along the bottom |
| `panel(parent, height)` | where `place(widget, x, y, width, height)` puts them |

| Method | Means |
| --- | --- |
| `.grow(weight)` | takes the room that is left over; several share it by weight |
| `.align("start")` | where it lies in more room than it needs: `"start"`, `"center"`, `"end"`, or `"fill"` to take it all |
| `.width(n)`, `.height(n)`, `.minWidth(n)`, `.minHeight(n)` | a size of its own |
| `.padding(n)`, `.spacing(n)` | the room around and between what it holds |
| `.span(n)` | takes several columns of a grid |

`spacer(row)` pushes what follows to the end. Text areas, lists, tables and
trees grow without being told. A window cannot be made smaller than its widgets
need. Lengths are in units of which a screen of normal density has 96 to the
inch; they grow with the density of the screen.

What the user opens, such as files, lies well on the pages of `documents`:

```klassic,norun
val book = documents(win, (at) => println("page #{at}"))
val notes = page(book, "notes.txt").icon("file")
textArea(notes, "").grow()
setUnsaved(notes)                              // a dot, until setUnsaved(notes, false)
onClosePage(book, (page) => remove(page))      // the cross of a tab
onNewPage(book, () => showPage(page(book, "New text")))   // the plus behind the tabs
```

A tab gets its cross with `onClosePage`; the handler decides whether the page goes,
after a question if `isUnsaved(page)`. The user drags tabs to other places, of which
`onMovePage(book, (from, to) => ...)` hears; `pages(book)` lists the pages as they
are now. Ctrl+Tab and Ctrl+PageDown turn to the next one. If there are more tabs than
fit, a button at the end lists them all.

`showPage(page)` turns to a page, on `tabs` and in a `navigation` too.

The main parts of a program lie well on the pages of a `navigation`, each with an
icon:

```klassic,norun
val parts = navigation(win)
val home = page(parts, "Home").icon("home")
val settings = page(parts, "Settings").icon("settings")
heading(home, "Welcome")
val rare = expander(settings, "Advanced")
checkbox(rare, "Keep a log")
```

In a narrow window only the icons are left of the list, if each page has one; a title
is then shown beside the mouse.

## Widgets

| Function | Makes |
| --- | --- |
| `label(parent, text)` | a line of text |
| `heading(parent, text)` | a title |
| `paragraph(parent, text)` | text that is broken into lines |
| `button(parent, text, onClick)` | a button |
| `menuButton(parent, text)` | a button that opens a menu, filled with `menuItem(button, text, onClick)` |
| `link(parent, text, onClick)` | text to press |
| `textField(parent, text, onChange)` | a line to type in |
| `passwordField(parent, text, onChange)` | the same, showing dots |
| `searchField(parent, text, onChange)` | the same for a search, with a cross that empties it, as Escape does |
| `textArea(parent, text, onChange)` | several lines, separated by `\n` |
| `richText(parent, text, onChange)` | the same, in which [parts of the text](#rich-text) have looks of their own |
| `checkbox(parent, text, checked, onToggle)` | a mark |
| `toggle(parent, text, on, onToggle)` | a switch |
| `radioGroup(parent, items, chosen, onSelect)` | choices of which one is taken |
| `segments(parent, items, chosen, onSelect)` | the same side by side in one frame, for a few short ones |
| `dropDown(parent, items, onSelect)` | one line to choose, shown closed |
| `comboBox(parent, items, text, onChange)` | a line to type in, with a list of answers to take |
| `listBox(parent, items, onSelect)` | lines to choose from |
| `tiles(parent, items, onSelect, size)` | large icons with a text below, as in a file manager |
| `table(parent, columns, onSelect)` | rows of text in columns |
| `tree(parent, onSelect)` | nodes with nodes under them |
| `treeTable(parent, columns, onSelect)` | a table whose rows are nodes |
| `slider(parent, low, high, value, onChange)` | a whole number on a line |
| `numberBox(parent, low, high, value, onChange)` | a whole number to type or step |
| `datePicker(parent, date, onChange)` | a day, written `"2026-12-31"`, with a calendar |
| `calendar(parent, date, onChange)` | a month whose days can be chosen, for a calendar that is always seen |
| `timePicker(parent, time, onChange, minutes)` | a time, written `"09:30"`, with a list of times that many minutes apart |
| `colorPicker(parent, color, onChange)` | a color, written `"#2563EB"`, with a panel to pick another |
| `progressBar(parent, value)` | how far something is, 0 to 100 |
| `separator(parent)` | a line |
| `icon(parent, name, size)`, `image(parent, path, width, height)` | a picture |
| `columnChart(parent, labels, series, stacked)`, `barChart`, `lineChart`, `pieChart` | [charts](#charts) |
| `canvas(parent, width, height)` | a surface to draw on |
| `spinner(parent, size)` | a ring that turns while something goes on |
| `gauge(parent, value, size)` | a ring that is filled up to a value, 0 to 100 |
| `rating(parent, value, onChange, stars)` | stars to give |
| `badge(parent, text, look)` | a word on a colored ground: `"info"`, `"success"`, `"warning"` or `"danger"`; without a text a dot |
| `avatar(parent, name, size)` | a circle with the first letters of a name |
| `breadcrumbs(parent, items, onSelect)` | the way to where the user is, each part of which can be pressed |
| `steps(parent, items, chosen, onSelect)` | the steps of something, and how far it is; the user can go back |
| `statistic(parent, title, text)` | a number that matters, with `setChange` and `setValues` |
| `sparkline(parent, values)` | a small line without axes |
| `tagField(parent, tags, onChange)` | words that the user adds and takes away |
| `schedule(parent, date, days, onSelect)` | [days with appointments](#schedules-and-boards) |
| `board(parent, columns, onSelect)` | [columns with cards](#schedules-and-boards) |

Reading and changing them:

| Functions | For |
| --- | --- |
| `text`, `setText` | whatever has a text; `setTitle` for a window |
| `value`, `setValue` | sliders, number boxes, progress bars, gauges, ratings |
| `isChecked`, `setChecked` | check boxes, switches, menu items with a mark, buttons that stay pressed, expanders that are open |
| `selected`, `select`, `setItems` | lists, drop-downs, radio groups, segments, tabs, navigations, tables, trees: a place counted from 0, or -1 |
| `date`, `setDate`, `time`, `setTime` | calendars, date pickers and time pickers |
| `setDateRange(picker, first, last)` | the dates that a calendar or a date picker lets the user choose |
| `pickedColor`, `setPickedColor` | color pickers; `""` is no color |
| `isEnabled`, `setEnabled`, `isVisible`, `setVisible`, `focus`, `hasFocus`, `remove` | every widget |
| `setPlaceholder` | fields that are empty, and tables, lists and trees that show nothing |
| `setReadOnly`, `setLimit`, `setAllowed`, `onEnter` | fields |
| `selection`, `setSelection`, `selectAll`, `insertText`, `undo`, `redo` | fields: what is marked, and changes |
| `appendText` | text areas: words at the end, as for a log |
| `setBusy` | a progress bar for work of unknown length; `setBusy(spinner, false)` stops a spinner |
| `setChange(statistic, "+3%", look)` | how a number has changed: up is green and down is red, unless a look is given |
| `setValues` | the line of a statistic or a sparkline |
| `tags`, `setTags` | a field for tags |
| `onFocus`, `setTooltip`, `setAccessibleName` | every widget; the handler of `onFocus` learns whether the focus came or went |

`selection(field)` is the places of the first marked character and of the one
behind the last, `setSelection(field, from, to)` marks others, or moves the cursor
when `to` is left out, and `insertText(field, words)` writes at the cursor. The
user takes back changes with Ctrl+Z, or Command+Z on macOS, as many as there are;
`undo(field)` and `redo(field)` do the same for a menu or a button and answer
whether there was something to do. `setText` begins anew. What was typed for a
password cannot be taken back.

`appendText(area, words)` adds to the end of a text area without a handler hearing
of it. The end stays in view if it was, while a user who has scrolled up to read
stays there.

`setLimit(field, 20)` lets the user write 20 characters at most, and
`setAllowed(field, allowed)` only texts that a function answers true for; after
any other change the field shows what it did before. The function also gets the
texts on the way to a finished one, such as `""` and `"-"` for a number:

```klassic,norun
val amount = textField(form)
setAllowed(amount, (text) => text.matches("-?[0-9]*"))
```

People who hear a window instead of seeing it need a name for each widget. A
screen reader reads out the texts of buttons and check boxes, for a field or a
table the label in front of it in the same row, column or grid, and for a button
with an icon only its tooltip. `setAccessibleName(widget, name)` names what has
none of these, such as a canvas.

`setError(field, reason)` marks a field as wrong, with the reason as its
tooltip, until it is called with `""`:

```klassic,norun
val mail = textField(form)
onEdit(mail, (text) => setError(mail, if(text.contains("@")) "" else "This is not an address"))
```

## Rich text

`richText` makes a text area whose characters can have a color, something behind
them, a size, and be bold, italic, underlined or struck out. What is not named
stays as it is:

```klassic,norun
val log = richText(win).grow()
appendText(log, "12:00 ", color = "muted")
appendText(log, "The disk is full\n", color = "danger", bold = true)
setStyle(log, 0, 5, underline = true)
```

| Function | Does |
| --- | --- |
| `setStyle(area, from, to, ...)` | changes looks of the characters from one place up to another |
| `clearStyles(area, from, to)` | gives them the looks of the area again; all without places |
| `insertPicture(area, path, width, height)` | puts a picture at the cursor, as large as it is or as told |
| `styleSelection(area, ...)` | changes what is selected, or what is typed next |
| `selectedStyle(area)` | the looks of what is selected, or of what is typed next, as a `TextStyle` |
| `onSelection(area, handler)` | runs `handler` when the cursor moves or something else is selected |
| `appendText(area, words, ...)` | adds words with looks at the end |
| `onLink(area, handler)` | gives `handler` the `link` of a text that is clicked on |
| `setParagraphs(area, from, to, ...)` | changes the paragraphs that have these characters |
| `styleParagraphs(area, ...)`, `selectedParagraph(area)` | the same for those that are selected |
| `styledParts(area)`, `setStyledParts(area, parts)` | the whole text as a list of `StyledText`, to keep it and to show it again |
| `paragraphStyles(area)`, `setParagraphStyles(area, styles)` | the looks of all lines, for the same purpose |

The looks are the arguments `color`, `background`, `bold`, `italic`, `underline`,
`strikeout`, `size`, in points, and `link`. Colors are written as everywhere in
this library, and tones follow the theme; `""` and a size of 0 are those of the
area. A click on a text with a `link` opens this address in the browser, unless
`onLink` gives it to a function of yours.

A picture is one character of the text, `"\u{FFFC}"`, whose `TextStyle` has the file
as its `picture` and a `width` and a `height`. The user can delete, copy and take it
back like any other.

Paragraphs have an `align`, which is `"left"`, `"center"` or `"right"`, a `list`,
which is `"bullet"`, `"number"` or `""` for none, and a `level`, which moves them
in, from 0 to 8:

```klassic,norun
setParagraphs(area, 0, 40, align = "center")
styleParagraphs(area, list = "bullet")
```

In a list, Enter begins the next line of it and ends the list on an empty one, Tab
at the beginning of a line moves it farther in, and Shift+Tab and Backspace move
it out again. The marks and numbers are not part of the text.

`setStyle` is for programs that color what they show, such as the words of a
programming language after each change: no handler runs, and the user cannot take
it back. `styleSelection` is for the buttons of an editor, and is taken back like
what was typed. Whatever is typed looks like the character before it. Styles go
along with copies inside the program; a text from elsewhere comes without any.

A button shows that it is "on" with `setChecked`:

```klassic,norun
val bold = button(bar, "", () => styleSelection(area, bold = !selectedStyle(area).bold)).icon("bold")
onSelection(area, () => setChecked(bold, selectedStyle(area).bold))
```

[gui_editor.kl](https://github.com/klassic/klassic/blob/main/examples/gui_editor.kl)
is an editor with such buttons, which keeps its texts in files.

## Tables and trees

```klassic,norun
val people = table(win, ["Name", "Age"], (row) => println("row #{row}"))
setRows(people, [["Ada", "36"], ["Grace", "85"]])
alignRight(people, 1)
setColumnWidths(people, [0, 80])   // 0 takes what is left
onActivate(people, (row) => println("open #{row}"))
```

- `addRow`, `removeRow`, `setCell`, `cell` and `rowCount` work on single rows.
  A row keeps its number however the table is sorted.
- A press on a title sorts by that column, which `setSortable(table, false)`
  turns off; `sortRows(table, column, ascending)` does it from the program. A column
  of numbers is sorted as numbers.
- `setEditable(table, (row, column, text) => ...)` lets the user change cells,
  after a double click or F2. `setColumnChoices(table, column, ["open", "done"])`
  offers a menu of texts for the cells of one column instead of a field.
- `setColumnChecks(table, column)` shows a column as check boxes, for cells that are
  `"true"` or not: a press or the space bar changes one if the table is editable.
  `setColumnBars(table, column)` shows numbers from 0 to 100 as bars.
- `setMultiSelect` allows several rows, which `selectedRows` lists and
  `selectRows(table, [0, 2])` chooses; in a list box as well.
- `setCustomizable(table)` lets the user drag columns to other places by their
  titles, and choose which are shown from a menu that the right button opens on a
  title. `setColumnOrder(table, [2, 0])` and `setColumnVisible(table, 1, false)` do
  so from the program; `columnOrder` and `isColumnVisible` tell how things are, to
  be kept for the next time. The numbers of the columns stay as they are.
- `setFrozenColumns(table, 1)` keeps the first column in view while the user scrolls
  the others to the side. It counts the columns that are shown, from the left. They
  scroll along like the others while the table is too narrow for more than them.
- `filterRows(table, words)` shows only the rows in which all of the words stand, in
  any column. Given what a `searchField` holds, that is a search:
  `searchField(win, "", (words) => filterRows(people, words))`.
  `filterRowsBy(table, (row) => ...)` decides by the number of a row, and
  `shownRows` lists the rows that are left. Both work on list boxes, `tiles` and
  trees too. The rows keep their numbers, and one that is not shown is not chosen.
- `groupRows(table, column)` puts the rows under headings, one for each text in that
  column, which the user opens and closes; `-1` takes them away. `rowGroups` lists
  the headings, and `setGroupOpen(table, "Food", false)` closes one.
- `setTotals(table, (rows) => ["Total", "...", "..."])` shows a line below the rows
  that does not scroll with them. The function gets the rows that are shown and
  answers a text for each column; it is called again whenever they change, and with
  `refreshRows`.
- `fitColumns` makes the columns as wide as what is in them, as a double click on
  the edge of a title does for one. `columnWidths` tells how wide they are, for
  `setColumnWidths` when the program runs again. A cell whose text does not fit
  shows the whole of it under the pointer.
- `setPlaceholder(table, "No people yet")` is what a table, a list or a tree says when
  it shows no rows.
- Ctrl+C (Command+C on macOS) copies the chosen rows, with tabs between the cells,
  so that they can be pasted into a spreadsheet; Ctrl+A chooses all rows, where
  several can be chosen. Typing the beginning of a row's first cell goes to it.
- `onActivate` hears of a double click and of Enter, on lists and trees too.
- `setRowIcon(table, row, icon, color, column)` puts an icon before the text of a
  cell, or of a list box's line: one of `iconNames()` or the path of a picture.
  The color and the column can be left out.
- `setRowStyle(table, row, color, background, bold, column)` gives a row, or one
  cell of it, looks of its own; `setRowStyle(table, row)` takes them away.
- `setCheckable(table, (row, on) => ...)` puts a check box before each row, which
  the user presses, or marks with the space bar. `isRowChecked`,
  `checkRow(table, row, on)` and `checkedRows` work on them.

`addNode(tree, under, title)` adds a node under another, or at the top with
`-1`, and answers its number. `removeNode` takes it out with what is under it,
`moveNode(tree, node, under)` takes it to another place with what is under it,
`setNodeIcon(tree, node, icon, color)` gives it an icon, `setCheckable` and
`setRowStyle` work on nodes too, `setExpanded` opens or
closes it, `isExpanded` tells whether it is open, and `onExpand` hears when the user
opens it, which is the time to fill it in. `nodeText`, `setNodeText` and `nodeParent`
tell about one.

`filterRows`, `filterRowsBy` and `shownRows` work on the nodes of a tree. The nodes
above what is found are shown as well, and are open until `filterRows(tree, "")` shows
all nodes again, as they were before. A word may stand in a node above, so that
`"letters ada"` finds `ada.txt` in `Letters`, and a folder that is found keeps what is
in it. Only nodes that were added are looked through, not what `onExpand` would add.

`treeTable(parent, columns)` is a tree and a table at once. Its rows are nodes, so
`addNode`, `moveNode`, `removeNode` and `clearNodes` change them, where `addRow` is
refused; everything else is as for a table, and a row is named by the number of its
node:

```klassic,norun
val files = treeTable(win, ["Name", "Size"], (node) => println("node #{node}"))
val folder = addNode(files, -1, "Letters")
val letter = addNode(files, folder, "ada.txt", ["2 KB"])   // the cells behind the name
setNodeIcon(files, folder, "folder")
setCell(files, letter, 1, "3 KB")
```

A press on a title sorts the nodes under each node among themselves. The Left key
closes a node or goes to the one above it, the Right key opens it or goes to the
first one under it.

`tiles(parent, items)` is a list box whose lines stand beside each other, as many as
fit, each with the icon that `setRowIcon` gives it above its text. `size` is how
large the icons are, 48 without it. Whatever works on a list box works on tiles:
`setItems`, `selectedRows`, `setCheckable`, `dragRows`, `onActivate`.

```klassic,norun
val photos = tiles(win, ["Beach", "Mountains"], (at) => println("chosen #{at}"), 96)
setRowIcon(photos, 0, "beach.jpg")
```

The user can drag rows of a table or a list box and nodes of a tree, within one
widget or to another one in the same window:

```klassic,norun
dragRows(plans, plans, (row, place) => moveRow(plans, row, place))
dragRows(plans, done, (row, place) => {
  addRow(done, [cell(plans, row, 0)], place)
  removeRow(plans, row)
})
dragRows(folders, folders, (node, under) => moveNode(folders, node, under))
```

The handler decides what happens. It gets the row and the place where it was
dropped: the row it comes before, the number of all rows if it was dropped behind
the last one, and on a tree the node it was dropped on, or `-1` beside all of
them. `moveRow` keeps what is chosen, and icons, check marks and looks go along.

## Schedules and boards

`schedule(parent, date, days, onSelect)` shows a week, or as many days as it is told,
with the hours from top to bottom. Appointments at the same time stand side by side:

```klassic,norun
val plan = schedule(page)
val meeting = addAppointment(plan, "Design review", "2026-12-28", "10:00", "11:30", "success")
onMoveAppointment(plan, (number) => save(appointment(plan, number)))
onNewAppointment(plan, (date, from, to) => { addAppointment(plan, "New", date, from, to); () })
```

The user drags an appointment to another time or day, and its lower edge to make it
longer or shorter; `onMoveAppointment` hears of both. Dragging over free hours, or a
double click there, calls the handler of `onNewAppointment`, which adds what the
program wants. With the keyboard the arrow keys go through the appointments, with
Shift they move the chosen one, and Page Up and Page Down turn to other days.

`addAppointment` answers a number, which stays the same whatever is added or removed.
`appointment(plan, number)` answers an `Appointment` with `title`, `date`, `from`, `to`
and `color`; `setAppointment` and `removeAppointment` change them, and `appointments`
lists the numbers in the order of the times. `date` and `setDate` are the first day that
is shown. A color is a tone such as `"warning"` or is written `"#8E44AD"`.

`board(parent, columns, onSelect)` has cards that the user drags from column to column,
or moves with Shift and the arrow keys:

```klassic,norun
val work = board(page, ["To do", "Doing", "Done"])
val card = addCard(work, 0, "Write the release notes", "Ada, until Friday", "warning")
onMoveCard(work, (card) => println("#{cardTitle(work, card)} is in column #{cardColumn(work, card)}"))
```

`cards(work, column)` lists the cards of a column from the top. `setCard`, `moveCard` and
`removeCard` change them. For both widgets, `selected`, `select` and `onActivate`, which
hears a double click or Enter, work with these numbers.

## Menus and keys

```klassic,norun
val file = menu(win, "File")
menuItem(file, "Save", () => save(), "Ctrl+S").icon("save")
menuCheck(file, "Save by itself", true, (on) => println(on))
menuSeparator(file)
val recent = menu(file, "Recent")      // a menu in a menu

val beside = contextMenu(list)         // on the right button of the mouse
menuItem(beside, "Delete", () => delete())

shortcut(win, "Ctrl+F", () => focus(search))
```

`Ctrl` is the Command key on macOS, where the bar at the top of the screen holds
the menus, with those that every program has. Copy, cut, paste and undo work in
fields without being asked for. On Windows and Linux, Alt and the underlined
letter open a menu; the letters are chosen for you, and a title that ends with
one, as `"ファイル (F)"`, gets that one. Tab goes from widget to widget, Enter presses the
`primary` button and Escape closes a dialog.

## Dialogs

| Function | Answers |
| --- | --- |
| `alert(window, message, detail)`, `alertError(...)` | nothing |
| `confirm(window, message, detail, yes, no)` | whether the user agrees |
| `confirmDanger(...)` | the same, for what cannot be undone |
| `prompt(window, question, text)` | `Some` text or `None` |
| `askColor(window, color)` | `Some` color, written `"#2563EB"`, or `None` |
| `openFile(window, kinds)`, `openFiles`, `saveFile(window, kinds, name)` | paths, from the dialog of the system |
| `openFolder(window, initialDirectory = "")` | `Some(path)` or `None` on cancellation |

`openFolder(win, initialDirectory = path)` starts in an existing directory,
even when the last selection was somewhere else. Omit the argument to let
the system choose. A missing or inaccessible directory also leaves the
choice to the system.

`yes` and `no` are the words on the buttons; better than OK is what will happen,
such as `"Delete"`. A kind of file is written `"Pictures: png, jpg"`.

A dialog of your own is a window that belongs to another. `showDialog` returns
when it is closed:

```klassic,norun
val form = dialog(win, "New person", 360)
val name = textField(form)
button(form, "OK", () => close(form)).primary()
showDialog(form)
```

`popup(anchor)` is a small window at a widget, which goes away when the user
presses elsewhere.

`messageBar(window, text, look, action, onAction, seconds)` tells something without
stopping the user: a bar along the top of the window, which goes when the user
closes it or after `seconds`. `look` is `"info"`, `"success"`, `"warning"` or
`"danger"`. A button in it can take back what was just done, which is quicker than
a question before each time:

```klassic,norun
messageBar(win, "Deleted 3 rows.", action = "Undo", onAction = () => bringBack(), seconds = 8)
```

`notify(window, title, detail)` shows a message in a corner of the screen, for work
that has ended while the user does something else. macOS shows it only for an
[application](#giving-the-program-away).

## Files and texts from other programs

`onFilesDropped(window, (paths) => ...)` hears of files that the user drags from
the desktop or another program onto a window. `clipboard()` and
`setClipboard(text)` read and write what is copied. On Windows, if another
program has the clipboard open, both retry briefly. If it stays busy,
`clipboard()` returns `""` and `setClipboard(text)` leaves the clipboard alone.

Use `setClipboardImage(image)` to copy an [`Image`](stdlib-modules.md#stdimage)
and `clipboardImage()` to paste one. Both use independent copies of straight
RGBA pixels. `clipboardImage()` returns `None` if the clipboard has no image.
Use `attempt(() => clipboardImage())` from `std.result` to distinguish a busy
clipboard or an image that cannot be read from a successful `Ok(None)`.

Windows publishes PNG and a 32-bit DIBV5 with straight BGRA channels and
explicit alpha. It can also paste ordinary CF_DIB screenshots. On macOS the
clipboard uses PNG and accepts TIFF on input. GTK exchanges RGB or RGBA
pixels. On Linux, keep the GUI event loop running to serve other applications
while the program owns the clipboard. Images are limited to 100 million pixels.

`openLink("https://...")` shows a page in the user's browser, or begins a mail for
a `mailto:` address. `openDocument(path)` opens a file or a folder in the program
the user has for it, as a double click does; that starts a file that is a
program, so be sure of where the path comes from. Both answer whether there is a
program for it.

## Looks

The look follows the system, dark or light. `setTheme("dark")`, `"light"` or
`"system"` chooses, `isDark()` tells, and `setAccent("#7c3aed")` changes the
color of what stands out.

`.primary()` marks the button to press, `.danger()` one that destroys something,
and `.flat()` shows no frame until the pointer is there. `.color(c)`,
`.background(c)` and `.font(size, bold)` change single widgets. A color is
`"#RRGGBB"`, which stays, or the name of a tone, which follows the theme:
`"text"`, `"muted"`, `"accent"`, `"danger"`, `"success"`, `"warning"`,
`"window"`, `"card"`, `"border"`, `"selection"`, `"fill"`.

`.icon(name)` puts one of the built-in icons on a button or an item of a menu;
`iconNames()` lists them and the gallery shows them.

## Drawing

```klassic,norun
val paper = canvas(win, 400, 300).grow()
clear(paper, "card")
fillRoundRect(paper, 10, 10, 80, 40, 8, "fill")
fillSlice(paper, 200, 100, 60, 0.0, 120.0, "#2563eb", 30)   // a part of a ring
drawText(paper, 10, 80, "Hello", 12, "text")
onMouse(paper, (event) => if(event.action == "drag") fillOval(paper, event.x, event.y, 4, 4, "accent"))
```

There are `fillRect`, `drawRect`, `fillRoundRect`, `drawRoundRect`, `fillOval`,
`drawOval`, `drawLine`, `drawLines`, `fillPolygon`, `fillSlice`, `drawText`,
`drawImage` (PNG or JPEG) and `drawIcon`. A canvas keeps what is drawn, so
nothing has to be drawn again when the window was covered; `clear(canvas, color)`
begins anew. `textWidth(words, size, bold)` helps to place text.
Both `drawText` and `textWidth` accept an optional `family` argument.
Use the same installed family, size and weight for both calls, for example
`drawText(paper, 0, 0, "Tokyo 東京", 14, "#222222", family = "Meiryo")`
and `textWidth("Tokyo 東京", 14, family = "Meiryo")`. An unavailable
family falls back to the platform default. The system handles missing glyphs.

`onMouse` gives a `MouseEvent` with `action` (`"press"`, `"release"`, `"move"`,
`"drag"`, `"wheel"`, `"leave"`), `x`, `y`, `button`, `clicks`, `wheel`, `shift`,
`ctrl` and `alt`. `onKey` gives a `KeyEvent` with `key`, the `text` it types,
and the same three. On macOS, `ctrl` means Command. On other systems it
means Control. Use `command` and `control` for the physical keys. For
`shortcut`, menu items and `pressKey`, both `Ctrl+V` and `Cmd+V` mean
the platform paste chord. Use `Control+V` for physical Control on every
system. A registered shortcut takes priority over `onKey`. Code constructing
a `KeyEvent` directly must supply both new Boolean fields.

`onResize(panel, (width, height) => ...)` reports the space allocated to
the panel after layout, excluding any sibling toolbar. A handler can call
`place` to size the children. Moving a panel without resizing it does not
trigger another notification.

`onResize(canvas, (width, height) => ...)` is the time to
draw for a new size.

### Text entry on a canvas

An editor that draws its own text can use the desktop input method (IME).
Register `onComposition` and switch on `setInputMethod` when entering Insert
mode. Use the rectangle of the insertion caret, measured from the top left
of the canvas in logical drawing units. Update it after moving the caret,
scrolling or zooming. Width may be zero and height must be positive.

```klassic,norun
import std.gui

val win = window("Input")
val area = canvas(win, 400, 120)
mutable document = ""
mutable marked = ""
onComposition(area, (e) => {
  marked = if(e.action == "preedit") e.text else ""
  if(e.action == "commit") document += e.text
  clear(area, "#ffffff")
  drawText(area, 8, 8, document + marked, 14, "#222222")
  val x = 8 + textWidth(document, 14)
  setCandidateWindow(area, x, 8, 1, 24)
})
setCandidateWindow(area, 8, 8, 1, 24)
setInputMethod(area, true)
show(win)
focus(area)
run()
```

A `CompositionEvent` arrives through `step` or `run`.

- `"preedit"` replaces the temporary text. Highlight `[start, end)` within
  `text` using Unicode character offsets as for `substring`. If there is no
  selected clause, the two offsets indicate the same cursor position.
- `"commit"` removes the temporary text and inserts `text` once. A direct
  keystroke can commit without a preedit. A partial commit can be followed
  by a new preedit.
- `"cancel"` removes the temporary text without inserting anything. Leaving
  Insert mode with `setInputMethod(area, false)` cancels a pending preedit.
  Removing the canvas drops its queued events.

Use `onKey` for commands and for keys the input method leaves to the editor.
Keys consumed during conversion bypass shortcuts. The system input method
decides how to place its candidate list and how much selection information
to provide. Windows uses IMM, Linux uses GTK 3 input contexts, and macOS uses
AppKit text input. Use `compositionAt(area, event)` to replay input on an
enabled canvas in tests.

### Drawing with a pen

Register `onPointer(area, (event) => ...)` to get a `PointerEvent` with the same
fields plus `device` (`"mouse"`, `"pen"`, `"eraser"` or `"touch"`), `pointerId`,
`pressure`, `tiltX` and `tiltY`. Track a stroke by ID from `"press"` through
`"drag"` to `"release"`. Discard an interrupted stroke on `"cancel"`. A mouse
uses ID 0 and pressure 1 during a press or drag. Pressure runs from 0 to 1
and falls to 0 on release or cancellation. Tilt ranges from -1 to 1 on each
axis, or is `null` when unavailable.

Windows reads pen and touch messages and reports capture loss even outside the
canvas. GTK reads the device and axes of its primary button and motion events
(ID 1 for a tablet or touch). Each click begins one stroke, including a double
click's second press. GTK cancels active contacts when the pointer grab breaks.
AppKit reads tablet data embedded in mouse events and cancels contacts when
their window loses key status.
A driver that supplies only mouse input gets the mouse defaults. The last of
`onPointer`, `onMouse` and `onPress` registered on a canvas handles the stream.
Use `pointerAt(area, event)` to replay a sample in a test.

### Updating a bitmap

Use `surface(image)` for pixels that change while the window is open. A canvas
retains each `drawSurface` command. Call `updateSurface` after editing the
image and all canvases that display it will repaint on the next event loop
iteration. The drawing stays in place when the window is covered and shown
again.

```klassic,norun
import std.gui
import std.image

val win = window("Pixels", 320, 320)
val paper = canvas(win, 256, 256)
val pixels = newImage(32, 32)
using (val layer = surface(pixels)) {
  drawSurface(paper, layer, 0, 0, 256, 256)
  pixels.put(1, 1, Pixel { red = 255; green = 70; blue = 20; alpha = 128 })
  updateSurface(layer, pixels, 1, 1, 1, 1)
  show(win)
  run()
}
```

- `surface(image)` copies straight RGBA into a native buffer with premultiplied
  alpha. Editing the original `Image` has no effect until you update the surface.
  Images must have positive dimensions, at most 100 million pixels and exactly
  four bytes per pixel.
- `updateSurface(layer, image, x, y, width, height)` copies only the indicated
  rectangle from a same-size image, using the same coordinates in both.
  Omit the rectangle to copy the whole image.
- `drawSurface(paper, layer, x, y, width, height, sourceX, sourceY, sourceWidth,
  sourceHeight, smooth)` maps source pixels into logical canvas coordinates.
  The default source is the whole image. A zero source extent means the
  remaining pixels to that edge. A zero destination extent uses the corresponding
  source extent. The default scaling is nearest neighbour for sharp pixels.
  Set `smooth = true` for interpolation.
- A surface can outlive a canvas and can be shared by several canvases.
  `clear` and closing a window remove their drawings. Use `using` as above,
  a local `auto layer = surface(pixels)` or an explicit `dispose(layer)` to release the buffer. Closing
  twice is safe. Existing drawings stop painting the closed surface and new
  updates or draws on it report an error.

## Embedding a native child on Windows

On the GUI thread, call `nativeCanvas(area)` on a plain canvas to borrow
its HWND. This works as soon as `canvas` returns, even on an inactive tab.
Other backends report an error. The host clips its painting around native
children and leaves their keyboard messages to Windows.

```klassic,norun
val area = canvas(page, 320, 240).grow()
val handle = nativeCanvas(area).handle
onNativeCanvasChanged(area, (state) => {
  // Set the controller's bounds to (0, 0, state.width, state.height).
  println([state.width, state.height, state.dpi])
  println(state.visible)
})
onNativeCanvasClosing(area, () => {
  // Release the child controller here.
  println("closing")
})
```

The bounds are client pixels. They can be zero before layout. Changes to
size, visibility and DPI arrive through the event loop, including when
switching pages. The closing callback runs synchronously before the native
parent is destroyed, including during removal of a containing page or window.
Release the child there without modifying the widget tree. Do not destroy the
borrowed HWND or use it after the callback returns.

### Handling a Windows canvas message

`onNativeCanvasMessage` registers one synchronous callback on the GUI thread
for messages reaching the canvas window procedure. A second registration
replaces the first. The callback can run inside a GUI call, including a
nested `SendMessageW`. Keep it short and leave changes to the widget tree
to the event loop. The message parameters are borrowed for this call only.

```klassic,norun
onNativeCanvasMessage(area, (m) => {
  // Answer a private WM_APP + 1 query. Leave all other messages to std.gui.
  if(m.message == 32769) Some(m.wParam + m.lParam) else None
})
// Later, when the controller no longer needs the callback.
clearNativeCanvasMessage(area)
```

`NativeCanvasMessage` provides `handle`, `message`, `wParam` and `lParam`.
Returning `None` runs the usual canvas processing, including the IME.
`Some(result)` supplies the window procedure result and skips that processing.
The callback is released after `onNativeCanvasClosing` and before the HWND
is destroyed, even when a parent is removed. This registration needs no
`SetWindowSubclass`. An ordinary function passed to an `extern` call remains
valid only during that call.

## Charts

```klassic,norun
val months = ["Jan", "Feb", "Mar"]
val sales = columnChart(win, months, [("Tea", [12.0, 19.0, 15.0]), ("Coffee", [22.0, 29.0, 13.0])])
setChartTitle(sales, "Cups sold")
val visitors = lineChart(win, months, [("Visitors", [1200.0, 1900.0, 3100.0])])
val costs = pieChart(win, [("Rent", 820.0), ("Food", 410.0), ("Travel", 150.0)]).grow()
setChartFormat(costs, (value) => "$#{int(value)}")
onChartPress(costs, (place) => println("slice #{place}"))
```

- `columnChart` compares numbers side by side, or on top of each other with
  `stacked = true`; `barChart` lays the bars down, for labels that are long;
  `lineChart` shows what changes with time; `pieChart` shows the parts of a whole.
- They follow the size of their place and the theme, and show the numbers of what
  is under the mouse. Screen readers read the numbers out.
- `setSeries(chart, labels, series)` and `setSlices(chart, parts)` show other
  numbers.
- `setChartTitle`, `setChartFormat`, and `setChartColors(chart, ["#2563eb"])`
  change how they look. Without colors of your own, series get eight colors that
  people who are color-blind can tell apart as well. A chart takes eight series at
  most, and a pie chart puts what is beyond into one slice.
- `drawChart(canvas, chart, x, y, width, height)` draws a chart on a canvas, or on
  a page that is [printed](#printing).

## Printing

`printPages` lets the user choose a printer, then asks for page after page. The
paper is drawn on like a canvas, and the answer tells whether another page
follows:

```klassic,norun
printPages(win, "Letter", (paper, page) => {
  val (width, height) = canvasSize(paper)
  drawText(paper, 0, 0, "Page #{page}", 18, "text", true)
  drawRect(paper, 0, 60, width, height - 60, 1, "border")
  page < 3
})
```

The unit is 1/96 inch, the edge of the paper is left out of the size, and tones
like `"text"` are those of the light theme. `printPages` answers `false` if the
user cancels. Only the pages that the user asked for get to the printer, but the
function is called for all of them.

## Time, long work and errors

`every(window, millis, handler)` runs the handler again and again,
`after(window, millis, handler)` once; `stop(timer)` ends either.

Handlers run on the main thread, one at a time, and the window stands still
meanwhile. What takes long belongs into the background. `work` runs in a thread
of its own and must not touch widgets; `done` gets its result on the main
thread:

```klassic,norun
inBackground(win, () => readAll("large.csv"), (text) => setText(area, text))
```

An uncaught run-time error in a handler ends the program with a message on
standard error, as elsewhere. Where nobody would see that, because the program
was not started from a terminal, a dialog shows it and lets the user go on or
quit. `onFailure((message) => ...)` handles such errors in another way, and the
program goes on.

## Windows

`run()` shows every window that is there. Later ones appear with `show(window)`.
`close(window)` destroys the window and its children. Closing a window or
removing a widget releases its text, retained drawing commands and handlers.
Pending file drops for a closed window are discarded. The library keeps
small records for old widget ids so that using a removed widget remains a
run-time error, even after you create another widget.

`onClose(window, handler)` replaces what
the user's close does, so the window stays open unless the handler calls
`close`: the place to ask about unsaved changes. `setWindowState` makes a window
`"maximized"`, `"minimized"`, `"fullscreen"` or `"normal"`. `quit()` ends `run`.

`rememberWindow(window, "my-notes")` lets a window appear where the user left it
and as large as it was, also when the screens have changed since. The name says
which program that is, and for a further window which one: `"my-notes/search"`. It
is kept in a small file of the user's settings. `windowSize(window)` and
`setWindowSize(window, width, height)` read and change the size.

`setResizable(win, false)` disables user resizing and maximization for a
top-level window. It keeps its taskbar entry and minimize and close buttons
where available. Call it before or after `show`. The program can still call
`setWindowSize`, and the layout can adapt to new contents or a different
screen. `setResizable(win, true)` restores the default.

`hide(window)` takes a window off the screen without closing it, and `show` brings
it back. With an icon in the notification area of Windows, the menu bar of macOS
or the tray of a Linux desktop a program can go on without a window:

```klassic,norun
val tray = trayIcon(win, "play", "Player")
onClick(tray, () => show(win))
val choices = contextMenu(tray)
menuItem(choices, "Quit", () => quit())
onClose(win, () => hide(win))
```

The icon is one of `iconNames()`, the path of a picture, or `""` for that of the
program; `setIcon` and `setText` change the icon and its tip. Some desktops of
Linux have no tray, as GNOME without an extension: `isTrayVisible(tray)` answers
whether the user can see the icon, and a program should keep its window where that
is false. Where the desktop itself opens the menu, what a press does is its first
entry.

All of `std.gui` must be used from the main thread.

## Giving the program away

```bash
klassic build --icon notes.png notes.kl -o Notes
```

`--windowed` makes a program that opens no console window on Windows, and an
application, `Notes.app`, on macOS. `--icon` does that and gives it a square PNG
picture, or an ICO file such as a favicon, as its icon. In a project, `windowed = true` and `icon = "notes.png"`
in [`klassic.toml`](../getting-started/projects.md) say the same. See
[Building Executables](../native/building.md#programs-with-windows).

Pictures can be part of the program, so that no files have to go with it:

```klassic,norun
val logo = embeddedPicture(FileInput#embedded("logo.png"))
image(win, logo, 48)
setIcon(win, logo)
```

The answer of `embeddedPicture` goes wherever `std.gui` takes the path of a picture:
`image`, `drawImage`, `setRowIcon`, `insertPicture`, `trayIcon`. It holds as long as
the program runs, so do not store it in a file. Keep it in a `val`, since each call
reads the picture again.

`setIcon(window, picture)` changes the icon of a window while the program runs; it takes
the names of `iconNames()` too, and `""` brings back the icon of `--icon`. On macOS,
where windows have none, it changes the one in the Dock.

On Windows, closing a window also releases both sizes of its custom icon.
You do not need to reset the icon before calling `close`. Reuse a picture
when opening several windows. The image cache belongs to the application
and can outlive any one window.

On Windows, `std.gui` caches up to 32 fonts. If controls need more fonts at
once, they keep them until they switch fonts or close. Solid fills use a
system brush shared across colors.

## Testing

A program can do what its user would: `click(widget)`, `choose(list, place)`,
`toggleRow(list, row)`, `toggleCell(table, row, column)`, `pressKey(window, "Ctrl+S")`, `pressAt(canvas, x, y)`,
`dragAt(canvas, x, y, toX, toY)`, `dragRow(source, row, target, place)`. The handlers run at the next
`step(false)`, which handles what has happened and returns.
`scriptDialogs(Some(answer))` answers every dialog from then on without showing
it, and `scriptDialogs(None)` cancels them. `printPages` writes the file that is
the answer, a PDF.
