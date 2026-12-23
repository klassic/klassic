# Windows and Widgets (`std.gui`)

`std.gui` opens windows with the operating system's own widgets: GTK 3 on
Linux, Win32 on Windows and AppKit on macOS. The same program builds for all
three.

```klassic,norun
import std.gui.{window, column, label, button, setText, run}

val win = window("Counter", 240, 120)
val content = column(win)
val shown = label(content, "0")
mutable count = 0
button(content, "Add one", () => {
  count += 1
  setText(shown, "#{count}")
})
run()
```

`examples/gui_counter.kl` and `examples/gui_notes.kl` in the repository show
the widgets, menus and dialogs.

On Linux the program needs GTK 3 (`libgtk-3-0`) when it runs. Windows and
macOS need nothing installed.

## Widgets

| Function | Makes |
| --- | --- |
| `window(title, width, height)` | a window |
| `column(parent)` | widgets stacked from top to bottom |
| `row(parent)` | widgets side by side, in equal widths |
| `label(parent, text)` | a line of text |
| `button(parent, text, onClick)` | a button |
| `textField(parent, text, onChange)` | an editable line; `onChange` gets the text |
| `checkbox(parent, text, checked, onToggle)` | a checkbox; `onToggle` gets the new state |
| `slider(parent, low, high, value, onChange)` | a slider over whole numbers |
| `textArea(parent, text, onChange)` | editable lines, separated by `\n` |
| `listBox(parent, items, onSelect)` | lines to choose one from |
| `dropDown(parent, items, onSelect)` | one line to choose, shown closed |
| `heading(parent, text)` | a title in large bold type |
| `progressBar(parent, value)` | how far something is, 0 to 100 |
| `separator(parent)` | a line across |
| `group(parent, title)` | a column in a frame with a title |
| `passwordField(parent, text, onChange)` | a text field that shows dots |
| `radioGroup(parent, items, chosen, onSelect)` | choices of which one is taken |
| `tabs(parent, onSelect)`, `page(tabs, title)` | pages, one seen at a time |
| `table(parent, columns, onSelect)` | rows of text under column titles |
| `statusBar(window, text)` | a line along the bottom of a window |
| `numberBox(parent, low, high, value, onChange)` | a whole number with arrows |
| `panel(parent, height)` | a part whose widgets lie where `place` puts them |
| `canvas(parent, width, height)` | a surface to draw on |
| `tree(parent, onSelect)` | nodes with nodes under them |

A window stacks what is put directly in it, like a column. Text areas and list
boxes take the height the other widgets leave, so they grow with the window.

## Reading and changing

A list box or a drop-down has `selected(list)` (a place counted from 0, or -1),
`select(list, place)` and `setItems(list, items)`.

`setText`, `text`, `setChecked`, `isChecked`, `setValue`, `value` and
`setEnabled` take the widget. A change the program makes does not call the
widget's handler; only what the user does.

`click(widget)` does what the user's click would, which is how a program can
test itself. The handler runs at the next `step` or in `run`.

A handler can only read what is bound where it is written. When two widgets
need each other, set the handler after both are made, with
`onSelect(list, handler)` or `onEdit(field, handler)`.

`choose(list, place)` chooses a line as the user would, and `click` also works
on a menu item.

## Forms

```klassic,norun
val book = tabs(win, (place) => ())
val entry = page(book, "New")
val plan = radioGroup(entry, ["Free", "Team"], 0, (place) => ())
val members = table(page(book, "Members"), ["Name", "Plan"], (row) => ())
setRows(members, [["Ada", "Team"], ["Alan", "Free"]])
val status = statusBar(win, "2 members")
```

A page is a column. A radio group, tabs and a table answer `selected`,
`select`, `choose` and `onSelect` as a list box does. A radio group always has
one choice taken. `setRows` replaces the rows of a table.

`setTooltip(widget, text)` shows a few words while the pointer rests on a
widget. `onClick(button, handler)` replaces the handler of a button or menu
item.

`examples/gui_forms.kl` shows these together.

## Places and drawing

```klassic,norun
val tools = panel(win, 36)
val size = numberBox(tools, 4, 60, 16, (n) => ())
place(size, 48, 4, 110, 28)

val paper = canvas(win, 416, 300)
fillOval(paper, 320, 30, 60, 60, "#f59e0b")
onPress(paper, (x, y) => fillOval(paper, x - 8, y - 8, 16, 16, "#dc2626"))
```

`place(widget, x, y, width, height)` puts a widget of a panel at `x`, `y` from
its upper left corner.

A canvas keeps what is drawn on it: `fillRect`, `fillOval`, `drawLine`,
`drawText` and `drawImage` (a PNG or JPEG file) add to it, and `clear(canvas, color)` takes everything off. Colors
are written `"#RRGGBB"`. It is painted at the next `step`. `onPress` hears of
presses of the mouse, and `pressAt` does what a user's press would.

`examples/gui_canvas.kl` shows these together.

## Trees

```klassic,norun
val files = tree(win, (node) => println("node #{node}"))
val src = addNode(files, -1, "src")
addNode(files, src, "main.kl")
```

`addNode(tree, under, title)` adds a node under another, or at the top with
`-1`, and answers its number: nodes are numbered from 0 as they are added.
`selected`, `select`, `choose` and `onSelect` speak of those numbers.
`clearNodes` takes every node out.

## Looks

```klassic,norun
val title = heading(win, "Settings")
setColor(title, "#2563EB")
setBackground(win, "#F3F4F6")
setFont(note, 12, true)     // size in points, bold
primary(saveButton)         // the button to press
setBackground(deleteButton, "#DC2626")
setColor(deleteButton, "#FFFFFF")
```

`setColor` is the color of the text of a label, button, field, text area or
list; `setBackground` the color behind a window or one of those. Colors are
written `"#RRGGBB"`. Where nothing is set, the system's looks stay. Some
systems keep their own colors for a part of a widget: check boxes and sliders
follow the window, and on macOS a button that is not colored keeps the color of
its title.

On Windows the program scales itself to the screen, so it stays sharp on a
high-density display. Sizes given to the library are in the same units on
every screen.

`examples/gui_gallery.kl` shows these together.

## Menus

```klassic,norun
val file = menu(win, "File")
menuItem(file, "Save", () => println("save"))
```

On macOS the bar at the top of the screen holds the menus of all windows, with
Quit and Edit menus in front.

## Timers

`every(window, millis, handler)` runs the handler again and again,
`after(window, millis, handler)` once. Both return the timer, which
`stop(timer)` ends; closing the window ends it too. A handler runs when the
program is waiting for events, so a timer can be late but never interrupts.

## Dialogs

`alert(window, message)` shows a message. `confirm(window, message)` is true
when the user answers OK. `openFile(window)` and `saveFile(window)` give the
chosen path as `Some(path)`, or `None`. Each waits for the user, and no handler
runs meanwhile.

`scriptDialogs(Some(path))` and `scriptDialogs(None)` are for tests: no dialog
is shown from then on, and each is answered as said.

## Running

- `run()` shows every window and handles events until all of them are closed or
  `quit()` is called.
- `step(wait)` handles what has happened, after sleeping for the next event if
  `wait` is true. Use it for a loop of your own.
- `show(window)` puts one window on screen.

Handlers run on the main thread, one at a time. All of `std.gui` must be used
from the main thread. A long computation in a handler freezes the window.

## Closing

A widget belongs to its window. Closing the window destroys everything in it,
and there is nothing else to free. Using one of its widgets afterwards is a
run-time error, which `attempt` can receive. `close(window)` closes it from the
program. `onClose(window, handler)` replaces what the user's close does: the
window stays open unless the handler calls `close`.

`isOpen(window)` and `openWindows()` tell what is left.

## Differences between the systems

- Windows: a program also gets a console window when it is started outside a
  terminal.
- Sizes are in the system's units. Windows scales the window on high-density
  displays, so text there is not sharp.
