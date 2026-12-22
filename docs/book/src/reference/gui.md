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

`examples/gui_counter.kl` in the repository uses every widget.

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

A window stacks what is put directly in it, like a column.

## Reading and changing

`setText`, `text`, `setChecked`, `isChecked`, `setValue`, `value` and
`setEnabled` take the widget. A change the program makes does not call the
widget's handler; only what the user does.

`click(widget)` does what the user's click would, which is how a program can
test itself. The handler runs at the next `step` or in `run`.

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

- macOS: a window cannot be resized by the user.
- Windows: a program also gets a console window when it is started outside a
  terminal.
- Sizes are in the system's units. Windows scales the window on high-density
  displays, so text there is not sharp.
