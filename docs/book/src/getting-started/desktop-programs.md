# Desktop Programs

A program with windows is as short as one for the terminal. This one counts:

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

<img class="kl-shot kl-small" src="../media/counter.webp" width="560" height="306" alt="Counter" loading="lazy">

Save it as `counter.kl` and run it:

```bash
klassic counter.kl
```

Windows and macOS need nothing else. Linux needs GTK 3, which most desktops
have (`libgtk-3-0` on Debian and Ubuntu).

## Building it for others

`--windowed` leaves out the console window on Windows and makes an application,
`Counter.app`, on macOS. Any system can build for the others:

```bash
klassic --target x86_64-pc-windows-msvc build --windowed counter.kl -o Counter.exe
klassic --target aarch64-apple-darwin build --windowed counter.kl -o Counter
klassic --target x86_64-unknown-linux-gnu build counter.kl -o counter
```

## Drawing

[`gui_sketch.kl`](https://github.com/klassic/klassic/blob/main/examples/gui_sketch.kl)
follows the mouse on a canvas, with colors, undo and redo, in 68 lines.

<div class="kl-demo">
  <video src="../media/sketch.mp4" poster="../media/sketch.webp" width="1520" height="1236" aria-label="Sketch" muted loop playsinline controls preload="none"></video>
</div>

## Every widget, light and dark

[`gui_gallery.kl`](https://github.com/klassic/klassic/blob/main/examples/gui_gallery.kl)
has a page for each kind of widget. The theme and the accent color change while
it runs.

<div class="kl-demo">
  <video src="../media/gallery.mp4" poster="../media/gallery.webp" width="1640" height="1316" aria-label="Gallery" muted loop playsinline controls preload="none"></video>
</div>

## Text in any language

[`gui_notes.kl`](https://github.com/klassic/klassic/blob/main/examples/gui_notes.kl)
keeps notes in a file and saves them while they are written. The fields are those
of the system, so its input methods work in them.

<img class="kl-shot" src="../media/notes.webp" width="1520" height="1096" alt="Notes" loading="lazy">

## A whole application

[`gui_expenses.kl`](https://github.com/klassic/klassic/blob/main/examples/gui_expenses.kl)
is the program on the [first page](../introduction.md#desktop): a table to search
and sort, a form that checks what is typed, charts, files, and a question before
anything is lost.

[Windows and Widgets](../reference/gui.md) describes all of `std.gui`.
