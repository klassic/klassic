<div class="kl-hero">
<img class="kl-pico" src="images/pico.png" width="1254" height="1254" alt="Pico" title="Pico">
<div class="kl-eyebrow">Klassic</div>
<div class="kl-wordmark">

# From a script to a native desktop app. **One language. One compiler.** {#klassic}

</div>
<div class="kl-tagline">

Built for humans and AI agents alike.

</div>
<div class="kl-actions">

[Install Klassic](./getting-started/install.md)
[Try the example](#script)
[Connect an AI assistant](./getting-started/ai-assistants.md)

</div>
</div>

<div class="kl-why">

## For every software engineer who wants to be lazy. {#why-klassic}

You just wanted to turn a CSV file into a chart. Now you're comparing
libraries, tracking down subtle differences between your laptop and CI,
and figuring out which versions still work together.

We move as much of that tedious work as we can into the language, the
standard tools and the standard library. We do it once so you can skip
it every time.

</div>

<div class="kl-pillars">

### Native by design. {#native}

One compiler turns scripts and apps into native code quickly. Its concurrent,
generational garbage collector is designed for short pauses.

### Batteries included. {#library}

Read CSV, query databases and draw charts with the standard library.
Klassic also includes a formatter, test runner and profiler.

### AI-friendly by design. {#ai}

The compiler gives AI agents a language guide, API search and suggested
edits through the CLI or its built-in MCP server.

</div>

## Desktop programs from one source {#desktop}

[Expenses](https://github.com/klassic/klassic/blob/main/examples/gui_expenses.kl)
uses **one source file and zero third-party packages**. Watch the same app
on each system as you edit a row, search the table and explore the charts.

<div class="kl-demo" data-by-system>
  <input type="radio" name="kl-system" id="kl-windows" checked>
  <label for="kl-windows">Windows</label>
  <input type="radio" name="kl-system" id="kl-macos">
  <label for="kl-macos">macOS</label>
  <input type="radio" name="kl-system" id="kl-linux">
  <label for="kl-linux">Linux</label>
  <video src="media/expenses-windows.mp4" poster="media/expenses-windows.webp" width="1290" height="972" aria-label="Expenses, Windows" muted loop playsinline controls preload="none"></video>
  <video src="media/expenses-macos.mp4" poster="media/expenses-macos.webp" width="1720" height="1256" aria-label="Expenses, macOS" muted loop playsinline controls preload="none"></video>
  <video src="media/expenses-linux.mp4" poster="media/expenses-linux.webp" width="1720" height="1316" aria-label="Expenses, Linux" muted loop playsinline controls preload="none"></video>
</div>

## Start with a script {#script}

Save this as `expenses.kl` and run `klassic expenses.kl`. It prints `Total: 200.0`.

```klassic
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()
println("Total: #{total}")
```

## Give it a window {#window}

Keep the calculation and use `std.gui` to show the total and a chart.
Replace the file with this version and run the same command.

```klassic,norun
import std.gui
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()

val win = window("Expenses", 480, 360)
heading(win, "Total: #{total}")
pieChart(win, costs).grow()
run()
```

Build for Windows, macOS or Linux from one machine. The compiler writes
each executable directly, without an external C compiler or linker.

```bash
klassic --target windows-x86_64 build --windowed expenses.kl -o Expenses.exe
klassic --target macos-aarch64 build --windowed expenses.kl -o Expenses
klassic --target linux-x86_64 build expenses.kl -o expenses-linux
```

Linux desktops need GTK 3. See [Building Executables](./native/building.md#programs-with-windows)
for app icons and macOS signing.

## A language that teaches itself to AI. {#assistants}

Ask your assistant to extend the app using the library installed on your machine.

> When I click a slice, show the category and amount below the chart.
> Look up the chart events in `std.gui`, then check the edited file.

```bash
klassic guide
klassic doc --search "pie chart"
klassic doc --brief std.gui
klassic check --json expenses.kl
klassic check --fix expenses.kl
```

The compiler reports errors with source locations and suggested edits.
`--fix` applies unambiguous corrections. [AI Assistants](./getting-started/ai-assistants.md)
shows how to connect Codex, Claude Code, Antigravity or another MCP client.

## A taste of the type system {#a-taste}

Klassic is statically typed. It infers types and checks that `match` covers every case.
Add a variant to `Shape` and the compiler shows you which function needs updating.

```klassic
enum Shape {
  case Circle(r: Double)
  case Rect(w: Double, h: Double)
}

def describe(s: Shape): String = s match {
  case Circle(r) if r > 100.0 => "a big circle"
  case Circle(r)              => "a circle"
  case Rect(w, h)             => "a #{w}x#{h} box"
}

println(describe(Rect(3.0, 4.0)))
```

Continue with the [language tour](./tour/variables.md), build another
[desktop app](./getting-started/desktop-programs.md) or try a
[recipe](./cookbook/index.md).
