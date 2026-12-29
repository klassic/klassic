# Klassic

<img align="right" src="./docs/book/src/images/pico.png" width="128" height="128" alt="Pico, the Klassic mascot" title="Pico">

<table>
  <tr>
    <td><strong>English</strong></td>
    <td><a href="./README-ja.md">日本語</a></td>
  </tr>
</table>

## From a script to a native desktop app. One language. One compiler.

**Built for humans and AI agents alike.**

Klassic is a statically typed, object-functional language for Windows, macOS
and Linux. Try an idea in the typed REPL, save it as a script, then give it
a window and build an app your colleagues can open with a double-click.

[Install Klassic](#install) · [Try the example](#start-with-a-script) · [Set up an AI assistant](#work-with-an-ai-assistant) · [Read the Book](https://klassic.github.io/klassic/)

## For every software engineer who wants to be lazy.

You just wanted to turn a CSV file into a chart. Now you're comparing
libraries, tracking down subtle differences between your laptop and CI,
and figuring out which versions still work together.

We move as much of that tedious work as we can into the language, the
standard tools and the standard library. We do it once so you can skip
it every time.

- **Native by design.** [Fast builds](docs/release-notes/v0.15.0.md#faster-builds)
  take you from an edit to a running program. The REPL, scripts and apps all run
  native code with a concurrent, generational garbage collector designed for short pauses.
- **Batteries included.** Read CSV, query a database, call an HTTP API and
  display a chart with the standard library. The same installation includes
  a formatter, test runner, profiler and language server.
- **AI-friendly by design.** Agents can learn the syntax, look up APIs and
  get suggested edits directly from your installed compiler, using the CLI
  or its built-in MCP server.

[![Expenses running on Windows, with totals and a chart of spending by category](docs/book/src/media/expenses-windows.webp)](https://klassic.github.io/klassic/#desktop)

[Expenses](examples/gui_expenses.kl) uses **one source file and zero third-party
packages**. Open a CSV, search the table, edit entries and see the charts update.
[Watch it on Windows, macOS and Linux](https://klassic.github.io/klassic/#desktop).

## Install

On Linux or macOS, run

```bash
curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
```

On Windows, open PowerShell and run

```powershell
irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex
```

The installers set your `PATH`. Run `klassic vscode` to install the
[VS Code extension](https://marketplace.visualstudio.com/items?itemName=klassic.klassic)
and `klassic upgrade` to update the compiler.

You can also download a [release](https://github.com/klassic/klassic/releases),
build from source with `cargo install --git https://github.com/klassic/klassic`,
or follow the [Homebrew, Scoop and GitHub Actions instructions](https://klassic.github.io/klassic/getting-started/install.html).

## Start with a script

Save this as `expenses.kl` and run `klassic expenses.kl`. It prints `Total: 200.0`.

```klassic
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()
println("Total: #{total}")
```

## Give it a window

Keep the calculation, import `std.gui` and replace the print statement with
a heading and a chart. Here is the entire file.

```klassic
import std.gui
import std.list

val costs = [("Travel", 120.0), ("Meals", 45.0), ("Office", 35.0)]
val total = costs.map((item) => item._2).sum()

val win = window("Expenses", 480, 360)
heading(win, "Total: #{total}")
pieChart(win, costs).grow()
run()
```

Run `klassic expenses.kl` again to open the window. To build a native app,
choose a target from any supported host.

```bash
klassic --target windows-x86_64 build --windowed expenses.kl -o Expenses.exe
klassic --target macos-aarch64 build --windowed expenses.kl -o Expenses
klassic --target linux-x86_64 build expenses.kl -o expenses-linux
```

Klassic writes the executable itself, without a C compiler, assembler or
external linker. Linux desktops need GTK 3. For macOS distribution, see the
[signing and notarization notes](https://klassic.github.io/klassic/native/building.html#programs-with-windows).

| Host | `klassic build` | Cross-builds |
| --- | --- | --- |
| Linux x86_64, arm64 | direct ELF64 | any of the targets |
| macOS arm64 | direct Mach-O | any of the targets |
| Windows x86_64 | direct PE64 | any of the targets |

`klassic targets` prints the live matrix.

## Work with an AI assistant

**A language that teaches itself to AI.** The same `klassic` that compiles your
program supplies the language guide, library signatures and diagnostics.
Try asking your assistant to extend the example.

> When I click a slice, show the category and amount below the chart.
> Look up the chart events in `std.gui`, then check the edited file.

An agent can use the [built-in MCP server](https://klassic.github.io/klassic/getting-started/ai-assistants.html)
with `klassic mcp` or call the CLI directly.

```bash
klassic guide                     # learn the language in one page
klassic doc --search "pie chart"  # find pieChart and its argument types
klassic doc --brief std.gui       # look up onChartPress
klassic check --json expenses.kl  # get diagnostics and suggested edits
klassic check --fix expenses.kl   # apply unambiguous fixes and check again
```

[Connect Codex, Claude Code, Antigravity or another MCP client](https://klassic.github.io/klassic/getting-started/ai-assistants.html).
Agents without access to the compiler can read [llms.txt](https://klassic.github.io/klassic/llms.txt).

## A taste of the type system

Klassic uses Hindley–Milner type inference and checks that a
`match` covers every case. Add a new shape and the compiler points out
where you still need to handle it.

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

println(describe(Rect(3.0, 4.0)))   // a 3.0x4.0 box

val ages = %["alice": 30, "bob": 27]
foreach(name in ["alice", "bob"]) {
  println("#{name} is #{ages.getOrElse(name, 0)}")
}
```

The [language tour](https://klassic.github.io/klassic/tour/variables.html)
walks through the whole surface — records, type classes, modules,
cleanup clauses, and the `axiom`/`theorem` trust surface.

## More desktop widgets

Build a dashboard with native controls from `std.gui`.

```klassic
import std.gui

val win = window("Release", 560)

val numbers = row(win).spacing(12)
val downloads = statistic(card(numbers).padding(16).grow(), "Downloads", "48,250")
setChange(downloads, "+12.4%", "success")
setValues(downloads, [3.0, 4.0, 3.5, 5.0, 6.0, 5.5, 7.0, 8.2])
val done = gauge(card(numbers).padding(16), 60).align("center")

val tasks = table(win, ["Task", "Owner"])
addRow(tasks, ["Write the release notes", "Ada"])
addRow(tasks, ["Translate the new pages", "Grace"])

val line = row(win).spacing(8)
val wish = textField(line).placeholder("A new task").grow()
button(line, "Add", () => { addRow(tasks, [text(wish), "me"]); setText(wish, "") }).primary()

val progress = slider(win, 0, 100, 60, (value) => setValue(done, value))

run()
```

<img src="docs/book/src/media/widgets.webp" width="560" alt="The program above on Linux: a statistic with a sparkline, a gauge, a table, a text field with a button and a slider">

There are also charts, trees, tabs, dialogs, a canvas, a schedule, a board and more.
See [Desktop Programs](https://klassic.github.io/klassic/getting-started/desktop-programs.html),
[Windows and Widgets](https://klassic.github.io/klassic/reference/gui.html) and the
`gui_*.kl` programs in [`examples/`](examples).

## CLI

```bash
klassic program.kl                 # build natively for this host and run
klassic -e '1 + 2'                 # build and run an expression, print 3
klassic                            # typed REPL (3: Int), native per entry
klassic build program.kl -o out    # native executable for the host
klassic --target windows-x86_64 build program.kl -o out.exe
klassic check src                  # report mistakes without running anything
klassic check --fix src            # add missing imports, correct misspelled names
klassic test                       # run the @test functions in this directory
klassic test --json --min-coverage 80 src tests   # CI report and coverage check
klassic fmt src                    # lay out the source files in the standard way
klassic doc -o doc src             # describe the modules in Markdown
klassic doc --search "sort by"     # look something up in the standard library
klassic debug program.kl           # run it in gdb or lldb
klassic profile program.kl         # run it, then say where its time and memory went
klassic new hello                  # begin a project; in it: klassic run, klassic build
klassic add tools --git <url>      # use a package, by the versions its git tags name
klassic fetch                      # bring the packages named in klassic.toml here
klassic lsp                        # language server, started by your editor
klassic dap                        # the same for debugging
klassic mcp                        # tools for AI assistants (plugins: Claude Code, Codex, Antigravity)
klassic guide                      # the language in one page, for an assistant or for you
klassic targets                    # target matrix
klassic --warn-trust proofs.kl     # report trusted proofs
klassic --gc=legacy build program.kl -o out   # opt out of the generational GC
```

## The Klassic Book

[English](https://klassic.github.io/klassic/) ·
[日本語](https://klassic.github.io/klassic/ja/) ·
[简体中文](https://klassic.github.io/klassic/zh-CN/) ·
[한국어](https://klassic.github.io/klassic/ko/) ·
[Español](https://klassic.github.io/klassic/es/) ·
[Português](https://klassic.github.io/klassic/pt-BR/) ·
[Français](https://klassic.github.io/klassic/fr/) ·
[Deutsch](https://klassic.github.io/klassic/de/) ·
[Русский](https://klassic.github.io/klassic/ru/)

### Going deeper

- [Native compilation](https://klassic.github.io/klassic/native/building.html)
  and the exhaustive [coverage matrix](docs/native-coverage.md)
- [Architecture notes](docs/architecture-rust.md) — how the compiler
  pipeline and the three binary writers fit together
- [GC docs](docs/gc/README.md) — the generational collector's current
  status, latency results and plans

## Development

The compiler is a Rust workspace. To build and test it locally, run

```bash
cargo build
cargo fmt --check
cargo clippy --all-targets --all-features -- -D warnings
cargo test
```

The compiler crates live under `crates/`, sample programs under
`test-programs/` and the Book under `docs/book/`.

## Meet Pico

[Pico](docs/book/src/images/pico.png) is a long-tailed tit from Hokkaido.
Look closely at the orange wing and you'll see the Klassic REPL prompt, `>`.

## License

[MIT](LICENSE)
