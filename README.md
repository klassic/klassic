# Klassic

A statically typed object-functional language whose compiler writes
native executables byte by byte — ELF on Linux, ad-hoc-signed Mach-O
on Apple Silicon, PE64 on Windows — with no `cc`, `as`, `ld`,
`codesign`, or `link.exe` anywhere in the loop.

```bash
$ cat fib.kl
def fib(n: Int): Int = if (n < 2) n else fib(n - 1) + fib(n - 2)
println(fib(25))

$ klassic build fib.kl -o fib && ./fib
75025

$ klassic --target x86_64-pc-windows-msvc build fib.kl -o fib.exe
$ file fib fib.exe
fib:     ELF 64-bit LSB executable, x86-64, statically linked
fib.exe: PE32+ executable (console) x86-64, for MS Windows
```

Hindley–Milner inference, algebraic data types with exhaustive
`match`, row-polymorphic records, type classes, a standard library
written in Klassic itself, a generational, concurrent, moving garbage
collector inside every native binary, managed threads, and a typed REPL.
Every program, from a one-liner to a script, runs as native code that
Klassic writes itself.

📖 **[The Klassic Book](https://klassic.github.io/klassic/)** is the
documentation: installation, a full language tour, and native compilation.
Also in
[日本語](https://klassic.github.io/klassic/ja/),
[简体中文](https://klassic.github.io/klassic/zh-CN/),
[한국어](https://klassic.github.io/klassic/ko/),
[Español](https://klassic.github.io/klassic/es/),
[Português](https://klassic.github.io/klassic/pt-BR/),
[Français](https://klassic.github.io/klassic/fr/),
[Deutsch](https://klassic.github.io/klassic/de/) and
[Русский](https://klassic.github.io/klassic/ru/).

## Install

Linux (x86_64 or arm64) or macOS:

```bash
curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
```

Windows (PowerShell):

```powershell
irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex
```

(or grab the zip from the
[releases](https://github.com/klassic/klassic/releases) by hand.)

The installers set your `PATH`. After that, `klassic vscode` installs the extension
for Visual Studio Code, which is also in the
[Marketplace](https://marketplace.visualstudio.com/items?itemName=klassic.klassic),
and `klassic upgrade` a newer release.

Also with Homebrew, Scoop and a step for GitHub Actions, see
[Installing](https://klassic.github.io/klassic/getting-started/install.html).

From source: `cargo install --git https://github.com/klassic/klassic`

| Host | `klassic build` | Cross-builds |
| --- | --- | --- |
| Linux x86_64, arm64 | direct ELF64 | any of the targets |
| macOS arm64 | direct Mach-O | any of the targets |
| Windows x86_64 | direct PE64 | any of the targets |

`klassic targets` prints the live matrix.

## A taste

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

## Desktop programs

`std.gui` opens windows with the widgets of Windows, macOS and Linux (GTK 3):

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

## AI assistants

A plugin gives assistants the compiler's own guide, library reference, checks and
fixes. In Claude Code:

```text
/plugin install klassic --marketplace klassic/klassic
```

[AI Assistants](https://klassic.github.io/klassic/getting-started/ai-assistants.html)
has the lines for Codex, Antigravity and every other client of the Model Context
Protocol.

## Going deeper

- [Native compilation](https://klassic.github.io/klassic/native/building.html)
  and the exhaustive [coverage matrix](docs/native-coverage.md)
- [Architecture notes](docs/architecture-rust.md) — how the compiler
  pipeline and the three binary writers fit together
- [GC docs](docs/gc/README.md) — the generational collector's current
  status, latency results and plans

## Development

Rust workspace; the usual Cargo workflow is the whole build:

```bash
cargo build
cargo fmt --check
cargo clippy --all-targets --all-features -- -D warnings
cargo test
```

Crates live under `crates/` (`klassic-syntax`, `klassic-types`,
`klassic-native`, …); sample programs under
`test-programs/`; the book source under `docs/book/`.

## License

[MIT](LICENSE)
