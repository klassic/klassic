<div class="kl-hero">
<div class="kl-eyebrow">

The Klassic Book

</div>
<div class="kl-wordmark">

# Forged straight into *machine code*. {#klassic}

</div>
<div class="kl-tagline">

Klassic is a statically typed object-functional language whose compiler
writes executables byte by byte — ELF on Linux, ad-hoc-signed Mach-O on
Apple Silicon, PE64 on Windows — with no `cc`, `as`, `ld`, `codesign`, or
`link.exe` anywhere in the loop.

</div>
<div class="kl-chips">

- Hindley–Milner inference
- ADTs + match
- generational GC
- linux · macos · windows
- zero toolchain

</div>
</div>

<div class="kl-terminal">
  <div class="kl-terminal-bar">
    <span></span><span></span><span></span>
    <em class="kl-terminal-title">klassic — 80×14</em>
  </div>
  <pre><code><span class="kl-prompt">$</span> curl -fsSL https://raw.githubusercontent.com/klassic/klassic/main/install.sh | sh
<span class="kl-dim">installed: klassic 0.12.0 -&gt; ~/.klassic/bin</span>
<span class="kl-prompt">$</span> cat fib.kl
<span class="kl-out">def fib(n: Int): Int = if (n &lt; 2) n else fib(n - 1) + fib(n - 2)
println(fib(25))</span>
<span class="kl-prompt">$</span> klassic build fib.kl -o fib && ./fib
<span class="kl-out">75025</span>
<span class="kl-prompt">$</span> klassic --target x86_64-pc-windows-msvc build fib.kl -o fib.exe
<span class="kl-prompt">$</span> file fib fib.exe
<span class="kl-out">fib:     ELF 64-bit LSB executable, x86-64, statically linked
fib.exe: PE32+ executable (console) x86-64, for MS Windows</span></code></pre>
</div>

The same `build` command targets the detected host — a direct ELF64
writer on Linux, a direct Mach-O arm64 writer (including the
embedded ad-hoc code signature Apple Silicon requires) on macOS, a
direct PE64 writer on Windows x86_64 — and `--target` cross-builds any
of them from any machine, as the transcript above shows, with no
C compiler, assembler, or linker involved. `klassic file.kl`,
`klassic -e`, and the REPL use the same compiler and run the result
right away.

## Desktop programs from one source {#desktop}

This is [one program](https://github.com/klassic/klassic/blob/main/examples/gui_expenses.kl)
of 266 lines, recorded on each system. `std.gui` uses the widgets of
Windows, macOS and Linux, and one machine can build the program for all
three.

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

[Desktop Programs](./getting-started/desktop-programs.md) starts with a window
of 15 lines and shows more of them.

## Why Klassic?

<div class="kl-cards">
<div class="kl-card">
<div class="kl-card-glyph">

type system

</div>

### Inference that works for you

Hindley–Milner inference with generalized schemes, nominal
algebraic data types with exhaustiveness checking, row-polymorphic
records, and type classes — annotations are for APIs, not for
appeasing the compiler.

</div>
<div class="kl-card">
<div class="kl-card-glyph">

backend

</div>

### No toolchain, anywhere

The compiler emits machine code and the executable container
itself: ELF64 via direct syscalls on Linux, signed Mach-O arm64 via
`svc #0x80` on macOS, PE64 calling
`kernel32.dll` through a hand-built import table on
Windows. One static file per program, no runtime to install.

</div>
<div class="kl-card">
<div class="kl-card-glyph">

memory

</div>

### A real garbage collector

Native binaries embed a generational, concurrent, moving
collector that runs alongside parallel threads — strings, lists,
maps, records, and enums all live on its heap.

</div>
<div class="kl-card">
<div class="kl-card-glyph">

pattern matching

</div>

### Enums and match, compiled

`enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }`
— construction, nested patterns, guards, and recursive functions
over them compile natively on all three targets.

</div>
<div class="kl-card">
<div class="kl-card-glyph">

stdlib

</div>

### A standard library in Klassic

`std.list`, `std.string`, `std.option`,
`std.result`, `std.json`, `std.time`
and more — written in the language itself and compiled into every
native build.

</div>
<div class="kl-card">
<div class="kl-card-glyph">

proofs

</div>

### A trust surface

A lightweight `axiom` / `theorem` layer
models trust dependencies; `--warn-trust` and
`--deny-trust` decide how much faith your build is
allowed to take on.

</div>
</div>

## A taste

```klassic
enum Shape {
  case Circle(r: Double)
  case Rect(w: Double, h: Double)
}

def describe(s: Shape): String = s match {
  case Circle(r) if r > 100.0 => "a big circle"
  case Circle(r)              => "a circle"
  case Rect(w, h)             => "a " + toString(w) + "x" + toString(h) + " box"
}

println(describe(Rect(3.0, 4.0)))   // a 3.0x4.0 box

val ages = %["alice": 30, "bob": 27]
println(ages.get("alice"))          // 30

foreach(name in ["alice", "bob"]) {
  println(name + " is here")
}
```

## How this book is organized

- 🚀 **Getting Started** — install with one command, run your first
  `hello.kl`, and meet the typed REPL.
- 🧭 **Language Tour** — one chapter per syntactic surface (variables,
  functions, records, type classes, …).
- 🍳 **Cookbook** — six runnable recipes that solve real scripting
  tasks (filter, word count, calculator, …).
- ⚙️ **Native Compilation** — producing standalone executables for
  Linux, Apple Silicon, and Windows.
- 📚 **Reference** — the comprehensive native compiler coverage and
  architecture overview.

## Status

Klassic is alive and shipping features in small commits. One native code
generator serves Linux on x86_64 and arm64, Windows on x86_64, and
Apple Silicon macOS, and anything it cannot lower fails with a
source-located diagnostic instead of producing wrong code. Releases ship as static
binaries for Linux, both macOS architectures, and Windows; the
installer verifies itself by running a Klassic program on your
machine.
