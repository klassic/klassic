# Modules and Imports

A Klassic module is a file whose first line declares a dotted module
name. The body of the file — everything after the header — belongs to
that module:

```kl
module math.demo

def double(x) = x * 2
def triple(x) = x * 3
```

Save that as `math/demo.kl` next to your program: imports resolve
modules from neighboring files, mapping `math.demo` to
`math/demo.kl` (or `math.demo.kl`).

```kl,norun
import math.demo.{double, triple}

println(double(21))   // 42
println(triple(7))    // 21
```

## Selective import

Pick out exactly what you need:

```kl,norun
import math.demo.{double}

println(double(10))   // 20
```

## Module aliases

Bind the whole module to a shorter name. Members are reachable with a
dot or with `#` (the same accessor the builtin objects like
`CommandLine#args` use):

```kl,norun
import math.demo as M

println(M.double(10))   // 20
println(M#triple(10))   // 30
```

## Deeper names

Dotted names nest as deep as your directory tree:

```kl
module outer.inner

def f() = 42
```

stored as `outer/inner.kl`, imported with:

```kl,norun
import outer.inner.{f}

println(f())   // 42
```

## Packages

Modules from elsewhere come in packages: directories that hold modules, on this
computer or in a git repository. A file `klassic.toml`, in the directory of the
program or above it, names them:

```toml
[dependencies]
shapes = { path = "../shapes" }
text-tools = { git = "https://example.com/text-tools.git", rev = "v1.2" }
```

`klassic fetch` brings packages from git here, and those that they name in a
`klassic.toml` of their own. Nothing else uses the network: a program that
needs a package that is not here yet does not build and says so. `rev` is a
tag, a branch or a commit. `directory = "src"` tells where in the package its
modules are, if not at the top.

An import then finds the modules of a package like those next to the program,
under their own names: `import shapes.square` if the package has
`shapes/square.kl`. The name in `klassic.toml` plays no part in it. A file next
to the program goes first; two packages with a module of the same name are an
error.

`klassic fetch` writes the commits it took to `klassic.lock`. Keep that file
with your sources, and everybody gets the same ones; `klassic fetch --update`
looks for newer commits of the same tags and branches. The packages themselves
are in `.klassic/`, which can be deleted at any time.

If two packages want different versions of a third one, name the third in your
own `klassic.toml`: what the project says holds for all of them.

## The standard library

The same syntax brings in the bundled standard library — no files
needed on disk:

```kl
import std.math.{max, clamp}
import std.list.{range}

println(max(3, 9))       // 9
println(clamp(99, 0, 10)) // 10
println(range(0, 4))     // [0, 1, 2, 3]
```

`Option` (`Some` / `None`) is declared in the prelude, so it needs
no import; `std.option` adds its helpers and extension methods.
`std.result` ships the `Result` enum (`Ok` / `Err`) plus its
helpers; `std.json` and `std.time` are written in pure Klassic on top
of them.
