# Modules and Imports

A Klassic module starts with a header declaring its dotted name. Blank lines
and comments may precede the header. The rest of the file belongs to that
module.

```kl
module math.demo

def double(x) = x * 2
def triple(x) = x * 3
```

Save that as `math/demo.kl` next to your program: imports resolve
modules from neighboring files, mapping `math.demo` to
`math/demo.kl` (or `math.demo.kl`).

An import follows the usual rules for spaces, tabs and comments. A semicolon
can separate two imports on one line. Text inside a comment or a string
never loads a module.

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

## Private definitions

`private` in front of a `def`, `val` or `mutable` keeps it inside the module:

```kl
module shop.price

private val rate = 8

private def tax(amount: Int): Int = amount * rate / 100

def total(amount: Int): Int = amount + tax(amount)
```

A program that imports `shop.price` can call `total`, but neither `tax` nor
`rate`. Within the module nothing changes, except that the compiler warns of
private functions and variables that nothing uses. Types take no `private`.

## The same name twice

Each module has names of its own. A program and the modules it imports can all
have a variable `count`, a record `Point` or an enum `Shape`, and each of them
means its own. What a file declares itself goes before what it imports.

If two imported modules declare the same name, using it is an error until the
program says which one it means, with a selective import or, for values, an
alias:

```kl,norun
import shapes.flat
import shapes.solid
import shapes.flat.{Shape}
```

Extension methods are the exception: a method belongs to its type in the whole
program. Two methods of one name for the same type are an error, and so is one
with the name of a method that the type has anyway, like `map` of a list.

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

Modules can also come from elsewhere, from a directory or a git repository that a
`klassic.toml` names. [Projects and Packages](../getting-started/projects.md)
describes them.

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

Lists, strings, maps, sets, arrays, `Option`, `Result`, mathematics and
the layout of numbers are so common that their modules need no import:
`range(0, 4)` alone works as well. [Standard Library
Modules](../reference/stdlib-modules.md) names them. `std.json` and `std.time` are written in pure Klassic on top
of them.
