# Modules and Imports

A Klassic module starts with a header declaring its dotted name. Blank lines
and comments may precede the header. The rest of the file belongs to that
module.

```kl
module math.demo

export {
  def double(x: Int): Int = x * 2
  def triple(x: Int): Int = x * 3
}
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

## What a module exports

Definitions are private by default. Group the public API in an `export`
block so a reader can find it and see its types without reading the
implementation.

```kl
module shop.price

val rate = 8

def tax(amount) = amount * rate / 100

export {
  val currency: String = "JPY"
  def total(amount: Int): Int = amount + tax(amount)
}
```

A program that imports `shop.price` can read `currency` and call `total`.
Only the module can use `tax` and `rate`. The braces mark visibility.
They introduce no new scope and leave initialization order unchanged.
A module can have several export blocks. For a single declaration you can
also write `export def total(amount: Int): Int = amount + tax(amount)`.

Write every parameter type and the return type of an exported top-level
function, including `Unit` for a function that returns nothing. Give an
exported `val` or `mutable` a type as well. This makes the public contract
readable from the signature alone. Private definitions, local variables
and methods nested inside extensions and instances still allow inference.

Use the same syntax for records, enums, type aliases, type classes,
instances and extensions. Exporting an enum also exports its cases.
A public function can pass a private type to another public function.
Importers can use the returned value, but cannot name its type or use
the private constructor. Record fields still follow the usual rules.
A module with no exports provides no names to its importers. An entry
script needs no `module` or `export`.

### Migrating existing modules

Before switching a package from the old public-by-default rules, add
any missing types to its public signatures. Run `klassic migrate-exports src`
on the legacy sources in a clean working tree. It edits the files in place,
skipping scripts and modules that already use `export`. It checks all
proposed edits before writing them. Review the result with `klassic doc src`
and run `klassic check src`. Only use this command on old modules. It
interprets unmarked declarations as part of the old public API.

The old `private` modifier still works and gives a deprecation warning.
Remove it to keep the definition private. A future release will remove
the modifier.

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

Exported extension methods are the exception. A method belongs to its type in the whole
program. Two methods of one name for the same type are an error, and so is one
with the name of a method that the type has anyway, like `map` of a list.

## Deeper names

Dotted names nest as deep as your directory tree:

```kl
module outer.inner

export def f(): Int = 42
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
