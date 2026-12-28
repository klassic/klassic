# Standard Prelude

Every Klassic program, whether you run it with `klassic`,
`klassic -e`, the REPL, or `klassic build`, starts with the
[prelude](https://github.com/klassic/klassic/blob/main/stdlib/prelude.kl)
in scope. It is bundled into the compiler, so there is no import to
write.

The prelude is deliberately small. It holds only what nearly every
program needs; everything else is in a `std.*` module. The everyday ones among
them need no import, the others do
(see [Standard Library Modules](./stdlib-modules.md)).

## Option and Result

`Option<a>` is declared in the prelude, so `Some` and `None` work
without an import:

```klassic
def describe(o) = o match {
  case Some(value) => "got " + toString(value)
  case None        => "nothing"
}

println(describe(Some(7)))   // got 7
println(describe(None))      // nothing
```

The helpers and extension methods on `Option` (`getOrElse`, `map`,
`flatMap`, `filter`, `fold`, ...) are in `std.option`:

```klassic
import std.option

println(Some(2).fold(0, (x) => x * 10))   // 20
println(None.getOrElse(5))                // 5
```

`Result<a, e>` is what a function that can fail answers, `Ok` or `Err`:

```klassic
def half(n: Int): Result<Int, String> =
  if(n % 2 == 0) Ok(n / 2) else Err("#{n} is odd")

println(half(4))   // Ok(2)
println(half(3))   // Err(3 is odd)
```

Its helpers and methods, and `attempt`, are in `std.result`.

A program may declare its own enum that reuses these names; its declaration
shadows the prelude's.

## Builtins

Besides the prelude, a set of builtin functions is always available:
`println`, `print`, `toString`, `size`, `head`, `tail`, `cons`, `map`,
`foldLeft`, the string functions (`length`, `substring`, `split`,
`join`, `trim`, `replace`, `padStart`, `padEnd`, `format`, ...), and
the `Map#` / `Set#` / `FileInput#` / `Dir#` / `Environment#` /
`CommandLine#` families. They are listed with the modules that wrap
them in [Standard Library Modules](./stdlib-modules.md).

## Where the old `stdlib*` helpers went

Earlier versions put list and number helpers in the prelude under a
`stdlib` prefix (`stdlibRange`, `stdlibFilter`, `stdlibMod`, ...).
They are gone; import the module that has the same function without
the prefix:

| Old prelude name | Now |
| --- | --- |
| `stdlibRange`, `stdlibRangeInclusive`, `stdlibTake`, `stdlibDrop`, `stdlibFilter`, `stdlibFind`, `stdlibAny`, `stdlibAll`, `stdlibCount`, `stdlibReplicate`, `stdlibLast`, `stdlibSum`, `stdlibProduct`, `stdlibReverse`, `stdlibMap`, `stdlibFoldRight`, `stdlibConcat`, `stdlibFlatten`, `stdlibContains`, `stdlibIndexOf` | `std.list` (`range`, `filter`, ...) |
| `stdlibMod`, `stdlibMax`, `stdlibMin`, `stdlibIsEven`, `stdlibIsOdd` | `std.math` (`mod`, `max`, ...) |

```klassic
import std.list.{range, filter, sum}
import std.math.{isEven}

println(sum(filter(range(0, 10), (x) => isEven(x))))   // 20
```
