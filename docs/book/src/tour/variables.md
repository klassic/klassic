# Variables and Values

Klassic has two kinds of bindings:

```klassic
val pi = 3.14159        // immutable
mutable counter = 0     // reassignable
counter = counter + 1
counter += 1
```

`val` bindings cannot be reassigned. `mutable` bindings can.

## Type annotations

Klassic infers types Hindley-Milner style, so you rarely need
annotations. They are still allowed (and sometimes required at module
boundaries):

```klassic
val name: String = "Klassic"
def square(n: Int): Int = n * n
```

## Built-in scalar types

| Type | Examples |
|---|---|
| `Int` | `0`, `42`, `-7`, `0xff` |
| `Long` | `42L`, `1_000_000_000L` |
| `Byte` | `0BY`, `127BY`, `-1BY` |
| `Short` | `0S`, `1000S`, `-32768S` |
| `Float` | `3.14F`, `1.0e9F` |
| `Double` | `3.14`, `1.0e9` |
| `Boolean` | `true`, `false` |
| `String` | `"hello"`, `"interpolated #{x}"` |
| `Null` | `null` (singleton) |
| `Unit` | `()` (the only inhabitant) |

## Numeric literals

```klassic
val big = 1000L             // L → Long
val small = 42BY            // BY → Byte
val mid = 1000S             // S → Short
val pi = 3.14F              // F → Float, no suffix → Double
val mask = 0xFF             // hex (radix 16)
val avo = 6.022e23          // scientific notation → Double
val readable = 1_000_000    // `_` digit separators, anywhere between digits
```

## Operators

Standard arithmetic operators (`+`, `-`, `*`, `/`), comparison
(`==`, `!=`, `<`, `<=`, `>`, `>=`), and the boolean `&&` / `||` /
`!` work as you would expect. `&&` and `||` short-circuit. There is no
`%` operator — `%` introduces map and set literals; use `std.math`'s
`mod(a, b)` for the remainder.

```klassic
val ok = (1 + 2) * 3 == 9 && true
println(ok)   // true
```

Comparing two `Int` values uses their exact signed 64-bit values, including
adjacent numbers above 2^53 and at either limit. For example:

```klassic
val high = 9223372036854775807
println(high > high - 1)  // true
```

Integer ordering compares the integers exactly, never through `Double`.
Comparisons involving floating values
retain their numeric promotions and floating-point rounding.
