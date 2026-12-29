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

| Type | Values | Examples |
|---|---|---|
| `Int8`, `Int16`, `Int32`, `Int64` | signed integers of that many bits | `42`, `-7`, `0xff`, `0b1010`, `1_000_000`, `42L` |
| `UInt8`, `UInt16`, `UInt32`, `UInt64` | unsigned integers of that many bits | `42`, `200B`, `42U`, `42UL` |
| `Float32`, `Float64` | IEEE 754 floating point | `3.14F`, `3.14`, `1.0e9` |
| `Boolean` | | `true`, `false` |
| `String` | | `"hello"`, `"interpolated #{x}"` |
| `T?` | a `T`, or no value | `null`; see [Values That May Be Missing](./null.md) |
| `Unit` | | `()` (the only inhabitant) |

The everyday names are aliases of the sized types. Either name means
the same type:

| Alias | Type |
|---|---|
| `Byte` | `UInt8` |
| `Int` | `Int32` |
| `Long` | `Int64` |
| `Float` | `Float32` |
| `Double` | `Float64` |

## Numeric literals

```klassic
val big = 1000L             // L -> Long (Int64)
val octet = 200B            // B -> Byte (UInt8)
val word = 4000000000U      // U -> UInt32
val huge = 18446744073709551615UL  // UL -> UInt64
val pi = 3.14F              // F -> Float (Float32), no suffix -> Double
val mask = 0xFF             // hex (radix 16)
val avo = 6.022e23          // scientific notation -> Double
val readable = 1_000_000    // `_` digit separators, anywhere between digits
```

Append `B` to a decimal or binary integer to write a `UInt8` in the range
0 to 255. Both `100B` and `0b0110_0100B` represent the same byte. The old
spelling `100BY` still works but produces a deprecation warning.

In hexadecimal, `B` is a digit, so `0x1B` means 27. To give a hexadecimal
literal a byte type, write `val code: UInt8 = 0x1B`.

A `Double` prints with the fewest digits that read back as the same value. From
`1.0e16` up and below `0.0001` it prints with an exponent.

A literal without a suffix is an `Int` (or a `Double` when it has a
fraction or an exponent), unless the context asks for another numeric
type. Then the literal takes that type:

```klassic
val port: UInt16 = 8080
val offset: Int8 = -5
val total = 10L + 1         // the 1 is a Long
println(total)              // 11
```

A literal that does not fit its type is a compile error:
`val b: Byte = 256` is rejected, and so is `val n = 3000000000`,
which needs `3000000000L`.

## Converting between numeric types

Values of different numeric types do not mix on their own, except that
an `Int` operand widens next to a `Double`. Everything else is
converted by calling the function named after the target type: `int8`,
`int16`, `int32`, `int64`, `uint8`, `uint16`, `uint32`, `uint64`,
`float32` and `float64`, or the aliases `byte`, `int`, `long`, `float`
and `double`.

```klassic
val count = 7
val bytes: Long = long(count) * 1000000000
println(bytes)              // 7000000000
println(byte(count))        // 7
println(int(3.99))          // 3
println(float(0.1))         // 0.1
```

A conversion to an integer type drops the fraction. When the result does not
fit the target type (or the value is not a number), the program stops
with an error instead of producing a different number.

## Operators

Standard arithmetic operators (`+`, `-`, `*`, `/`, `%`), comparison
(`==`, `!=`, `<`, `<=`, `>`, `>=`), and the boolean `&&` / `||` /
`!` work as you would expect. `&&` and `||` short-circuit. `%` is the
remainder of an integer division that rounds toward zero, so `-7 % 3`
is `-1`.

`==` compares what values contain, whatever their size: two lists, records or
maps are equal if their parts are. `0.0 == -0.0` is true and `nan == nan` is
false, as for all floating-point numbers. As part of another value, or as a key
of a map or a set, a NaN does equal itself.

```klassic
val ok = (1 + 2) * 3 == 9 && true
println(ok)   // true
```

Integers also have the bitwise `&`, `|`, `^` and the shifts `<<` and
`>>`. A shift keeps the type of its left side: bits shifted out are
lost, and `>>` of a negative number stays negative. A count that is
negative or not smaller than the width of the type stops the program.

```klassic
println(17 % 5)        // 2
println(1 << 10 | 3)   // 1027
```

Integer arithmetic is checked in every width. A result that does not
fit the type of its operands stops the program with `integer overflow`;
it never wraps around. Use a wider type when the range is too small:

```klassic
val n = 2000000000
println(long(n) + long(n))   // 4000000000
```

Integers of the same type compare exactly, up to the limits of
`Int64` and `UInt64`, never through `Double`:

```klassic
val high = 9223372036854775807L
println(high > high - 1)  // true
```

Comparisons involving floating values
retain their numeric promotions and floating-point rounding.

## Other names for types

`type` gives a type another name, for one that is long or that says little by
itself. The new name can have type parameters:

```klassic
type Stock = Map<String, Int>
type Pair<a> = (a, a)
type Check = (Int) => Boolean

def swap<a>(p: Pair<a>): Pair<a> = (p._2, p._1)

val stock: Stock = %["apple": 3]
val isLarge: Check = (n) => n > 100
println(swap((1, 2)))          // (2, 1)
println(isLarge(stock["apple"]))   // false
```

It is the same type under both names: a `Stock` goes wherever a
`Map<String, Int>` does, and messages show the latter. For a type that must not
be mixed up with others, declare a [record](records.md) or an
[enum](../reference/enums.md); an `enum` can also contain itself, which a
`type` cannot. Other files get the name by importing the module, as they do
for records.
