# Control Flow

## `if` expressions

`if` is an expression — every branch must return the same type.

```kl
val n = 7
val parity = if (n > 0) "positive" else "non-positive"
```

Without an `else`, the value is `Unit`:

```kl
val debug = true
if (debug) println("hello")
```

## Ternary operator

`if` doubles as a ternary. There is no separate `?:` syntax.

Klassic also supports a postfix `then...else` form that reads more like
a sentence:

```kl
val score = 75
val label = score >= 60 then "pass" else "fail"
```

Both forms compile to the same `Expr::If` node, so they are fully
interchangeable. `then...else` requires an `else` branch; use `if`
without `else` when the result is `Unit`.

## `while` loops

```kl
mutable i = 0
while (i < 10) {
  println(i)
  i += 1
}
```

`while` is an expression that returns `Unit`.

## `foreach`

```kl
foreach (x in [1, 2, 3]) {
  println(x)
}

foreach (name in ["alice", "bob"]) {
  println(name)
}
```

The native compiler unrolls `foreach` over static integer lists, so
small loops have zero per-iteration overhead.

## Blocks as expressions

Curly braces make a block. The last expression in the block becomes
the value of the block.

```kl
def compute() = 87

val score = {
  val raw = compute()
  val clamped = if (raw < 0) 0 else raw
  clamped
}
```

This pattern is handy for keeping local helpers tucked next to where
they are used.

## Match-on-shape

Klassic has an algebraic `match` expression for pattern dispatch over
[enums](../reference/enums.md):

```kl
enum Color { case Red; case Green }
val c = Red
println(c match { case Red => "r"; case Green => "g" })   // r
```

`match` also binds constructor payloads, matches literals, and supports
`if` guards; see the [Enums](../reference/enums.md) reference for the
full surface. Chained `if` / `else` still works for plain boolean
dispatch.
