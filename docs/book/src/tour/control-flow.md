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

## Inline ternary (`then`/`else`)

For short one-liner decisions, Klassic has an inline ternary form that
reads left-to-right without parentheses around the condition:

```kl
val n = 7
val label = n > 0 then "positive" else "non-positive"
println(label)   // positive
```

The `else` branch is required. Because the condition is any expression
that precedes `then`, this form composes naturally in `def` bodies:

```kl
def max(a, b) = a > b then a else b
println(max(3, 7))   // 7
```

There is no `?:` operator — `then`/`else` fills that role.
The `if(cond) ... else ...` form above is otherwise equivalent and
more natural when the condition needs parentheses of its own or the
branches span multiple lines.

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
