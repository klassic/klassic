# Control Flow

## `if` expressions

`if` is an expression — every branch must return the same type.

```klassic
val n = 7
val parity = if(n > 0) "positive" else "non-positive"
```

Without an `else`, the value is `Unit`:

```klassic
val debug = true
if(debug) println("hello")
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

There is no `?:` operator — `then`/`else` fills that role, and it always
needs an `else` branch (use `if` without `else` when the result is `Unit`).
The `if(cond) ... else ...` form above is otherwise equivalent and
more natural when the condition needs parentheses of its own or the
branches span multiple lines.

## `while` loops

```klassic
mutable i = 0
while(i < 10) {
  println(i)
  i += 1
}
```

`while` is an expression that returns `Unit`.

## `foreach`

```klassic
foreach(x in [1, 2, 3]) {
  println(x)
}

foreach(name in ["alice", "bob"]) {
  println(name)
}
```

It walks lists, arrays and sets, the characters of a string, and maps, which
give each key with its value:

```klassic
foreach((name, age) in %["ann": 31 "bob": 28]) {
  println("#{name} is #{age}")
}
```

To count, walk a `range` from `std.list`. No list is made for it, so it is as
fast as a `while`:

```klassic
import std.list

foreach(i in range(0, 3)) println(i)            // 0 1 2
foreach(i in rangeInclusive(1, 3)) println(i)   // 1 2 3
```

## Leaving early

`break` ends the innermost loop around it, and `continue` goes on with that
loop's next round. `return` ends the `def` around it with a value, or without
one when the function returns `Unit`:

```klassic
def firstLong(words: List<String>, limit: Int): String = {
  foreach(word in words) {
    if(word.length() <= limit) continue
    return word
  }
  "none"
}
println(firstLong(["a", "to", "three", "seven"], 2))   // three

mutable n = 0
while(true) {
  n += 1
  if(n * n > 50) break
}
println(n)   // 8
```

They are expressions that have no value, so they can stand wherever one is
expected:

```klassic
def next(o: Option<Int>): Int = {
  val n = o match {
    case Some(n) => n
    case None => return -1
  }
  n + 1
}
println([next(Some(1)), next(None)])   // [2, -1]
```

None of them can leave a lambda, and only a `def` can be returned from. The
value of a lambda is its last expression. Leaving a block this way first
closes its [`using` resources](cleanup.md) and runs any `finally` or `cleanup`
clauses, from the inside out. A call like `return f(n - 1)` can reuse the
current stack frame. A call inside a loop or with cleanup still to run
keeps its frame.

## Blocks as expressions

Curly braces make a block. The last expression in the block becomes
the value of the block.

```klassic
def compute() = 87

val score = {
  val raw = compute()
  val clamped = if(raw < 0) 0 else raw
  clamped
}
```

This pattern is handy for keeping local helpers tucked next to where
they are used.

## Match-on-shape

Klassic has an algebraic `match` expression for pattern dispatch over
[enums](../reference/enums.md):

```klassic
enum Color { case Red; case Green }
val c = Red
println(c match { case Red => "r"; case Green => "g" })   // r
```

`match` also binds constructor payloads, matches literals, and supports
`if` guards; see the [Enums](../reference/enums.md) reference for the
full surface. Chained `if` / `else` still works for plain boolean
dispatch.
