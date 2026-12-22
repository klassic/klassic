# Functions

Klassic has two function syntaxes that differ mostly in style.

## Named definitions

```klassic
def add(x, y) = x + y

def fact(n) =
  if (n < 2) 1
  else n * fact(n - 1)

println(add(1, 2))     // 3
println(fact(5))       // 120
```

`def` is the preferred form for top-level functions. It infers
parameter and return types when it can, and you can still annotate:

```klassic
def repeat(s: String, n: Int): String =
  if (n == 0) ""
  else s + repeat(s, n - 1)
```

A call whose value is the function's own value (a call in tail
position) reuses the function's frame. Recursion written that way runs
like a loop, however many steps it takes:

```klassic
def sumTo(n: Int, total: Long): Long =
  if (n == 0) total
  else sumTo(n - 1, total + long(n))

println(sumTo(1000000, 0))   // 500000500000
```

Other recursion uses stack for every step, and stops with
`klassic: stack overflow` when it runs out.

## Default arguments

A parameter of a `def` can have a default value. A call may leave out the last
arguments that have one:

```klassic
def pad(text: String, width: Int = 6, fill: String = "."): String =
  if (length(text) >= width) text
  else pad(fill + text, width, fill)

println(pad("ab"))           // ....ab
println(pad("ab", 4, "-"))   // --ab
```

The value is computed for each call that needs it. It can use whatever is in
scope where the function is declared, but not the other parameters. Passed as
a value, a function takes all of its arguments. Lambdas and methods of
extensions and instances have no default arguments.

## Lambda expressions

```klassic
val add = (x, y) => x + y
val inc = (n) => n + 1
println(add(2, 3))     // 5
```

## Placeholder syntax

Underscore placeholders create one-off lambdas:

```klassic
val inc = _ + 1
val mul3 = 3 * _
println(inc(10))       // 11
```

## First-class functions

Functions are values. Pass them around freely:

```klassic
def apply2(f, x) = f(f(x))
println(apply2(_ + 1, 10))   // 12
```

## Closures

Lambdas capture their enclosing bindings:

```klassic
def make_counter() = {
  mutable n = 0
  () => {
    n += 1
    n
  }
}

val tick = make_counter()
println(tick())       // 1
println(tick())       // 2
println(tick())       // 3
```

## Currying

Multi-parameter `def`s can be partially applied through curried
helpers like `assertResult`, `cons`, `map`, and `foldLeft`.
