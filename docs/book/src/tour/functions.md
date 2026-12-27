# Functions

Klassic has two function syntaxes that differ mostly in style.

## Named definitions

```klassic
def add(x, y) = x + y

def fact(n) =
  if(n < 2) 1
  else n * fact(n - 1)

println(add(1, 2))     // 3
println(fact(5))       // 120
```

`def` is the preferred form for top-level functions. It infers
parameter and return types when it can, and you can still annotate:

```klassic
def repeat(s: String, n: Int): String =
  if(n == 0) ""
  else s + repeat(s, n - 1)
```

A parameter whose methods are called needs no type either. Every type that
has the method will do, and each call is checked for its own:

```klassic
def describe(xs) = "#{xs.size()} in #{xs}"

println(describe([1 2 3]))        // 3 in [1, 2, 3]
println(describe(%["a": 1]))      // 1 in %[a: 1]
```

A call whose value is the function's own value (a call in tail
position) reuses the function's frame. Recursion written that way runs
like a loop, however many steps it takes:

```klassic
def sumTo(n: Int, total: Long): Long =
  if(n == 0) total
  else sumTo(n - 1, total + long(n))

println(sumTo(1000000, 0))   // 500000500000
```

Other recursion uses stack for every step, and stops with
`klassic: stack overflow` when it runs out, unless an
[`attempt`](../reference/stdlib-modules.md#recovering-from-errors) receives that.

A run-time error names its place and the calls that led there, the innermost
first:

```text
rates.kl:3:3: rate: division by zero
  at rates.kl:5:38 in total
  at rates.kl:7:9
```

A call in tail position is not in the list, since its frame was reused.

## Default and named arguments

A parameter of a `def` can have a default value. A call may leave out the
arguments that have one, and may name arguments, in any order:

```klassic
def pad(text: String, width: Int = 6, fill: String = "."): String =
  if(length(text) >= width) text
  else pad(fill + text, width, fill)

println(pad("ab"))                       // ....ab
println(pad("ab", 4, "-"))               // --ab
println(pad("ab", fill = "*"))           // ****ab
println(pad(width = 3, text = "ab"))     // .ab
```

Once an argument is named, those after it need names too. Arguments are
evaluated in the order they are written in, then the default values. A default
value is computed for each call that needs it. It can use whatever is in scope
where the function is declared, but not the other parameters.

Methods of extensions work the same way, and their default values can use
`this`. The arguments of a constructor can be named as well:

```klassic
record Point { x: Int; y: Int }

extension (this: Point) {
  def show(sep: String = ", ", y: Int = this.y): String = this.x + sep + y
}

val p = Point { y = 2; x = 1 }
println(p.show())            // 1, 2
println(p.show(y = 5))       // 1, 5
```

Passed as a value, a function takes all of its arguments, without names.
Builtin functions, lambdas and methods of instances have neither default
values nor names for their parameters.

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

The function is the whole argument, or whatever else the placeholder stands in,
with its operators and method calls. Each `_` is a parameter of its own:

```klassic
import std.list

println([1, 2].map(_ * 2 + 1))              // [3, 5]
println([" a ", "b"].map(_.trim().length()))   // [1, 1]
println([1, 2, 3].foldLeft(0, _ + _))       // 6
```

An argument that is only `_` belongs to the call: `xs.map(add(_, 1))` is
`xs.map((x) => add(x, 1))`.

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
