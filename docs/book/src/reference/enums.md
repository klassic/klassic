# Algebraic Data Types (`enum`)

Klassic's `enum` keyword declares a tagged union: every variant
becomes a constructor, and runtime values pattern match via a
Scala-style postfix `match` expression.

```klassic
enum Option<a> {
  case Some(value: a)
  case None
}

enum Result<a, e> {
  case Ok(value: a)
  case Err(message: e)
}
```

Each variant takes named typed parameters (`value: a`). Nullary
variants (`case None`) omit the parameter list entirely; they bind
the variant name to a ready-made value rather than a constructor
function.

## Constructing values

```klassic
val good = Ok(42)             // Result<Int, _>
val bad  = Err("nope")        // Result<_, String>
val maybe = Some("hi")        // Option<String>
val empty = None              // Option<_>
```

## Pattern matching

Postfix `match` dispatches on the variant tag and binds the
positional fields inside each arm body:

```klassic
def describe(o) = o match {
  case Some(value) => "got " + toString(value)
  case None        => "nothing"
}

println(describe(Some(7)))   // got 7
println(describe(None))      // nothing
```

A `match` has to take every value there can be, and the compiler names one that is
missing. For numbers and strings that means an arm like `case _` at the end.

Pattern variables are local to each arm. As in a `val` declaration, a name
can appear only once as a binding in a pattern, including its nested parts.
To test whether two values are equal, write `case (x, y) if x == y`.
The wildcard `_` binds nothing, so it can appear any number of times.
An arm `case _ => ...` accepts any variant.

An arm can have several patterns, with `|` between them. A name one of them
binds has to be bound by all of them:

```klassic
def days(month: Int): Int = month match {
  case 2 => 28
  case 4 | 6 | 9 | 11 => 30
  case _ => 31
}
println(days(9))   // 30

enum Tree { case Leaf(n: Int); case Node(left: Tree, right: Tree, n: Int) }
def weight(t: Tree): Int = t match { case Leaf(n) | Node(_, _, n) => n }
println(weight(Node(Leaf(1), Leaf(2), 7)))   // 7
```

It works inside a pattern as well: `case Some(1 | 2)`, `case (0 | 1, "a" | "b")`.

Arms are tried in order. A guard can fail, so `case Some(x) if x > 0` leaves
room for a later `case Some(x)`. In the opposite order the guarded arm is
unreachable and the compiler reports it. The same holds for a final `case _`
after both `true` and `false` on a `Boolean`. On a `Boolean?` that last arm
can still take `null`.

`case null` matches a value that is not there, such as what a map gives for a
key it does not have. In the arms behind it the value is no longer nullable:

```klassic
val ages = %["ann": 40]
def age(name: String): String = ages.get(name) match {
  case null => "unknown"
  case n => toString(n + 1)
}
println(age("ann") + " " + age("bob"))   // 41 unknown
```

## Lists

A list matches `[]`, a pattern for each of its elements, or patterns for the
first ones and `...` before a name for the others. `..._` leaves them unnamed.

```klassic
def sum(xs: List<Int>): Int = xs match {
  case [] => 0
  case [first, ...rest] => first + sum(rest)
}
println(sum([1, 2, 3]))   // 6

def run(line: String): String = line.split(" ") match {
  case ["quit"] | ["exit"] => "bye"
  case ["greet", name] => "hello " + name
  case [other, ..._] => "unknown: " + other
  case [] => ""
}
println(run("greet Ada"))   // hello Ada
```

The checker reports the lengths that no arm matches.

## Comparison with records

Records (`record Point { x: Int; y: Int }`) and enums are
complementary:

- A record has **one** shape known statically. Field access
  (`p.x`, `p.y`) is fixed.
- An enum has **several** shapes; the right one is decided at
  runtime, and `match` is the typed way to read the payload.

Use records for fixed-shape data; use enums when the value carries
either a payload or a tag (Option, Result, parse trees, ...).

## Native compilation

Native builds compile enums and `match`. Monomorphic enums lower to
GC records with short-circuit tag dispatch; generic enums compile
per instantiation, with payload shapes tracked through bindings,
control-flow joins, and annotated function boundaries — so recursive
functions over `Option<Int>`-style annotations work, and the checker
also diagnoses match exhaustiveness and unreachable arms ahead of
codegen. Enum values compare structurally with `==` / `!=`. The remaining native gaps — such as a `List<SomeEnum>`
payload field — fail at build time with a source-located diagnostic,
never with wrong code.
