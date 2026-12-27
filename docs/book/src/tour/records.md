# Records

Records are Klassic's flat data structures. They come in two flavours.

## Nominal records

Declared with `record Name { ... }`, a value of them is written with
the name and the fields in braces:

```klassic
record Point {
  x: Int
  y: Int
}

val origin = Point { x = 0; y = 0 }
println(origin.x)    // 0
println(origin)      // Point { x = 0; y = 0 }
```

The name is also the type: `def f(p: Point): List<Point> = [p]`. The fields can
stand in any order, divided by `;`, `,` or the ends of lines. Where a variable has
the name of the field, the name alone is enough:

```klassic
record Segment { from: Int; to: Int }

val from = 3
println(Segment { to = 5; from })   // Segment { from = 3; to = 5 }
```

Up to version 0.12 a record was written `#Point(0, 0)` and its type `#Point`. That
still works, with a warning, and `klassic check --fix` rewrites it.

Fields do not change. `copy` gives another record in which the named fields
have new values:

```klassic
record Size { width: Int; height: Int; unit: String }

val small = Size { width = 320; height = 200; unit = "px" }
println(small.copy(width = 640))   // Size { width = 640; height = 200; unit = px }
```

A field can have a default value, for when it is left out. Those after it need
one too:

```klassic
record Window { title: String; width: Int = 640; tags: List<String> = [] }

println(Window { title = "a" })                 // Window { title = a; width = 640; tags = [] }
println(Window { title = "b"; tags = ["x"] })   // Window { title = b; width = 640; tags = [x] }
```

A default value is computed each time it is needed.

A function can declare records, enums and extension methods for itself. Only it
knows them, and they do not see its variables.

A function parameter that is copied this way needs its type written when
several records have the field.

## Structural records

Built inline with `record { ... }`, they don't need a name and are
typed structurally — any function expecting `{ x: Int; y: Int }`
accepts them:

```klassic
val p = record { x: 10; y: 20 }
println(p.x + p.y)   // 30

def magnitude_squared(o) = o.x * o.x + o.y * o.y
println(magnitude_squared(p))                    // 500
println(magnitude_squared(record { x: 3; y: 4 }))  // 25
```

## Field selection through type classes

Klassic's row-polymorphic field types let generic functions accept any
record that has a particular field, regardless of what other fields it
also carries:

```klassic
def name_of(o: { name: String }): String = o.name
println(name_of(record { name: "Klassic" }))
```

The expected-type-driven check looks for the fields the function
mentions and ignores the rest, so you can pass richer records freely.

## Functions in fields

A field can hold a function, which is called like a method:

```klassic
record Button { label: String; press: (Int) => String }

val ok = Button { label = "ok"; press = (times) => "pressed " + times }
println(ok.press(2))   // pressed 2
```

When the function's first parameter is declared to be the record itself, as in
`width: (Button) => Int`, the call passes the record: `ok.width()`.

## Operators and text of your own types

An operator between records or enums calls an extension method of the type on
its left, if there is one of the right name:

```klassic
record Vec { x: Int; y: Int }

extension (this: Vec) {
  def plus(other: Vec): Vec = Vec { x = this.x + other.x; y = this.y + other.y }
  def times(factor: Int): Vec = Vec { x = this.x * factor; y = this.y * factor }
  def compare(other: Vec): Int = this.x - other.x
  def toString(): String = "<#{this.x} #{this.y}>"
}

println(Vec { x = 1; y = 2 } + Vec { x = 3; y = 4 } * 2)   // <7 10>
println(Vec { x = 1; y = 2 } < Vec { x = 3; y = 4 })       // true
println([Vec { x = 1; y = 2 }])                  // [<1 2>]
```

| Written | Called |
|---|---|
| `a + b`, `a - b`, `a * b` | `a.plus(b)`, `a.minus(b)`, `a.times(b)` |
| `a / b`, `a % b` | `a.dividedBy(b)`, `a.remainder(b)` |
| `-a` | `a.negate()` |
| `a < b`, `a <= b`, `a > b`, `a >= b` | `a.compare(b)`, an `Int` below, equal to or above 0 |

The other operand and the result can be of any type. `==` always compares
contents, and `+` with a `String` always makes text. A function whose parameters
have no types, like `def add(x, y) = x + y`, works for each type that has the
operator, as long as both operands and the result are of that type.

`toString` decides how a value is shown: by `println`, in `#{...}`, within lists
and other values. A type with type parameters cannot have one of its own, and it
cannot read variables outside of functions.

## Taking records apart

What makes a record is also a pattern. The fields that it does not mention can
be anything, and `y` alone stands for `y = y`, a variable with the name of the field:

```klassic
record Place { x: Int; y: Int }

def describe(p: Place): String = p match {
  case Place { x = 0; y = 0 } => "at the origin"
  case Place { x; y = 0 } => "on the axis, at #{x}"
  case Place { y } => "at height #{y}"
}
println(describe(Place { x = 3; y = 0 }))   // on the axis, at 3

val Place { x = across; y = up } = Place { x = 4; y = 5 }
println(across + up)           // 9

val places = [Place { x = 1; y = 2 } Place { x = 3; y = 4 }]
foreach(Place { x; y } in places) {
  println(x * y)
}
println(places.map((Place { x }) => x))   // [1, 3]
```

As for [enums](../reference/enums.md), the compiler names a value that no `case`
covers.

## Method-style record fields

Records can carry lambda values that are called with the receiver:

```klassic
val counter = record {
  n: 5;
  bump: (self) => self.n + 1
}
println(counter.bump(counter))
```
