# Records

Records are Klassic's flat data structures. They come in two flavours.

## Nominal records

Declared with `record Name { ... }`, they get a generated constructor
named after the type:

```klassic
record Point {
  x: Int
  y: Int
}

val origin = #Point(0, 0)
println(origin.x)    // 0
println(origin.y)    // 0
```

Fields do not change. `copy` gives another record in which the named fields
have new values:

```klassic
record Size { width: Int; height: Int; unit: String }

val small = #Size(320, 200, "px")
println(small.copy(width = 640))   // #Size(640, 200, px)
```

A field can have a default value, for when it is left out. Those after it need
one too. Arguments can have the names of the fields, as in other calls:

```klassic
record Window { title: String; width: Int = 640; tags: List<String> = [] }

println(#Window("a"))                 // #Window(a, 640, [])
println(#Window("b", tags = ["x"]))   // #Window(b, 640, [x])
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

val ok = #Button("ok", (times) => "pressed " + times)
println(ok.press(2))   // pressed 2
```

When the function's first parameter is declared to be the record itself, as in
`width: (#Button) => Int`, the call passes the record: `ok.width()`.

## Operators and text of your own types

An operator between records or enums calls an extension method of the type on
its left, if there is one of the right name:

```klassic
record Vec { x: Int; y: Int }

extension (this: Vec) {
  def plus(other: #Vec): #Vec = #Vec(this.x + other.x, this.y + other.y)
  def times(factor: Int): #Vec = #Vec(this.x * factor, this.y * factor)
  def compare(other: #Vec): Int = this.x - other.x
  def toString(): String = "<#{this.x} #{this.y}>"
}

println(#Vec(1, 2) + #Vec(3, 4) * 2)   // <7 10>
println(#Vec(1, 2) < #Vec(3, 4))       // true
println([#Vec(1, 2)])                  // [<1 2>]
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

`#` and the name of a record are also a pattern, with one part for each field in
the order of the declaration:

```klassic
record Place { x: Int; y: Int }

def describe(p: #Place): String = p match {
  case #Place(0, 0) => "at the origin"
  case #Place(x, 0) => "on the axis, at #{x}"
  case #Place(_, y) => "at height #{y}"
}
println(describe(#Place(3, 0)))   // on the axis, at 3

val #Place(across, up) = #Place(4, 5)
println(across + up)           // 9

val places = [#Place(1, 2) #Place(3, 4)]
foreach(#Place(x, y) in places) {
  println(x * y)
}
println(places.map((#Place(x, _)) => x))   // [1, 3]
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
