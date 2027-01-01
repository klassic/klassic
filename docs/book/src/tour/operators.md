# Operators, indices and slices

An operator selects an instance using its operands in written order.
A class's associated type `Output` determines the result.

```klassic
def square<A, using Numeric<A>>(x: A): A = x * x
def product<A, B, using Mul<A, B>>(x: A, y: B): Mul<A, B>.Output = x * y
println(square(6))       // 36
println(product(3, 7))   // 21
```

`Numeric<A>` requires addition, subtraction, multiplication, division and
negation with results of type `A`. A function that only multiplies values
of one type can request `Mul<A, A, Output = A>` directly.

| Syntax | Class | Method |
| --- | --- | --- |
| `+`, `-`, `*`, `/`, `%` | Add, Sub, Mul, Div, Rem | add, sub, mul, div, rem |
| `&`, `\|`, `^` | BitAnd, BitOr, BitXor | bitAnd, bitOr, bitXor |
| `<<`, `>>` | ShiftLeft, ShiftRight | shiftLeft, shiftRight |
| `@` | MatMul | matMul |
| unary `-` | Neg | neg |
| `<`, `<=`, `>`, `>=` | Compare | compare |
| `x[k]` | Index | get |
| `x[k] = v` | IndexSet | set |

Comparison uses the sign of an `Int`. Floating-point predicates retain
their behavior for NaN. Infix `@` associates to the left at the same
precedence as `*`, `/` and `%`. Equality, assignment, short-circuit logic,
logical negation and range construction have fixed meanings.

## Defining an operation

```klassic
record Vec2 { x: Int; y: Int }
extension (this: Vec2) {
  operator def times(k: Int): Vec2 = Vec2 { x = this.x * k; y = this.y * k }
  operator def times(v: Vec2): Int = this.x * v.x + this.y * v.y
}
val v = Vec2 { x = 2; y = 3 }
println(v * v)       // 13
println(mul(v, 3).x) // 6
```

This defines `Mul<Vec2, Int>` and `Mul<Vec2, Vec2>`. Define `Mul<Int, Vec2>`
separately if the reverse order makes sense. An explicit instance can
supply an operation without adding a dot method. Providing the same
instance twice is an error. The most specific applicable instance wins.

## Index keys

An `operator def get(i: Int, j: Int): T` takes a pair as its index key.
Both `m[i, j]` and `m[(i, j)]` call that operation. A matching
`operator def set(i: Int, j: Int, value: T): Unit` allows writes.
A key can have any type. When there are more than six coordinates, the
sixth component holds a tuple of the remaining coordinates, recursively.
For example, the key of `m[a,b,c,d,e,f,g]` is `(a,b,c,d,e,(f,g))`.

In `m[i,j] += value`, the receiver and indices are evaluated once from
left to right. The program reads the old element, evaluates the right
side once, adds and writes back. A read-only index cannot be assigned.

## Ranges and views

```klassic
val a = Array#fromList([0, 1, 2, 3, 4])
val odds = a[1..<5 by 2]
odds[0] = 9
println(a)                   // [0, 9, 2, 3, 4]
a[1..4] = a[0..<4]
println(a)                   // [0, 0, 9, 2, 3]
println(a[.. by -1].copy())  // [3, 2, 9, 0, 0]
```

`0..10` includes 10 and `0..<10` excludes it. The default step is 1.
A negative step visits decreasing indices. A step of zero fails.
A range pointing away from its end is empty. A finite `foreach` advances
a wide counter without creating a list, including at either limit of `Int`.
An open range needs a collection to supply the missing bound. For a
forward slice, `3..` starts at 3 and `..<10` stops before 10. For
`.. by -1` the start is the last element and the end includes index 0.
Indices start at zero. Out-of-bounds access fails.

Arrays and fixed-size buffers created by `buffer(size, initial)` yield
`MutableSlice<A>`. A further slice shares storage. Use `readOnly()` for
a `Slice<A>` and `copy()` for an independent array. Copying is shallow.
Assigning a scalar fills a range. Assigning another slice requires equal
lengths and preserves the original right side even on overlap.
A push or pop invalidates existing array views, including when the size
later returns to its original value. A view keeps ordinary storage alive.
A view borrowed from an `auto` or `using` resource must stay within its scope.
List and string slices return lists and strings.

The `std.image` module supports `image[x,y]` and assignment of a pixel,
alongside `at` and `put`. Selecting a range on either axis gives an
`ImageRegion`. Coordinates in a region start at zero. Editing a region
updates the original image.

## Migration

Existing extensions named `plus`, `minus`, `times`, `dividedBy`,
`remainder`, `negate` and `compare` retain their dot syntax. Give each
operand and result an explicit type to expose the corresponding instance.
Use `operator def` for new methods. Ordinary `get` and `set` stay ordinary
methods. Existing `range`, `rangeInclusive`, `Plus` and `Num` remain available.
Rebuild older compiled modules before linking with the new compiler.
