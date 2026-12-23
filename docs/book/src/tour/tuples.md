# Tuples

A tuple holds two to six values of any types. Parentheses build one, name its
type, and take it apart:

```klassic
def divide(n: Int, d: Int): (Int, Int) = (n / d, n % d)

val (quotient, rest) = divide(17, 5)
println(quotient)              // 3
println((rest, "left over"))   // (2, left over)
```

`_` skips a part, and tuples nest: `val ((x, _), name) = ((1, 2), "a")`. With
`mutable` instead of `val`, the names can be assigned to.

A single part is also at hand by its position, from `_1`: `(1, "a")._2` is
`"a"`.

## In parameters and `foreach`

A parameter or a `foreach` variable can be taken apart where it is declared. A
lambda with one such parameter has two pairs of parentheses: `((a, b)) => ...`
takes one tuple, `(a, b) => ...` two values.

```klassic
val prices = [("apple", 120) ("pear", 90)]

foreach((name, price) in prices) {
  println("#{name}: #{price}")
}
println(prices.map(((_, price)) => price * 2))   // [240, 180]
```

## In `match`

Patterns of any kind can stand inside. The compiler checks that together they
cover every value, and names one that they miss:

```klassic
def sides(p: (Boolean, Option<Int>)): String = p match {
  case (true, Some(n)) => "left " + n
  case (false, Some(n)) => "right " + n
  case (_, None) => "nowhere"
}
println(sides((true, Some(3))))   // left 3
```

Without its last case, this is refused with `match on a tuple is not
exhaustive: missing (true, None)`.

`<` and its like compare the first parts, and the next ones when those are
equal, which makes a tuple a way to sort by several keys.

Tuples are equal when their parts are, so they can be map keys and members of
sets. A [record](records.md) is the better choice once the parts need names.
