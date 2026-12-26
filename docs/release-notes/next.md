## Changed

- Threads that make objects at the same time no longer slow each other down: with
  four threads, making records, arrays, strings or lists is 3.8 to 5.7 times as
  fast. A `mutable` that no function uses costs no more in a program with
  threads than in one without.
- Making small objects takes less time: a program that does little but make
  records is 14% faster.
- `xs.foldLeft(0)(f)` is answered with how to write it: both arguments go into one
  pair of parentheses.

## Fixed

- A function that was handed on by the name of a parameter or variable, to `map`,
  `foldLeft`, `filter`, `thread` or `stopwatch`, could read variables of the place
  that handed it on instead of those of the place it was written in, if they had
  the same name. The program then went on with a wrong value. This is so in
  v0.11.0, v0.11.1 and v0.12.0. In the same way `val f = g` could stand for a
  `g` further in.
- Many programs that use one name for several variables and functions can be
  built that were refused before.
- A function whose parameter is a record of functions, as in
  `def go(r, x) = r.act(x)`, needs no written result type to be built, and the
  functions in the record may read variables of the function they were written
  in.
- `sumBy` with a function that answers a `Long`, and generic functions that call a
  method declared for lists of several numeric types, as `def total(xs) = xs.sum()`
  at a `List<Long>`, can be built.
