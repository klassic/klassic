## Changed

- Threads that make objects at the same time no longer slow each other down: with
  four threads, making records, arrays, strings or lists is 3.8 to 5.7 times as
  fast. A `mutable` that no function uses costs no more in a program with
  threads than in one without.
- Making small objects takes less time: a program that does little but make
  records is 14% faster.
- `xs.foldLeft(0)(f)` is answered with how to write it: both arguments go into one
  pair of parentheses.

## Faster

- `m = m.put(k, v)`, `s = s.add(x)` and `m = m.remove(k)` change the map or set in
  place when nothing else has got hold of it. Filling and counting that way takes
  a third to a fifth of the time. What a program prints stays the same.
- `getOrElse` of `std.map` looks for the key once instead of twice, and lookups
  no longer note what they work with for the collector: half the time.
- `m = m.put(k, m.getOrElse(k, 0) + 1)`, also with `get` or `m[k]`, looks for the
  key once: counting words takes 20% less time.
- Making an object takes up to 20% less time in programs without threads.
- A loop that only computes no longer makes an object for each record of numbers in
  it: `p = step(p)` with a `Point` of two `Double`s takes a tenth of the time. A
  debugger shows the fields as variables `p.x` and `p.y` in such a loop.
- `xs.map(f).filter(p).sum()` and the like, with `foldLeft`, `count`, `product` or
  `sumBy` at the end, make no lists in between when the functions only compute
  with numbers: a tenth of the time. Loops over lists of numbers and loops that
  call a lambda by its name are faster, too.
- Strings are compared eight bytes at a time.
- An array of numbers or `Boolean`s takes as many bytes for each element as its
  type has instead of eight: one for a `Byte` or a `Boolean`, four for an `Int` or
  a `Float`. A sieve of five million numbers takes a third of the time.
- An enum case without fields, as `None` or the leaf of a tree, is one object for
  the whole program instead of a new one at each use. Building and walking binary
  trees takes 40% less time.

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
