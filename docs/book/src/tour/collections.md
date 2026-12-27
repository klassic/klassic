# Collections

Klassic supports lists, maps, and sets as first-class literals, and
[mutable arrays](#arrays). The separators in a literal can be commas, spaces, or newlines — pick whichever style
the surrounding code uses.

## Lists

```klassic
val list1 = [1, 2, 3]
val list2 = [
  1
  2
  3
]
val list3 = [1 2 3]    // space-separated also works
```

Where spaces separate, a sign with a space before it and none behind it starts
the next element: `[1 -1]` has two elements, `[1 - 1]` one. A parenthesis after a space starts
the next element as well: `[a (b)]` has two elements, `[a(b)]` is one call.

### Common operations

| Function | Behaviour |
|---|---|
| `head(xs)` | First element. Empty list aborts. |
| `tail(xs)` | Every element except the head. |
| `size(xs)` | Element count. |
| `isEmpty(xs)` | Boolean. |
| `contains(xs, value)` | Membership. |
| `cons(value, xs)` | Prepend; method-style: `value #cons xs`. |
| `map(xs, f)` | Apply `f` to each element. |
| `foldLeft(xs)(initial)(f)` | Curried left fold. |
| `join(xs, sep)` | Concatenate string elements. |

```klassic
val numbers = [1, 2, 3, 4, 5]
val doubled = numbers.map(_ * 2)
println(doubled)             // [2, 4, 6, 8, 10]

val sum = foldLeft(numbers)(0)((acc, n) => acc + n)
println(sum)                 // 15
```

### Concatenating lists

`+` makes one list of two that hold the same type:

```klassic
println([1, 2, 3] + [4, 5, 6])  // [1, 2, 3, 4, 5, 6]

mutable names = ["a", "b"]
names += ["c"]
println(names)                  // [a, b, c]
```

Both lists are walked, so do not build a long one an element at a time this
way: push to an array, or put new elements in front with `#cons`.
`concat(xs, ys)` from `std.list` is the same as a function.

### Reading by position

```klassic
val xs = [10, 20, 30]
println(xs[1])                  // 20
```

`xs[i]` stops the program when there is no such element. It walks the list up
to there; an [array](#arrays) answers at once. Maps are read by key,
`ages["ann"]`, which stops the program for a key that is not there, and `text[i]`
is a character of a string.

### Sorting, zipping, grouping

`std.list` ships higher-order helpers, each with a dot-callable
twin. `sort` / `.sorted()` order a list ascending; `zip` /
`.zip(ys)` pair two lists into a list of tuples;
`groupBy` / `.groupBy(key)` bucket by a key into `{key, items}`
records; `mkString` / `.mkString(sep)` render with `toString` and
a separator.

```klassic
import std.list.{sort, zip, groupBy, mkString}

println([5, 3, 8, 1].sorted())                    // [1, 3, 5, 8]
println(sort([5, 3, 8, 1]))                       // [1, 3, 5, 8]
println(zip([1, 2, 3], [10, 20, 30]))             // [[1, 10], [2, 20], [3, 30]]
println(groupBy([1, 2, 3, 4, 5, 6], (n) => n % 2))
                                  // [#(1, [1, 3, 5]), #(0, [2, 4, 6])]
println(mkString([1, 2, 3], " - "))               // 1 - 2 - 3
```

`zip` stops at the shorter list, and both inputs must share an element
type (each pair `[x, y]` is itself a list). `sortBy(xs, key)` /
`.sortBy(key)` and `partition(xs, p)` / `.partition(p)` round out
the set.

### Slicing, scanning, indexing

A second wave of `std.list` helpers covers the slicing and scanning
patterns. `flatten` concatenates a list of lists; `takeWhile` /
`dropWhile` split on a predicate from the front; `chunk(n)` packs the
list into fixed-size sublists; `slice(from, to)` is the half-open
`[from, to)` window; `scanLeft(init, f)` is a fold that keeps every
intermediate accumulator.

```klassic
import std.list.{flatten, takeWhile, chunk, slice, scanLeft}

println(flatten([[1, 2], [3], [4, 5]]))          // [1, 2, 3, 4, 5]
println(takeWhile([1, 2, 3, 1], (x) => x < 3))   // [1, 2]
println(chunk([1, 2, 3, 4, 5], 2))               // [[1, 2], [3, 4], [5]]
println(slice([10, 20, 30, 40, 50], 1, 4))       // [20, 30, 40]
println(scanLeft([1, 2, 3], 0, (a, b) => a + b)) // [0, 1, 3, 6]
```

`maxBy(xs, key)` / `minBy(xs, key)` pick the element with the
greatest / smallest key, and `zipWithIndex` pairs each element with
its zero-based index into a list of `{item, index}` records:

```klassic
import std.list.{zipWithIndex, maxBy}

println(maxBy([3, 1, 4, 1, 5], (x) => x))        // 5
foreach(p in zipWithIndex(["a", "b", "c"])) {
  println(toString(p.index) + ": " + p.item)     // 0: a / 1: b / 2: c
}
```

Each has a dot-callable twin: `.flatten` is implicit through the free
function, while `.takeWhile(p)`, `.dropWhile(p)`, `.chunk(n)`,
`.slice(from, to)`, `.maxBy(key)`, `.minBy(key)`, and
`.zipWithIndex()` mirror the free functions. `.scanLeft(init)` is curried,
so the folding function comes second:

```klassic
import std.list

println([1, 2, 3, 4, 5].chunk(2))              // [[1, 2], [3, 4], [5]]
println([10, 20, 30, 40].slice(1, 3))           // [20, 30]
println([1, 2, 3].scanLeft(0)((a, b) => a + b))   // [0, 1, 3, 6]
```

## Maps

```klassic
val ages = %["alice": 30, "bob": 27, "carol": 42]

println(ages.getOrElse("alice", 0))      // 30
println(ages.getOrElse("dave", 0))       // 0 — the default
println(ages.containsKey("dave"))        // false
println(ages.size())                     // 3

foreach(name in ages.keys()) {
  println(name + " is " + toString(ages.getOrElse(name, 0)))
}
```

### Map helpers

| Method | Behaviour |
|---|---|
| `m.getOrElse(key, default)` | The value for `key`, or `default` if absent — typed as the value type |
| `m.keys()` | The keys as `List<K>`, in insertion order |
| `m.values()` | The values as `List<V>`, in insertion order |
| `m[key]` | The value; an error if absent |
| `m.get(key)` | The value, or [`null`](./null.md) if absent |
| `m.containsKey(key)` / `m.containsValue(value)` | Boolean |
| `m.size()` / `m.isEmpty()` | Self-explanatory |

`keys()` and `values()` return real lists, so they iterate with
`foreach` and feed the `std.list` helpers. Reach for `getOrElse` over
`get` when you have a sensible default: its result is a plain value, while
the one of `get` has to be tested for `null` before it can be used.

### Building and transforming maps

Maps are immutable: `put` and `remove` return a fresh map rather than
mutating the receiver. `mapValues` rewrites every value, and `merge`
overlays another map (the right-hand entries win on a key clash).

```klassic
import std.map

val prices = %["apple": 100, "pear": 150]
val withKiwi = prices.put("kiwi", 80)
println(withKiwi.getOrElse("kiwi", 0))            // 80

val cheaper = prices.mapValues((v) => v - 10)
println(cheaper.getOrElse("apple", 0))            // 90

val merged = (%["a": 1, "b": 2]).merge(%["b": 20, "c": 30])
println(merged.keys())                            // [a, b, c]
println(merged.getOrElse("b", 0))                 // 20
```

`Map#fromLists(keys, values)` builds a map from two lists and `xs.toMap()` one
from a list of pairs, both faster than putting in the entries one by one.
`Map#fromPairs([[k, v], ...])` takes 2-element lists, whose keys and values have
the same type. `Map#empty()` gives the empty map to fold into. `filterValues(p)`
keeps only the entries whose value satisfies `p`.

## Sets

```klassic
val tags = %("rust", "klassic", "compiler", "rust")
println(tags.size())              // 3 — duplicates collapse
println(tags.contains("rust"))    // true
```

### Set helpers

| Function | Behaviour |
|---|---|
| `Set#contains(s, value)` | Boolean |
| `Set#size(s)`, `Set#isEmpty(s)` | Self-explanatory |

### Set algebra

Sets support the usual algebra, with method twins for chaining.
`add` / `remove` return a fresh set; `union` / `intersect` /
`subtract` combine two; `toList` materialises the members in order.

```klassic
val a = %(1, 2, 3)
val b = %(3, 4, 5)
println(a.union(b).toList())       // [1, 2, 3, 4, 5]
println(a.intersect(b).toList())   // [3]
println(a.subtract(b).toList())    // [1, 2]
```

Sets are equal when they have the same elements, and maps when they have the same
entries, whatever the order they were filled in: `%(1 2) == %(2 1)` is `true`.

`Set#fromList(xs)` collapses duplicates into a set, and `Set#empty()`
seeds an empty one.

## Arrays

Lists, maps and sets never change. An `Array` does: its elements lie next to
each other in memory, reading or writing any of them takes the same short time,
and it grows at the end.

```kl
val squares = Array#new(3, 0)     // three zeros
squares[1] = 1
squares[2] = squares[1] + 3
squares[2] += 5
println(squares)                  // [0, 1, 9]

val words = Array#empty()         // Array<String>, says the next line
words.push("b")
words.push("a")
println(words.pop() + words[0])   // ab
println(words.size())             // 1
foreach(word in words) { println(word) }   // b
```

Write the `[` right behind the array: `[a [1]]` is a list of two elements.

| Operation | Behaviour |
|---|---|
| `Array#new(n, v)` | `n` elements, each of them `v`. |
| `Array#empty()`, `Array#fromList(xs)` | An empty array; one with the elements of a list. |
| `a[i]`, `a[i] = v`, `a[i] += v` | Read, replace, update. An index outside the array stops the program. |
| `a.push(v)`, `a.pop()` | Add at the end; take the last element away. |
| `a.size()`, `a.isEmpty()`, `a.toList()` | Self-explanatory. |

Two names can stand for one array, and a change through one shows through the
other. `==` compares the elements. `std.array` has sorting, copying and
[more](../reference/stdlib-modules.md#stdarray).

An array is also the way to build a long text. Each `+` copies both strings, so
a loop that adds to a string gets slower with every turn. Collect the parts and
join them once:

```kl
import std.array

val parts: Array<String> = Array#empty()
mutable i = 0
while(i < 5) {
  parts.push("#{i * i}")
  i += 1
}
println(parts.join(", "))   // 0, 1, 4, 9, 16
```

## Storage

Collections live on the managed heap and are as large as the program makes
them; the garbage collector frees them.
