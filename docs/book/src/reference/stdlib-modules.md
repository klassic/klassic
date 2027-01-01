# Standard Library Modules

The standard library is a set of `std.*` modules written in Klassic.
They ship as embedded sources (see
[`stdlib/std/`](https://github.com/klassic/klassic/tree/main/stdlib/std)),
are loaded as separate translation units before user code runs, and
expose their members through `import` statements:

```klassic
import std.math.{mod, clamp, sign}
import std.list.{range, filter, sum}
import std.path.{basename, join}
```

The names of nine everyday modules need no import: `std.list`, `std.string`, `std.map`,
`std.set`, `std.array`, `std.option`, `std.result`, `std.math` and `std.format`. A name that
the program does not declare or import is looked for there; what the program has itself
always comes first. If a file imports one of these modules, it gets the functions which that
import lists and no others. See also the [Standard Prelude](./stdlib-prelude.md).

```klassic
println(range(0, 10).filter((x) => isEven(x)).sum())   // 20
```

Some subjects have their own pages: [`std.net`, `std.tls` and `std.http`](./network.md),
[`std.concurrent`](../native/concurrency.md), and
[`std.gui`](./gui.md).

## std.list

Plain-Klassic list helpers.

| Member | Example |
| --- | --- |
| `range(start, end)` | `range(0, 5)` → `[0, 1, 2, 3, 4]` |
| `rangeInclusive(start, end)` | `rangeInclusive(1, 4)` → `[1, 2, 3, 4]` |
| `take(xs, n)` / `drop(xs, n)` | `take([1, 2, 3], 2)` → `[1, 2]` |
| `filter(xs, p)` / `find(xs, p)` | `filter([1, 2, 3], (x) => x > 1)` |
| `any(xs, p)` / `all(xs, p)` / `count(xs, p)` | `any([1, 2, 3], (x) => x > 2)` |
| `replicate(n, x)` | `replicate(3, "x")` → `[x, x, x]` |
| `sum(xs)` / `product(xs)` / `last(xs)` | `sum([1, 2, 3])` → `6` |
| `sumBy(xs, f)` | `sumBy([1, 2, 3, 4], (x) => x * x)` → `30` |
| `at(xs, i)` | `at([10, 20, 30], 1)` → `20` (out-of-range raises the head-on-empty error) |
| `foldRight(xs, init, f)` | `foldRight([1, 2, 3], 0, (x, acc) => x + acc)` → `6` |
| `sort(xs)` / `sortBy(xs, key)` | `sort([3, 1, 2])` → `[1, 2, 3]` |
| `zip(xs, ys)` | `zip([1, 2], [3, 4])` → `[(1, 3), (2, 4)]`; `unzip` is the reverse |
| `transpose(rows)` | `transpose([[1, 2], [3, 4]])` → `[[1, 3], [2, 4]]`; stops at the shortest row |
| `partition(xs, p)` | `partition([1, 2, 3, 4], (x) => x > 2)` → `([3, 4], [1, 2])` |
| `zipWithIndex(xs)` | `zipWithIndex(["a", "b"])` → `[(a, 0), (b, 1)]` |
| `groupBy(xs, key)` | `groupBy([1, 2, 3], (x) => x % 2)` → `%[1: [1, 3], 0: [2]]` |
| `mkString(xs, sep)` | `mkString([1, 2, 3], "-")` → `1-2-3` |

The module also installs extension methods on `List<a>` and
`List<Int>` so the same operations are reachable via dot syntax:

```klassic
import std.list

println([1, 2, 3].size())          // 3
println([1, 2, 3].isEmpty())       // false
println([1, 2, 3].headOr(0))           // 1
println([1, 2, 3].filter((x) => x > 1))
println([1, 2, 3, 4].sum())          // 10
println([1.5, 2.5, 3.5].sum())       // 7.5
println([1, 2, 3, 4].product())      // 24
println([3, 1, 4, 1, 5, 9].min())    // 1
println(["b", "c", "a"].max())       // c
println([1, 2, 3].join("-"))         // 1-2-3
["a", "b"].foreach((s) => println(s))
```

`sum`, `product` and `sumBy` are there for lists of `Int`, `Long` and
`Double`; `min` and `max` for everything `<=` compares.

The higher-order helpers have matching method twins:

```klassic
import std.list

println([5, 3, 8, 1].sorted())            // [1, 3, 5, 8]
println([5, 3, 8, 1].sortWith((x, y) => x > y))  // [8, 5, 3, 1]
println([(2, "b"), (1, "c"), (1, "a")].sortBy((p) => (p._1, p._2)))  // several keys
println([1, 2, 3].zip([10, 20, 30]))  // [(1, 10), (2, 20), (3, 30)]
println([1, 2, 3].mkString(" - "))    // 1 - 2 - 3
```

`.toSet()` makes a set of the elements. `.sortBy(key)`, `.partition(p)`, and `.groupBy(key)` round out
the dot-callable set. The newer helpers add `.at(i)`, `.sumBy(f)`,
and `.foldRight(init, f)`:

```klassic
import std.list

println([10, 20, 30].at(1))                 // 20
println([1, 2, 3, 4].sumBy((x) => x * x))        // 30
println([1, 2, 3].foldRight(0, (x, acc) => x + acc)) // 6
```

Every method has the same name as the free function it calls
(`xs.take(2)` is `take(xs, 2)`). Earlier versions used other names for
some of them; those still work but are deprecated, so a build that
uses one prints a warning naming the replacement:

| Deprecated | Use |
| --- | --- |
| `.takeN(n)` / `.dropN(n)` | `.take(n)` / `.drop(n)` |
| `.filterBy(p)` / `.findBy(p)` | `.filter(p)` / `.find(p)` |
| `.anyMatch(p)` / `.allMatch(p)` / `.countBy(p)` | `.any(p)` / `.all(p)` / `.count(p)` |
| `.lastItem()` / `.reversed()` / `.distinctItems()` | `.last()` / `.reverse()` / `.distinct()` |
| `.flatMapBy(f)` / `.indexOfItem(x)` / `.atIndex(i)` | `.flatMap(f)` / `.indexOf(x)` / `.at(i)` |
| `.sortedBy(k)` / `.zipWith(ys)` / `.partitionBy(p)` / `.groupedBy(k)` | `.sortBy(k)` / `.zip(ys)` / `.partition(p)` / `.groupBy(k)` |
| `.groupToMap(k)` | `.groupBy(k)` |
| `.mkStringWith(sep)` / `.takeWhileBy(p)` / `.dropWhileBy(p)` | `.mkString(sep)` / `.takeWhile(p)` / `.dropWhile(p)` |
| `.withIndex()` / `.maxByKey(k)` / `.minByKey(k)` | `.zipWithIndex()` / `.maxBy(k)` / `.minBy(k)` |
| `.chunked(n)` / `.sliced(a, b)` / `.scanned(init)` | `.chunk(n)` / `.slice(a, b)` / `.scanLeft(init)` |
| `.isEmptyList()` / `.lengthOf()` | `.isEmpty()` / `.size()` |
| `.total()` / `.productOf()` / `.minimum()` / `.maximum()` | `.sum()` / `.product()` / `.min()` / `.max()` |

## std.array

More for [mutable arrays](../tour/collections.md#arrays). What changes an array
changes it in place and returns nothing, except for `removeAt`.

| Member | Behaviour |
| --- | --- |
| `tabulate(n, f)` | A new array of `f(0)`, `f(1)`, ..., `f(n - 1)` |
| `a.copy()`, `a.map(f)` | A new array |
| `a.foldLeft(init, f)` | As for lists |
| `a.sort()` | Sort `Int`s, `Double`s or `String`s, ascending |
| `a.sortBy(key)`, `a.sortWith(before)` | Sort by `key(x)`, or by `before(x, y)`; equal elements keep their order |
| `a.insertAt(i, v)`, `a.removeAt(i)` | Put a value in front of the one at `i`, or take that one out, which is the result |
| `a.clear()` | Take everything out |
| `a.reverse()`, `a.swap(i, j)`, `a.fill(v)` | Self-explanatory |
| `a.join(separator)` | The strings of an `Array<String>` in one |

```kl
import std.array

val a = Array#fromList([3 1 2])
a.sort()
println(a.map((x) => x * 10))   // [10, 20, 30]
```

## std.string

String helpers ship exclusively as extension methods on `String`
so they coexist with the existing top-level `length` / `trim` /
... builtins:

```klassic
import std.string

println("hello".upper())                  // HELLO
println("  hi  ".trimmed())               // hi
println("a,b,c".lines())                  // [a,b,c]
println("hi there".words())               // [hi, there]
println("klassic".containsText("la"))     // true
println("klassic".startsWithText("kl"))   // true
println("klassic".lengthChars())          // 7
println("hello".reverseChars())           // olleh
println("hello".take(3))                  // hel
println("hello".drop(2))                  // llo
println("hello".sliceFromTo(1, 4))        // ell
```

`substring`, `at` and `text[i]` count characters from the start of the text or
from the place that was last read, whichever is nearer, so that going through a
text by places is cheap, but jumping about in a long one is not (and neither is
any of it in a program with threads or with `--gc=legacy`). The UTF-8 bytes of a
text cost the same anywhere: `byteLength()`,
`byteAt(i)`, `byteSlice(start, end)`, `byteIndexOf(needle)` and
`byteLastIndexOf(needle)`. `byteSlice` refuses to cut a character in two. `codePoint()` is the Unicode code point of the first character, `chars()` a list of all, and `fromCodePoint(n)` the character with a Unicode
number.

```klassic
import std.string

val text = "x=あ"
println(text.byteLength())          // 5
println(text.byteAt(1))             // 61
println(text.byteSlice(2, 5))       // あ
println(text.byteIndexOf("あ"))     // 2
println(fromCodePoint(12354))       // あ
```

## std.math

Plain helpers (`mod`, `min`, `max`, `clamp`, `isEven`, `isOdd`,
`sign`) plus an `extension (this: Int) { ... }` block that exposes
dot-style equivalents for integer-typed receivers:

```klassic
import std.math.{mod, clamp}
println(mod(17, 5))           // 2
println(clamp(15, 0, 10))     // 10

println(4.isEvenN())          // true
println(5.isOddN())           // true
println((-3).absValue())      // 3
println((-7).signOf())        // -1
println(15.clampTo(0, 10))    // 10
```

`min`, `max` and `clamp` take any type of number, as long as all arguments
have the same one: `max(1.5, 2.0)`.

`Long` receivers have the same methods. For another integer type,
convert the receiver first: `int(b).isEvenN()`.

The module also carries the math constants `pi()` and `e()`, the
angle conversions `degreesToRadians(d)` / `radiansToDegrees(r)`, and
the integer helpers `lcm(a, b)`, `hypot(x, y)`, `factorial(n)` (which
returns a `Long`), and `isPrime(n)`:

```klassic
import std.math.{pi, degreesToRadians, lcm, hypot, factorial, isPrime}

println(degreesToRadians(180.0))   // 3.141592653589793
println(lcm(4, 6))                 // 12
println(hypot(3, 4))               // 5.0
println(factorial(5))              // 120
println(isPrime(7))                // true
```

`Double` receivers gain `.toRadians()` / `.toDegrees()` for the same
conversions in method form:

```klassic
import std.math

println((180.0).toRadians())       // 3.141592653589793
```

## std.path

POSIX-style path string helpers. Windows-style paths are not yet
supported.

```klassic
import std.path.{basename, dirname, fileExtension, join}

println(basename("/usr/lib/foo.txt"))      // foo.txt
println(dirname("/usr/lib/foo.txt"))       // /usr/lib
println(fileExtension("/usr/lib/foo.txt")) // .txt
println(join("/usr", "lib"))               // /usr/lib
```

The helper is called `fileExtension` rather than `extension` because
`extension` is reserved by the language's extension-method syntax.

## std.option

The `Option<a>` enum itself (`Some` / `None`) is declared in the
prelude, so the constructors are in scope without any import. This
module adds function-style helpers and extension methods on
`Option<a>`:

```klassic
import std.option.{some, none, getOrElse}

val maybe = some(7)
println(getOrElse(maybe, 0))     // 7   (function-style)
println(maybe.getOrElse(0))      // 7   (method-style)

println(none.isNone())         // true
println(some("hi").isSome())     // true
println(some(2).map((x) => x * 10).getOrElse(0)) // 20
```

`none` is a polymorphic value (`Option<a>` for any `a`), so it takes no
parentheses — write `none`, not `none()`. `some(v)` stays a function
because it carries a payload. (Klassic's inference generalizes a nullary
constructor like `None` to a polymorphic value, so `val none = None`
just works.)

Beyond `getOrElse` / `map` / `flatMap` / `orElse`, the module ships
`filter(o, p)`, `toList(o)`, `fold(o, ifNone, f)`, and `ifPresent(o, f)`
as free functions, each with a matching method twin `.filter`,
`.toList`, `.fold`, and `.ifPresent`. Two predicate helpers round out
the set — `contains(o, x)` tests value equality and `exists(o, p)`
tests a predicate (both `false` on `None`), each with a method twin:

```klassic
import std.option.{some, none}

println(some(5).contains(5))           // true
println(some(5).contains(9))           // false
println(none.contains(5))              // false
println(some(5).exists((x) => x > 3))  // true
println(none.exists((x) => x > 3))     // false
```

The same clean `map` / `filter` /
`fold` / `flatMap` names live on `std.result` and `std.list` too;
co-import them and reach for the **method form**, which dispatches by
receiver type, or qualify the free function with an alias:

```klassic
import std.option.{some, none, filter, fold}

println(filter(some(7), (x) => x > 3).getOrElse(0)) // 7   (free fn)
println(fold(some(10), 0, (x) => x * 2))            // 20

println(some(7).filter((x) => x > 3).getOrElse(0))  // 7   (method)
println(some(5).fold(0, (x) => x + 1))              // 6
println(some(5).toList())                           // [5]
some(99).ifPresent((x) => println("got " + toString(x)))  // got 99
```

The underlying ADT lives in the same file:

```klassic
enum Option<a> {
  case Some(value: a)
  case None
}
```

Pattern-match on it directly when the helpers don't fit:

```klassic
import std.option

val n = some(42) match {
  case Some(v) => v
  case None    => 0
}
```

## std.result

ADT-based Result/Either with both function-style helpers and
extension methods on `Result<a, e>`:

```klassic
import std.result.{ok, err}

val good = ok("payload")
val bad  = err("nope")

println(good.isOk())                   // true
println(bad.isErr())                   // true
println(good.unwrapOr("fallback"))     // payload
println(bad.unwrapOr("fallback"))      // fallback
println(good.map((x) => x + "!").unwrapOr("")) // payload!
```

`unwrapOr` also answers to `getOrElse(r, fallback)` (an alias), and the
module adds the predicate helpers `exists(r, p)` and `contains(r, x)`
(both `false` on `Err`), each with a method twin:

```klassic
import std.option.{some, none}
import std.result.{ok, err}

println(ok(5).getOrElse(0))            // 5
println(err("e").getOrElse(0))         // 0
println(ok(5).exists((x) => x > 3))    // true
println(ok(5).contains(5))             // true
println(err("e").contains(5))          // false
```

### Recovering from errors

A runtime error, such as a missing file, text that is not a number, an
overflow, recursion without an end or a failed assertion, stops the program. `attempt` runs a block
and answers `Err(message)` instead:

```klassic
import std.result.{attempt, fail, unwrap}

attempt(() => FileInput#all("no-such-file.txt")) match {
  case Ok(text)     => println(text)
  case Err(message) => println("using defaults: " + message)
}

def port(text: String): Int = {
  val n = String#parseInt(text)
  if(n < 1 || n > 65535) fail("no such port: " + n) else n
}
println(attempt(() => port("80")))       // Ok(80)
println(attempt(() => port("70000")))    // Err(no such port: 70000)
println(unwrap(attempt(() => port("80"))))   // 80
```

`fail(message)` raises an error of your own, and `unwrap(r)` takes the
value out of an `Ok` or fails with the message of an `Err`. Before
`attempt` returns an `Err`, Klassic [runs the cleanup](../tour/cleanup.md)
for each `using`, `finally` or `cleanup` block the error leaves. Assignments
and files already written stay in place. Running out of memory and
`Process#exit` end the program without cleanup.

### Chaining

The chaining surface is `map(r, f)` / `flatMap(r, f)` / `andThen(r, f)`,
`mapErr(r, g)`, `orElse(r, h)`, `filter(r, p, errVal)`,
`fold(r, onOk, onErr)`, and `toOption(r)`, with method twins `.map`,
`.flatMap`, `.andThen`, `.mapErr`, `.orElse`, `.filter`, `.fold`, and
`.toOption`. `map` / `filter` / `fold` / `flatMap` / `orElse` are the
same clean names `std.option` and `std.list` use; under co-import
prefer the method form, which dispatches by receiver type:

```klassic
import std.result.{ok, err, andThen, fold}

println(andThen(ok(4), (x) => ok(x * 2)).unwrapOr(0))     // 8
println(fold(err("boom"), (x) => "ok", (m) => "err " + m)) // err boom

println(ok(4).flatMap((x) => ok(x + 10)).unwrapOr(0))     // 14
println(err("e").orElse((m) => ok(7)).unwrapOr(0))        // 7
println(ok(3).toOption().getOrElse(0))                    // 3
```

The type itself is declared in the prelude, so `Ok` and `Err` need no
import:

```klassic
enum Result<a, e> {
  case Ok(value: a)
  case Err(message: e)
}
```

Direct pattern matching is also available:

```klassic
val answer: Result<Int, String> = Ok(42)
val message = answer match {
  case Ok(v)  => "got " + toString(v)
  case Err(m) => "error: " + m
}
```

## std.map / std.set

Method-style helpers on `Map<k, v>` and `Set<a>`. The members are
extension methods, so they become available through dot syntax once
the stdlib bundle is loaded — no explicit import required.

```klassic
import std.map
import std.set

val users = %["alice": 1, "bob": 2]
println(users.containsKey("alice"))           // true
println(users.get("bob"))                     // 2
println(users.getOrElse("missing", 0))        // 0
println(users.sizeOf())                       // 2

val tags = %("rust", "klassic")
println(tags.containsElement("rust"))          // true
println(tags.sizeOf())                         // 2
```

`getOrElse(key, fallback)` is a small convenience on top of the
builtin — the underlying `Map#get` returns the raw value (or fails).
`sizeOf()` and `isEmptyMap()` / `isEmptySet()` avoid name clashes
with the top-level `size` / `isEmpty` builtins.

`std.map` also adds the immutable transforms `mapValues(f)`,
`filterValues(p)`, `filterKeys(p)`, and `merge(other)` (right-hand
entries win on a key clash). They build on the `Map#put` /
`Map#fromLists` builtins, which return
fresh maps rather than mutating:

```klassic
import std.map

val prices = %["apple": 100, "pear": 150]
println(prices.put("kiwi", 80).getOrElse("kiwi", 0))    // 80
println(prices.mapValues((v) => v - 10).getOrElse("apple", 0)) // 90
println((%["a": 1]).merge(%["a": 9, "b": 2]).getOrElse("a", 0)) // 9

val m = %["a": 1, "b": 2, "c": 3]
println(m.filterKeys((k) => k != "b").containsKey("b")) // false
println(m.filterKeys((k) => k != "b").containsKey("a")) // true
```

These `Map#put`-based transforms (`mapValues` / `filterValues` /
`filterKeys` / `merge` / `mapKeys`) work in native builds alike.

Sets carry the algebra builtins `Set#union` / `Set#intersect` /
`Set#subtract` (plus `Set#add` / `Set#remove` / `Set#fromList` /
`Set#toList` / `Set#empty`), each with a dot-callable twin:

```klassic
val a = %(1, 2, 3)
val b = %(3, 4, 5)
println(a.union(b).toList())       // [1, 2, 3, 4, 5]
println(a.intersect(b).toList())   // [3]
println(a.subtract(b).toList())    // [1, 2]
```

Both have the names lists have, too: `foreach`, `filter`, and for sets `map`
and `foldLeft(init, f)`. The function for a map takes the key and the value:

```klassic
import std.map
import std.set

val stock = %["pen": 3, "book": 7]
stock.foreach((name, n) => println("#{name}: #{n}"))   // pen: 3, then book: 7
println(stock.filter((name, n) => n > 5))              // %[book: 7]
println(%(1, 2, 3).map((x) => x * x).toList())         // [1, 4, 9]
println(%(1, 2, 3).foldLeft(10, (acc, x) => acc + x))  // 16
```

`m.pairs()` lists the entries as tuples, which patterns take apart, and
`xs.toMap()` makes a map of a list of tuples; of two with the same key the
later one counts:

```klassic
import std.list
import std.map

val stock = %["pen": 3, "book": 7]
println(stock.pairs().sortBy(((name, n)) => -n))       // [(book, 7), (pen, 3)]
println(stock.pairs().map(((k, v)) => (v, k)).toMap()) // %[3: pen, 7: book]
```

For traversal and reshaping, `std.map` adds `toPairs(m)` (alias
`entries(m)`) to materialise the entries as `MapEntry` records --
read them with `.key` and `.value` -- in insertion order, `fold(m, init, f)` (alias `foldMap`) to fold over
all entries with `f(acc, key, value)`, and `mapKeys(m, g)` to rewrite
every key. The method twins are `.toPairs()` / `.entries()`,
`.mapKeys(g)`, and `.foldMap(init, f)`:

```klassic
import std.map.{toPairs, fold, mapKeys}

val m = %["a": 1, "b": 2, "c": 3]
println(toPairs(m))                              // [MapEntry { key = a; value = 1 }, ...]
println(head(toPairs(m)).value)                  // 1
println(fold(m, 0, (acc, k, v) => acc + v))      // 6
println(mapKeys(m, (k) => k + "!").keys())       // [a!, b!, c!]
println(m.foldMap(0, (acc, k, v) => acc + v))     // 6
```

`std.set` mirrors this with `setMap(s, f)`, `setFilter(s, p)`, and
`setFold(s, init, f)`, each with a method twin (`.setMap` / `.setFilter`
and `.setFold(init, f)`):

```klassic
import std.set.{setMap, setFilter, setFold}

val s = %(1, 2, 3, 4)
println(setMap(s, (x) => x * 10).toList())       // [10, 20, 30, 40]
println(setFilter(s, (x) => x > 2).toList())     // [3, 4]
println(setFold(s, 0, (acc, x) => acc + x))      // 10
println(s.setFold(0, (acc, x) => acc + x))        // 10
```

## std.sorted

Maps and sets that keep their items in order. Like `Map` and `Set` they never
change: `put`, `add` and `remove` answer a new one. Each of these, and looking
something up by its key or its place, takes a few steps even among millions of
items.

```kl
import std.sorted

val prices: SortedMap<Int, String> = sortedMap().putAll([(300, "cup"), (100, "pen"), (900, "bag")])
println(prices.keys())             // [100, 300, 900]
println(prices.first())            // (100, pen)
println(prices.floor(500))         // (300, cup)
println(prices.between(100, 900))  // [(100, pen), (300, cup)]

val names = sortedSetBy((x: String, y: String) => length(x) < length(y)).addAll(["Penelope" "Al" "Mia"])
println(names.toList())            // [Al, Mia, Penelope]
```

`sortedMap()` and `sortedSet()` order by `<`; `sortedMapBy(before)` and
`sortedSetBy(before)` by a function of yours that says whether one key comes
before another. Two keys of which neither comes first are the same key.

| Member of a map | Meaning |
| --- | --- |
| `put(k, v)`, `putAll(pairs)`, `remove(k)` | A map with that change. |
| `get(k)`, `getOrElse(k, other)`, `containsKey(k)` | Look a key up; `get` answers null without one. |
| `keys()`, `values()`, `pairs()`, `foreach((k, v) => ...)` | All of it, in order. |
| `first()`, `last()`, `at(i)` | A pair by its place, or null. |
| `floor(k)`, `ceiling(k)` | The last pair up to `k`, the first one from `k` on, or null. |
| `rank(k)` | How many keys come before `k`. |
| `between(from, to)` | The pairs from `from` up to, not including, `to`. |
| `mapValues(f)`, `filter((k, v) => ...)`, `size()`, `isEmpty()` | As for `Map`. |

A set has `add`, `addAll`, `remove`, `contains` and `toList`, and the rest with
items in place of pairs.

## std.queue

Containers that change in place. A `Deque` takes and gives items at both ends;
a `PriorityQueue` always gives the item that comes first in its order.

```kl
import std.queue

val line: Deque<String> = deque()
line.pushLast("b")
line.pushLast("c")
line.pushFirst("a")
println(line.popFirst())   // a
println(line.popLast())    // c
println(line.size())       // 1

record Job { name: String; urgency: Int }
val jobs = priorityQueueBy((job: Job) => -job.urgency)
jobs.push(Job { name = "tidy"; urgency = 1 })
jobs.push(Job { name = "save"; urgency = 9 })
val next = jobs.pop()
if(next != null) println(next.name)   // save
```

`popFirst`, `popLast`, `pop`, `first` and `last` answer null when nothing is
there. `line.at(i)` reads any place of a `Deque` at once. `priorityQueue()`
gives the smallest item first, `priorityQueueBy(key)` the one with the smallest
key, and `priorityQueueWith((x, y) => ...)` the one that is to come before the
others. For passing values between threads, use a
channel of [`std.concurrent`](../native/concurrency.md).

## std.cache

Values that are kept so that they need not be made again: as many as fit, and
each only for a while if you say so. When a cache is full, the entry that was
used longest ago goes.

```kl
import std.cache.{cache}

val squares: Cache<Int, Int> = cache(1000, keepFor = 60000L)
val slowSquare = (n: Int) => {
  println("computing #{n}")
  n * n
}
println(squares.getOrPut(12, () => slowSquare(12)))   // computing 12, then 144
println(squares.getOrPut(12, () => slowSquare(12)))   // 144
println(squares.get(13))                              // null
```

`keepFor` is in milliseconds, counted from when a value was put in; without it
values stay until there is no room. `put(key, value)`, `remove(key)`, `clear()` and
`size()` do what their names say; `hits()` and `misses()` tell how often a value was found.

Several threads can use one cache. If they ask `getOrPut` for the same key at
the same time, one of them makes the value and the others wait for it, while
other keys go on. If making it fails, so does `getOrPut`, and nothing is kept.

## std.msgpack

[MessagePack](https://msgpack.org) says what JSON says in fewer bytes. Values are
written and read by the rules of [`std.json`](#stdjson):

```klassic
import std.msgpack

record Point { x: Int; y: Int; name: String? }

val bytes = encodeMsgpack([Point { x = 1; y = 2; name = "a" }, Point { x = 300; y = -4; name = null }])
println(bytes.size())    // 30
val points: List<Point> = decodeMsgpack(bytes)
println(points[1].x)     // 300
```

`msgpackToJson` and `jsonToMsgpack` do the same with a `Json`. JSON has fewer kinds of
values, so bytes of the kind `bin` are read as a text in base64, and times as one
like `"2026-01-31T12:00:00Z"`. Other extensions are an error.

## std.protobuf

Protocol Buffers, the messages of gRPC and of many services. There is no code to
generate: the program reads the `.proto` file, and messages become records with
the same members.

```kl
import std.protobuf

record Person { name: String; id: Int; emails: List<String>; phone: String? }

val schema = parseProto("""
syntax = "proto3";
message Person {
  string name = 1;
  int32 id = 2;
  repeated string emails = 3;
  optional string phone = 4;
}
""")

val bytes = encodeProto(schema, "Person", Person { name = "Mika"; id = 7; emails = ["m@k.org"]; phone = null })
println(bytes.size())   // 17
val person: Person = decodeProto(schema, "Person", bytes)
println(person.name)    // Mika
```

`readProto(path)` reads a file and what it imports, from the directory of the file
or from the `roots` you give; `parseProto(text, imports)` takes the texts, for
example from `FileInput#embedded`. Files of `proto2`, `proto3` and the editions are
understood, but for groups and extensions.

The members have the names and forms of the JSON of Protocol Buffers:

| In the file | In the program |
| --- | --- |
| `first_name` | `firstName`; when writing, `first_name` too |
| `optional`, a member of a `oneof`, a message | a type that may be null, as `String?` |
| `repeated`, `map<string, T>` | `List<T>`, `Map<String, T>` |
| `enum` | an `enum` with cases of the same names, or a `String` |
| `bytes` | a `String` in base64 |
| `uint64`, `fixed64` | a `Long`; what is larger is a text |
| `Timestamp`, `Duration` | texts like `"2026-01-31T12:00:00Z"` and `"1.5s"` |
| `Struct`, `Value`, `ListValue` | `Json` |
| `Int64Value`, `StringValue` and so on | the value, which may be null |

A field that a message does not say has the value the format gives it, 0 or an
empty text. Fields that the schema does not know are left out.

`protoToJson` and `jsonToProto` do the same with a value of
[`std.json`](#stdjson) in place of a record. `schema.services` lists the calls that
the services of a file offer; [`std.grpc`](network.md#calls-with-grpc) makes and
answers such calls.

## std.dir

```klassic
import std.dir.{current, home, temp, isDirectory, list}

println(current())            // current working directory
println(home())               // user's home directory
println(isDirectory(temp()))  // true
println(list(temp()))         // names of what is in it
```

`mkdir`, `mkdirs`, `delete` (an empty directory), `copy` and `move` do what
their names say.

`glob` finds files by a pattern, `walk` lists everything below a directory:

```klassic
import std.dir.{glob, walk, fitsPattern}

foreach(path in glob("src/**/*.kl")) println(path)
val all = walk(".", (directory) => !directory.endsWith("/.git"))
println(fitsPattern("src/a/b.kl", "src/**/*.kl"))   // true
```

`*` stands for any characters of one name, `?` for one, `[a-z]` for one of these,
`[!a-z]` for one of the others, and a part `**` for any number of directories.
The function given to `walk` says which directories to look into. Neither
follows a symbolic link found by `**` or on the way down.

`deleteTree(path)` deletes a directory with all that is in it. It deletes
symbolic links, not what they lead to.

`watch` calls a function whenever something below a directory has changed, until the
function answers `false`:

```klassic,norun
import std.dir

watch("src", (changes) => {
  foreach(change in changes) change match {
    case Created(path) => println("new: #{path}")
    case Changed(path) => println("changed: #{path}")
    case Deleted(path) => println("gone: #{path}")
  }
  true
})
```

It looks every half second, or as often as `every` says in milliseconds, by the times and
sizes of the files. For large trees, keep it out of what does not matter with `enter`,
as for `walk`.

## std.process

Wraps `Process#exit`, `CommandLine#args`, and the StandardInput
helpers under one module-qualified namespace.

```klassic,norun
import std.process.{args, stdinAll, exitWith}

val files = args()            // CommandLine#args()
val text  = stdinAll()        // stdin contents
if(isEmpty(files)) exitWith(1)
```

For incremental input on native targets, keep one `val input = stdinReader()`
per process. The reader buffers up to 16 KiB from the same stream as
`StandardInput#all()`. Switching to other readers or batch calls can skip
buffered bytes.

- `input.readLine(maxBytes = 1048576)` returns `Some(text)` for each UTF-8
  line, including `Some("")` for an empty line. It removes LF or CRLF,
  returns a final unterminated line and then returns `None`. The byte limit
  excludes the line ending and can be zero. Invalid UTF-8 and oversized lines
  fail after consuming the line. Use `attempt` from `std.result` to continue.
- `input.readSome(maxBytes = 16384)` returns `Array<Byte>` with up to the
  positive limit, empty only at EOF. It waits for available bytes and can
  split a UTF-8 character. Both operations consume the same buffer in order.

`startProcess(program, arguments, joinErrors = false)` starts a program and goes
on beside it, where `Process#run` waits for its end. It fails if the program
cannot be started. What the program writes to its error stream goes where this
program's own does, or with `joinErrors` among its output.

```klassic,norun
import std.process.{startProcess}

val bc = startProcess("bc")
bc.writeLine("6 * 7")
println(bc.readLine())        // Some(42)
bc.writeLine("2 ^ 100")
println(bc.readLine())        // Some(1267650600228229401496703205376)
println(bc.wait())            // 0
```

It begins in `directory`, if one is given, and has the variables of `environment`
beside those of this program, or no others with `inheritEnvironment = false`:

```klassic,norun
import std.process.{startProcess}

println(startProcess("git", ["log", "-1"], directory = "/srv/shop", environment = %["TZ": "UTC"]).readAll())
```

| Method | |
| --- | --- |
| `write(text)`, `writeLine(text)` | Send text to its input. Fails if the program no longer reads. |
| `closeInput()` | The program finds the end of its input. |
| `readLine()` | Wait for the next line of output: `Some(line)`, or `None` at the end. |
| `readSome()` | Wait for some output, however it is divided; `""` at the end. |
| `readAll()` | All the output that is left. |
| `exchange(text)` | Send `text` as all of its input and answer all of its output, however long both are. |
| `wait()` | Close the input, wait for the end and answer the exit code; -1 if a signal ended it. |
| `waitWithin(millis)` | The same for a limited time: `Some(code)`, or `None` if it still runs. |
| `isRunning()` | Whether it still runs. |
| `terminate()` | Ask it to end (SIGTERM). Windows has no such request and ends it. |
| `kill()` | End it at once. |
| `close()` | Give up both pipes, for a program whose output is not read to its end. |

A pipe holds little. A program that writes more waits until somebody reads, so
read its output before `wait()`, and use `exchange` for long texts. Many
programs keep their output back until they have a lot of it or end, unless they
write to a terminal; such a program needs an option of its own to answer line by
line. A program that is started does not end with this one.

## std.signal

A program is asked to end by Ctrl-C, by `kill` or a service manager (SIGINT and
SIGTERM), and on Windows by Ctrl-C, Ctrl-Break or closing its console. It then
ends at once, unless it has called `stopSignal()`: from there on the first
request is only noted, so that the program can finish what it has begun. The
second one ends it.

```klassic,norun
import std.signal.{stopSignal}

val stop = stopSignal()
while(!stop.waitWithin(1000L)) {
  println("working")          // once a second
}
println("closing files")
```

`wait()` waits for the request, `waitWithin(millis)` for a limited time and
answers whether it has come, and `isRequested()` answers at once. Any number of
threads may wait. When its console is closed, Windows gives a program a few
seconds.

## std.env

Wraps the existing `Environment#*` builtins with shorter
module-qualified names.

```klassic
import std.env.{get, exists, vars, getOrElse}

println(getOrElse("HOME", "/unknown"))   // env var or fallback
println(exists("DEBUG"))                  // Boolean
```

`get(name)` is equivalent to `Environment#get(name)` — it throws a
runtime error when the variable is not set; use `getOrElse` when a
fallback is needed. `exists` mirrors `Environment#exists`, `vars()`
mirrors `Environment#vars()`, and `getOrElse(name, fallback)` returns
the env var's value when present, otherwise the supplied fallback.

## std.file

A file as a whole:

```klassic
import std.file.{readAll, writeLines, exists}

if(exists("config.txt")) {
  println(readAll("config.txt"))
}
writeLines("out.txt", ["hello", "world"])
```

`readLines`, `write`, `append` and `delete` belong to these. `rename(from, to)`
gives a file another name, replacing one that is there.
`replaceFile(path, text)` writes so that the file holds either the old text or
the new one, even if the power fails in between.

Piece by piece, for files that are large or stay open:

```klassic
import std.file.{createFile, eachLine, openFile, withFile}

withFile(createFile("log.txt"), (f) => {
  f.writeLine("first")
  f.writeLine("second")
})
eachLine("log.txt", (line) => println(line))
withFile(openFile("log.txt"), (f) => {
  f.seek(6L)
  println(f.readLine())   // second
})
```

`openFile` reads, `createFile` writes a new or emptied file, `appendFile` writes
at the end, and `updateFile` reads and writes anywhere. `withFile` closes the
file when the callback finishes. You can also use a [`using` block](../tour/cleanup.md)
such as `using (val f = openFile(path)) { f.readAll() }`. Both forms close
the file on error too. A local `auto f = openFile(path)` releases the file
at the end of the enclosing block. For manual ownership, call `dispose(f)` to
flush pending writes and release the file.

| Method | |
|---|---|
| `readLine()` | the next line, `null` at the end |
| `readSome()`, `readAll()` | up to 64 KiB, everything that is left; `""` at the end |
| `write(text)`, `writeLine(text)` | gathered and handed over in larger pieces |
| `flush()`, `sync()` | hand over now; also wait until it is on the disk |
| `position()`, `seek(n)`, `size()`, `truncate(n)` | in bytes |
| `lock()`, `tryLock()`, `unlock()` | among programs that ask the same way |

What the system knows about a file:

```klassic
import std.file.{fileInfo, setPermissions, write}

write("run.sh", "#!/bin/sh\n")
val about = fileInfo("run.sh")
if(about != null) {
  println(about.size)          // bytes
  println(about.modified)      // milliseconds since 1970, as in std.time
  println(about.permissions)   // rw-r--r--
}
setPermissions("run.sh", "rwxr-xr-x")
```

`fileInfo` answers `null` if there is no such file. The record also holds
`isFile`, `isDirectory` and `isLink`; `fileInfo(path, followLinks = false)`
describes a symbolic link itself. `setModified(path, millis)` sets the time. On
Windows the only permission that can be missing is the one to write.

`temporaryFile()` and `temporaryDirectory()` make one with an unused name, which
only the present user can read, and answer its path:
`temporaryFile("report-", ".csv")`. They stay until the program deletes them.

### Files in the program

A file can become part of the executable, so that only that has to be copied:

```klassic,norun
val page = FileInput#embedded("page.html")          // the content, as `FileInput#all` gives it
val pictures = Dir#embedded("pictures")             // a map: "logo.png", "icons/left.png", ...
```

The files are read when the program is built. Their path is written as a literal and
leads from the directory of the source, also of a module or a package, to something in it
or below it. `Dir#embedded` takes all files of the directory and those below, except what begins with
a dot. Keep the result in a `val`: each use of `FileInput#embedded` makes a new string.
`embedded` of a [router](./network.md) serves such a map.

## std.font

Shape one line of text into editable vector contours without creating a
window. On Linux install PangoCairo and a font such as DejaVu Sans. Windows
uses GDI and macOS uses Core Text.

```klassic,norun
import std.font
val run = textOutline("Aあ", 48.0, family = "Arial", weight = 700, x = 12.0, baseline = 60.0)
println(run.family)
println(run.advance)
```

The `size` is the em size in drawing units, greater than zero and at most
16384. The default family is the system sans-serif face. Weight ranges
from 100 to 900 (default 400). Style is `"normal"` or `"italic"`. The font
system can substitute an available face. The result reports the resolved
primary family, including when the requested one is unavailable.

`TextOutline.commands` is an array of `OutlineMove(x, y)`, `OutlineLine(x, y)`,
`OutlineQuad(cx, cy, x, y)`, `OutlineCubic(cx1, cy1, cx2, cy2, x, y)` and
`OutlineClose`. All coordinates are absolute. The origin defaults to (0, 0)
at the baseline, and y increases down the page. Fill the contours together
to preserve holes. Changing `x` or `baseline` does not change `advance`,
`ascent`, `descent` or `leading`. Ascent and descent are positive distances.
Leading is zero where the backend reports no separate line gap.

The system shapes the whole line, so several characters may share a glyph
and fallback glyphs can use a different family. A missing glyph may become
a substitution mark. Spaces and glyphs without vector outlines can advance
the pen without adding commands. Exact shapes and metrics depend on installed
fonts and the platform. The input is limited to 8192 UTF-8 bytes and the
family to 1024 bytes (31 UTF-16 units on Windows). Split lines before calling
and omit embedded zero bytes. Invalid arguments and native failures raise
errors that can be handled with `attempt`.

## std.windows

These functions return a [`Result`](#recovering-from-errors). An `Err`
contains a message, including when the program runs outside Windows. Folder
lookups use the current user's shell settings, including redirected folders.
They do not create missing directories.

| Function | Value in `Ok` |
| --- | --- |
| `localAppData()` | The local application data directory |
| `desktopFolder()` | The user's Desktop directory |
| `programsFolder()` | The user's Programs directory in the Start menu |
| `availableSpace(directory)` | Bytes available to this user as a `Long`, taking quotas into account |
| `shortcutBytes(target, workingDirectory)` | The contents of a Windows Shell shortcut as an `Array<Byte>` |
| `inspectShortcut(bytes)` | A `ShellShortcut` with `target` and `workingDirectory` strings |

For an installation into a new directory, check the space in an existing
parent on the same volume. A missing directory returns `Err`. A full volume
can return `Ok(0L)`.

```kl
import std.windows

localAppData() match {
  case Ok(path) => println(availableSpace(path))
  case Err(message) => println(message)
}
```

Give `shortcutBytes` two absolute Windows paths, each shorter than 260 UTF-16
code units. The result stays in memory. For example, this inspects the
target and working directory without writing a file or launching a program.

```kl
import std.windows

shortcutBytes("C:/Tools/My App/app.exe", "C:/Tools/My App") match {
  case Ok(bytes) => println(inspectShortcut(bytes))
  case Err(message) => println(message)
}
```

For an existing `.lnk` file, use `inspectShortcut(readBytes(path))` with
[`std.bytes`](#stdbytes). The shell may expand short filenames. The working
directory can be empty. Inspection reads the stored paths without searching
for a moved target. It does not check arguments or establish that the file
is safe to launch or replace. `writeBytes` overwrites an existing file.

## std.bytes

Files, streams and network formats that are not text. Bytes are an
`Array<Byte>`, so everything [arrays](../tour/collections.md#arrays) can do
works on them.

| Member | Behaviour |
| --- | --- |
| `readBytes(path)`, `writeBytes(path, bytes)`, `appendBytes(path, bytes)` | Whole files |
| `stdinBytes()`, `printBytes(bytes)` | All of standard input; to standard output, with no line end |
| `text.toBytes()` | The UTF-8 encoding of a string |
| `bytes.toText()` | The string that UTF-8 bytes encode; a run-time error if they are not UTF-8 |
| `bytes.isText()` | Whether `toText` would succeed |
| `bytes.slice(start, end)` | A new array; `end` may be left out |
| `bytes.addAll(more)` | Append in place |

```kl
import std.bytes

writeBytes("pixel.bin", Array#fromList([255B 0B 127B]))
val bytes = readBytes("pixel.bin")
println(bytes[0])               // 255
println("あ".toBytes())         // [227, 129, 130]
println(bytes.isText())         // false
FileOutput#delete("pixel.bin")
```

## std.encoding

Bytes written as text: `toHex` / `fromHex`, `toBase64` / `fromBase64`, and
`toBase64Url`, which uses `-` and `_` and no padding. `fromBase64` reads both
kinds of Base64. Text that is not in the format is a run-time error, which
[`attempt`](#recovering-from-errors) receives.

```kl
import std.bytes
import std.encoding

println(toHex("Hi".toBytes()))              // 4869
println(toBase64("Hello".toBytes()))        // SGVsbG8=
println(fromBase64("SGVsbG8=").toText())    // Hello
```

`fromShiftJis(bytes)` and `toShiftJis(text)` use the same strict Windows
CP932 mapping on every host. The bundled table comes from the Python
`cp932` decoder and includes half-width kana, NEC and IBM extensions,
and user-defined characters.

```kl
import std.encoding.{fromShiftJis, toShiftJis}

println(fromShiftJis(Array#fromList([130B, 160B]))) // あ
println(toShiftJis("あ"))                          // [130, 160]
```

Invalid or truncated sequences report the zero-based offset of the first
byte of the sequence. Encoding reports the character index and the UTF-8
byte offset, both zero-based. Convert the whole text before opening a file
for writing. Use `attempt` to handle errors without writing partial output.

Encoding accepts only characters that decode back to the same Unicode
value. For example, `81 60` maps to `～` (U+FF5E). The similar `〜`
(U+301C) fails to encode. When multiple byte sequences decode to the
same character, encoding uses the lowest one. Both `87 9C` and `81 BE`
decode to `∪`, which encodes as `81 BE`. Keep the original bytes if exact
byte preservation matters.

## std.hash

Digests of bytes. `sha256` gives the 32 bytes and `sha256Hex` the same in
hexadecimal; `sha384` and `sha512` give longer ones, and `hmacSha256(key,
message)` one that only the holders of a key can compute. `crc32` is the checksum of zip and
PNG files, as a `Long`. `sha1` and `md5` are for protocols that ask for them; they no
longer protect against anybody.

```kl
import std.bytes
import std.hash

println(sha256Hex("abc".toBytes()))
// ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad
println(crc32("123456789".toBytes()))       // 3421780262
```

## std.uuid

```klassic
import std.uuid

println(length(uuid()))        // 36
println(parseUuid("{F81D4FAE-7DEC-41D0-A765-00A0C91E6BF6}"))
// f81d4fae-7dec-41d0-a765-00a0c91e6bf6
```

`uuid()` makes one of random bits (version 4), `timeUuid()` one that begins with the
time (version 7), so that they are sorted by age, which suits the keys of a database.
Both answer a text in lower case. `parseUuid(text)` answers it in that form, or null
if it is none; `uuidBytes` and `uuidOfBytes` go to its 16 bytes and back.

## std.password

Store what `hashPassword` makes of a password, never the password:

```klassic
import std.password

val stored = hashPassword("correct horse")   // $scrypt$ln=15,r=8,p=3$...
println(checkPassword("correct horse", stored))  // true
println(checkPassword("battery staple", stored)) // false
```

Each takes about a second and 32 MiB on purpose (scrypt), which makes trying out
passwords expensive for whoever steals the table. The settings stand in the text;
`isOldPassword(stored)` tells when later versions of Klassic use stronger ones.
`scrypt(password, salt, log, block, rounds, count)` makes a key of a password.

## std.jwt

Signed tokens (JSON Web Tokens), with which a service recognizes who it has let in:

```klassic
import std.jwt

record Claims { sub: String; admin: Boolean }

val key = sharedKey("a secret of at least 32 characters!!")
val token = signToken(Claims { sub = "ann"; admin = true }, key, seconds = 3600L)
val claims: Claims = readToken(token, key)
println(claims)  // Claims { sub = ann; admin = true }
```

- `readToken` fails, for `attempt` of `std.result` to receive, if the token was not
  signed with the key, has ended (`exp`) or not begun (`nbf`). With `issuer = "..."`
  and `audience = "..."` it compares `iss` and `aud` too.
- The key says which algorithm is meant; a token that names another one is refused.
  `sharedKey(secret)` is HS256. `signingKey(pem)` takes a secret key of RSA (RS256) or
  P-256 (ES256), and `verifyingKey(pem)` the public key or certificate, for services
  that only read tokens.
- Everybody can read what is in a token.

## std.cli

Describe what a program accepts, and `parse` reads it:

```klassic
import std.cli.{command}

val app = command("resize", "Make pictures smaller.", version = "1.0")
  .flag("verbose", "v", "Say what happens")
  .option("width", "w", "The new width", value = "PIXELS", default = "800", kind = "integer")
  .option("format", help = "What to write", choices = ["png", "jpeg"], required = true)
  .arguments("picture", "What to read", atLeast = 1)

val given = app.parse(["--format=png", "-vw640", "a.png", "b.png"])
println(given.integer("width"))   // 640
println(given.has("verbose"))     // true
println(given.all("picture"))     // [a.png, b.png]
```

`parse()` without arguments reads those of the program, `CommandLine#args()`:
what follows the file in `klassic file.kl <args>`. It answers `--help` and
`--version` by itself. A mistake is told on standard error with exit code 2:

```text
resize: there is no option `--widht`. Did you mean `--width`?
Try `resize --help`.
```

`--width 640`, `--width=640`, `-w 640` and `-w640` are the same, `-vx` is `-v -x`,
and behind `--` everything is an argument. `argument(name)` takes one,
`arguments(name)` as many as there are. An option given several times keeps all
its values in `all(name)`; `text(name)`, `integer(name)` and `number(name)` answer
the last, `find(name)` a `String?`, `count(name)` how often a flag was given.

Commands inside a command say what they do, and `run` calls it:

```klassic
import std.cli.{command}

val app = command("notes")
  .flag("quiet", "q", "Say nothing")
  .subcommand(command("add", "Add a note")
    .argument("text")
    .does((given) => println("added #{given.text("text")}")))
  .subcommand(command("list", "Show all notes")
    .does((given) => println("nothing yet")))

app.run(["add", "milk"])   // added milk
```

`helpText()` answers the text of `--help`, and `read(args)` what `parse` would do,
as a value of `CliOutcome`, without printing or ending the program.

For a script, three functions on the list of arguments can be enough:

```klassic
import std.cli.{flag, option, positionals}

val args = CommandLine#args()
val verbose = flag(args, "--verbose")        // Boolean
val output  = option(args, "--out")          // the word behind it, or null
val files   = positionals(args)              // all that do not start with --
```

## std.test

Checks for [`@test` functions](../getting-started/checking-and-testing.md) and
scripts. These end the test, or the program, with an error if they do not hold:

| Function | Meaning |
| --- | --- |
| `assertEquals(a, b)` | The values are equal. Of texts with several lines the message has only what differs. |
| `assertNotEquals(a, b)` | They are not. |
| `assertNear(a, b, within = 1.0e-9)` | Two `Double`s are near to each other. |
| `assertFails(() => ...)` | The function stops with a run-time error. The answer is its message. |

```klassic
import std.test

assertEquals([3, 1].size(), 2)
assertNear(0.1 + 0.2, 0.3)
println(assertFails(() => %["a": 1]["b"]))   // the map does not have the key "b"
```

Others report on the console and go on:

```klassic
import std.test.{expectTrue, expectEqualsInt, expectEqualsString}

expectTrue("simple", true)
expectEqualsInt("math",   6,        1 + 2 + 3)
expectEqualsString("name", "hello", "hel" + "lo")
```

A passing check prints `[ OK ] <name>` on stdout; a failing one
prints `[FAIL] <name>: <reason>` on stderr without aborting, so a
script can run a whole suite and aggregate results.

## std.template

Texts with places to fill in, such as web pages, mails or configuration files. The
language is [Mustache](https://mustache.github.io/mustache.5.html), which most other
programming languages know as well:

```klassic
import std.template

record Item { name: String; price: Double }
record Order { customer: String; items: List<Item> }

val mail = template("""
Dear {{customer}},
{{#items}}
- {{name}}: {{price}} EUR
{{/items}}
{{^items}}
Your cart is empty.
{{/items}}
""", html = false)
print(mail.render(Order { customer = "Ann"; items = [Item { name = "Tea"; price = 4.5 }] }))
```

`render` takes a record, a map or whatever else `encode` of [`std.json`](#stdjson)
takes.

| In the template | |
|--------|--------|
| `{{name}}`, `{{owner.name}}` | a value, escaped for HTML unless the template has `html = false` |
| `{{{name}}}` or `{{&name}}` | a value as it is |
| `{{#items}}...{{/items}}` | once for each item of a list, whose fields can be used inside; `{{.}}` is the item itself. For other values once, if there is one: `null`, `false`, `""` and an empty list are none |
| `{{^items}}...{{/items}}` | only if there is none |
| `{{>name}}` | another template |
| `{{<layout}}{{$body}}...{{/body}}{{/layout}}` | another template, in which `{{$body}}...{{/body}}` is replaced |
| `{{! ... }}` | nothing, a comment |

The other templates come as a map from names to texts: `template(text, others)`. A
mistake in a template is a run-time error with its line, which `template` finds at
once. A name that the values do not have shows nothing; with `strict = true` it is an
error.

Make a template once and render it often, also from several threads.

## std.diff

What changed between two texts or two lists:

```klassic
import std.diff

println(changes([1, 2, 3], [1, 3, 4]))   // [Same(1), Removed(2), Same(3), Added(4)]
val patch = unifiedDiff("one\ntwo\n", "one\n2\n", "old.txt", "new.txt")
print(patch)
println(applyDiff("one\ntwo\n", patch) == "one\n2\n")   // true
println(closest("instal", ["build", "install"]))         // install
```

`unifiedDiff(before, after, from, to, context = 3)` writes what `diff -u` does, for
`patch` and `git apply`, and `""` for equal texts. `applyDiff(text, patch)` makes the
changes of such a text for one file, also where lines were added before them, and is a
run-time error where they do not fit. There are always as few changes as possible;
two texts of tens of thousands of lines with the same lines in quite another order can
take seconds. `editDistance(a, b)` counts the characters that differ, and `closest(word,
choices)` answers the choice most like a word, or `null`.

## std.unicode

Text in all the scripts of the world. A `String` is made of code points, and what a
reader sees as one letter can be several of them, or the same letter be written in two
ways:

```klassic
import std.unicode

println("\u00e9" == "e\u0301")                    // false, though both are shown as é
println(nfc("\u00e9") == nfc("e\u0301"))          // true
println(upperCase("straße"))                      // STRASSE
println(equalsIgnoringCase("STRASSE", "straße"))  // true
println(withoutMarks("Crème brûlée"))             // Creme brulee
println(size(graphemes("e\u0301🇯🇵")))              // 2
println(displayWidth("日本語 abc"))                // 10
```

| Function | |
|--------|--------|
| `nfc(s)`, `nfd(s)` | the same text with letters and their marks as one code point, or as several. Bring texts into one of these forms before you compare them; `nfc` is the usual one |
| `nfkc(s)`, `nfkd(s)` | the same, and what only looks different becomes equal: wide letters, ligatures, small digits. For searching |
| `upperCase(s)`, `lowerCase(s)`, `titleCase(s)` | of all scripts. `toUpperCase` and `toLowerCase` are quicker and change only A to Z |
| `foldCase(s)`, `equalsIgnoringCase(a, b)` | for comparing without regard to capital and small letters |
| `withoutMarks(s)` | without accents and other marks |
| `graphemes(s)` | the characters as readers see them |
| `isLetters(s)`, `isDigits(s)`, `isSpaces(s)` | whether there is nothing else in it, and something at all |
| `displayWidth(s)` | terminal columns. Wide CJK characters and emoji take two. A halfwidth kana and its spacing voicing mark form one grapheme occupying two cells |
| `cutToWidth(s, width, ending = "...")`, `padToWidth(s, width)`, `padStartToWidth(s, width)` | text for a column |
| `wrapText(s, width)` | in lines of at most `width` columns |
| `codePoints(s)`, `textOfCodePoints(codes)` | the numbers, as an `Array<Int>`, and back |

The special rules of Turkish and Lithuanian for capital letters are not applied. The
tables are those of Unicode 18.

## std.terminal

For programs that somebody uses in a terminal:

```klassic
import std.terminal

print(table([["Tea", "4.50"], ["Coffee", "12.00"]], ["Name", "Price"]))
println(green("done") + ", " + bold("2") + " rows")
```

```text
Name    Price
------  -----
Tea      4.50
Coffee  12.00
done, 2 rows
```

- **Colors**: `red`, `green`, `yellow`, `blue`, `magenta`, `cyan`, `gray`, `onRed`,
  `onGreen`, `onYellow`, `onBlue`, `colored(text, red, green, blue)`, and `bold`, `dim`,
  `italic`, `underline`, `strikethrough`, `inverse`. The text stays plain where the output
  goes to a file or another program, or the variable `NO_COLOR` is set; `FORCE_COLOR`
  asks for colors there, too, and `useColors(on)` decides it in the program.
  `withoutStyles(text)` takes them out again.
- **Tables**: `table(rows, header, borders = false)` answers text. Columns of numbers
  stand to the right.
- **Progress**: `eachWithProgress(items, (item) => ..., "copying")` shows how far it is
  and how long the rest takes. Or `val p = progress(total, label)`, then
  `p.advance(steps, text)`, `p.say(message)` and `p.finish()`; a total of `0L` is for
  when nobody knows it. This goes to the errors, and only if they are shown in a terminal.
- **Questions**: `ask("Name? ")` answers a line or, at the end of the input, `null`;
  `askHidden("Password? ")` does not show what is typed; `confirm("Delete it?")` wants yes
  or no.
- **Keys**: `readKey()` waits for one key: `"a"`, `"enter"`, `"up"`, `"escape"`,
  `"ctrl-a"`, `"f1"` and so on. `eachKey((key) => ...)` goes on until the function answers
  false.
- `withRawTerminal(() => ...)` delivers editing keys such as Ctrl-C and Ctrl-S to
  the application and restores the console modes when the block ends, including on
  failure. Use `eachKey` inside. On Windows this also enables VT output. On a Unix
  terminal, if the application enables bracketed paste (ESC [ ? 2004 h), a paste
  arrives as one key beginning with `"paste:"`, followed by its literal text. Turn
  bracketed paste off with ESC [ ? 2004 l in a cleanup clause.
- `terminalColumns()`, `terminalRows()`, `isTerminal()`, `isErrorTerminal()`,
  `isInputTerminal()`.

## std.property

Tests with values made at random. `forAll` calls a function a hundred times with a
`v` that it takes values from, and looks for a case in which it fails:

```klassic,norun
import std.list
import std.property

@test
def reversing(): Unit = forAll((v) => {
  val xs = v.list(() => v.int())
  assert(reverse(xs) == xs)
})
```

```text
  FAIL  reversing
        fails after 5 runs with
          [0, 1]
        (for the same values again: seed = 411793491L)
        reverse_test.kl:7:3: reversing: assertion failed
```

The values that failed first may have been a list of twenty long numbers. They are
made simpler for as long as the test still fails, so what is shown is about the
smallest example there is. `forAll(..., seed = 411793491L)` takes the same values
again; without a seed they are others each time. `runs = 1000` tries more.

- `v.int()`, `v.long()`, `v.double()` take limits: `v.int(1, 6)`. The limits
  themselves come up often, as do small numbers. `v.boolean()`, `v.byte()`.
- `v.text()` has line ends, emoji and other characters that programs often get
  wrong; `v.textOf("abc", least = 1, most = 8)` only those of its alphabet.
- `v.list(() => ..., least = 0, most = 30)`; `v.oneOf([...])`.
- `v.made(() => User { name = v.text(); age = v.int(0, 120) })` makes a value of your own type and
  shows it as one. It becomes simpler without any code for that.
- `v.require(a != b)` skips values that do not fit the test.

Good things to test this way: that reading gives back what was written, that a quick
way and a simple way agree, that an order or a sum holds whatever comes in.

## std.statistics

What many numbers have in common. The values are a `List<Double>`:

```klassic
import std.statistics

val waits = [2.5, 3.25, 5.5, 11.25, 11.75, 5.5]
println(mean(waits))             // 6.625
println(median(waits))           // 5.5
println(quantile(waits, 0.9))    // 11.5: nine in ten are not above it
println(summary(waits).deviation > 3.96)   // true
val line = linearFit([1.0, 2.0, 3.0], [5.0, 7.0, 9.0])
println(line.at(10.0))           // 23.0
```

| Function | |
|--------|--------|
| `total(xs)`, `mean(xs)` | the sum without the errors that adding up one by one makes, and the average |
| `median(xs)`, `quantile(xs, part)` | the middle value, and the one that `part` (0.0 to 1.0) of them are not above |
| `variance(xs)`, `standardDeviation(xs)` | how far values are from the mean, for a sample; `populationVariance(xs)` if there are no others |
| `modes(xs)` | the values that come up most often, of any type |
| `summary(xs)` | a record with `count`, `mean`, `deviation`, `least`, `quarter`, `median`, `threeQuarters`, `most` |
| `covariance(xs, ys)`, `correlation(xs, ys)` | how much two lists change together |
| `linearFit(xs, ys)` | the line nearest to the points: `slope`, `intercept`, `correlation`, and `at(x)` |
| `histogram(xs, bins = 10)` | how many values are in each of `bins` ranges: `from`, `to`, `count` |

Too few values for an answer are a run-time error. For values that are too many to
keep, `val r = running()` takes them one by one with `r.note(x)`, and answers
`r.count()`, `r.mean()`, `r.variance()`, `r.standardDeviation()`, `r.least()` and
`r.most()` at any time.

## std.benchmark

How long something takes:

```klassic,norun
import std.benchmark

val quick = benchmark("fib 20", () => fib(20))
val slow = benchmark("fib 25", () => fib(25))
println(slow.timesAsLong(quick))
def fib(n: Int): Int = if(n < 2) n else fib(n - 1) + fib(n - 2)
```

```text
fib 20                             44.0 us   +- 1.52%        22727 / s
fib 25                              490 us   +- 0.97%         2038 / s
11.147186147186147
```

A line has the time of one call, how far the samples are from it at most, and how many
calls there are in a second. `measure(name, f, samples = 11, millis = 100)` writes
nothing. Both answer a `Timing`, whose `middle`, `least` and `most` are nanoseconds.
To see where the time goes, use [`klassic profile`](../native/building.md).

## std.json

`encode` writes a value as JSON, and `decode` reads one. The types of the
program say what the document looks like; there is nothing else to write:

```klassic
import std.json

enum Role { case Admin
  case Guest }
record User { name: String; age: Int?; role: Role; tags: List<String> }

println(encode(User { name = "Ann"; age = 30; role = Admin; tags = ["a"] }))
// {"name":"Ann","age":30,"role":"Admin","tags":["a"]}

val user: User = decode("""{"name": "Bob", "role": "Guest", "tags": []}""")
println(user)                                    // User { name = Bob; age = null; role = Guest; tags = [] }
val counts: Map<String, Int> = decode("""{"x": 1}""")
println(counts)                                  // %[x: 1]
```

The place of a call has to say the type to `decode`: a `val` with a type, the
result of a function, or an argument. A document that does not fit is a run-time
error, which says where the mistake is and which `attempt` of `std.result`
receives:

```klassic
import std.json
import std.result.{attempt}

record Friend { name: String; age: Int }
def friends(text: String): List<Friend> = decode(text)

println(attempt(() => friends("""[{"name": "Bob", "age": "7"}]""")))
// Err($[0].age needs a whole number, not "7")
```

| Type | JSON |
| --- | --- |
| numbers, `String`, `Boolean` | a number that fits the type, a text, `true` or `false` |
| `List`, `Array`, `Set`, tuples of two or three | an array |
| `Map<String, T>` | an object |
| `T?`, `Option<T>` | `null` for nothing; in a record it can be left out |
| a record | an object with a member for each field; others are ignored; a field with a default value can be left out |
| an enum whose cases hold nothing | the name of the case |
| another enum | an object with the name of the case as `"type"`: `{"type":"Circle","radius":1.0}` |
| `Json` | anything, as it is |

A type with a part that is not in the table, such as a function, has no form in
JSON, and `encode` of it does not compile. For another form than the one above,
write an instance of the type class behind it. `place` goes to `jsonMismatch`,
which tells where the mistake is, and to `readJson` for the parts:

```klassic
import std.json

record Color { red: Int; green: Int; blue: Int }
instance JsonForm<Color> {
  def toJson(value: Color): Json = toJson([value.red, value.green, value.blue])
  def readJson(json: Json, place: List<String>): Color = {
    val parts: List<Int> = readJson(json, place)
    if(size(parts) == 3) Color { red = parts[0]; green = parts[1]; blue = parts[2] }
    else jsonMismatch(json, place, "three numbers")
  }
}

println(encode(%["sky": Color { red = 120; green = 180; blue = 255 }]))  // {"sky":[120,180,255]}
```

For JSON whose shape is not known beforehand there is the type `Json`.
`toJson(value)` makes one of a value, `fromJson(json)` a value of it. `parse` reads JSON and answers a `Result<Json, String>` whose error
message says at which character the text went wrong. A text nested more than
1000 levels deep is an error too. `stringify` renders
compact JSON, `pretty` puts each item on its own line:

```klassic
import std.json.{parse, stringify, pretty}

parse("{\"a\": [1, 2.5, null], \"b\": \"hi\"}") match {
  case Ok(j) => {
    println(stringify(j))       // {"a":[1,2.5,null],"b":"hi"}
    println(pretty(j))
  }
  case Err(e) => println(e)
}

parse("[1, 2") match {
  case Ok(_)  => println("unreachable")
  case Err(e) => println(e)     // expected `,` or `]` at position 5
}
```

A value is one of these; arrays and objects are ordinary lists and maps:

```klassic,norun
enum Json {
  case JNull
  case JBool(b: Bool)
  case JNum(n: Long)      // a number written without a fraction or exponent
  case JReal(x: Double)   // any other, or one too large for a Long
  case JStr(s: String)
  case JArr(items: List<Json>)
  case JObj(members: Map<String, Json>)
}
```

`field` and `item` reach into an object and an array, and `asString`,
`asLong`, `asDouble` and `asBoolean` take a value out. Each answers an
`Option`:

```klassic
import std.json

val config = parse("{\"server\": {\"port\": 8080}}").getOrElse(JNull)
val port = config.field("server").flatMap((s) => s.field("port")).flatMap((p) => p.asLong())
println(port)                                    // Some(8080)
println(JObj(%["port": JNum(80L)]).stringify())  // {"port":80}
```

An object keeps the order its members were written in. If a key is
repeated, its last value counts. `JReal` infinities and NaN, which JSON
cannot write, render as `null`.

## std.toml

TOML 1.0, for configuration files. `decodeToml` reads a document into a value of
the program, by the same rules as `decode` in `std.json`, and `encodeToml` writes
one:

```klassic
import std.toml

record Server { host: String; port: Int }
record Settings { title: String; timeout: Double?; servers: List<Server> }

val settings: Settings = decodeToml("""
title = "Example"

[[servers]]
host = "a.example"
port = 8080
""")
println(settings)  // Settings { title = Example; debug = null; servers = [Server { host = a.example; port = 8080 }] }
print(encodeToml(settings))
```

`parseToml` answers a `Result<Json, String>` for a document of any shape; a
mistake is told with its line and column. `formatToml` writes a `Json`. Dates and
times are texts, `"2024-05-01T12:00:00Z"`, for `parseIso` of `std.time`. TOML has no
null: members that are null are left out.

## std.yaml

YAML 1.2, with the same functions: `decodeYaml`, `encodeYaml`, `parseYaml` and
`formatYaml`. `parseYamlDocuments` reads a text with several documents.

```klassic
import std.yaml

record Step { name: String; run: String }
record Job { image: String; env: Map<String, String>?; steps: List<Step> }

val jobs: Map<String, Job> = decodeYaml("""
test:
  image: debian
  env: {LANG: C.UTF-8}
  steps:
    - name: Check
      run: |
        make
        make check
""")
println(size(jobs["test"].steps))  // 1
print(encodeYaml(jobs))
```

- Words mean what the core schema of YAML 1.2 says: `yes`, `on` and `2024-05-01` are
  texts, `012` is the number 12.
- Anchors (`&a`), aliases (`*a`) and `<<` are resolved. A document whose aliases
  stand for more than ten million values is refused.
- `!!str`, `!!int`, `!!float`, `!!bool` and `!!null` are followed; a scalar with
  another tag is a text.
- Keys become texts. A key that is there twice is an error.

## std.xml

`parseXml` answers the outermost element of a document, as a
`Result<XmlElement, String>`:

```klassic
import std.xml

parseXml("""<shop><item id="1"><name>Tea</name></item><item id="2"/></shop>""") match {
  case Ok(shop) => foreach(item in shop.select("item")) {
    println("#{item.attribute("id")}: #{item.textOfFirst("name")}")
  }
  case Err(message) => println(message)
}
// 1: Tea
// 2: null
```

| Method | Answer |
| --- | --- |
| `elements()`, `elements(name)` | the elements right in this one |
| `first(name)` | the first of them, or null |
| `select("a/b")` | the elements that a way through names leads to; `*` is any |
| `attribute(name)` | its value, or null |
| `text()` | all text in it |
| `textOfFirst(name)` | the text of the first element of the name, or null |

`name`, `attributes` and `children` are the fields; a child is an `XmlText(text)` or
an `XmlInner(element)`. `element(name, attributes, children)` and
`textElement(name, text)` make elements, `formatXml` writes one as it is, and
`prettyXml` a document with an element to a line:

```klassic
import std.xml

val note = element("note", %["lang": "en"], [XmlInner(textElement("to", "A & B"))])
println(formatXml(note))  // <note lang="en"><to>A &amp; B</to></note>
```

Names keep their prefix, `dc:date`. Comments and processing instructions are read
over, and so is the document type: entities that it declares are not known, so a
document from outside cannot fetch files or grow while it is read.

## std.time

Wall-clock helpers over the `Time#nowMillis` builtin. `formatIso`
renders UTC (`YYYY-MM-DDTHH:MM:SS.mmmZ`) for non-negative epoch
milliseconds using integer-only civil-date conversion. A time in
milliseconds is a `Long`; the date components are `Int`.

```klassic
import std.time.{nowMillis, nowIso, formatIso, durationMillis}

println(formatIso(0))              // 1970-01-01T00:00:00.000Z
println(formatIso(1718000000123))  // 2024-06-10T06:13:20.123Z
println(durationMillis(100, 350))  // 250
println(nowIso())                  // the current instant
```

The time of day jumps when somebody sets the clock. How long something takes is the
difference of two `nanos()`, nanoseconds on a clock that only goes forward.

The same civil-date conversion powers the component accessors
`year` / `month` / `day` / `hour` / `minute` / `second`, the
`toDate(millis)` record (with `year`, `month`, `day`, `hour`,
`minute`, `second` fields), the `formatHuman(millis)` renderer
(`YYYY-MM-DD HH:MM:SS`), and `parseIso(s)` which turns an ISO-8601
string back into epoch milliseconds. An offset (`+09:00`) may stand for
the `Z`, and the time may be left out; text that is no date, `2026-02-30`
included, is a run-time error. `millisOf(2026, 7, 1, 9, 30)` gives the
milliseconds of a date in UTC, where month 13 is the January after it, and `weekday(millis)` its day of the week, from 0
for Sunday. For local time see [std.zone](#stdzone).

```klassic
import std.time.{year, month, day, toDate, formatHuman, parseIso}

val ms = 1718000000123L
println(year(ms))                              // 2024
println(month(ms))                             // 6
println(day(ms))                               // 10
val d = toDate(ms)
println(toString(d.hour) + ":" + toString(d.minute)) // 6:13
println(formatHuman(ms))                       // 2024-06-10 06:13:20
println(parseIso("2024-06-10T06:13:20.123Z"))  // 1718000000123
```

## std.date

Days of the calendar, without a time: due dates, birthdays, months.

```kl
import std.date

val signed = date(2026, 1, 31)
println(signed + 14)                            // 2026-02-14
println(signed.plusMonths(1))                   // 2026-02-28
println(date(2026, 12, 25) - signed)            // 328
println(signed < parseDate("24.12.2026", "%d.%m.%Y")) // true
println(signed.format("%A, %e %B"))             // Saturday, 31 January
println(formatDuration(parseDuration("1.5h")))  // 1h 30m
```

| | |
|---|---|
| `date(year, month, day)`, `parseDate(text, pattern)` | A `Date`, or an error if the calendar has no such day. Without a pattern the text is like `2026-01-31`. |
| `today(zone)`, `dateAt(millis, zone)` | The date in a zone of [std.zone](#stdzone), the local one unless given. |
| `d.at(hour, minute, second, zone)` | The other way: when it is that time of the day. |
| `d + days`, `d - other`, `d < other` | A date, a number of days, a `Boolean`. |
| `d.plusMonths(n)`, `d.plusYears(n)` | The last day if the month is too short. |
| `d.monthsUntil(other)`, `d.yearsUntil(other)` | Whole ones; the second makes an age of a birthday. |
| `d.weekday()`, `d.isWeekend()`, `d.dayOfYear()`, `d.week()` | From 0 for Sunday; from 1; the year and number of the week by ISO 8601. |
| `d.startOfWeek(first)`, `d.startOfMonth()`, `d.endOfMonth()` | Weeks start on `Monday` unless `Sunday` is given. |
| `d.until(end)` | The list of days, without `end`. |
| `daysInMonth(year, month)`, `isLeapYear(year)` | |
| `formatDuration(millis)`, `parseDuration(text)` | `1d 2h 3m 4s 5ms`, and the milliseconds of such text, for settings. |

## std.csv

Reads and writes CSV (RFC 4180). A field may be quoted with `"`;
inside quotes a doubled `""` is a literal quote, and commas and line
breaks belong to the field. Records end at `\n` or `\r\n`.

`fieldCount` and `field` read one record without building a list.
`escapeField`, `formatLine` and `format` write CSV:

```klassic
import std.csv.{field, fieldCount, escapeField, formatLine, format}

val line = "name,\"Smith, J\",42"
println(fieldCount(line))                  // 3
println(field(line, 1))                    // Smith, J
println(field(line, 9) == "")              // true
println(escapeField("say \"hi\""))          // "say ""hi"""
println(formatLine(["a", "", "b,c"]))      // a,,"b,c"
println(format([["x", "y"], ["1", "2"]]))  // x,y / 1,2, each line ending in \n
```

`parse` turns a whole document into rows, and `parseLine` turns one
record into its fields. A final line break does not start an empty
row:

```klassic
import std.csv.{parse, parseLine}

println(parse("name,age\r\n\"Smith, J\",42\n"))  // [[name, age], [Smith, J, 42]]
println(parseLine("a,,\"b\"\"c\""))               // [a, , b"c]
```

`decodeCsv` reads a file whose first row has names into records, and `encodeCsv`
writes one:

```kl
import std.csv

record Person { name: String; age: Int; city: String? }

val people: List<Person> = decodeCsv("name,age,city\nAnn,31,Oslo\nBob,45,\n")
println(people)                   // [Person { name = Ann; age = 31; city = Oslo }, Person { name = Bob; age = 45; city = null }]
print(encodeCsv(people))          // name,age,city / Ann,31,Oslo / Bob,45,
```

`decodeCsv` finds columns by name, accepts `first_name` for `firstName` and skips
columns the record does not use. An empty field is null for a `T?`. Fields can
have any type that [std.json](#stdjson) can read.

In a quoted field, write `""` for a quote. A field can span lines. `decodeCsv`
reports a quote in an unquoted field, a missing closing quote or text after
a closing quote. The message identifies the header or data row and the field,
as in `row 2, field 3: unterminated quoted field`. The first record after the
header is row 1, even if it spans several lines. For permissive parsing use
`parse` or `parseLine`.

`encodeCsv` uses the first record's field names as the header. It also accepts
maps with string keys. The first map sets the column order for every row.
Each map must have the same keys. A missing or extra key gives an error such
as `row 2: missing column name`.

## std.random

Random numbers for simulations, games and tests:

```klassic
import std.random.{generator, newGenerator}

val dice = generator(42L)          // the same values in every run
println(dice.int(1, 6) <= 6)       // true: 1 and 6 can both come up
println(dice.double() < 1.0)       // true
println(size(dice.sample(["a", "b", "c"], 2)))   // 2
val other = newGenerator()         // other values in every run
println(other.normal(170.0, 10.0) > 0.0)         // true
```

| Method | |
|--------|--------|
| `g.int(lo, hi)`, `g.long(lo, hi)` | a whole number from `lo` to `hi`, all of them alike |
| `g.double(lo = 0.0, hi = 1.0)` | from `lo` up to, but without, `hi` |
| `g.boolean(chance = 0.5)` | true with this probability |
| `g.normal(mean = 0.0, deviation = 1.0)` | a value of a bell curve |
| `g.exponential(mean = 1.0)`, `g.poisson(mean)` | how long until something happens, and how often it does |
| `g.oneOf(xs)`, `g.weighted([("a", 3.0), ("b", 1.0)])` | one of these values, or one by its weight |
| `g.shuffle(xs)`, `g.sample(xs, count)` | all values in another order, or `count` of them |
| `g.bits()`, `g.fork()` | 64 random bits; another generator, for another thread |

A generator belongs to one thread. The numbers are those of xoshiro256++, the same on
every system. They are not meant for secrets: for those there is `randomBytes(count)`
in `std.crypto`.

A smaller one keeps no state of its own. `seed` makes a state from any `Int`, `next`
the one after it, and `below`, `between` and `chance` read a value from it
(`state * 48271 mod 2^31 - 1`, by Park and Miller):

```klassic
import std.random.{seed, next, below, between, chance, skip, seedFromTime}

mutable r = seed(42)
r = next(r)
println(below(r, 6) + 1)        // 1: a die roll in 1..6
r = next(r)
println(between(r, 10, 20))     // a value in 10..20
println(chance(r, 50))          // true about half the time
println(skip(1, 3))             // 1291394886: three steps on from state 1
val fresh = seedFromTime()      // seeded from the wall clock
```

## Native availability

All stdlib modules compile natively: `import std.<X>` splices
the module's declarations into the translation unit (selective, bulk,
and aliased imports all work), so `std.list`, `std.string`,
`std.math`, `std.option`, `std.result`, `std.time`, `std.json`, and
the rest run natively.

## std.regex

Regular expressions. `regex(pattern)` prepares a pattern; it stops the program
if there is a mistake in it (`attempt(() => regex(pattern))` receives that as an
`Err`).

```kl
import std.regex
import std.option

val date = regex("(?<year>\\d{4})-(\\d\\d)-(\\d\\d)")

println(date.isIn("on 2026-12-22"))         // true
println(date.matchesAll("on 2026-12-22"))   // false

date.find("on 2026-12-22") match {
  case Some(m) => println("#{m.text()} is in #{m.named("year").getOrElse("?")}")
  case None => println("no date")
}

println(regex("\\s*,\\s*").split("a , b,c"))            // [a, b, c]
println(regex("\\d+").replace("1 to 10", (m) => "<#{m.text()}>"))   // <1> to <10>
```

| Method of a `Regex` | Result |
|--------|--------|
| `r.matchesAll(text)` | whether the whole text matches |
| `r.isIn(text)` | whether a part of the text matches |
| `r.find(text)` | the first match, `Option<Match>` |
| `r.findAll(text)` | all matches, `List<Match>`; they do not overlap |
| `r.replace(text, f)` | the text with each match `m` replaced by `f(m)` |
| `r.split(text)` | the parts between the matches |

| Method of a `Match` | Result |
|--------|--------|
| `m.text()` | the part that matched |
| `m.start()`, `m.end()` | where it is, in characters; `end` is behind it |
| `m.group(i)` | group `i`, counted from 1, as an `Option<String>`: `None` if the group has no part in the match |
| `m.groups()` | the texts of all groups from the first, `""` for one that has no part in the match: `m.groups() match { case [year, month] => ... }` |
| `m.named(name)` | the same as `m.group(i)` for a group written as `(?<name>...)` |

`escapeRegex(text)` is a pattern that matches exactly `text`. The builtin
`matches(text, pattern)`, also `text.matches(pattern)`, tells whether the whole
text matches and needs no import. It prepares the pattern at each call, so use
`regex` where the same one is needed many times.

Patterns know:

- `.` (any character but a newline), `[a-z]`, `[^a-z]`, `\d`, `\w`, `\s` and
  their opposites `\D`, `\W`, `\S`
- `*`, `+`, `?`, `{2}`, `{2,}`, `{2,5}`, each with a `?` behind it to take as
  little as possible
- `a|b`, `(...)`, `(?:...)`, `(?<name>...)`
- `^`, `$`, `\b`, `\B`
- `(?i)`: ignore the case of the letters A to Z, `(?s)`: `.` takes newlines,
  `(?m)`: `^` and `$` hold at every line; also for a part, `(?i:...)`
- `\n`, `\t`, `\r`, `\x41`, `\u3042`, `\u{1F600}`, and `\` in front of any sign

In a string literal of Klassic, `\` has to be written twice. A pattern never
takes more time than the length of the text times its own; the price is that it
cannot refer back to a group (`\1`) or look ahead (`(?=...)`).

## std.format

Numbers as text.

```klassic
import std.format

println(3.14159.toFixed(2))                  // 3.14
println(1234567.grouped())                   // 1,234,567
println(groupDigits(1234567.891.toFixed(2))) // 1,234,567.89
println(255.toRadix(16))                     // ff
println(fromRadix("ff", 16))                 // 255
println(7.toString().padStart(3, "0"))       // 007
```

| Function | Result |
|--------|--------|
| `toFixed(x, digits)`, `x.toFixed(digits)` | a `Double` with exactly that many decimals. The value the `Double` really has is rounded, a half away from zero, so `1.005.toFixed(2)` is `1.00` |
| `groupDigits(text, separator = ",")` | the digits before the point in groups of three |
| `n.grouped()` | the same for an `Int` or a `Long` |
| `toRadix(n, base)`, `n.toRadix(base)` | an `Int` or a `Long` to the base 2 to 36, in lower case |
| `fromRadix(text, base)` | the `Long` that such text stands for |

## std.decimal

Decimal numbers without rounding, for money and whatever else has to add up. A
`Double` cannot hold 0.1, so sums of cents drift; a `Decimal` has as many digits
as it needs.

```kl
import std.decimal

val price = decimal("19.99")
val tax = (price * decimal("0.1")).round(2)
println(price + tax)                                     // 21.99
println(decimal("0.1") + decimal("0.2") == decimal("0.30"))   // true
println(decimal("10").dividedBy(decimal("3"), 4))        // 3.3333
println(decimal("1234.5").toFixed(2))                    // 1234.50
```

| | |
|---|---|
| `decimal(text)`, `decimalOf(n)` | The number `text` writes, or an error; the whole number `n`, a `Long`. |
| `isDecimal(text)` | Whether `decimal` takes the text. |
| `a + b`, `a - b`, `a * b` | Exact. |
| `a.dividedBy(b, digits, rounding)` | The quotient with at most `digits` digits after the point. |
| `a % b` | What a division without fraction leaves, with the sign of `a`. |
| `a.round(digits, rounding)` | At most `digits` digits after the point. |
| `a.toFixed(digits, rounding)` | Text with exactly that many. |
| `a < b`, `a.compare(b)`, `a.sign()` | `compare` and `sign` answer -1, 0 or 1. |
| `-a`, `a.abs()`, `sumOf(list)` | |
| `a.text`, `a.toLong()`, `a.toDouble()` | The number written out; without its fraction; the nearest `Double`. |

The rounding is `HalfUp` unless another is given: `HalfEven`, which banks use,
`HalfDown`, `AwayFromZero`, `TowardsZero`, `Floor` or `Ceiling`. A number has one
way to be written, without zeros at its end, so `decimal("1.50") ==
decimal("1.5")`, also as the key of a map. Sort with
`sortWith(xs, (a, b) => a < b)`. For thousands separators, give the text
to `groupDigits` of `std.format`.

## std.bigint

Whole numbers of any size, with the operators of other numbers.

```kl
import std.bigint

println(big(2L).power(100))                                  // 1267650600228229401496703205376
println(parseBigInt("123456789012345678901") * big(-3L))     // -370370367037037036703
println(parseBigInt("ff", 16) > big(254L))                   // true
println(big(3L).powerModulo(big(1000L), big(1009L)))         // 404
```

| | |
|---|---|
| `big(n)`, `parseBigInt(text, base)`, `isBigInt(text, base)` | The number `n`, a `Long`; the one that `text` writes, or an error; whether it writes one. The base is 10 unless given. |
| `a + b`, `a - b`, `a * b`, `-a`, `a < b` | Exact. |
| `a / b`, `a % b`, `a.divided(b)` | As for `Int`: the quotient without its fraction, what is left with the sign of `a`, and both. |
| `a.modulo(b)` | What is left, never below 0. |
| `a.power(n)`, `a.squareRoot()`, `a.gcd(b)`, `a.abs()`, `a.sign()` | The root is without its fraction. |
| `a.powerModulo(e, m)`, `a.inverseModulo(m)`, `a.isPrime()` | Not for secrets: how long they take tells something about the numbers. |
| `a.shiftLeft(n)`, `a.shiftRight(n)`, `a.bitLength()`, `a.bit(n)` | |
| `a.toString()`, `a.toRadix(base)`, `a.toDouble()` | |
| `a.toLong()`, `a.fitsLong()` | An error if there is no room, and whether there is. |
| `a.toBytes(count)`, `bigOfBytes(bytes)` | Without the sign, the highest byte first, at least `count` of them. |

## std.log

Lines about what a program does, with a time and a level:

```kl
import std.log

val log = logger()
log.info("order accepted", [("order", "1042"), ("customer", "J. Smith")])
// 2026-01-31T09:30:00.125Z INFO  order accepted order=1042 customer="J. Smith"

val request = log.withFields([("request", "7")])
request.warn("slow answer", [("millis", "2300")])
```

`logger(level, json)` writes to standard error, `fileLogger(path, level, json,
most, keep)` adds to a file. What is less important than `level`, which is
`Info` unless given, is left out: the levels are `Debug`, `Info`, `Warn`, `Error`
and `Off`, and `levelOf("warn")` reads one from a setting. With `json = true`
each line is a JSON object.

Before the file would grow past `most` bytes, it is renamed to `path.1`, the old
`path.1` to `path.2`, and so on; `keep` old ones stay, 5 unless given. One logger
can be used by several threads. Two programs can share a file only without
`most`.

A message is always one line. A line break in it or in a field is written as
`\n`, so what comes from outside cannot pass for a line of its own.
`log.writes(Debug)` says whether a message is worth making.

## std.metrics

Numbers about a running program, in the format that Prometheus and other systems for
watching programs read:

```kl
import std.metrics

val all = metrics()
val orders = all.counter("shop_orders_total", "Orders accepted.", ["country"])
val waiting = all.gauge("shop_waiting", "Orders not sent yet.")
val times = all.histogram("shop_packing_seconds", "Time to pack an order.")

orders.add(labels = ["JP"])
orders.add(2.0, ["DE"])
waiting.set(3.0)
val parcel = times.time(() => "a parcel")

println(all.text())
// # HELP shop_orders_total Orders accepted.
// # TYPE shop_orders_total counter
// shop_orders_total{country="JP"} 1
// shop_orders_total{country="DE"} 2
// ...
```

| | |
| --- | --- |
| `counter(name, help, labels)` | Only grows: `add(count, labels)`. By custom its name ends in `_total`. |
| `gauge(name, help, labels)` | Goes up and down: `set`, `add`, `subtract`. |
| `gaugeOf(name, help, read)` | Calls `read()` whenever the text is made. |
| `histogram(name, help, labels, bounds)` | How values are distributed: `observe(value, labels)`; `time(f, labels)` observes the seconds that `f()` takes. The bounds are those for the seconds of a request unless given. |

`value(labels)`, and `count` and `sum` of a histogram, read a number back. Any thread
may count. Each choice of labels is kept for ever, so a label is for things of which
there are few: a country, not a customer. In a web application, `measured` and
`metricsPage` of [std.web](network.md#watching-a-server) do the usual.

## std.trace

Which steps a request goes through and how long each takes, also across programs. The
spans go to Jaeger, Grafana Tempo or anything else that takes OpenTelemetry's
protocol (OTLP) over HTTP:

```klassic
import std.http.{request}
import std.trace

def order(steps: Tracer, number: Int): Int = steps.span("order", (span) => {
  span.set("order.id", number)
  span.child("pay", (inner) => request("POST", "http://pay.example/", inner.headers(), "").status)
})

// val steps = tracer("shop", "http://localhost:4318")
val steps = tracerTo("shop", (json) => println(json))
println(steps.span("add", (span) => 1 + 2))
steps.close()
```

`span(name, f)` calls `f` with a new span and answers its value; the span ends with
`f`. `span.child(name, f)` is a step inside, which may run on another thread.
`span.set(key, value)` tells a detail, `span.event(name)` that something happened
now, `span.fail(message)` that the step went wrong, which a run-time error does by
itself.

`span.headers()` has the header `traceparent`, by which another program goes on with
the trace. This one goes on with that of a request by
`steps.span(name, f, r.traceParent())`.

A thread sends the spans, some together, `millis` after the first. If the collector
is away, they are lost, the program goes on, and one line on standard error says so;
`steps.lost()` counts them. With `share = 0.1` a tenth of the traces is kept.
`steps.close()` sends what waits, before a program ends. `tracerTo(service, send)`
gives the JSON to a function instead.

## std.compress

`gzip` makes bytes smaller, `gunzip` gives them back. `zlib` and `unzlib` do the
same for the format that HTTP calls `deflate`, `deflate` and `inflate` for the
bare data inside zip files.

```kl
import std.bytes
import std.compress

val bytes = repeat("the same again ", 1000).toBytes()
val small = gzip(bytes)
println(small.size() < 200)                          // true
println(gunzip(small, most = 100000) == bytes)       // true
```

Damaged data is an error. A small file can hold gigabytes of zeros: `most`
limits how many bytes come out, and belongs with every file from outside.

## std.zstd

Zstandard is smaller than gzip, and quicker to unpack. Files with the ending `.zst` hold
it.

```kl
import std.bytes
import std.zstd

val bytes = repeat("the same again ", 1000).toBytes()
val small = zstd(bytes)
println(small.size() < 60)                           // true
println(unzstd(small, most = 100000) == bytes)       // true
```

`unzstd` reads what any program writes, except with a dictionary, and checks the checksum
if there is one. `most` works as for `gunzip`, and `isZstd(bytes)` tells whether bytes
start like such a file. For a `.tar.zst`, use it together with `packTar` and `unpackTar`
of `std.archive`.

## std.archive

Zip and tar files, read and made in memory. An archive is a list of entries.

```kl
import std.archive
import std.bytes
import std.compress

val entries = [archiveFile("notes/today.txt", "buy milk"), archiveFile("empty.txt", "")]
writeBytes("notes.zip", packZip(entries))
writeBytes("notes.tar.gz", gzip(packTar(entries)))

foreach(entry in unpackZip(readBytes("notes.zip"), most = 100000000)) {
  println("#{entry.name}: #{entry.bytes().size()} bytes")
}
unpackInto(unpackTar(gunzip(readBytes("notes.tar.gz"))), "copy")
writeBytes("copy.zip", packZip(packDirectory("copy", (name) => !name.endsWith(".tmp"))))
```

| Function | |
|--------|--------|
| `packZip(entries)`, `unpackZip(bytes, most)` | a zip file and its entries; `most` limits their bytes together |
| `packTar(entries)`, `unpackTar(bytes)` | the same for tar; `gzip` and `gunzip` of `std.compress` compress it |
| `isZip(bytes)` | whether they begin like a zip file |
| `archiveFile(name, content, modified, permissions)`, `archiveDirectory(name, ...)` | an entry; the time is now unless it is given |
| `packDirectory(directory, choose)` | the entries below a directory, without symbolic links |
| `unpackInto(entries, directory)` | writes them there, with their times and permissions |

An `ArchiveEntry` has `name`, `content`, `modified` (milliseconds since 1970),
`permissions` (`"rw-r--r--"`), `isDirectory` and `link`, where a symbolic link
leads. `content` is a `String` of the bytes as they are; `entry.bytes()` has
them as an array.

`unpackInto` refuses an archive with a name that leads out of the directory, as
`../x` does, or with a symbolic link, before it writes anything. Encrypted
entries, and methods other than Deflate, are errors. An archive has to fit in
memory and is smaller than 2 GB.

## std.image

Read, edit and write PNG, JPEG, BMP, GIF, TIFF and WebP images.

```kl
import std.image

val photo = newImage(1200, 800, Pixel { red = 40; green = 90; blue = 160; alpha = 255 })
val small = photo.fit(300, 300)                      // keeps the proportions
println("#{small.width} x #{small.height}")          // 300 x 200
val bytes = encodeJpeg(small, quality = 80)
println(imageSize(bytes))                            // (300, 200)
println(decodeImage(encodePng(small)).at(0, 0))      // Pixel { red = 40; green = 90; blue = 160; alpha = 255 }
```

- `readImage(path)` and `decodeImage(bytes)` identify the format from the file signature.
  `imageFormat(bytes)` returns `"png"`, `"jpeg"`, `"bmp"`, `"gif"`, `"tiff"`, `"webp"`
  or `""` for an unknown signature. `imageSize(bytes)` reads dimensions without decoding pixels.
- `writeImage(path, image)` selects the encoder by the file extension, ignoring case.
  Each encoder also returns bytes directly. `encodePng(image)` keeps transparency.
  `encodeJpeg(image, quality)` produces photos with adjustable quality from 1 to 100.
  Only JPEG (`.jpg` or `.jpeg`) uses the `quality` argument of `writeImage`.
- `encodeWebp(image)` writes a lossless `.webp` (VP8L) with up to 16384 pixels on each
  side and full RGBA. The reader accepts static VP8L and lossy VP8 with optional
  alpha. Both `imageSize` and `decodeImage` reject animated WebP.
- `encodeGif(image)` writes one `.gif` frame with at most 256 palette entries.
  Alpha below 128 becomes transparent, and all other pixels become opaque.
  The reader draws the first frame on the logical screen with transparent pixels
  outside the frame. The pixel limit applies to that whole screen.
- `encodeTiff(image)` writes one uncompressed RGBA page (`.tif` or `.tiff`).
  The reader returns the first page in its display orientation. It accepts
  classic TIFF strips with interleaved unsigned samples (grayscale, palette or
  RGB, including alpha), uncompressed or compressed with PackBits, LZW or Deflate.
  Tiled TIFF and BigTIFF are unsupported.
- The BMP reader accepts uncompressed Windows 24-bit BGR and 32-bit BGRX rows in
  either order. A 32-bit bitmap with explicit BGRA channel masks retains its alpha.
  `encodeBmp(image)` and `writeImage("picture.bmp", image)` produce 24-bit BMP
  files with transparent areas composited over white.
- `encodeDib(image)` produces a packed 32-bit Windows DIBV5 with straight alpha.
  `decodeDib(bytes, most)` accepts packed DIBs without the BMP file header,
  including the 24-bit and 32-bit formats used for clipboard exchange.
- `readImage(path, most)` and `decodeImage(bytes, most)` check the pixel count
  before allocating a pixel buffer. The default is 100 million. Set it lower
  for files from outside, for example `decodeImage(bytes, most = 2000000)`.
- `resize`, `fit`, `crop`, `turn` (by 90, 180 or 270 degrees), `mirror`, `flip` and `gray`
  answer a new image; `put` and `draw`, which puts one image on another, change the image.
- `image.pixels` has four bytes for each pixel, red, green, blue and how opaque it is, row
  by row. `mapPixels(f)` computes each pixel anew.

A photo that a camera noted as turned comes out upright. Color profiles, comments and
animations are left out, and colors of 16 bits become 8.

## std.zone

Dates in local time. A point in time stays a `Long` count of milliseconds; a
zone says what calendar and clock show then.

```kl
import std.zone
import std.time.{nowMillis, parseIso}

val here = localZone()
println(here.format(nowMillis(), "%Y-%m-%d %H:%M"))   // the time on the wall

val berlin = zone("Europe/Berlin")
val start = parseIso("2026-07-01T09:00:00+09:00")
println(berlin.formatIso(start))                // 2026-07-01T02:00:00.000+02:00
println(berlin.date(start).hour)                // 2
println(berlin.millisOf(2026, 7, 1, 2) == start) // true
```

| Zone | |
|--------|--------|
| `localZone()` | what the computer is set to; on Linux and macOS the variable `TZ` can name another (`TZ=Asia/Tokyo`) |
| `zone(name)` | `zone("Asia/Tokyo")`: a name of the time zone database |
| `utcZone()`, `fixedZone(seconds)` | always the same offset |
| `ruleZone(rule)` | a rule as POSIX writes them |
| `zoneFromFile(path)` | a file of the time zone database, such as those in `/usr/share/zoneinfo` |

| Method | Result |
|--------|--------|
| `z.date(millis)` | a record with `year`, `month`, `day`, `hour`, `minute`, `second`, `millisecond`, `weekday` (0 is Sunday) and `offset` (seconds ahead of UTC) |
| `z.millisOf(year, month, day, hour, minute, second)` | the reverse; the time may be left out |
| `z.offsetAt(millis)` | seconds ahead of UTC |
| `z.format(millis, pattern)` | text; see below |
| `z.parse(text, pattern)` | the reverse of `format`; text that does not fit is an error |
| `z.formatIso(millis)` | `2026-01-31T12:00:00.000+09:00` |

`zone(name)` reads the files that Linux and macOS keep up to date; where there is none,
as on Windows, it takes the database that comes with Klassic. `zoneNames()` lists the
names. One that does not exist is a run-time error.

A pattern may hold `%Y` `%m` `%d` `%H` `%M` `%S`, `%L` (milliseconds), `%z`
(offset), `%a` `%A` (day of the week, short and long), `%b` `%B` (name of the
month), `%e` (day without a leading zero), `%I` `%p` (hour of 12 and AM or PM),
`%y` (two digits of the year), `%j` (day of the year), `%s` (seconds since 1970)
and `%%`. `z.parse(text, pattern)` reads what such a pattern writes, except `%j`
and `%s`, and answers milliseconds; with `%z` the offset in the text counts, else
the zone:

```kl
import std.zone

val sent = utcZone().parse("Sat, 31 Jan 2026 12:34:56 +0100", "%a, %d %b %Y %H:%M:%S %z")
println(utcZone().formatIso(sent))              // 2026-01-31T11:34:56.000+00:00
```

When clocks are put forward, `millisOf` of a time that is left out counts on
from before the gap; when they are put back, a time that occurs twice is the
first of the two. Windows knows no rules from before about 1990.
