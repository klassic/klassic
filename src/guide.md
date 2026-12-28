# Klassic in one page

For those who know other languages. Klassic is statically typed with inference,
compiles to native executables and has a garbage collector. This text belongs to
the `klassic` that printed it.

## Work in this order

1. `klassic doc --search "unique elements"` finds functions by what they do, `klassic doc --brief
   std.list` lists a module with types, `klassic doc` names all modules, `klassic
   doc --brief builtins` shows what needs no import. Look up; do not guess. A search
   answers in a few lines, a whole module in many.
2. `klassic check --fix FILE...` adds missing imports and corrects misspelled names,
   then reports what is left. All type errors come at once, but a syntax error
   hides everything behind it.
3. `klassic FILE args...` builds and runs. `klassic -e 'EXPR'` prints a value.
4. `klassic test` runs the `@test` functions, `klassic fmt FILE...` lays files out.
5. `klassic rename FILE:LINE old new` changes a name everywhere, or refuses if that
   would change what the program means.

## Not like elsewhere

| You may want to write | Klassic |
| --- | --- |
| `let x`, `const x`, `var x`, `let mut x` | `val x = 1`, `mutable x = 1` |
| `fn`, `fun`, `func`, `function`, `-> Int {` | `def f(x: Int): Int = expression` or `= { ... }`; the `=` is always there |
| `if x > 0 {`, `while x {` | `if(x > 0) { }`, `while(x) { }`; the parentheses are needed |
| `elif`, `c ? a : b` | `else if`, `if(c) a else b` |
| `for x in xs`, `for (x <- xs)`, `0..n` | `foreach(x in xs) { }`, `foreach(i in range(0, n)) { }` |
| `match x { A => 1, B => 2 }` | `x match { case A => 1; case B => 2 }` |
| `x => x + 1`, `\|x\| x + 1` | `(x) => x + 1`, or `_ + 1`, `_.trim()` |
| `"${x}"`, `"{x}"`, `f"..."` | `"#{x}"`, with any expression inside |
| `'a'`, `'text'` | `"a"`, `"text"`; there is no type for one character |
| `List[Int]`, `Bool`, `str`, `void` | `List<Int>`, `Boolean`, `String`, `Unit` |
| `{"a": 1}`, `Set(1)` | `%["a": 1]`, `%(1)` |
| `new Point(1, 2)`, `Point { x: 1 }` | `Point { x = 1; y = 2 }` for a record, `Circle(1.0)` for a case of an enum |
| `Color.Red` | `Red` |
| `xs.length`, `len(xs)` | `xs.size()` for collections, `s.length()` for strings |
| `t.0`, `t[0]`; `val [a, b] = xs` | `t._1`; `xs match { case [a, b] => ... }` |
| `and`, `or`, `not`, `**`, `i++` | `&&`, `\|\|`, `!`, `pow(a, b)`, `i += 1` |
| `# comment` | `// comment`, `/* comment */` |
| `try`, `throw`, `panic` | `Result` and `attempt` from `std.result`; `assert` |
| `class`, `trait`, `interface`, `impl` | `record`, `enum`, `extension`, `typeclass` |
| `import std.json.*` | `import std.json` |
| `fn main()` | the top level of the file is the program |

## Values and functions

```klassic
val name = "Ann"              // cannot change
mutable count = 0             // can
count += 1
def area(w: Int, h: Int = 2): Int = w * h
def shown(n: Int): String = {
  val doubled = n * 2         // the last expression is the value
  "#{name}: #{doubled}"
}
println(area(3))              // 6
println(area(h = 5, w = 2))   // 10
println(shown(count))         // Ann: 2
```

Types of parameters may be left out, but write them for functions that others
call: errors are then found where they are made. Functions at the top level can
call each other in any order. A call in tail position uses no stack.

`return`, `break` and `continue` exist. None of them can leave a lambda.

## Numbers

`Int` is 32 bits, `Long` 64, `Double` the usual floating point; also `Int8` to
`UInt64`, `Byte`, `Float`. Overflow stops the program, nothing wraps around.
Types do not mix on their own: call `long(n)`, `double(n)`, `int(x)`. An `Int`
next to a `Double` in an expression is the exception. A literal takes the type
its place asks for.

```klassic
val total: Long = 3000000000L
val n = 7
println(total + long(n))      // 3000000007
println(n / 2)                // 3
println(n / 2.0)              // 3.5
println(double(n))            // 7.0
```

## Text

Positions count characters. Strings are joined with `+`, which takes any value on
the other side.

```klassic
val line = "a=1;b=2"
println(line.split(";"))            // [a=1, b=2]
println(line.substring(0, 3))       // a=1
println(line[0] + line.length())    // a7
println("7".padStart(3, "0"))       // 007
println(line.indexOf("z"))          // -1
```

`"""` holds text over several lines without escapes. `"42".toInt()` stops the program if the
text is no number, `"42".toIntOrNull()` answers an `Int?` and `"42".toIntOr(0)` an `Int`.
`(3.14159).toFixed(2)` is `"3.14"`. `replaceAll` and `split` take text, not patterns: for those `regex("[^a-z]+")` of `std.regex` has
`find`, `findAll`, `split` and `replace(text, (m) => "")`.

## Collections

Lists, maps and sets never change: their methods answer a new one. `Array` does
change and is the one to fill in a loop or to index a lot; `xs[i]` on a list walks
to the place.

```klassic
val xs = [3, 1, 2]
println(xs.sorted().map((x) => x * 10))         // [10, 20, 30]
println(xs.filter((x) => x > 1).sum())          // 5
println(xs.foldLeft(0, (sum, x) => sum + x))    // 6
println(["fig", "kiwi", "date"].sortBy((w) => (0 - w.length(), w)))  // [date, kiwi, fig]
println([0] + xs)                               // [0, 3, 1, 2]

val ages = %["ann": 31, "bob": 28]
println(ages["ann"])                            // 31
println(ages.getOrElse("eve", 0))               // 0
println(ages.put("eve", 5).size())              // 3

val squares: Array<Int> = Array#empty()
foreach(i in range(0, 4)) { squares.push(i * i) }
squares[0] = 100
println(squares)                                // [100, 1, 4, 9]

foreach((who, age) in ages) { if(age > 30) println(who) }  // ann
```

`xs.zip(ys)`, `m.pairs()` and `xs.zipWithIndex()`, `(x, i)`, answer tuples, and
`xs.groupBy(f)` a `Map` with a list for each key.

To build a long text in a loop, push the parts to an `Array<String>` and `join("")`.

## Records, enums, tuples

```klassic
type Row = List<Double>             // another name for a type
record Point { x: Int; y: Int }
record Window { title: String; width: Int = 640; tags: List<String> = [] }
enum Shape {
  case Circle(center: Point, radius: Double)
  case Line(from: Point, to: Point)
  case Nothing
}
val p = Point { x = 1; y = 2 }
println(p.copy(y = 5))              // Point { x = 1; y = 5 }
val Point { x; y = py } = p         // also `case Point { x; y = 0 } =>` and `foreach(Point { x } in ps)`
println(Window { title = "a"; tags = ["x"] })   // Window { title = a; width = 640; tags = [x] }

def size(s: Shape): Double = s match {
  case Circle(_, r) if r > 100.0 => 100.0
  case Circle(_, r) => r
  case Line(a, b) => double(b.x - a.x)
  case Nothing => 0.0
}
println(size(Circle(p, 1.5)))       // 1.5

val (word, times) = ("tea", 2)
println(word + times)               // tea2

extension (this: Point) {
  def sum(): Int = this.x + this.y
}
println(p.sum())                    // 3
```

The name of a record or an enum is its type: `Point`, `Shape`. `Point { x }` is short for
`Point { x = x }`, also in patterns, which may leave out fields. `match` has to cover every
case. Patterns: constructors, literals, `A | B`, `[]`, `[first, ...rest]`, `(a, b)`,
`null`, `_`. Arms stand on lines of their own or are separated by `;`.

A type class declares methods, and an instance defines them for a type:

```klassic
typeclass Describe<a> {
  def describe(value: a): String
}
instance Describe<Int> {
  def describe(value: Int): String = "int #{value}"
}
def framed(value) = "<" + describe(value) + ">"
println(framed(5))                  // <int 5>
```

## Missing values and errors

Only `T?` can hold `null`, and it has to be tested before use, by `if(x != null)`,
`x ?? other` or `x?.name`. `Option` (`Some`,
`None`) exists too. Functions that can fail answer a `Result`, `Ok` or `Err`. A run-time error stops the program unless
`attempt` receives it.

```klassic
val ages = %["ann": 31]
val names = %["ann": "Ann"]
val age = ages.get("bob")           // Int?
println(if(age != null) age + 1 else 0)     // 0
println(ages.get("bob") ?? 0)               // 0
println(names.get("ann")?.length() ?? 0)    // 3

def half(n: Int): Result<Int, String> =
  if(n % 2 == 0) Ok(n / 2) else Err("#{n} is odd")
println(half(3) match { case Ok(n) => "got #{n}"; case Err(e) => e })   // 3 is odd

println(attempt(() => ages["bob"]) match { case Ok(_) => "there"; case Err(_) => "failed" })  // failed
```

## Files, input, arguments

```klassic,norun
val text = FileInput#all("in.txt")
FileOutput#write("out.txt", text)
foreach(line in stdinLines()) { println(line) }
val args = CommandLine#args()       // without the name of the program
exit(1)
```

`FileInput#embedded("page.html")` and `Dir#embedded("static")`, a map from names to
contents, make files next to the source part of the executable.

`Dir#mkdir(p)`, `Dir#list(p)` (names), `Dir#exists(p)`, `Dir#delete(p)` and
`FileOutput#delete(p)` need no import either, and
`Process#run("git", ["status"])` answers a record with `exitCode`, `stdout` and `stderr`. `std.file`, `std.dir`, `std.path`, `std.process`, `std.http`, `std.regex`, `std.cli`
and others build on these. Where names may differ from what you expect:

- `std.json`: `parse(text)` answers a `Result` with a `Json`, which has `j.field("a")`,
  `j.item(0)`, `j.asString()` and so on, each an `Option`; `stringify(j)` writes it.
  Records and enums need no such steps: `encode(user)` is a text, and
  `val user: User = decode(text)` reads one; `attempt(() => decode(text))` has a `Result`.
- `std.concurrent`: `val t = task(() => work())`, then `t.await()`. With `val l = lock()`,
  `l.hold(() => ...)` runs a function while no other thread is in `hold`; `channel()`.
- `std.time`: `nowMillis()`, `millisOf(2024, 2, 28)`, `toDate(millis)`; time zones are in
  `std.zone`.
- `std.decimal`: `decimal("1.10") + d`, `d.toFixed(2)`; `decimalOf(3L)` converts a number.
- `std.http`: `get(url)` answers a `Response` with `status` and `body` and stops when there
  is no connection. `serve(8080, (r) => respond(200, "hi"))` answers requests; `r.path`
  has no query, `r.parameter("name")` is an `Option`. For a free port,
  `val l = listen(0)` of `std.net`, `l.port`, `serveOn(l, handler)`.
- `std.sqlite`: `val db = openSqlite("a.db")`, `db.execute(sql, ["1", "ann"])`; parameters are
  strings.
- `getEnv("HOME")` reads the environment and stops if there is none; ask `hasEnv` first.

## Modules and tests

The names of `std.list`, `std.string`, `std.map`, `std.set`, `std.array`, `std.option`,
`std.result`, `std.math` and `std.format` need no import. A definition of your own comes
first. Every other module has to be imported.

`module shop.price` on the first line makes a file a module; it belongs in
`shop/price.kl`. `import shop.price` brings everything, `import shop.price.{total}`
one name, `import shop.price as P` lets you write `P.total(1)`. Extension methods
come with every import of their module. `private` in front of a definition hides it.

```klassic
import std.test

def fizz(n: Int): String = if(n % 3 == 0) "Fizz" else toString(n)

@test
def threes_are_fizz() = {
  assertEquals(fizz(9), "Fizz")     // `assertNear`, `assertFails(() => ...)` too
  assertEquals(fizz(4), "4")
}
```

`klassic new hello` begins a project with `klassic.toml`; in it `klassic run`,
`klassic build` and `klassic test` need no file.
