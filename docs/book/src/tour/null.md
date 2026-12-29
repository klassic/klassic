# Values That May Be Missing

`null` stands for a value that is not there. Only a type that says so can hold
it: `String?` is a `String` or `null`, `Int?` an `Int` or `null`, and so on for
every type. A plain `String` is always a text.

```klassic
def nickname(name: String): String? = if(name == "Elizabeth") "Liz" else null

val found: String? = nickname("Elizabeth")
println(found)                    // Liz
println(nickname("Ann"))          // null
```

`val name: String = null` does not compile, and neither does using a value that
may be missing as if it were there:

```klassic,norun
nickname("Ann").length()
// this may be null, its type is String?; test it with `if(x != null)` or a
// `match` with `case null` first
```

What a type variable stands for can be nullable as well: a list may be a
`List<Int?>`, and `[1, null]` is one.

## Testing for it

After `if(x != null)` the value is a plain one. The same holds behind `&&` and
`||`, after a `return`, and in a loop with such a condition:

```klassic
def greeting(name: String?): String = {
  if(name == null) return "Hello, whoever you are"
  "Hello, " + name + ", all #{name.length()} letters of you"
}
println(greeting("Ann"))          // Hello, Ann, all 3 letters of you
println(greeting(null))           // Hello, whoever you are
```

This works for variables and for fields such as `person.email`. An assignment to
a `mutable` ends what was known about it. For a `mutable` that a function or a
lambda assigns the test has to be made on a copy, since any call may change it:
`val now = current`.

`match` has a pattern for it, and in the arms below the value is there:

```klassic
def size(text: String?): Int = text match {
  case null => 0
  case t => t.length()
}
println(size(null) + size("four"))   // 4
```

A `match` on such a value without an arm for `null` is an error, and so is a test
for `null` of a value that always is there.

A `match` reads its value once. If a guard changes the variable, later arms
still match the original value. Use the name bound by the pattern to read it:

```klassic
mutable current: Int? = 1
val answer = current match {
  case null => 0
  case _ if { current = null; false } => 0
  case n => n + 1
}
println(answer)                     // 2
println(current)                    // null
```

In the last arm, `current + 1` is a type error. The same rule applies when
matching a field such as `person.email` and a guard replaces `person`.

## Shorter ways

`x ?? other` is `x`, or `other` if `x` is null. `x?.name` and `x?.f()` go on only if
`x` is there; the rest of the chain is left out too, and the answer is null:

```klassic
record City { name: String }
record Person { name: String; home: City? }
def homeOf(p: Person): String = p.home?.name.toUpperCase() ?? "nowhere"

val rome = City { name = "Rome" }
println(homeOf(Person { name = "Ann"; home = rome }))    // ROME
println(homeOf(Person { name = "Bob"; home = null }))    // nowhere
```

`??` binds tighter than comparisons and looser than `+`. Behind it may stand a
`return`, a `continue` or a `fail(...)`:

```klassic
def double(text: String?): Int = {
  val t = text ?? return 0
  t.parseInt() * 2
}
println(double("21") + double(null))              // 42
```

## Where it comes from

`m.get(key)` answers `null` for a key that the map does not have, `find` from
`std.list` when no element fits, and `option` from `std.cli` when the option is
not given. When a key has to be there, `m[key]` is shorter: it answers the plain
value, and stops the program for a key that is missing. Null itself is neither a
key of a map nor an element of a set: putting it in stops the program.

```klassic
val ages = %["ann": 40]
println(ages["ann"] + 1)             // 41
println(ages.get("bob"))             // null
println(ages.getOrElse("bob", 0))    // 0
```

A function that has something to say about why there is no value answers a
`Result`; see [Standard Library Modules](../reference/stdlib-modules.md).
