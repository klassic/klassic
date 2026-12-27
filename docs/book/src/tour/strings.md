# Strings

A Klassic string is a sequence of characters (Unicode code points):
lengths and positions count characters. In memory it is one contiguous
run of UTF-8 bytes, not a list. Automatic garbage collection means you
never manage a string's storage yourself — a literal, an
interpolated result, and the output of a loop that concatenates in
a `mutable` are all just `String` values, managed identically by
the GC.

## Literals and interpolation

```klassic
val name = "Klassic"
val greeting = "Hello, #{name}!"
println(greeting)   // Hello, Klassic!
```

`#{...}` evaluates an arbitrary expression and splices its rendering
into the surrounding string. A hole is parsed with the full expression
grammar, so it may contain blocks, `match`, and even nested interpolated
strings to any depth:

```klassic
val x = 9
println("outer #{ "inner #{x}" }")   // outer inner 9
```

A character can be written by its number, `\uXXXX` with four
hexadecimal digits or `\u{X}` with up to six. The other escapes are
`\n`, `\r`, `\t`, `\b`, `\f`, `\"` and `\\`. A `#{` that is only text is
`\u0023{`.

```klassic
println("\u3042 \u{1F600}")   // あ 😀
```

Three quotes hold text as it stands, over several lines if need be. Quotes
and backslashes mean themselves there; `#{...}` still works. A line break
right behind the opening quotes is not part of the text:

```klassic
val name = "ann"
println("""{"name": "#{name}", "path": "C:\new"}""")
println("""
first line
second line""")
```

A line of such a text ends in `\n`, also when the source file itself ends its
lines the Windows way, in `\r\n`.

## Concatenation

```klassic
val parts = "foo" + "bar"
val mixed = "count = " + 42
```

## Common operations

| Function | Behaviour |
|---|---|
| `length(s)` | Character (code point) count |
| `substring(s, i, j)` | Characters `[i, j)`; positions outside `s` mean its ends, and `s.substring(i)` goes to the end |
| `at(s, i)`, `s[i]` | One-character string at index; a run-time error if there is none |
| `trim(s)`, `trimLeft(s)`, `trimRight(s)` | Strip ASCII whitespace |
| `toLowerCase(s)`, `toUpperCase(s)` | ASCII case shift |
| `replace(s, from, to)` | Replace first occurrence |
| `replaceAll(s, from, to)` | Replace every occurrence |
| `startsWith(s, prefix)`, `endsWith(s, suffix)` | Boolean predicates |
| `contains(s, needle)` | Whether `needle` occurs |
| `indexOf(s, needle)`, `lastIndexOf(s, needle)` | Character position of the first / last occurrence, or -1; `s.indexOf(needle, from)` looks from a character on |
| `repeat(s, n)` | Concatenate `s` with itself `n` times |
| `reverse(s)` | UTF-8 aware reverse |
| `split(s, delimiter)` | Returns a list of segments |
| `join(parts, separator)` | Inverse of `split` |

Method-style calls work too:

```klassic
val tidy = "  Klassic  ".trim().toUpperCase()
println(tidy)   // KLASSIC
```

To take a string apart into its bytes, or to scan a long text quickly,
use the [byte operations of `std.string`](../reference/stdlib-modules.md#stdstring).

Strings also order lexicographically by code point, so `<`, `<=`, `>`,
and `>=` work on text and `std.list.sort` can sort it:

```klassic
import std.list.{sort}
println("apple" < "banana")   // true
println(sort(["banana", "apple"]))   // [apple, banana]
```

## Formatting and padding

`format(template, args)` fills each `{}` placeholder from the `args`
list in order, rendering every element with `toString`; there is no `%d` or `%s`. A literal
brace is written `{{`. `padStart` / `padEnd` widen a string to a
target width with a chosen pad string; both have method twins.

```klassic
println(format("Hello, {}! You have {} messages.", ["Klassic", "3"]))
                              // Hello, Klassic! You have 3 messages.
println(format("{{not a slot}} {}", ["filled"]))
                              // {not a slot} filled
println(padStart("7", 3, "0"))    // 007
println(padEnd("7", 3, "."))      // 7..
println("42".padStart(5, " "))    //    42
```

The `args` list is homogeneous like every Klassic list, so format an
all-`Int` or all-`String` list — mix types by converting to strings
first.

## Text shaping with std.string

`std.string` adds a few text-shaping helpers on top of the builtins.
`count(s, sub)` counts non-overlapping occurrences;
`capitalize(s)` upper-cases the first byte; `unlines(xs)` is the
inverse of splitting on newlines; `indent(s, n)` prefixes every line
with `n` spaces; `stripPrefix` / `stripSuffix` remove an affix when it
is present (and leave the string untouched otherwise).

```klassic
import std.string.{count, capitalize, unlines, indent, stripPrefix, stripSuffix}

println(count("banana", "a"))              // 3
println(capitalize("hello"))               // Hello
println(unlines(["a", "b", "c"]))          // a / b / c (newline-joined)
println(indent("line1\nline2", 2))         //   line1 /   line2
println(stripPrefix("foobar", "foo"))      // bar
println(stripSuffix("foobar", "bar"))      // foo
```

Each has a method twin so you can chain off a `String` value:
`.count(sub)`, `.capitalized()`, `.indented(n)`,
`.withoutPrefix(p)`, and `.withoutSuffix(s)`.

```klassic
import std.string

println("banana".count("a"))               // 3
println("hello".capitalized())             // Hello
println("foobar".withoutPrefix("foo"))     // bar
```

## Parsing numbers

`text.parseInt()`, `text.parseLong()` and `text.parseDouble()` parse a string, which
may have space around the number, or abort on bad input. `String#parseInt(text)`
and so on are the same as functions. The recoverable variants never crash: `toIntOr(d)` /
`toDoubleOr(d)` fall back to `d`, and `isInteger()` / `isFloat()`
report whether a parse would succeed. `String#parseLong`,
`toLongOr(d)` and `isLong()` do the same for the `Long` range.

```klassic
import std.string

println("42".parseInt())            // 42
println("3.14".parseDouble())       // 3.14

println("42".toIntOr(0))            // 42
println("oops".toIntOr(-1))         // -1
println("3.14".toDoubleOr(0.0))     // 3.14
println("nope".toDoubleOr(0.0))     // 0.0

println("42".isInteger())           // true
println("4.2".isFloat())            // true
println("x".isInteger())            // false

println("3000000000".isInteger())   // false
println("3000000000".toLongOr(0L))  // 3000000000
```

The same operations are available as free functions under
`import std.string.{parseInt, parseLong, parseDouble, parseIntOr, parseLongOr, parseDoubleOr}`.

## Building strings at runtime

Growing a string in a loop needs no special API — `+` and
interpolation both work on a `mutable` binding, and the GC manages
the result exactly like any other value:

```klassic
mutable greeting = "Hello"
greeting = greeting + ", world!"
println(greeting)   // Hello, world!
```
