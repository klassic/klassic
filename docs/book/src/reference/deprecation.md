# Deprecation

Mark a `def` with `@deprecated` when it should no longer be used. The
program still builds and runs; every use of the def in your code gets
a warning on stderr that names the def and, when given, your message:

```klassic
@deprecated("use plus instead")
def add(x: Int, y: Int): Int = x + y

def plus(x: Int, y: Int): Int = x + y

println(add(1, 2))   // warning: `add` is deprecated: use plus instead
```

```text
program.kl:6:9: warning: `add` is deprecated: use plus instead
3
```

The message is optional: a bare `@deprecated` reports only the name.
The attribute goes on its own line or on the same line as the `def`,
and works on top-level defs and on methods inside an `extension`
block (a call `value.method()` is then reported):

```klassic
extension (this: String) {
  @deprecated("use shout instead")
  def yell() = this + "!"
  def shout() = this + "!"
}

println("hi".shout())   // no warning
```

Deprecated defs exported by a module are reported however you import
them: `import m`, `import m.{name}`, or `import m as M` with `M.name`.

Uses that are not reported:

- uses inside the body of another deprecated def, so an old wrapper can
  keep calling the old name;
- uses inside the prelude and the standard library;
- uses of a name that your program also binds itself (a `val`, a
  parameter, or a non-deprecated `def` of the same name), because that
  name may refer to your binding.

`@deprecated` and [`@test`](../getting-started/checking-and-testing.md) are the only
attributes; any other `@name` is a parse error.
