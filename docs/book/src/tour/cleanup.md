# Resource Cleanup with `using` and `finally`

Use `using` to close a resource when you leave a block. Use `finally` for
other work that must happen on the way out, such as deleting a temporary
file.

## Opening and closing a file

```klassic
import std.file

val path = temporaryFile()
val text = {
  using (val output = createFile(path)) {
    output.write("hello")
  }
  using (val input = openFile(path)) {
    input.readAll()
  }
} finally {
  delete(path)
}
println(text)  // hello
```

The first block closes the file and flushes the pending write before the
second block opens it. The second block returns the text it read. Both
`using` and `finally` preserve the value of the body, so `text` is still
available after the file has been deleted.

A `using` binding is a `val` scoped to the block. You can give it a type,
as in `using (val input: File = openFile(path))`. To close a file you
already have, write `using (input) { input.readAll() }`.

See [`std.file`](../reference/stdlib-modules.md#stdfile) for more ways to
open a file.

## Other resources

Any value with a callable `close(): Unit` method works, including one you
define with an extension. You can omit the binding when the body needs no
name for the value.

```klassic
record Trace { name: String }
extension (this: Trace) {
  def close(): Unit = println("close " + this.name)
}

val outer = Trace { name = "outer" }
val answer = using (outer) {
  using (Trace { name = "inner" }) { 42 }
}
println(answer)
```

This prints `close inner`, then `close outer`, then `42`. Each `using`
evaluates its resource expression once. It closes that same value even if
the body reassigns the variable that supplied it. If acquisition fails,
the body is skipped and there is no resource to close. An enclosing
`using` still closes its own resource.

## Leaving a block

`finally { ... }` and `cleanup { ... }` mean the same thing. The clause
runs once when the expression before it finishes. Here it runs after the
whole loop.

```klassic
mutable i = 0
while(i < 10) {
  i += 1
} cleanup {
  println("loop finished at i = #{i}")
}
```

A `break`, `continue` or `return` runs the cleanup for each block it
leaves, from the inside out. A runtime error follows the same order.

An enclosing [`attempt`](../reference/stdlib-modules.md#recovering-from-errors)
receives the error after cleanup. If both the body and `close()` fail,
`attempt` returns an `Err` with the error from `close()`. The same rule
applies when a `finally` or `cleanup` clause fails.

Without an enclosing `attempt`, Klassic reports the original error first,
then any errors during cleanup, and exits with status 1. An uncaught error
on one thread ends the whole program and runs only that thread's cleanup.
`Process#exit` and running out of memory end the program without cleanup.
