# Resource Cleanup with `auto`, `using` and `finally`

Use `auto` to manage a resource until the end of the current block.
Use `using` to give the resource its own, shorter block. Use `finally` for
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
  auto input = openFile(path)
  input.readAll()
} finally {
  delete(path)
}
println(text)  // hello
```

Leaving the inner block flushes the pending write before the read.
The outer block returns the text it read. Its local `auto` binding disposes
the input before `finally` deletes the temporary file. The text remains
available because it is independent of the file.

A `using` binding is a `val` scoped to the block. You can give it a type,
as in `using (val input: File = openFile(path))`. To close a file you
already have, write `using (input) { input.readAll() }`.

See [`std.file`](../reference/stdlib-modules.md#stdfile) for more ways to
open a file.

## Other resources

The prelude defines `typeclass Disposable<'a> where { dispose: ('a) => Unit }`.
Both forms require a unique instance. You can omit the binding in a
`using` block when the body needs no name for the value.

```klassic
record Trace { name: String }
instance Disposable<Trace> where {
  def dispose(item: Trace): Unit = println("close " + item.name)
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

## Migrating from a close method

Move the release operation to a `Disposable` instance. If an existing
`close` operation has additional options, keep the method and have the
instance call it with the usual defaults. The names `close` and `dispose`
alone do not provide an instance. Export the instance for use across modules.
For generic code, write the constraint on the function.

```klassic
def finish<'a>(item: 'a): Unit where Disposable<'a> = {
  auto owned = item
  ()
}
```

An `auto` binding is immutable and local to the innermost block.
Each initializer runs once. Successful acquisitions unwind in reverse
order, including when a later acquisition fails.

## Keeping references in scope

Hand over an unshared value. After `using (input)`, the original handle
cannot be used again. Assigning a fresh handle to a mutable variable is
allowed. The old handle is still disposed. Avoid existing aliases, a
second owner and manual disposal of a managed value.

You can borrow the resource in a helper or in a callback that runs
immediately. An independent result such as `input.readAll()` may leave the
block. Returning the resource, storing it in an outer array or keeping a
closure that captures it is a compile-time error. An instance of
`Disposable` must also release its argument without keeping a reference.
When the compiler cannot establish how a call uses a reference, it rejects
the transfer. Rebuild older compiled libraries to publish these facts.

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
receives the error after cleanup. If both the body and `dispose` fail,
`attempt` returns an `Err` with the error from `dispose`. The same rule
applies when a `finally` or `cleanup` clause fails.

Without an enclosing `attempt`, Klassic reports the original error first,
then any errors during cleanup, and exits with status 1. An uncaught error
on one thread ends the whole program and runs only that thread's cleanup.
`Process#exit` and running out of memory end the program without cleanup.
