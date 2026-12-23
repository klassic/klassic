# Cleanup Blocks

`cleanup` runs after the associated expression finishes, similar to a
`finally` clause:

```klassic
mutable i = 0
while(i < 10) {
  i += 1
} cleanup {
  println("loop finished at i = #{i}")
}
```

The cleanup body runs once, after the `while` loop exits.

## Why use it?

The most common idiom is "release this resource regardless of how the
preceding expression ends":

```klassic
FileOutput#write("notes.txt", "hello")
val content = {
  FileInput#readAll("notes.txt")
} cleanup {
  FileOutput#delete("notes.txt")
}
println(content)
```

It also runs when `break`, `continue` or `return` leaves the expression.

A runtime error runs the cleanup bodies around it as well, from the inside
out. They run before
[`attempt`](../reference/stdlib-modules.md#recovering-from-errors) answers with
an `Err`. Where no `attempt` receives the error, its message is written first,
and the program ends with status 1 after the last cleanup body.

`exit(...)` and running out of memory end the program without any cleanup. An
error on one thread ends the whole program and runs only the cleanup bodies of
that thread.
