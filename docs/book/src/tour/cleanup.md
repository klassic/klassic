# Cleanup Blocks

`cleanup` runs after the associated expression finishes, similar to a
`finally` clause:

```klassic
mutable i = 0
while (i < 10) {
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

A runtime error normally ends the program on the spot. Inside
[`attempt`](../reference/stdlib-modules.md#recovering-from-errors), the
cleanup bodies between the error and the `attempt` run first.
