# Standard Streams and the Environment

Generated executables observe the process environment that they are
launched in — not the environment that built them.

## Standard input

```kl,norun
val all = StandardInput#all()
println("Read #{length(all)} bytes")

val lines = StandardInput#lines()
foreach(line in lines) {
  println("> " + line)
}
```

Aliases: `stdin()` and `stdinLines()` work as shorthand for
`StandardInput#all()` and `StandardInput#lines()`.

Both batch calls wait for the end of input. For a native request/reply
program, create one [`std.process` reader](../reference/stdlib-modules.md#stdprocess)
and keep it for the lifetime of the pipe.

```kl,norun
import std.process.{stdinReader}

val input = stdinReader()
while(true) {
  input.readLine() match {
    case Some(line) => println(line)
    case None => break
  }
}
```

## Standard output / error

```kl
println("normal output")        // → stdout
printlnError("warning")         // → stderr
```

`print` and `printError` do the same without ending the line. All four take
a value of any type. Bytes that are not text are read and written with
[`std.bytes`](../reference/stdlib-modules.md#stdbytes).

## Command-line arguments

```kl
val rest = CommandLine#args()
println("got #{size(rest)} arguments")
foreach(a in rest) {
  println(a)
}
```

`args()` is shorthand for `CommandLine#args()`. Both forms strip
`argv[0]` (the binary path).

## Process exit

```kl,norun
if(size(args) == 0) {
  printlnError("usage: tool <input>")
  Process#exit(1)
}
```

`exit(code)` is also accepted.

## Environment variables

```kl
if(Environment#exists("DEBUG")) {
  println("DEBUG=" + Environment#get("DEBUG"))
}

foreach(entry in Environment#vars()) {
  println(entry)
}
```

Aliases:
- `getEnv(name)` for `Environment#get`
- `hasEnv(name)` for `Environment#exists`
- `env()` for `Environment#vars`

On the Windows target, `Environment#get` / `Environment#exists` resolve
names case-insensitively (matching Windows' own semantics — the OS
stores `Path`, not `PATH`), while on Linux and macOS lookups are
case-sensitive.

## Sample CLI tool

```kl,norun
val args = CommandLine#args()
if(size(args) != 1) {
  printlnError("usage: cat <path>")
  Process#exit(1)
}

val path = head(args)
if(!FileOutput#exists(path)) {
  printlnError("error: " + path + " does not exist")
  Process#exit(2)
}

println(FileInput#readAll(path))
```

```bash
klassic build cat.kl -o kat
./kat hello.kl
```
