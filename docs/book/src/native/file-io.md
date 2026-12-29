# File and Directory I/O

Native binaries talk directly to the OS: raw syscalls (`open`, `read`,
`write`, `unlink`, `mkdir`, `getdents`, and friends) on Linux and
macOS, or the equivalent Win64 `kernel32.dll` calls (`CreateFileA`,
`ReadFile`, `WriteFile`, `DeleteFileA`, `CreateDirectoryA`,
`FindFirstFileA`, and friends) on the Windows target. The language
surface below is identical on every target. Paths are UTF-8 on all of
them; on Windows this takes version 1903 or later.

## Reading

```kl,norun
val content = FileInput#readAll("notes.txt")
println(content)
```

Or stream it line-by-line:

```kl,norun
val lines = FileInput#readLines("notes.txt")
foreach(line in lines) {
  println(line)
}
```

`FileInput#readAll` and `FileInput#readLines` accept both static
literal paths and runtime string paths.

For a file you read in stages, [`using`](../tour/cleanup.md) closes the
file when you leave its block, even on an early return or an error.

```kl,norun
import std.file

val first = using (val file = openFile("notes.txt")) {
  file.readLine()
}
println(first)
```

## Writing

```kl
FileOutput#write("output.txt", "Hello!\n")
FileOutput#append("output.txt", "Another line.\n")
```

You can also write a list of lines in one call:

```kl
FileOutput#writeLines("output.txt", ["one", "two", "three"])
```

## Existence and deletion

```kl
if(FileOutput#exists("scratch.txt")) {
  FileOutput#delete("scratch.txt")
}
```

## Directories

```kl,norun
Dir#mkdir("/tmp/klassic-demo")
Dir#mkdirs("/tmp/klassic-demo/nested/path")

if(Dir#exists("/tmp/klassic-demo")) {
  foreach(entry in Dir#list("/tmp/klassic-demo")) {
    println(entry)
  }
}
```

| Function | Behaviour |
|---|---|
| `Dir#exists(path)` | Boolean |
| `Dir#isFile(path)`, `Dir#isDirectory(path)` | Boolean |
| `Dir#mkdir(path)` | Single directory |
| `Dir#mkdirs(path)` | Whole chain (`mkdir -p`) |
| `Dir#delete(path)` | Single directory |
| `Dir#list(path)` | Entries (no parent path prefix) |
| `Dir#listFull(path)` | Entries with the directory prefix |
| `Dir#copy(src, dst)`, `Dir#move(src, dst)` | Recursive |
| `Dir#current()` | `getcwd` (Windows: `GetCurrentDirectoryA`) |
| `Dir#home()` | `$HOME` (Windows: `%USERPROFILE%`) |
| `Dir#temp()` | `$TMPDIR`, falling back to `/tmp` (Windows: `GetTempPathA`) |

## Callback style

`FileInput#open` runs a callback with an open stream and closes it
afterwards:

```kl,norun
FileInput#open("config.txt", (stream) => {
  println(FileInput#readAll(stream))
})
```

The native compiler tracks the stream's path through the callback so
`FileInput#readAll(stream)`, `FileInput#readLines(stream)`, and `cleanup` blocks all
compose correctly.

## Errors

To handle an error such as a missing file, wrap the entire `using`
expression in [`attempt`](../reference/stdlib-modules.md#recovering-from-errors)
so it also covers opening the file. An uncaught error reports its source
location on standard error and ends the program with a non-zero status.
