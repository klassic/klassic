# Calling C Libraries

`extern` declares a function of a shared library of the system, and a program
calls it like any other function:

```klassic,norun
extern "libc.so.6" def strlen(s: String): Long
extern "libm.so.6" def power(a: Double, b: Double): Double = "pow"

println(strlen("klassic"))   // 7
println(power(2.0, 10.0))    // 1024.0
```

The string after `extern` names the library as the system's loader knows it:
`"libc.so.6"` on Linux, `"kernel32.dll"` on Windows,
`"/usr/lib/libSystem.B.dylib"` on macOS. The name after `=` is the library's
own name for the function, when it differs from yours. No C compiler or linker
is involved: Klassic writes the import tables itself.

A library exists on one system only, so a program with an `extern` builds for
any target and runs where its libraries are.

## Types

| Klassic | C, as an argument | C, as a result |
| --- | --- | --- |
| `Int` | `int` | `int` |
| `Long` | any 64-bit integer or pointer | the same |
| `Int8` ... `UInt64` | the integer of that size | the same |
| `Double`, `Float` | `double`, `float` | the same |
| `String` | `const char *`, zero-terminated UTF-8 | copied up to the zero; `""` for `NULL` |
| `String?` | the same, or `NULL` for `null` | the same, but `null` for `NULL` |
| a record of numbers | the structure, by value | the same |
| `(Int, Double) => Int` | a pointer to a function | |
| `Unit` | | `void` |

A `String` argument is a copy that lasts for the call, so a library that keeps
the pointer must be given memory of its own. Small arguments share a 128 KiB
buffer. When the UTF-8 bytes and their terminating zeros do not fit, the
runtime requests temporary memory for the call. This also works in a nested
callback. A returned string is copied before that memory is released.
If the request fails, the runtime reports an error before calling C.

### Structures

A `record` whose fields are numbers, or records of numbers, is passed and
returned by value. Its fields have the types and the order of those in C:

```klassic,norun
record Division { quotient: Int; remainder: Int }

extern "libc.so.6" def div(a: Int, b: Int): Division

println(div(17, 5).remainder)   // 2
```

### Functions with `...`

Write `...` where C has it, and after it the arguments that this declaration
passes. Another combination of types is another declaration of the same symbol:

```klassic,norun
extern "libc.so.6" def printInt(format: String, ..., value: Int): Int = "printf"
extern "libc.so.6" def printTwo(format: String, ..., a: Double, b: String): Int = "printf"
```

### Functions that C calls

A parameter with a function type takes a lambda or a function, which the
library can call until the foreign call returns:

```klassic,norun
extern "libc.so.6" def malloc(size: Long): Long
extern "libc.so.6" def sort(values: Long, count: Long, size: Long, compare: (Long, Long) => Int): Unit = "qsort"

val values = malloc(24L)
__pokeWord(values, 30L)
__pokeWord(values + 8L, 10L)
__pokeWord(values + 16L, 20L)
sort(values, 3L, 8L, (a, b) => int(__peekWord(a) - __peekWord(b)))
println(__peekWord(values))     // 10
```

Its parameters are numbers and strings, its result is a number or `Unit`. The
library must call it on the thread that made the call. A run-time error in it
ends the program, unless an `attempt` inside the function receives it: one
around the foreign call does not. Calling it after the foreign call returned is
a run-time error too.

A library that keeps a function and calls it later gets its address from
`__lasting(signature, f)`. The signature has a letter for each parameter and,
after a `>`, one for the result: `i` for `Int`, `l` for `Long`, `d` for `Double`,
`v` for nothing.

```klassic,norun
extern "libexample.so" def onEvent(handler: Long): Unit

mutable events = 0
onEvent(__lasting("i>v", (kind: Int) => { events += 1 }))
```

The function lasts as long as the program, or until the same place in the program
is reached again, whose new function then takes over. At most 64 places can call
`__lasting`. It must be called on the main thread, during another foreign call,
such as the one that waits for events.

### Functions found at run time

An `extern` without a library calls the function whose address is its first
argument, such as one that the loader looked up or an entry of a table of
functions. The function itself gets the others:

```klassic,norun
extern "libc.so.6" def dlsym(library: Long, name: String): Long
extern "" def measure(function: Long, text: String): Long

println(measure(dlsym(0L, "strlen"), "klassic"))   // 7
```

### Memory

A pointer is a `Long`. To fill in or read a structure, allocate memory with the
library's own allocator and use these:

- `__peekByte(address)`, `__pokeByte(address, byte)`
- `__peekWord(address)`, `__pokeWord(address, value)` for 64 bits
- `__stringAt(address)`: the zero-terminated string there

Nothing checks an address: a wrong one crashes the program.

## Threads

Foreign functions can be called from the main thread only. A call from another
thread is a run-time error.

On Linux, a program with an `extern` is dynamically linked and needs glibc's
loader, or musl's when it names musl's C library, `"libc.musl-x86_64.so.1"` or
`"libc.musl-aarch64.so.1"`. A program without one stays a static executable that
runs with either.
