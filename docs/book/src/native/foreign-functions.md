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

Linux on arm64 does not have `extern` yet: a program that calls one does not
build for it, and neither does one that opens a `std.gui` window.

A library exists on one system only, so a program with an `extern` builds for
any target and runs where its libraries are.

## Types

| Klassic | C, as an argument | C, as a result |
| --- | --- | --- |
| `Int` | `int` | `int` |
| `Long` | any 64-bit integer or pointer | the same |
| `Double` | `double` | `double` |
| `String` | `const char *`, zero-terminated UTF-8 | copied up to the zero; `""` for `NULL` |
| `Unit` | | `void` |

A `String` argument is a copy that lasts for the call, so a library that keeps
the pointer must be given memory of its own. The arguments of one call share
128 KiB for their copies. Variadic functions, `float`, structures passed by
value and C callbacks are not supported.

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
loader; a program without one stays a static executable.
