# Pending Builtins

A handful of builtins type-check but are not implemented by the native
backend yet. They worked under the former evaluator; today any program
that uses them (through `klassic build`, `klassic file.kl`, `klassic -e`,
or the REPL) fails with the source-located `native call target is not
supported by the native compiler yet` diagnostic. They are listed here
with their intended behaviour until the native compiler supports them.

## Floating-point math

These take and return `Double` (except `round`, which returns an
`Int`). They complement the native-friendly integer helpers
(`Math#powInt`, `Math#sqrtInt`, `Math#gcd`). `sqrt`, `floor`, `ceil`,
`abs` and `double` already build natively and are not listed here.

When every operand is known at compile time, the native compiler folds
these calls to their result, so the example below builds today. They are
still pending for operands that are only known while the program runs.

| Builtin | Example | Result |
|---|---|---|
| `round(x)` | `round(3.7)` | `4` (Int) |
| `pow(b, e)` | `pow(2.0, 10.0)` | `1024.0` |
| `sin(x)` / `cos(x)` / `tan(x)` | `sin(0.0)` | `0.0` |
| `asin(x)` / `acos(x)` / `atan(x)` | `atan(1.0)` | `0.7853981633974483` |
| `atan2(y, x)` | `atan2(1.0, 1.0)` | `0.7853981633974483` |
| `exp(x)` | `exp(0.0)` | `1.0` |
| `log(x)` / `log10(x)` / `log2(x)` | `log2(8.0)` | `3.0` |

```klassic
println(round(3.7))         // 4
println(pow(2.0, 10.0))     // 1024.0
println(log2(8.0))          // 3.0
println(atan2(1.0, 1.0))    // 0.7853981633974483
```

`String#parseDouble(s)` parses a floating-point literal, mirroring the
native-supported `String#parseInt`. Like the math builtins, it builds
when its argument is a compile-time constant string.

## Formatting and padding

`format`, `padStart`, and `padEnd` are covered on the
[Strings](../tour/strings.md) tour page; they are pending too.

## Recoverable parsing

The non-aborting parse builtins are pending as well:

```klassic
println("42".toIntOr(0))      // 42
println("oops".toIntOr(-1))   // -1
println("4.2".isFloat())      // true
println("x".isInteger())      // false
```

See [Strings → Parsing numbers](../tour/strings.md) for the full
surface, including the `String#parseIntOr` / `String#parseDoubleOr`
builtin forms and the `std.string` free functions.

## Running a subprocess

`Process#run(command, args)` runs an external command and returns a
record `{ stdout, stderr, exitCode }`. `command` is the program name
(or path); `args` is a `List<String>` of arguments.

It builds natively for Linux x86-64. It is still pending on Windows and
on Apple Silicon. A program name without a `/` is looked up in each
`PATH` directory. A program that cannot be started reports
`exitCode = -1` with the error text in `stderr`, and so does a program
killed by a signal. Each of `stdout` and `stderr` holds at most 64 KiB.

```klassic,norun
val result = Process#run("echo", ["hello"])
println(result.exitCode)                       // 0
println("[" + result.stdout + "]")             // [hello\n]
println("[" + result.stderr + "]")             // []
```

`stdout` and `stderr` are captured verbatim — note that `echo` appends
its own trailing newline. A non-zero `exitCode` is reported, not
thrown:

```klassic,norun
val failed = Process#run("false", [])
println(failed.exitCode)                        // 1
```
