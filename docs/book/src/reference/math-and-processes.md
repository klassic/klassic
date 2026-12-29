# Math and Processes

## Floating-point math

These take and return `Double` (except `round`, which returns an
`Int`). They complement the integer helpers (`Math#powInt`,
`Math#sqrtInt`, `Math#gcd`) and `sqrt`, `floor`, `ceil` and `abs`.
Their results are the same on every platform: Klassic computes them
itself instead of calling the system's math library.

`floor`, `ceil`, `round` and `int` make an `Int` of a `Double`: `floor` goes down,
`ceil` up, `round` to the nearest, a half away from zero, and `int` drops the digits
behind the point. `floor(-2.5)` is `-3`, `int(-2.5)` is `-2`.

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

## Parsing numbers

`String#parseDouble(s)` parses a floating-point literal, like
`String#parseInt` and `String#parseLong` for integers. These parsers, their
`isInt`, `isLong` and `isDouble` checks, and the forms with a fallback ignore
ASCII spaces and character codes 9 through 13 at either end. Other characters,
including a non-breaking space or an ideographic space, stay part of the input.

The forms that do not stop the program are in `std.string`:

```klassic
import std.string

println("42".toIntOr(0))      // 42
println("oops".toIntOr(-1))   // -1
println("4.2".isFloat())      // true
println("x".isInteger())      // false
```

See [Strings](../tour/strings.md) for the full surface, including the
`String#parseIntOr` / `String#parseDoubleOr` builtin forms, `format`,
`padStart` and `padEnd`.

## Running a subprocess

`Process#run(command, args)` runs an external command and returns a
record `{ stdout, stderr, exitCode }`. `command` is the program name
(or path); `args` is a `List<String>` of arguments.

It works on every target. A program name without a `/` is looked up in
each `PATH` directory; Windows also looks next to the running program and
in the current and system directories. On Windows a batch file (`.bat`,
`.cmd`) is run only without arguments, because its interpreter could read
an argument as a command. A program that cannot be started reports
`exitCode = -1` with the error text in `stderr`, and so does a program
killed by a signal.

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

To talk to a program while it runs, use `startProcess` of
[`std.process`](./stdlib-modules.md#stdprocess).
