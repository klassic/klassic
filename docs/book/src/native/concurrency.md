# Threads, Sleep, and Stopwatch

The native compiler implements three lightweight concurrency / timing
primitives. They are deliberately small — the goal is to cover the
80% of scripting use cases without a full runtime.

## Threads

```kl
thread(() => {
  println("from a queued thread")
})
println("from the main thread")
```

`thread(() => { ... })` queues the body to run after the main expression
finishes. The current native sample surface focuses on literal
bodies and lambda values; future iterations will widen what can be
launched from inside a thread.

With `--gc=generational` on Linux x86-64 the body runs on a real OS
thread instead (its own stack, its own GC roots), as in the evaluator:

```kl
mutable count = 1
thread(() => {
  count = count + 10        // shared with the main program
  println("thread #{count}")
})
sleep(200)                  // the thread runs while the main program sleeps
println("main #{count}")    // main 11
```

- One thread runs Klassic code at a time. A thread gives the others a
  turn where it sleeps or ends, and the main program when it has finished
  (it then waits for every thread). There is no preemption, so a thread
  that never sleeps runs to its end first; the evaluator's threads run in
  parallel, and a program whose output depends on that order may print
  its lines in a different order.
- Variables a thread captures are shared with the code that started it,
  in both directions, including through nested threads. A thread started
  inside a function keeps sharing that function's variables until the
  function returns, and has its own copies from then on.
- What is shared is a variable holding an Int, a Boolean, a Double, an enum
  value or a string. A variable holding a list, a record, a map or a set
  can be read by a thread, but assigning it once a thread shares it is a
  build error (`assigning ... once a native thread shares it`): the thread
  works on its own copy of such values, taken when it starts.
- At most 63 threads exist at a time besides the main program
  (`klassic: too many threads`). Deep recursion on a thread's 8 MiB stack
  is reported as `klassic: stack overflow`.
- A runtime error on a thread ends the program (the evaluator only ends
  that thread).

You can also pass a saved lambda value:

```kl
val job = () => println("hello from job")
thread(job)
```

## Sleep

```kl
sleep(500)   // milliseconds
```

Both literal integer arguments and runtime integer values work. The
native code lowers to `nanosleep` (Windows target: `Sleep`). Negative
arguments emit a source-located diagnostic and exit non-zero.

## Stopwatch

```kl
val elapsed = stopwatch(() => {
  // do work
})
println("took #{elapsed} ms")
```

`stopwatch` accepts a literal `() => ...` lambda or a saved lambda
value, runs the body, and returns the elapsed milliseconds as an
`Int`. The native code lowers to `clock_gettime(CLOCK_MONOTONIC)`
(Windows target: `QueryPerformanceCounter` / `QueryPerformanceFrequency`).

## Weak handles

```kl
enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }

val cache = weakRef(expensiveTree())          // Weak<Tree>
// ...
if (weakAlive(cache)) println("still there")
val tree = weakGet(cache, Leaf(0))            // the tree, or Leaf(0)
```

`weakRef(x)` makes a handle of type `Weak<a>` that does not keep `x`
alive. `weakGet(handle, fallback)` answers the referent while the
collector has not reclaimed it and `fallback` afterwards;
`weakAlive(handle)` asks without making the referent reachable again.

- Native builds need `--gc=generational`; the referent and the fallback
  must be heap objects (enum values and nominal records, not strings,
  numbers or collection literals). At most 4096 referents can be weakly
  held at once (`weakRef: too many weak handles`); a handle whose
  referent died costs nothing.
- A referent dies when a collection finds nothing else holding it, which
  is some time after the last strong reference is gone. In the evaluator,
  which has no collector, it never dies. Do not print a handle: its
  representation differs between the two.

## Wall-clock time

```kl
val nowMs = Time#nowMillis()
println("epoch ms: #{nowMs}")
```

`Time#nowMillis()` returns wall-clock milliseconds since the UNIX
epoch. Same surface in eval and native — the native code lowers to
`clock_gettime(CLOCK_REALTIME)` (Windows target:
`GetSystemTimeAsFileTime`, converted from its 100ns-tick FILETIME
epoch to unix millis). Use `stopwatch` for "how long did this take",
and `Time#nowMillis` for "what time is it right now" (timestamps, log
lines, deadlines).

## Integer exponentiation

```kl
println(Math#powInt(2, 10))  // 1024
println(Math#powInt(7, 0))   //    1
println(Math#powInt(-2, 3))  //   -8
```

`Math#powInt(base, exp)` computes `base^exp` for non-negative `exp`
using square-and-multiply (O(log exp) multiplies). Result wraps on
i64 overflow — same as the rest of Klassic's integer arithmetic.
Negative exponents are rejected at runtime with a stderr
diagnostic.

```kl
println(Math#sqrtInt(99))     //   9 (floor)
println(Math#sqrtInt(100))    //  10
println(Math#gcd(12, 18))     //   6
println(Math#gcd(-12, 18))    //   6 (operates on |a|, |b|)
```

`Math#sqrtInt(n)` floors the integer square root via Newton iteration
(O(log n) i64 divides). Negative `n` is a runtime error.
`Math#gcd(a, b)` is the Euclidean algorithm on the absolute values;
`Math#gcd(0, 0)` is `0`.

## String parsing

```kl
println(String#parseInt("42"))   // 42
println(String#parseInt("-7"))   // -7
println(String#parseInt("" + 5)) // 5
```

`String#parseInt(s)` reads a decimal integer (leading `+`/`-`
optional, no surrounding whitespace). Malformed input is a runtime
error. Native build folds literal/static-string arguments at compile
time and emits a strict parser for fixed-buffer runtime strings such
as concatenation or input-derived values.

## Pseudo-random numbers

```kl
Random#seed(42)
println(Random#nextInt(100))    // 69 — deterministic
println(Random#nextInt(100))    // 53
```

`Random#seed(s)` and `Random#nextInt(bound)` share a single LCG state
(Knuth's MMIX constants). The same seed produces the same sequence in
both eval and native modes — the cli_smoke suite pins this. The
generator is fine for shuffling and toy randomness; it is **not**
cryptographically secure.
