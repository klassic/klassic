# Threads, Sleep, and Stopwatch

`thread` starts a thread, and `std.concurrent` has what threads need to work
together: tasks, which return a value, locks and channels.

## Threads

```kl
thread(() => {
  println("from a thread")
})
println("from the main thread")
```

`thread(() => { ... })` starts the body on its own OS thread, with its
own stack and GC roots, and the main program carries on at once. Threads
run in parallel with the main program and with each other. When the main
program reaches its end it waits for every thread.

```kl
mutable count = 1
thread(() => {
  count = count + 10        // shared with the main program
  println("thread #{count}")
})
sleep(200)                  // the thread runs while the main program sleeps
println("main #{count}")    // main 11
```

- Variables a thread captures are shared with the code that started it,
  in both directions, including through nested threads. A thread started
  inside a function keeps sharing that function's variables until the
  function returns, and has its own copies from then on.
- What is shared is a variable holding an Int, a Boolean, a Double, an enum
  value or a string. A variable holding a list, a record, a map or a set
  can be read by a thread, but assigning it once a thread shares it is a
  build error (`assigning ... once a native thread shares it`): the thread
  works on its own copy of such values, taken when it starts.
- At most 63 threads exist at a time besides the main program. At this
  limit, `attempt(() => thread(job))` returns `Err(too many threads)`
  to the caller. An unhandled error ends the program with
  `klassic: too many threads`. Deep recursion on a thread's 8 MiB stack
  is reported as `klassic: stack overflow`.
- A runtime error on a thread ends the program.

What two threads change at the same time needs a lock, or goes through a channel;
see below. `count = count + 1` on two threads at once can lose one of the two.

With `--gc=legacy` there are no OS threads: each body is queued and runs
after the main program finishes. Start threads only at the top level of the
program there, not inside an `if`, a loop or a function.

You can also pass a saved lambda value:

```kl
val job = () => println("hello from job")
thread(job)
```

## Tasks

```kl
import std.concurrent

val sizes = ["one", "three", "seven"].map((word) => task(() => word.length()))
println(sizes.map((t) => t.await()))   // [3, 5, 5]
```

`task(() => ...)` computes a value on a thread of its own, and `await()` waits
for it. If the computation fails, `await()` fails in the same way, so
`attempt(() => t.await())` receives it; the program goes on otherwise.
`isDone()` tells whether `await()` would return at once.

## Locks

```kl
import std.concurrent

val guard = lock()
val total = Array#fromList([0])
val workers = [1 2 3 4].map((_) => task(() => {
  foreach(i in [1 2 3 4 5]) { guard.hold(() => { total[0] = total[0] + i }) }
}))
foreach(w in workers) { w.await() }
println(total[0])                      // 60
```

`guard.hold(() => ...)` returns the value of the function, during which no
other thread is in a `hold` of the same lock. The lock is given back when the
function fails, too. Asking for a lock inside its own `hold` waits forever.

The functions of an [HTTP server](../reference/network.md) run on several
threads, so what they change needs a lock.

## Channels

```kl
import std.concurrent

val jobs: Channel<Int> = channel()
val worker = task(() => {
  mutable sum = 0
  jobs.foreach((n) => { sum += n })
  sum
})
foreach(n in [1 2 3]) { jobs.send(n) }
jobs.close()
println(worker.await())                // 6
```

- `send(value)` hands a value over, `receive()` waits for the next one. Each
  value goes to one receiver, in the order in which they were sent.
- `foreach(f)` calls `f` with each value until the channel is closed and empty.
- After `close()` no more can be sent. `receive()` returns what is left and
  then `None`.
- `channel(capacity = 10)` makes `send` wait while ten values are waiting.
- `receiveWithin(millis)` returns `None` when nothing comes in that time.

## Workers

`workers(n)` in `std.workers` starts `n` threads that do whatever they are given,
one thing after another:

```kl
import std.concurrent
import std.workers

val team = workers(4)
val sizes: Channel<Int> = channel()
foreach(word in ["one" "three" "seventeen"]) { team.run(() => sizes.send(length(word))) }
team.close()                           // when all is done, the threads end
println(sizes.receive().getOrElse(0) + sizes.receive().getOrElse(0) + sizes.receive().getOrElse(0))  // 17
```

They can also wait for [connections](../reference/network.md), for thousands at
once: `team.whenMore(c, job, millis, late)` has one of them do `job` as soon as
something arrives over `c`, or `late` when nothing does for so long. A connection
that waits takes no thread. Both functions often end with calling `whenMore` again.
The HTTP server of the library works like this.

With `--gc=legacy`, whose threads run after the main program, waiting for one
never ends.

## A list on all processors

`std.parallel` spreads the work on the elements of a list over the processors:

```kl
import std.parallel

val words = ["one" "three" "seventeen"]
println(words.parallelMap((word) => length(word)))   // [3, 5, 9]
println(words.parallelFilter((word) => length(word) > 3))
words.parallelForeach((word) => { sleep(length(word)) })
```

The results are in the order of the elements, and when elements fail, the error is
that of one of them, as if the loop had met it. It is worth it where the
work on all elements takes some milliseconds. A second argument,
`words.parallelMap(f, 16)`, says how many threads to use: more than there are
processors when the work is mostly waiting, such as for a server. `processors()` is
how many can compute at once, fewer in a container that is limited.

The caller takes part in the work. If the program reaches the thread limit,
the caller and any workers already started finish the remaining parts. This
also applies to nested calls. A failure in the function you pass to
`parallelMap`, `parallelFilter` or `parallelForeach` still reaches the caller.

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

## Wall-clock time

```kl
val nowMs = Time#nowMillis()
println("epoch ms: #{nowMs}")
```

`Time#nowMillis()` returns wall-clock milliseconds since the UNIX
epoch as a `Long`. The native code lowers to
`clock_gettime(CLOCK_REALTIME)` (Windows target:
`GetSystemTimeAsFileTime`, converted from its 100ns-tick FILETIME
epoch to unix millis). That clock jumps when somebody sets it, so
use `stopwatch` for "how long did this take", and `Time#nowMillis` for
"what time is it right now" (timestamps, log lines).

`Time#nanos()` reads the clock of `stopwatch` in nanoseconds. It counts from
some moment in the past, so only the difference of two answers means
something.

## Integer exponentiation

```kl
println(Math#powInt(2, 10))  // 1024
println(Math#powInt(7, 0))   //    1
println(Math#powInt(-2, 3))  //   -8
```

`Math#powInt(base, exp)` computes `base^exp` for non-negative `exp`
using square-and-multiply (O(log exp) multiplies). A result
that does not fit `Int` stops the program with `integer overflow`, like
the rest of Klassic's integer arithmetic.
Negative exponents are rejected at runtime with a stderr
diagnostic.

```kl
println(Math#sqrtInt(99))     //   9 (floor)
println(Math#sqrtInt(100))    //  10
println(Math#gcd(12, 18))     //   6
println(Math#gcd(-12, 18))    //   6 (operates on |a|, |b|)
```

`Math#sqrtInt(n)` floors the integer square root via Newton iteration
(O(log n) divides). Negative `n` is a runtime error.
`Math#gcd(a, b)` is the Euclidean algorithm on the absolute values;
`Math#gcd(0, 0)` is `0`.

## String parsing

```kl
println(String#parseInt("42"))   // 42
println(String#parseInt("-7"))   // -7
println(String#parseInt("" + 5)) // 5
```

`String#parseInt(s)` reads a decimal integer (leading `+`/`-`
optional, no surrounding whitespace). Malformed input, or a number
that does not fit `Int`, is a runtime error; `String#parseLong` reads the
`Long` range.

## Pseudo-random numbers

```kl
Random#seed(42)
println(Random#nextInt(100))    // 69 — deterministic
println(Random#nextInt(100))    // 53
```

`Random#seed(s)` and `Random#nextInt(bound)` share a single LCG state
(Knuth's MMIX constants). The same seed produces the same sequence on
every target. The
generator is fine for shuffling and toy randomness; it is **not**
cryptographically secure.
