# The REPL

Run `klassic` with no arguments to enter the read-eval-print loop. Each
entry is compiled to a native executable together with the definitions
you made earlier, run, and its value and type are printed:

```text
$ klassic
> 1 + 2
3: Int
> val x = 10
(): Unit
> x * 4
40: Int
> def double(n: Int): Int = n * 2
(): Unit
> double(21)
42: Int
> :history
1: 1 + 2
2: val x = 10
3: x * 4
4: def double(n: Int): Int = n * 2
5: double(21)
> :exit
```

An entry whose value is `()` (a `val`, `def`, `record`, `enum`, ...) is
kept and replayed in front of every later entry, so its names stay
visible. Output it prints while being replayed is hidden.

## Commands

| Command | Action |
|---|---|
| `:help` | Show the commands. |
| `:history` | Show every entry you have evaluated this session. |
| `:load <path>` | Add the definitions in `<path>` to the session. |
| `:reset` | Forget every definition in the session. |
| `:exit` / `:quit` | Leave the REPL. `Ctrl-D` on an empty line works too. |

## Multi-line input

The REPL keeps reading until braces, brackets, parentheses, and string
literals close:

```text
> def fact(n: Int): Int = {
|   if (n < 2) 1 else n * fact(n - 1)
| }
(): Unit
> fact(5)
120: Int
```

## Persisted state

REPL state is per-process; closing the REPL throws away every binding.
For longer experiments, write the code to a `.kl` file and `:load` it.
The REPL accepts what the native compiler accepts; a construct it does
not support yet is reported as a build error.
