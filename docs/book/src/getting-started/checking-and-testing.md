# Checking, Testing and Laying Out

## Finding mistakes without running

```bash
klassic check program.kl
klassic check src examples/demo.kl
```

`check` compiles the files, and every `.kl` file in the directories,
without running or writing anything. It prints the place of each mistake with
the line it is in, and exits with status 1 if there was one:

```text
program.kl:1:14: type mismatch: expected Int, found String
  1 | val x: Int = "one"
    |              ^^^^^
program.kl:5:9: undefined variable `totla`; did you mean `total`?
  5 | println(totla)
    |         ^^^^^
```

Type errors are reported for the whole file at once, also by
`klassic build` and `klassic program.kl`. A syntax error ends the
reading of its file.

`klassic check --fix src` also changes the files where there is no doubt how: it
adds missing imports, corrects misspelled names and removes unused imports. It
names each change and reports what is left. `klassic check --json src` prints the
problems as [data for other programs](./ai-assistants.md#the-commands-behind-it).

## Warnings

Code that does nothing is most often a mistake. `check`, `build` and running a
program point it out, and go on:

```text
program.kl:3:3: warning: nothing uses `total`; name it `_total` if that is meant
  3 |   val total = price * count
    |   ^^^^^^^^^
program.kl:4:3: warning: nothing uses this value; `put` changes nothing, it answers with a new value
  4 |   prices.put("tea", 3)
    |   ^^^^^^^^^^^^^^^^^^^^
```

There are warnings about variables and imports nobody uses, variables that are
only assigned, values that are thrown away, statements after a `return`,
`break` or `continue`, and uses of
[deprecated](../reference/deprecation.md) functions. A name that starts with
`_` says that nobody needs to use it.

With `--deny-warnings` a program with warnings is refused, for a check before a
commit:

```bash
klassic --deny-warnings check src
```

## Writing tests

Put `@test` in front of a function without parameters:

```klassic
import std.test

def fizz(n: Int): String = if(n % 3 == 0) "Fizz" else toString(n)

@test
def multiples_of_three_are_fizz() = {
  assertEquals(fizz(9), "Fizz")
  assertEquals(fizz(0), "Fizz")
}

@test
def others_are_numbers() = assertEquals(fizz(4), "4")
```

`klassic test` runs the tests of the files and directories it is given,
or of the current directory. It recognizes `@ test` and `@/*note*/test`
just as the compiler does. It reports syntax errors in files with tests.
It ignores examples of `@test` in complete strings and comments. If a
missing closing quote or `*/` hides a test, it reports the syntax error.

```text
$ klassic test
fizz.kl
  ok    multiples_of_three_are_fizz
  ok    others_are_numbers
2 passed, 0 failed
```

`--name` runs only the tests that have a text in their name, and builds only the
files with such a test:

```bash
klassic test --name fizz
klassic test --name fizz src/fizz.kl
```

A test fails when an error stops it, such as an `assertEquals` that does not
hold. The report names the line of the test:

```text
  FAIL  others_are_numbers
        <stdlib std.test>:14:3: assertEquals: 4 is not four
          at fizz.kl:12:28 in others_are_numbers
```

The value of a test does not matter, so it has to assert what it expects.
[`std.test`](../reference/stdlib-modules.md#stdtest) also has `assertNear` for
numbers with a fraction and `assertFails` for errors, and `assert(condition)`
needs no import. Its `expect...` functions report a failure and
go on, so one test can show several. What a failed test printed is shown
below its name. The exit status is 1 if a test failed, a file did not
compile, or there were no tests.

[`std.property`](../reference/stdlib-modules.md#stdproperty) tries a function with values
made at random and finds the smallest example that fails.

To test that something fails, use
[`attempt`](../reference/stdlib-modules.md#recovering-from-errors).

Every test runs in a process of its own, after the top-level code of its
file. Tests therefore cannot disturb each other's variables, but they do
share the files they write. Tests can stand next to the functions of a
module, or in files of their own that import it. In a program that is
run or built in the usual way, a test is a function that nobody calls.

### Coverage

`--coverage` also says how many of the lines with code the tests have run, and
which ones they have not:

```text
$ klassic test --coverage
fizz_test.kl
  ok    multiples_of_three_are_fizz
1 passed, 0 failed

Lines run by the tests:
  fizz.kl: 1 of 3 (33%), not 5-8
  1 of 3 (33%)
```

Lines behind `partly` have run, but not everything in them, such as one side of an
`if`. The tests themselves do not count. A file that no test imports is
listed as `in no test`. Programs built this way are slower.

To require a minimum on a build server, give an integer from 0 to 100.
This also turns on coverage.

```bash
klassic test --min-coverage 80 src tests
```

Only fully covered lines count. At exactly 80% the command above succeeds if
the tests pass. Below 80% it exits with status 1. A positive minimum also fails
if there are no lines to measure or if any requested file is in no test.
With `--name`, only the selected tests contribute. Give the paths you want
those tests to cover.

### Test reports for other programs

`klassic test --json` writes one JSON object to standard output. The exit
status is the same as for the text report. For example, a test file containing
just `@test def adds() = assert(1 + 1 == 2)` gives this result.

```json
{
  "ok": true,
  "passed": 1,
  "failed": 0,
  "tests": [
    {"file": "calc.kl", "name": "adds", "passed": true, "failure": null}
  ],
  "buildErrors": [],
  "error": null
}
```

`tests` lists results in execution order. A failed test includes its output
and diagnostic in `failure`. Files that could not be read or compiled appear
in `buildErrors`, each with a `file` and `message`. An empty selection or an
interrupted run sets `error`. Check `ok` for the overall result, since a file
that did not build contributes no tests to either count.

With `--coverage`, the `coverage` object includes `covered`, `total`,
`percent` (rounded down, or `null` if there are no lines), `untested` paths and
`files`. Each file lists its path in `file`, its counts in `covered` and
`total`, and one-based line numbers in `missed` and `partial`.
`--min-coverage` adds `minimum` and `meetsMinimum` to the same object.

## Documentation

`klassic doc` describes modules in Markdown. It takes the declarations that a
module does not keep [private](../tour/modules.md), and the comments right above
them:

```bash
klassic doc src/fizz.kl
klassic doc -o doc src
```

The first prints the description. The second writes a file for each module below
`src`, and `index.md` with a list of them. A file that does not begin with
`module` is passed over.

A comment is Markdown itself, so names of types belong between backquotes. What
stands above the first declaration and is separated from it by an empty line is
about the module. For a function that leaves out types, the type the compiler
found is shown below it.

`klassic doc` also knows the standard library. Alone it lists the modules, `klassic
doc --brief std.list` shows a module with one line for each declaration, and
`klassic doc --search "unique elements"` finds declarations by what they are for:
ordinary words do, the names need not be known.

## Laying out

`klassic fmt` gives source files one layout and names the ones it changed.
With `--check` it only names them, and its exit status is 1 if there are
any, for a check before a commit:

```bash
klassic fmt src program.kl
klassic fmt --check .
```

Where a line breaks stays your choice. The formatter sets the rest: two
spaces of indentation for each level, one space around operators and after
commas, `if(` without a space, and at most one empty line in a row. Comments
and strings stay as written. It never changes what a program means, and it
leaves a file with a syntax error alone.
