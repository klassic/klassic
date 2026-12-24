## Incompatible changes

Each of these is a compile error where the old meaning is gone, unless it says
otherwise.

### Numbers

- `Int` has 32 bits. Larger literals need `L`, or a type that says `Long`.
  Arithmetic that does not fit its type stops the program, in every width.
- `Byte` is unsigned (0 to 255). `Short` and the suffix `S` are gone; there is
  `Int16`. `Time#nowMillis()` and `factorial` answer a `Long`.
- `int("12")` and `double("1.5")` are refused: use `String#parseInt` and
  `String#parseDouble`.
- Very large and very small `Double`s print with an exponent, `1.0e300`.
  *Changes output.*

### Null

- Only a type with a `?` holds `null`. `m.get(k)`, `find` and `option` answer
  a `T?`, which has to be tested before it is used.
- `m[k]` is a run-time error for a missing key.
- Comparing a value that is never null with `null` is an error.

### Syntax

- `f(x = 1)` names a parameter. An assignment as an argument needs braces.
- `x[...]` without a space in front of the `[` reads an element. In a collection
  without commas `[x [1]]` still has two elements.
- `[1 -1]` and `[f (x)]` have two elements. `[1 - 1]` and `[f(x)]` have one.
  *Changes results where both readings fit the types.*

### Modules

- Using a name that two imported modules declare is an error. The later import
  used to win; say which one is meant with `import module.{name}`.
- Two extension methods of one name for the same type are an error, and so is one
  with the name of a method the type has anyway.
- The helpers inside the modules of the standard library, those the Book does
  not mention, are private.
- The `stdlib...` functions of the prelude are gone. `std.list` and `std.math`
  have them without the prefix.

- In the body of an extension method, its bare name is the function of that name,
  not the method. The method is `this.name(...)`.

### Types and classes

- Names of types and classes that do not exist, and two definitions of one name,
  are errors.
- A type has one instance of a class, and an instance has exactly the methods of
  its class. `println(zero())` needs a type.
- `def f<a>(x: a): a = 1` is an error: a declared type parameter stands for any
  type. So does a type variable of an instance in its methods.
- Of two instances for a type, `Show<List<Int>>` goes before `Show<List<'a>>`
  whatever their order. *Changes results* where the general one came last.
- `match` has to cover every combination of the fields of a variant.
- `Array` is the name of mutable arrays, not one for an enum of a program.
- `foreach` over something that cannot be walked is an error.
- `Map#fromPairs` answers a map. Its result used to pass for a value of any type.
- `abs(x)` has the type of `x`, and `FileInput#open(path, f)` the type of what `f`
  answers. Both used to pass for a value of any type.

### Library

- `at(s, i)` and `s[i]` of a string stop the program where there is no such
  character. They used to answer an empty string, or the first character for a
  negative `i`.
- `parseIso` stops the program for text that is no date or time, such as
  `2026-02-30` or `2026-01-01T25:00`. It used to count on into the next month or
  day.
- 0.0 and -0.0 are one key of a map or a set, and equal inside a tuple, a record
  or an enum as well. A NaN in a list, a tuple or such equals itself; `nan == nan`
  is still false. `distinct` goes by the same rules. *Changes results.*
- `zip` and `partition` answer tuples instead of nested lists.
- In `std.json`, `JArr` holds a `List<Json>` and `JObj` a `Map<String, Json>`.
  `JReal` is new, and `JNum` holds a `Long`.
- The pattern of `matches` is a regular expression. *Changes results.*
- `indexOf` and `lastIndexOf` count characters. *Changes results for text that is
  not ASCII;* `byteIndexOf` counts bytes.
- Constant paths are read when the program runs, not when it is built.
  *Changes results.*

### Command line

- What follows the file in `klassic program.kl ...` goes to the program. Options
  of `klassic` go in front of it.

## New

- **Language:** `break`, `continue` and `return`; tuples; mutable arrays; default
  and named arguments; list patterns and `case 1 | 2`; `p.copy(y = 3)`; `"""`
  texts; `private` definitions; methods on parameters without a type; run-time
  errors as values with `attempt`.
- **Library:** `std.array`, `std.bytes`, `std.encoding`, `std.hash`, `std.regex`,
  `std.format`, `std.zone`, `std.random`, `std.csv`, `std.net`, `std.http`,
  `std.tls`, `std.concurrent`, `std.decimal`, `std.log`, `std.compress`, `std.postgres`, `std.signal`, `std.gui`, and `extern` for shared libraries of
  the system. The cryptography under `https` is written in Klassic and has not
  been audited.
- **Tools:** `klassic check`, `klassic test` (`--name` picks tests, `--coverage` names
  the lines they do not run), `klassic fmt`, `klassic doc`, `klassic lsp` with
  an extension for Visual Studio Code, projects and packages with
  `klassic.toml`: `klassic new`, `add`, `remove` and `fetch`, versions that are
  chosen among the git tags of a package, and `klassic.lock`. `klassic build` and
  `klassic run` without a file are about the program of the project.
- **License:** Klassic is under the MIT license.
- **Installing:** Homebrew, Scoop and a step for GitHub Actions. Releases carry
  checksums, which the installers compare, and attestations of their origin.
- **Messages:** compile errors show the line, name both types and suggest names;
  all errors of a file come at once. Run-time errors list the calls that led to
  them. Unused variables and imports and code that is never reached are warnings.
- **Targets:** Linux on arm64. Programs carry the names and lines that `gdb`,
  `lldb` and profilers need, on every system.
- **Builds:** a program that has not changed is not compiled again; what was
  built is kept in the user's cache directory (`KLASSIC_CACHE=off` switches this
  off). `klassic check` and `klassic test` work on several files at once. Large
  programs compile in about half the time, small ones that import a large
  module such as `std.http` in less than a fifth. The same program gives the same
  file in every build.
- **Speed:** loops that only compute, without new objects, keep their
  variables in registers. Loops over arrays run up to three times as fast.
  Small functions called in such a loop are written out in it, which makes loops
  over arrays with accessors such as `at(a, x, y)` up to ten times as fast.
  `sort`, `sortBy` and `sortWith` of lists take a tenth of the time, `distinct`,
  `indent` and `unlines` no longer a time that grows with the square of the size.
  `Map#fromLists(keys, values)`, `toMap`, `mapValues`, `filter` and `merge` of
  maps and `Set#fromList` fill a new table in place, in a quarter to half of the
  time.
  Programs that build large data take up to a third less time and half the
  processor time, because helping the collector no longer wakes its threads each
  time.
  Numbers, booleans and characters in lists, maps, sets, tuples, records and
  enums no longer take an object each: a list of 6 million `Int`s is built in
  0.8 seconds instead of 2, and a map of 1.2 million items in 1.5 instead of
  3.6, with less memory.
  `push` and `pop` of arrays take a third of the time, and with them `gunzip`
  less than half.

## Fixed

- A variable of a function with the name of a builtin, such as `tail`, kept other
  functions from using that builtin on a list that holds `Long`s.
- A function with type variables may fill a `mutable` that starts as an empty
  list, map or set. Such functions did not build.
- Comparing tuples, records or enums that hold a list of 100,000s of elements
  ended the program with a segmentation fault.
- `[Show_Int]`, `(p, 3)` or `Array#fromList([p])` did not build where the name
  was a `val` with a `record { ... }` of nothing but functions.
- `cleanup` clauses also run when a run-time error ends the program. They used to
  run only inside `attempt`.
- `-int8(-128)` was 128, and a large `Long` was not always rounded to the nearest
  `Float`.
- `attempt(() => f + 1)` did not build in a program with a variable `f`, and
  neither did a text with `\u0023{`.
- `formatIso` wrote years before 1000 without zeros in front and dates before
  the year 0 wrong. `millisOf(2026, 13, 1)` is the January after.
- `String#parseInt(" 5 ")` is 5, as `isInteger()` says.
- Results that were silently wrong: functions piled up in a loop, folds that
  begin with an empty list, writes to a `mutable` from a function passed on,
  variables, types and extension methods of one name in two modules, and a
  function inside another one with the name of an imported one.
- A loop that only computes, with a `mutable last: Int? = i` inside, left wrong
  numbers in its other variables.
- `foldLeft` works out the list before the value it starts with, as it is
  written. It used to be the other way round.
- `y[i]` printed nothing, or gave no error out of range, when `y` was a list made
  out of `m.get(k)`, and a value that was null matched `case []`.
- An empty collection or a `None` works as a key or an element beside others:
  `m[[]]`, `%[Some(1): "a", None: "b"]`.
- Code for a value that is never there no longer keeps a program from building,
  such as `z.length()` after `if(z == null) return 0` when the map was empty.
- The compiler crashed on `#Node<Int>` with `record Node<a> { value: a; next:
  #Node<a>? }`, and refused some records with a field of type `a?`.
- Some programs with recursive functions, or with `unzip`, kept the compiler busy
  for ever or did not build.
- `_ + 1` works inside `match`, and `long(abs(i))` builds.
- Many programs with type classes did not build: those with instances for generic
  enums, records and tuples, such as `instance Show<Option<'a>> where Show<'a>`,
  with instances that call themselves, and with functions that reach a class
  through others. Functions with a `where` clause or type parameters may call
  each other.
- Records and enums can be used above their declaration.
- The compiler crashed on some values of enums that contain themselves.
- Files and standard input above 1 MiB were cut off. Maps and sets are hash
  tables, and loops written as tail calls do not run out of stack.
- A long program no longer fails with "this many variables outside its functions"
  because of its statements, and compiling one with thousands of functions or
  enums takes a fraction of the time.
- `klassic doc src | head` and the like ended with a crash of the compiler.
- `split`, `lines` and `foreach` over a string crashed the program when there
  were more than about 500,000 parts, lines or characters, and earlier on a
  thread or in deep recursion. `foreach` over a string no longer makes a list of
  all its characters first. `parse` of `std.csv` ran out of stack on long
  files, and `format` took time that grew with the square of the rows.
- A program can keep about 1.9 GB of data alive instead of 380 MB;
  `--gc-hard-max` goes up to 16 GiB (7.9 GB of data) instead of 2 GiB.
  Memory is taken from the system only when it is used. The message about a heap
  that is full names the option.
- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it.
- The collector stopped programs with "runtime invariant violated" when an array
  held more than about 4 million strings or records, and with "remembered set is
  full" when more than a million places held one new value.
- A file operation that failed left the file open: reading a directory as a
  file, writing to a full disk, `Dir#copy` to a place that does not exist. A
  program that received such errors and went on could open nothing any more after
  about a thousand of them. `Process#run` left its pipes when it could not start.
- Anyone who could send a server JSON, headers or numbers that become the keys of
  a map could keep it busy for long with keys that all hash alike. The hash
  now depends on a random number of each run.
- `attempt` receives a stack overflow (`stack overflow`) like any other run-time
  error; it answered with a message that was null. A thread that recursed deeply
  ended the program with "runtime invariant violated". `parse` of `std.json`
  refuses a text nested more than 1000 levels deep, which used up the stack.
- On x86-64, a program with threads did not notice that a file could not be
  written, for example because the disk was full.
