# Applications and libraries

These commands are available in a source build after v0.10.0.
Run the following from a directory where you can create two sibling
projects. Each project owns its own `klassic.toml`.

```bash
klassic new --lib my-tools
klassic new demo
cd demo
klassic check
klassic test
klassic run
klassic build
./build/demo
```

Both executions print `Hello, Klassic!`. On Windows use
`build\demo.exe`. The default output name comes from the package name.
Pass `klassic build -o other-name` for a different destination.
Run commands from the project root. Runtime file paths are relative to
the working directory, even when the executable is in `build/`.
Arguments after `klassic run --` reach `CommandLine#args()`.

## Use another package

From `demo/`, run `klassic add ../my-tools`. The CLI reads the package
name from the other manifest and records the path you supplied.

```toml
[package]
name = "demo"

[dependencies]
my-tools = "../my-tools"
```

Replace `demo/src/main.kl` with the following code.

```klassic,norun
import lib_my_tools.{hello}

println(hello("Ada"))
```

Now `klassic run` prints `Hello, Ada!`. Run `klassic build` again to
include changes in the executable. To undo the example, restore the
original import and run `klassic remove my-tools`.

The library template creates `src/lib_my_tools.kl` with a module named
`lib_my_tools`. The prefix and conversion of hyphens to underscores
are naming conventions for the generated file. Imports name modules,
not packages. You can add `src/finance/tax.kl` declaring
`module finance.tax` and import it with `import finance.tax.{rate}`.

- Paths are resolved relative to the manifest that declares them.
  Dependencies can themselves have local dependencies. Use relative
  paths and commit the corresponding source trees together for CI.
- Each package contributes its `src/` to a single module namespace.
  Duplicate names from different packages, missing dependencies,
  package name mismatches and dependency cycles are errors. A shared
  dependency reached along two paths loads once.
- Local packages are read from disk at each invocation. No registry,
  network download, version resolution or lockfile is involved.
  Only run code from dependencies you trust.
- A standalone file outside a project keeps its neighboring module
  lookup. For a file inside a project the closest ancestor manifest
  determines the source roots. Keep imports on separate lines.
- Project module loading is intended for the evaluator and direct
  native backends. Portable backends have their own coverage limits.

## Look up a library

Run `klassic doc` to list the modules embedded in your compiler.
`klassic doc std.csv` prints the declarations from the installed copy
of that module. From the project root, `klassic doc greeting` or
`klassic doc lib_my_tools` works on project and dependency modules.
The command parses source without executing it. It shows declared
signatures, not inferred types or function bodies.

## Check and test

`klassic check` checks the application entry point and its imported
modules without running user code. In a library it checks the generated
`src/lib_<name>.kl` entry. Use `klassic check path/to/file.kl` to
check another file. Checking types does not guarantee that a particular
native backend can compile the program.

`klassic test` runs every `.kl` file under `tests/` in sorted order,
each in its own process. `klassic test --native` first compiles each
test for the host into `build/tests/` and runs it only on successful
compilation. Test files can import modules under `src/`. They can use
`assert`, or the named expectations in `std.test`.

```klassic,norun
import greeting.{hello}
import std.test.{expectEqualsString}

expectEqualsString("greeting", "Hello, Klassic!", hello("Klassic"))
```

Both runners continue after a failing file. The summary counts files,
not individual expectations. Compilation errors, nonzero exits, stderr
lines beginning with `[FAIL] ` (the std.test convention), and empty
test directories produce a nonzero exit status. Reserve that prefix
for test failures. Running a single file with `klassic run` keeps the
usual standalone behavior of `std.test`.

## Try a complete application

From the repository checkout, with a freshly built CLI on PATH:

```bash
cd examples/csv-report
klassic check
klassic test
klassic test --native
klassic run
klassic build
./build/csv-report
```

The application reads `people.csv` and prints
`First customer: Tanaka, Yuki`. The comma is part of a quoted field.
The tests cover a missing row, an empty name, embedded punctuation
and malformed quoting. See [CSV](../reference/stdlib-modules.md#stdcsv).
