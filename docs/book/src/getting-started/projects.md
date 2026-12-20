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
  network download or version resolution is involved.
  Only run code from dependencies you trust.
- A standalone file outside a project keeps its neighboring module
  lookup. For a file inside a project the closest ancestor manifest
  determines the source roots. Keep imports on separate lines.
- Project module loading is intended for the evaluator and direct
  native backends. Portable backends have their own coverage limits.

## Install a tagged Git library

Git is required for importing, restoring missing releases, listing
available versions and updating dependencies. From the application
directory, supply an HTTPS repository URL or a path to a local Git
repository. For example, if the sibling library above has been committed
and tagged `v1.2.0`, install it in a fresh application with:

```sh
klassic add --git ../my-tools --version "^1.2"
klassic lock
klassic lock --check
```

The highest matching semantic version wins. Both `v1.2.0` and `1.2.0`
are valid tags. Use `"=1.2.0"` for an exact release. A stable requirement
skips prereleases. The library needs a root `klassic.toml` and a `src/`
directory. If present, `package.version` must match the tag without the
`v` prefix. Every dependency must be inside the same repository, using
relative paths with forward slashes. Run `klassic vendor` in the library
before tagging it if it depends on sibling packages. Symlinks and Git
submodules anywhere in the tagged tree are unsupported.

Review the copied source and licenses. Commit `klassic.toml` and
`klassic.lock` together. The manifest records the Git source, allowed
version range and local path. The lock records the source and range,
selected version, exact commit and source fingerprints. Avoid credentials
in URLs and machine-specific paths in shared manifests.

### Reproduce a build

```sh
klassic fetch --locked
klassic test
klassic build
```

Missing Git packages are restored by commit, even if newer tags now
match the same range. The server must still serve that commit. For
local Git paths the same repository must be accessible at that path.
Existing packages are checked without contacting Git. A checksum
mismatch fails the command. Neither the lock nor the manifest changes.
For fully offline checkouts, include `packages/` in version control.
Ordinary path dependencies must still be supplied separately.

### Plan and apply an upgrade

```sh
klassic outdated
klassic update my-tools
klassic test
```

`outdated` lists the locked version, highest allowed tag and latest stable
tag for each direct Git dependency. It reads tag names only. An actual
update also checks the package manifest. With `^1.2`, a project locked
to 1.10.0 can move to 1.12.0 while 2.0.0 remains outside the range.

| Requirement | Examples accepted | Examples excluded |
| --- | --- | --- |
| `^1.2` | 1.2.0, 1.12.0 | 2.0.0 |
| `^0.2.3` | 0.2.3, 0.2.9 | 0.3.0 |
| `~1.2.3` | 1.2.9 | 1.3.0 |
| `=1.2.3` | 1.2.3 | 1.2.4 |
| `>=1.2, <1.5` | 1.4.0 | 1.5.0 |

Use `klassic update my-tools --version "^2"` for a major upgrade or
`klassic update my-tools --version "=1.10.0"` for an explicit rollback.
The command checks the current lock first, updates the manifest and
regenerates the lock. Review both diffs and run your tests. A tag moved
to another commit at the currently installed version is rejected.
Earlier snapshots stay on disk. A modified snapshot will not be
overwritten. A project can have only one source tree per package name.
Transitive packages ship inside the selected Git tree and update with
it. Update Git dependencies before running `vendor`, which replaces
the package paths with copies under `vendor/`.

## Share an application with its dependencies

With `my-tools` still listed in the application's manifest, run these
commands from `demo/`:

```sh
klassic lock
klassic vendor
klassic lock --check
klassic test
```

`vendor` creates `vendor/my-tools/` and rewrites the dependency path in
`klassic.toml`. Transitive packages are copied alongside it, once per
package. Commit the manifest, `vendor/` and `klassic.lock`. A fresh
checkout then works without the original sibling directory. Changes in
that sibling no longer reach the application.

The snapshot includes package manifests, regular `.kl` files under
`src/` and top-level license and notice files. Check redistribution
terms and supply runtime assets separately. Source symlinks are rejected.
The command refuses to overwrite an existing `vendor/`. To refresh,
keep a backup, restore the original dependency paths and move the old
directory aside first. If copying fails, the original manifest remains
in place and a partial directory may need to be moved aside.

Run `klassic lock --check` before building or testing in CI. It fails if
the lock is missing or the dependency graph or source fingerprints
changed. Review the diff before running `klassic lock` to accept updates.
Verification is explicit. Ordinary builds read the current source files.

You can also use the lock with sibling packages alone. It records package
names, dependency edges and SHA-256 hashes of module paths and UTF-8
contents, normalizing CRLF to LF. It excludes checkout locations, the
application's own sources, runtime data and the compiler version.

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
