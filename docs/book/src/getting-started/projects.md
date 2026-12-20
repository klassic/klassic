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
`v` prefix. Explicit path dependencies must be inside the same repository, using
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
Bundled path dependencies ship inside the selected Git tree and update with
it. Use shared requirements below for independently released dependencies.
Update Git dependencies before running `vendor`, which replaces
the package paths with copies under `vendor/`.

## Share a package registry

A team can maintain a Git repository containing a reviewed
`klassic.registry.toml` file. There is no default public registry.
Choose a trusted repository and run these commands in the application
directory. The example assumes a sibling index repository and a library
named `report`.

```sh
klassic registry sync ../catalog
klassic registry check
klassic search customer
klassic info report
klassic add report --version "^1"
klassic test
```

`registry sync` reads the index at the repository's default branch HEAD.
You can also pass an HTTPS Git URL. The command writes a local snapshot
with its origin, index commit and content checksum. It refuses to overwrite
a handwritten index, local edits or a snapshot from another origin.
Review the diff before adopting a new snapshot. The checksum detects
local edits and does not authenticate the publisher.

`search` matches package names and descriptions offline. With no query
it lists all available packages. `info` lists releases and commit IDs.
`registry check` validates the local file's structure, names, versions
and commit syntax without checking repository availability.

`add report --version "^1"` adds a requirement, resolves the graph and
writes the lock. New Git tags become candidates only after the index
lists them. Explicit `[sources]` entries take precedence over the index.
Adding or removing a package prefers existing locked versions where
possible. Use `klassic update report` to upgrade one direct requirement,
`klassic update report --version "=1.0.0"` to roll back, or
`klassic resolve` to reconsider all shared versions.

Commit `klassic.toml` and `klassic.lock`. You can commit the index
snapshot too. CI can run `klassic fetch --locked` without the index
because the manifest and lock record the selected repositories and
commits. New resolutions require the index or explicit sources.

### Maintain an index

Start a catalog in a separate Git repository. To prepare the first
entry, run the following command there against a tagged library:

```sh
klassic registry entry ../report 1.0.0
```

The command inspects the release and prints TOML. It does not publish
anything. Review the output and put it in `klassic.registry.toml`.
For later releases, merge the new version and commit into the existing
table. Use one top-level `format` field. A library can provide a short
`description` in its `[package]` table for search.

```toml
format = 1

[packages.report]
git = "../report"
description = "Calculate customer totals"
yanked = []

[packages.report.releases]
"1.0.0" = "0123456789abcdef0123456789abcdef01234567"
```

Replace the example ID with the real commit. Include all packages
needed by the release's `[requires]` table. Local catalogs may use
`./` or `../` paths relative to the consuming application. Use HTTPS
package URLs for indexes distributed over HTTPS. Run
`klassic registry check` and test a clean install before sharing.

To withdraw a bad release, keep its commit and set
`yanked = ["1.0.0"]` in the package table. New resolutions exclude it.
Existing locks can still reproduce it, so explicitly update affected
projects. Sync refuses removal of previously indexed versions, changes
to their commit IDs and changes to an existing package's Git source.

## Resolve a dependency shared by multiple libraries

Suppose two libraries, `left` and `right`, import the same `shared` module.
Each library can specify its own acceptable range in its `klassic.toml`.
For example, the release of `right` below requires a 1.3.x release:

```toml
[package]
name = "right"
version = "1.0.0"

[requires]
shared = "~1.3"
```

In the application, declare the two libraries you need. Map each package
name, including indirect ones, to a local Git repository or an HTTPS URL.
Only the application's source map and selected registry control where
packages are fetched. Dependency manifests cannot select other registries.

```toml
[package]
name = "app"

[requires]
left = "^1"
right = "^1"

[sources]
left = "../left"
right = "../right"
shared = "../shared"
```

```sh
klassic resolve
klassic lock --check
klassic test
```

The resolver tries packages in name order and matching tags from newest
to oldest. It returns the first complete solution. For example:

| Release | Requires | Result |
| --- | --- | --- |
| left 1.1.0 | shared ^2 | Conflicts with right |
| left 1.0.0 | shared ^1.2 | Selected |
| right 1.0.0 | shared ~1.3 | Selected |

With shared 1.1.0, 1.3.0 and 2.0.0 available, the application gets a
single copy of 1.3.0. Pinning left to `=1.1.0` makes a solution impossible.
The diagnostic includes both parents and their requirements. A failed
search leaves the manifest and lock unchanged. A failed Git operation
stops resolution rather than silently choosing an older version.

- Review and commit both `klassic.toml` and `klassic.lock`. Generated
  entries in `[dependencies]` carry `resolved = true`. Edit `[requires]`
  and run `klassic resolve` again to upgrade or remove them. This may
  change several releases together. Use `klassic fetch --locked` in CI
  to restore the recorded choices without selecting newer tags.
- A library's generated entries belong to its own checkout. The consuming
  application solves the original requirements again. An explicitly added
  local dependency can supply a required package if its `package.version`
  satisfies everyone. Its version stays fixed during resolution.
- Ordinary builds check installed versions without contacting Git.
  A dependency cycle, missing source, or incompatible local version is
  an error. Packages cannot use multiple versions of the same module
  side by side.

## Check a library release before tagging it

Keep a checkout of the previous release in a sibling directory. Both
checkouts must have the same package name and their dependencies available.
From the new checkout, compare the declarations first:

```sh
klassic api diff ../previous-release
```

Suppose `math.twice` used to return an integer and now returns a string.
Even if neither function declared its return type, the checker reports:

```text
changed math.twice: def (Int) => Int -> def (Int) => String
API: breaking
```

`api diff` reports changes without requiring a version. For a release
gate, set a stable version in the existing `[package]` table in each
checkout. For example, if the previous version was `1.2.3`, the change
above requires at least `2.0.0`:

```toml
[package]
name = "calc"
version = "2.0.0"
```

```sh
klassic api check ../previous-release
klassic test
klassic test --native
```

`api check` exits unsuccessfully for an insufficient bump. The policy
follows the compatibility boundaries of caret requirements:

| Previous version | Same signatures | Additions only | Removals or changed signatures |
| --- | --- | --- | --- |
| 1.2.3 | 1.2.4 | 1.3.0 | 2.0.0 |
| 0.2.3 | 0.2.4 | 0.2.4 | 0.3.0 |
| 0.0.3 | 0.0.4 | 0.0.4 | 0.0.4 |

These are minimum versions. Changing only build metadata does not
increase precedence. Use `api diff` for prereleases.

The comparison covers declarations in the package's own `src/` modules,
including functions, values, records, enums, type classes, instance heads
and explicitly typed extension methods. Paths must match module names.
A headerless `src/main.kl` is skipped. Each module is checked with its
imports, without running user initializers. Imported bindings alone do
not count as declarations. Proof and PEG declarations and extension
methods lacking type annotations are unsupported.

The check is conservative. Adding an enum case changes the enum signature
because callers can match exhaustively. Equivalent spelling changes to
generic parameters can also be reported. An unchanged signature cannot
guarantee the same behavior, runtime values or binary compatibility.
Keep tests for the behavior callers rely on.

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
