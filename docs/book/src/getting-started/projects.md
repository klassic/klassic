# Projects and Packages

A single file needs nothing around it. For more than that, begin a project:

```bash
klassic new hello
cd hello
klassic run
```

```text
Hello, world!
```

`klassic new` writes these files, and leaves alone what is there already:

```text
hello/
  klassic.toml       what the project is called and what it needs
  .gitignore
  src/main.kl        the program
  src/greeting.kl    a module, with a test
```

| Command | What it does |
| --- | --- |
| `klassic run` | builds the program and runs it; arguments for it go behind `--` |
| `klassic build` | writes the executable `build/hello`, or with `-o` another one |
| `klassic test` | runs the `@test` functions |
| `klassic check .` | reports mistakes in all files |

`klassic new --lib shapes` begins a package for others: modules without a program.

## `klassic.toml`

```toml
[package]
name = "hello"
klassic = "0.11"
main = "src/main.kl"
directory = "src"

[dependencies]
text-tools = { git = "https://example.com/text-tools.git", version = "1.2" }
shapes = { path = "../shapes" }
```

Each table can occur at most once. Put all packages under a single
`[dependencies]` heading.

Everything in `[package]` can be left out:

- `name` is the name of the executable.
- `klassic` is the oldest version of Klassic that will do. An older one says so
  instead of reporting errors in code it does not know.
- `main` is the program that `klassic build` and `klassic run` are about.
- `directory` holds the modules. Programs elsewhere in the project, as in
  `examples/`, find them there, and so do projects that use this one as a package.
- `windowed = true` is for programs with windows, and `icon = "icon.png"` gives
  them an icon. They do what [`--windowed` and
  `--icon`](../native/building.md#programs-with-windows) do.

## Packages

A package is a directory with modules, on this computer (`path`) or in a git
repository. `klassic add` writes it into `klassic.toml` and fetches it,
`klassic remove` takes it out:

```bash
klassic add text-tools --git https://example.com/text-tools.git
klassic add text-tools --git https://example.com/text-tools.git --version 1.2
klassic add text-tools --git https://example.com/text-tools.git --rev main
klassic add shapes --path ../shapes
klassic remove shapes
```

An import finds the modules of a package under their own names: `import
shapes.square` if the package has `shapes/square.kl`. The name in `klassic.toml`
plays no part in it. What is in the project goes first; two packages with a module
of the same name are an error. If a package has no `klassic.toml` that says where
its modules are, `directory = "src"` behind the `git` or `path` does.

### Versions

The versions of a package are the tags of its repository that look like `v1.2.3`
or `1.2.3`. Publishing one is pushing a tag. There is no registry.

| `version` | takes |
| --- | --- |
| `"1.2"` | 1.2.0 and newer, but not 2.0.0 |
| `"0.3.1"` | 0.3.1 and newer, but not 0.4.0: before 1.0 the middle number may break |
| `"=1.2.3"` | this one only |
| `">=1.2, <3"` | what fits all of the bounds: `<`, `<=`, `>`, `>=` |

A project has one version of a repository, the newest that fits everybody who
wants it, packages of packages included. If there is none, `klassic fetch` lists who
wants what. `rev`, a tag, a branch or a commit, goes instead of `version`. In the
`klassic.toml` of the project it settles such a quarrel, since it holds for all
packages; so does a `path`, for trying out a change in a package.

### The same packages everywhere

`klassic fetch` brings the packages here and writes the commits it took to
`klassic.lock`. Keep that file with your sources: everybody then gets the same
commits, whatever has been tagged since.

- `klassic fetch --update` looks for newer versions of all packages, `klassic fetch
  --update text-tools` for those of one.
- `klassic fetch --locked` takes only what is in `klassic.lock`, and fails if that
  is not all that `klassic.toml` needs. It is the one to use in a build server.

Only `klassic fetch`, `add` and `remove` use the network. They run `git`, so private
repositories work the way they do for `git` itself. Once the packages are here,
`klassic fetch --locked` and builds work offline.

### Checking cached packages

When Klassic fetches a Git package, it keeps the files in `.klassic/packages/`
and a checksum in `.klassic/checksums/`. Before using the package again, it
checks the files against that local record. This detects changed, missing and
extra files, including in packages that other packages depend on. Symbolic
links must be relative and resolve to files or directories inside the package.
This check relies on the local checksum remaining intact.

Older caches have no checksums. Run `klassic fetch --locked` once with access
to the repositories. Klassic compares each old checkout with a fresh copy of
the commit in `klassic.lock` before recording its checksum. Fetching preserves
any existing rules in `.klassic/.gitignore`.

If the files differ, Klassic stops and leaves them untouched. Move the package
directory named in the error aside and run `klassic fetch --locked` to get a
clean copy. To work on a package locally, use a `path` dependency. Its files
can change freely.

## On a build server

For GitHub Actions there is a step that installs Klassic, on Linux, macOS and
Windows:

```yaml
steps:
  - uses: actions/checkout@v4
  - uses: klassic/klassic@main
    with:
      version: v0.11.0
  - run: klassic fetch --locked
  - run: klassic --deny-warnings check .
  - run: klassic test
  - run: klassic build
```

Elsewhere the [installer](./install.md) does the same with `KLASSIC_VERSION`.
