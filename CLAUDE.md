# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

Klassic is a statically typed object-functional programming language implemented
as a Rust 2024 Cargo workspace (crate version 0.17.0). The `klassic` executable is
a native compiler that writes executables **byte by
byte** — ELF64 on Linux x86_64 and arm64, ad-hoc-signed Mach-O on Apple Silicon, PE64 on
Windows x86_64 — with no `cc`/`as`/`ld`/`codesign`/`link.exe` in the loop. The
language has Hindley-Milner inference, algebraic data types with exhaustive
`match`, row-polymorphic records, type classes (incl. higher-kinded), a standard
library written in Klassic itself, a generational, concurrent, moving garbage
collector inside every native binary, managed OS threads, and a lightweight
theorem / trust / axiom surface. There is no interpreter: `klassic file.kl`,
`klassic -e`, and the REPL compile natively for the host and run the result.

## Common Commands

```bash
cargo build                                          # debug build
cargo build --release                                # release build
cargo test                                           # full workspace suite
cargo test --test cli_smoke <test_name>              # one integration test in a file
cargo test -p klassic-macro-peg                      # a single crate's tests
cargo fmt --check                                    # formatting gate
cargo clippy --all-targets --all-features -- -D warnings   # lint gate (warnings are errors)
cargo run -- -e "1 + 2"                              # compile + run an expression, print its value
cargo run -- path/to/program.kl                      # compile + run a file (also: -f path)
cargo run                                            # REPL (`:history`, `:exit`), native per entry
cargo run -- build path/to/program.kl -o program     # native build (host-detected target)
cargo run -- check path/to/dir                       # report the errors and warnings of files / directories
cargo run -- --deny-warnings check path/to/dir       # the same, warnings count as errors (`lints.rs`)
cargo run -- test path/to/dir                        # run their `@test` functions (`--name text` picks some, `--coverage`)
cargo run -- fmt stdlib examples                     # lay out Klassic sources (`--check` only names them)
cargo run -- doc -o out path/to/dir                  # describe the modules there in Markdown (`src/doc.rs`)
cargo run -- check --fix path/to/dir                  # make the changes that are sure (`--json`: problems as data; `src/repair.rs`)
cargo run -- doc --search "sort by"                   # look up the library (`--brief std.list`; `src/reference.rs`)
cargo run -- debug program.kl                        # run it in gdb or lldb (`src/debug.rs`, `src/debugger.py`)
cargo run -- profile program.kl                      # run it, then say where its time and memory went (`src/profile.rs`)
cargo run -- new hello                                # begin a project; `run` and `build` in it need no file
cargo run -- fetch                                    # bring the packages of klassic.toml here (runs git; also `add`, `remove`)
cargo run -- upgrade                                  # what an installed klassic replaces itself with (`src/setup.rs`; also `vscode`)
cargo run -- build --icon app.png app.kl -o App       # an application with windows: no console, an icon (`--windowed` without one)
cargo run -- targets                                  # print the live target matrix
cargo run -- --target x86_64-pc-windows-msvc build program.kl -o program.exe   # cross-build
cargo run -- --warn-trust program.kl                 # report trusted proofs
cargo run -- --deny-trust program.kl                 # reject trusted proofs
cargo run -- --gc=legacy build program.kl -o program # opt out of the default generational GC
cargo run -- --gc-log build program.kl -o program    # GC stats to stderr (--gc-log-format=json too)
cargo run -- --gc-verify build program.kl -o program # check references while running and at exit
cargo run -- --gc-stress build program.kl -o program # collect before every alloc (bug-shaker)
cargo run -- --gc-poison build program.kl -o program # slow/poisoned barriers; selects legacy unless --gc= is given
```

The targets share GC emission through `portable_asm.rs`; consult the
current target tests for flag coverage and timing support. The GC conformance
tests inside `klassic-native` compile small C drivers (`crates/klassic-native/tests/*.c`)
that call the emitted machine code and check it against the C reference cases in
`crates/klassic-native/tests/gc_reference/`; they need a C11 compiler (set
`KLASSIC_CLANG` to pick one). Missing tooling fails validation; it does not
turn an unexecuted test into a passing result. Klassic itself never needs a C
compiler: the C code is test-only.

## Architecture

### Compiler Pipeline

1. Source text
2. `klassic-span`: source files, spans, diagnostics
3. `klassic-syntax`: lexer, parser, untyped AST
4. `klassic-rewrite`: placeholder desugaring and syntax normalization
5. `klassic-types`: HM inference, record typing, typeclass constraints, proof checks
6. `klassic-native`: native code generation (one generator, four targets — see
   below)
7. Root `src/`: CLI argument handling (`src/cli.rs`), running a freshly built
   executable for `klassic file.kl` / `-e`, and the REPL (`src/main.rs`),
   `klassic check` / `klassic test` / `klassic fmt` (`src/project.rs`),
   what earlier runs built (`src/cache.rs`), work on several files at once
   (`src/in_order.rs`), the compiler's memory (`src/allocator.rs`),
   `klassic doc` (`src/doc.rs`), `klassic debug` (`src/debug.rs`; `src/debugger.py`
   shows values in gdb and lldb), `klassic dap`, the same for editors
   (`src/dap.rs`), `klassic profile` (`src/profile.rs`), coverage of tests
   (`src/coverage.rs`), `klassic guide`, `doc --brief` and `doc --search`
   (`src/reference.rs`, `src/search.rs`, `src/guide.md`), `check --json`, `check --fix` and `rename`
   (`src/repair.rs`), these as tools for AI assistants, `klassic mcp`
   (`src/mcp.rs`), the language server `klassic lsp` (`src/lsp.rs`;
   `src/workspace.rs`, what names mean across files; `src/quick_fixes.rs`), the
   search for imported modules (`src/modules.rs`), and packages, `klassic.toml`,
   `klassic new` and `klassic fetch` (`src/packages.rs`, `src/versions.rs`),
   `klassic upgrade` and `klassic vscode` (`src/setup.rs`)

Every target takes the same path. When a construct is not yet supported, the
build fails with a source-located `Diagnostic` — never wrong code. There is no
interpreter to fall back to. Tests pin expected output directly.

### Crates

- `crates/klassic-span` — spans / diagnostics; `collections.rs`, the `HashMap` and
  `HashSet` every crate of the compiler uses (their order is the same in every
  run, so that builds can be repeated)
- `crates/klassic-syntax` — parser + AST; `format.rs`, the token-based formatter;
  `names.rs`, where names are declared (for the language server)
- `crates/klassic-rewrite` — rewrite passes
- `crates/klassic-types` — static checking; `checked.rs`, a program with what its
  check found out, so that later passes need not check it again; `builtins.txt`, a
  sentence about each builtin for `klassic doc` (a new builtin needs one)
- `crates/klassic-native` — all native code generation (see below)
- `crates/klassic-runtime` — the sources of the standard library, embedded
- `crates/klassic-wasm` — the WebAssembly target (`wasm32-wasip1`, `wasm32-unknown-unknown`,
  `web`): lowers the checked program to symbolic Wasm functions and assembles them in
  process (`.wat` files hold its run-time routines); `klassic-native` calls it. See
  `docs/compiler/` and the Wasm part of `docs/book/src/native/building.md`
- `crates/klassic-macro-peg` — standalone macro PEG parser/evaluator

### Native code generation (`crates/klassic-native/src/`)

Klassic writes every executable itself; there is no C or LLVM backend and no
external toolchain. One generator serves all targets
(`docs/architecture-rust.md` has the details):

- `generator.rs` — the code generator, `Emitter<M: Machine>`. Parts of it: `generator_calls.rs` (what a
  function reads besides its arguments), `generator_closures.rs` (functions as
  run-time values), `generator_system.rs` (directories, processes),
  `generator_tables.rs` + `tables.kl` (maps and sets),
  `generator_arrays.rs` + `arrays.kl` (mutable arrays),
  `generator_text_place.rs` (finding the characters of long strings),
  `generator_recover.rs` (`attempt`: receiving run-time errors),
  `generator_exits.rs` (`break`, `continue`, `return`),
  `generator_loops.rs` (loops that only compute, with variables in registers),
  `generator_inline.rs` (small functions written out where they are called),
  `generator_escape.rs` (values that need no object, since they never leave
  their function),
  `generator_fusion.rs` (`map`, `filter` and a fold as one such loop),
  `generator_parts.rs` (records in such loops, a variable for each field),
  `generator_net.rs` (the socket calls under `std.net`), `cipher_instructions.rs` (AES-GCM
  by the processor, for `std.crypto`),
  `generator_ffi.rs` + `foreign_abi.rs` (`extern`, and where C expects
  arguments),
  `generator_gc.rs` (its side of the generational collector),
  `generator_trace.rs` (the calls listed after a run-time error),
  `generator_debug.rs` + `debug_info.rs` (names, lines and variables for
  debuggers and profilers),
  `generator_profile.rs` (`klassic profile`: noting where a program is).
- `indexed.rs` — `Indexed`, the lists of functions, records and enums, which are
  found by name; never walk such a list to look for a name.
- `owned_tables.rs` — which maps and sets `m = m.put(k, v)` changes in place.
- `root_lifetimes.rs` — which references the collector has to find; the program
  is compiled twice for it.
- `type_aliases.rs` — `type Row = List<Int>`: writes out what the names stand for.
- `reachable.rs` — drops functions that nothing reaches, right after the check.
- `late_bindings.rs` — variables that a function value reads before they are made.
- `embedded.rs` — `FileInput#embedded` and `Dir#embedded`: files that become part of
  the executable, read right after parsing.
- `divide_by_constant.rs` — reciprocals for divisions by a constant.
- `machine.rs` — the `Machine` trait: each instruction, stack, operating-system
  and collector operation the generator uses.
- `arm64_asm.rs` + `os_darwin.rs` — `Machine` for arm64. For Linux on arm64,
  `os_linux.rs` translates system calls and stands in for the C library.
- `x64_machine.rs` — `Machine` for x86-64, `X64<WINDOWS>`.
- `windows_system.rs` — Windows versions of the directory and process
  primitives.
- `windows_console.rs` — text on a Windows console, which wants UTF-16.
- `x64_asm.rs`, `x64_runtime.rs` — the x86-64 assembler, and `X64Runtime`: the
  run-time routines an x86-64 executable carries, `win_*` shims included.
- `lib.rs` — targets, the driver (`compile_internal`), module inlining.
- `elf.rs`, `pe.rs`, `macho.rs` — the ELF64, PE64 and Mach-O writers;
  `application.rs` + `icon.rs`, applications with an icon.
- `portable_asm.rs` — `PortableAsm`, the instruction interface that run-time
  routines shared by all targets are written on.
- `gc_codegen/` (notably `gc_codegen/production/`) plus `gc_abi.rs` — the
  default generational collector; `legacy_gc.rs` — the `--gc=legacy` one.

### The garbage collectors

Do not confuse these implementations:

- **Generational collector (default since v0.10.0)** for direct ELF/PE/Mach-O
  builds (`--gc=generational`, implied by `build`). Young/Old generations, N
  managed mutator threads, concurrent marking, Young collection during Old
  marking, concurrent evacuation. Emitted from `gc_codegen/` (`production/` is
  the live path). Status per capability (G01-G15) is in
  `docs/gc/g01-g15-status.md`; start from `docs/gc/README.md`.
- **Legacy hand-emitted ZGC-style collector** (`--gc=legacy`; routines in
  `portable_asm.rs`, wiring in `legacy_gc.rs`; emitted
  only under the flag). Object header is 16
  bytes `[size | low-bit flags][type_tag]`; bit 0 denotes forwarding and bits
  1/2 are alternating mark bits. Pointers are *colored* (bits 60-62) and
  non-canonical until stripped by the load barrier.

The C headers under `crates/klassic-native/tests/gc_reference/` are a reference
model used only by the conformance tests; they are never linked into a Klassic
program.

### Tests

- Rust unit tests live inside each crate.
- Integration tests under `tests/`:
  - `tests/cli_smoke.rs` — CLI + native build behavior (largest; one
    test per scenario, usually a temp `.kl` source compiled to an executable whose
    stdout/stderr/exit code is asserted). Use temp paths keyed on `SystemTime`.
  - `tests/sample_programs.rs` — builds and runs every program in
    `test-programs/` against its expected output.
  - `tests/language_regressions.rs` — language-level cases run through
    `klassic -e`, with the expected value or diagnostic pinned.
  - `tests/project_commands.rs` — `klassic check`, `klassic test`, `klassic fmt`,
    projects and packages.
  - `tests/install_script.rs` — `install.sh`, `klassic upgrade` and `klassic vscode`
    against a directory of releases.
  - `tests/build_cache.rs` — builds that are kept, their order, equal output.
    `.cargo/config.toml` switches the cache off for `cargo run` and `cargo test`.
  - `tests/network.rs` — `std.net` and `std.http` against sockets of the test,
    `https` against `openssl s_server`.
  - `tests/child_processes.rs` — `std.process` and `std.signal`, with the programs
    in `tests/child-processes/`.
  - `tests/postgres.rs` — `std.postgres` against a script of the protocol; with
    `--include-ignored` also against a PostgreSQL server that it starts.
  - `tests/mysql.rs` — the same for `std.mysql` and a MySQL server.
  - `tests/redis.rs` — `std.redis` against a script, and with `--include-ignored`
    against `redis-server`.
  - `tests/mail.rs` — `std.mail` against a script of SMTP.
  - `tests/terminal.rs` — `std.terminal` in a terminal that `script` makes.
  - `tests/sqlite.rs` — `std.sqlite`, with the SQLite of the system.
  - `tests/language_server.rs` — `klassic lsp`, driven like an editor would.
  - `tests/ai_assistants.rs` — `klassic mcp`, driven like a client would; the
    examples of `src/guide.md`; the versions of the plugins.
  - `tests/profile.rs` — the report of `klassic profile`.
  - `tests/debugger.rs` — variables in gdb (Linux, Windows) and lldb (macOS),
    which have to be installed.
  - `tests/windows_console.rs` — what a console shows and gives, on Windows.
  - `tests/native-programs/`, `tests/native-collections/` — programs with their
    expected output, run on every host, also under GC stress.
  - `tests/cross-exec/` — cross-target execution fixtures.
- Klassic sample programs live under `test-programs/` and `examples/`.
- Native integration tests are cfg-gated by host: ELF path `#[cfg(all(target_os
  = "linux", target_arch = "x86_64"))]`, Mach-O path `#[cfg(all(target_os =
  "macos", target_arch = "aarch64"))]`.

### Benchmarks

`benchmarks/` holds the same small programs in Klassic, Go and Rust.
`python3 benchmarks/run.py [--runs N] [NAME...]` compares results and times.

### Editors

`editors/vscode/` is the extension for Visual Studio Code: a TextMate grammar and
a client that starts `klassic lsp` and `klassic dap`; `install.js` finds or
installs the compiler; `tests.js` shows the
`@test` functions. A new keyword goes into
`syntaxes/klassic.tmLanguage.json` as well, and into `docs/book/theme/klassic.js`,
which colors the sources in the Book; `npm test` there tokenizes the
standard library and the examples.

### AI assistants

`plugins/klassic/` is one plugin for Claude Code, Codex and Antigravity, with a
manifest for each; `.claude-plugin/marketplace.json` and
`.agents/plugins/marketplace.json` offer it. The skill in it only says how to work.
What the language is like stands in `src/guide.md`, which `klassic guide` prints: a
change of the language that others would trip over goes there. What people write out
of habit from other languages is answered by the two `habits.rs`.

### Docs

- `docs/architecture-rust.md` — how the compiler is put together today. Change
  the description when the design changes; it is not a log.
- `docs/native-coverage.md`, `docs/native-backend-strategy.md` — native scope.
- `docs/gc/README.md` — entry point for the current generational GC docs.
- `docs/roadmap.md` — what is missing for practical use, in the order it is being
  done. Remove an item when it is done.
- `docs/releasing.md` — cutting a release. `Formula/` (Homebrew) and `bucket/`
  (Scoop) are written by `tools/package_managers.py`; `action.yml` is the step for
  GitHub Actions.
- `docs/book/` — the user-facing Klassic Book. English (`src/`) is the source;
  `translations/*.po` has the other languages of `languages.toml`, paragraph by
  paragraph, and `tools/book.py` builds and updates them. A pull request that
  changes the English text need not touch the translations: a paragraph whose
  English changed is shown in English until it is translated again.

## Native Compiler Development Pattern

1. Probe with a small `.kl` snippet through `cargo run -- build` to find a gap.
2. Extend the generator (`generator.rs` or a `generator_*.rs` file), or add a
   rewrite before it. Never add a language feature for one target only. Touch a
   `Machine` implementation only for a new instruction or system call, and then
   all of them.
3. Add a focused test in `tests/cli_smoke.rs`, or a program with its expected
   output in `tests/native-programs/`.
4. If a known gap closes, remove it from `docs/native-coverage.md`.
5. `cargo fmt --check && cargo test`.

Prefer `unsupported(span, "<feature>")` returning a `Diagnostic` for paths that
remain unimplemented.

## Workflow For Language Changes

When adding syntax or semantics:

1. Update `klassic-syntax` for parsing and AST shape.
2. Add or adjust rewrite behavior in `klassic-rewrite` when needed.
3. Extend `klassic-types` for static behavior.
4. Extend the generator for codegen (or leave unsupported with a clear
   diagnostic).
5. Add focused tests in the relevant crate plus integration tests where the
   user-visible surface changes, with expected output written out.
6. `cargo fmt --check && cargo test`.

## Conventions

- Rust 2024 edition. Avoid `unsafe` unless documented.
- Keep diagnostics source-span aware end-to-end.
- Tests must be hermetic; use temp directories for filesystem behavior.
- Default to ASCII in source and docs unless the file already justifies Unicode.
- Prefer `rg` for source search.
- The default build and runtime path is native Rust — keep it that way.
- A change that can break a program or is worth knowing for its author goes into
  `docs/release-notes/next.md` in the same pull request; the rules are in
  `docs/book/src/reference/compatibility.md`.
- Commit subjects: imperative mood, under ~72 characters. CI must be green on the
  Rust-native path.

## Language Surface (quick reference)

- `val` (immutable) / `mutable` (reassignable) bindings.
- Numeric types: `Int8`..`Int64`, `UInt8`..`UInt64`, `Float32`, `Float64`.
  Aliases: `Byte`=`UInt8`, `Int`=`Int32`, `Long`=`Int64`, `Float`=`Float32`,
  `Double`=`Float64` (there is no `Short`). Literal suffixes are `B` / `U` / `UL` /
  `L` / `F`. The old `BY` suffix is deprecated. A final `B` in a hexadecimal
  literal remains a digit. An unsuffixed literal adapts to its context.
  Integer arithmetic is overflow-checked in every width; conversions are explicit
  calls (`long(x)`, `uint8(x)`) that fail when the value does not fit. `%` is the
  remainder, `<<` / `>>` shift; all three take integers only.
- A call in tail position reuses the frame, so recursion can stand for a loop.
- A line may start with the `.` of a method call on the line before.
- `break` and `continue` act on the innermost loop, `return` on the `def`; none
  of them can leave a lambda. `cleanup` clauses in between run.
- `def f(x: Int, y: Int = 3)`, `f(y = 1, x = 2)`: the parser declares a function
  per default value and `Expr::NamedArgument`s. `arguments.rs` in
  `klassic-native` puts the arguments of calls by name in order,
  `arrange_method_calls` in `klassic-types` those of extension methods; later
  passes see neither names nor gaps.
- `def f(x) = ...` and `(x) => ...` lambdas; placeholders like `_ + 1`. Top-level
  defs may forward-reference each other (mutual recursion); `else` may start a
  continuation line.
- Space- / comma- / newline-separated collection literals: `[1 2 3]`,
  `%["a":1 "b":2]`, `%(1 2 3)`. In them a sign or `(` behind a space starts
  an element (`element_signs` in `klassic-syntax`).
- String interpolation: `"Hello #{name}"`; `"""` holds text without escapes.
- `foreach` walks lists, arrays, sets, maps (as tuples) and strings. `x[i]` reads
  from lists, maps and strings too; `xs + ys` joins lists; `t._1` is a part of a
  tuple.
- `type Row<a> = List<a>` is another name for a type, written out by `type_aliases.rs`
  in `klassic-native` before the check.
- `T?` is a `T` or `null`; no other type holds `null`. `if(x != null)`, `&&`,
  `return` and `case null` narrow it (`nullable.rs` in `klassic-types`).
  `m.get(k)` answers `V?`, `m[k]` a `V` or a run-time error. A collection that may
  be null is kept in an object of its own (`is_boxed_if_nullable`), since an empty
  one is 0.
- A method called on a parameter without a type is a requirement of the function
  (`open_methods.rs` in `klassic-types`), checked at each use.
- `@test def name() = ...` is run by `klassic test`; `@deprecated("...")` warns
  at each use. `attempt(() => ...)` in `std.result` turns a run-time error into
  an `Err(message)`.
- `finally { ... }` runs on exit from an expression. The older `cleanup`
  spelling is still accepted. `using (val f = openFile(path)) { ... }`
  and local `auto f = openFile(path)` evaluate the initializer once and
  call `dispose(f)` via `Disposable` on scope exit. Managed references
  must stay inside the scope. Compiled interfaces carry escape contracts.
- A module is a whole file, declared by `module foo.bar` on its first line
  (there is no block form); imports may be selective or aliased. It is looked
  for next to the program, then in the packages of `klassic.toml`.
  Definitions are private by default. Group the public API in `export { ... }`
  or export one declaration with `export def ...`. Exported top-level functions
  require parameter and result types, and exported bindings require a type.
  The old `private` modifier is deprecated.
- The modules in `EVERYDAY_MODULES` (`std.list`, `std.string`, ...) need no import: a program
  that fails for a name of theirs is compiled again with it (`everyday.rs` in
  `klassic-native`).
- Names of several modules: functions and variables of modules are renamed
  (`__mod_...`) when they are put into the program; types, constructors and type
  classes only where two units declare the same name (`type_names.rs`, undone for
  messages by `written_name`). Two extension methods of one name for a type are an
  error (`extension_clashes.rs`).
- Mutable arrays: `Array#new(n, v)`, `Array#empty()`, `Array#fromList(xs)`,
  `a[i]`, `a[i] = v`, `a.push(v)`, `a.pop()`. The type is the prelude's
  `enum Array<a>`; `generator_arrays.rs` lays the values out. `a[i]` needs the
  `[` right behind the array, since `[a [1]]` is a list of two elements.
- Tuples `(1, "a")` of two to six parts, typed `(Int, String)`. The parser turns
  them into the prelude's `__TupleN` enums. `val (a, b) = t`,
  `foreach((k, v) in xs)` and `((a, b)) => ...` take them apart.
- Structural records (`record { x: 1; y: 2 }`) and nominal record declarations
  (`record Point { x: Int; y: Int }`), made by `Point { x = 1; y = 2 }`
  (`{ x }` is `{ x = x }`); the older `#Point(1, 2)` still works, with a warning
  (`old_records.rs` in `klassic-syntax`).
  `p.copy(y = 3)` changes some fields (`record_copies.rs` in `klassic-native`).
- `encode` / `decode` of `std.json` use the type class `JsonForm`; its instances
  for the records and enums of a program are made by `json_forms.rs`.
- Algebraic data types: `enum Option<a> { case Some(value: a); case None }` and
  Scala-style postfix pattern matching (`o match { case Some(v) => v; case None
  => 0 }`). Lists match `[]`, `[a, b]` and `[head, ...tail]`, records `Point { x; y = 0 }`; `case 1 | 2` has
  several patterns, which bind the same names if any; `case null` is the absent
  value. Enums are real nominal types in the checker (match exhaustiveness and
  unreachable arms are diagnosed); native builds compile
  monomorphic and generic enums, recursive ones included.
- Extension methods: `extension <a>(this: List<a>) { def headOr(d) = ... }` adds
  dot-callable methods. The stdlib (written in Klassic) leans on this for
  `std.string`, `std.list`, `std.array`, `std.math`, `std.option`, `std.result`, `std.map`,
  `std.set`, `std.time`, `std.json`, `std.toml`, `std.yaml`,
  `std.xml`, `std.protobuf`, `std.msgpack`, `std.grpc`, `std.path`, `std.cli`, `std.dir`, `std.env`,
  `std.file`, `std.process`, `std.signal`, `std.test`, `std.property`, `std.benchmark`, `std.random`, `std.statistics`, `std.template`, `std.diff`, `std.unicode`, `std.terminal`
  (one source per operating system under `stdlib/std/terminal/`), `std.bytes`, `std.encoding`, `std.hash`,
  `std.zone`, `std.date`, `std.format`, `std.decimal`, `std.bigint`, `std.log`, `std.metrics`, `std.trace`, `std.compress`, `std.zstd`, `std.archive`, `std.image`, `std.concurrent` (tasks, locks, channels), `std.workers`, `std.parallel` (one part per operating system under `stdlib/std/parallel/`), `std.regex` (the builtin
  `matches` uses it as well), `std.gui`
  (shared parts and one backend per operating system under `stdlib/std/gui/`), `std.net` (likewise,
  under `stdlib/std/net/`), `std.dns` (likewise), `std.http`, `std.http2` (what `std.http` and `std.grpc` use), `std.websocket`, `std.web`, `std.url`, `std.tls` (likewise, under
  `stdlib/std/tls/`), `std.x509`, `std.crypto`, `std.uuid`,
  `std.password`, `std.jwt`, `std.postgres`, `std.mysql`,
  `std.sqlite`, `std.redis`, `std.mail`, `std.sorted`, `std.queue`, `std.cache`.
- `a + b` on a record or an enum calls its extension method `plus` (`minus`, `times`,
  `dividedBy`, `remainder`, `negate`, `compare` for the orderings): `operators.rs`
  in `klassic-types`. An extension `toString` shows the values of its type
  (`emit_own_text` in the generator).
- `extern "library" def f(...): T = "symbol"` calls a shared library of the
  system. Records go by value, lambdas as function pointers.
- Type classes with constraints, including higher-kinded ones. The type of a method
  where it is used chooses the instance (`resolve_dispatch` in `numeric.rs`),
  so the result can decide it, as for `val s: String = zero()`.
- Arithmetic operators are type-class-constrained, so unannotated generic
  arithmetic infers a polymorphic signature: `def add(x, y) = x + y` is
  `(a, a) -> a where Plus<a>` (works at Int / Double / String), and
  `def diff(x, y) = x - y` is `Num<a>` (numbers only). `add(true, false)` is a
  compile error (`missing instance for Plus<Boolean>`).
- Proof surface: `axiom`, `theorem`, with `--warn-trust` / `--deny-trust` flags.
