# Klassic Spec Matrix

Status values:
- `not started`
- `partial`
- `complete`
- `verified`

Classification values:
- `required`: part of the supported language/runtime surface
- `optional`: sample or roadmap behavior that is not yet part of the core contract
- `unknown`: needs more repository evidence before being promoted

Rust tests under `tests/` and crate-local unit tests are the executable
authority for this matrix.

| Feature | Classification | Evidence | Rust Status | Verification |
| --- | --- | --- | --- | --- |
| Native CLI entrypoint (`klassic`, `-e`, `-f`, positional `.kl`) | required | `README.md`, `tests/cli_smoke.rs` | verified | `cargo test`, CLI smoke, sample-program harness |
| Native build command (`klassic build [--target <target>] <file> -o <output>`) | required | `tests/sample_programs.rs`, `tests/cross-exec/`, `docs/native-coverage.md` | verified | `cargo test` builds and runs every `test-programs/*.kl` and `examples/*.kl` on the host and cross-builds them for the other tier-0 targets; `tests/cross-exec/` compares each fixture's output against the Linux-native build's on real arm64 and Windows in CI (there is no evaluator; the Linux x86_64 binary is the reference). The per-construct coverage this row used to enumerate lives in `docs/native-coverage.md`. |
| Direct ELF64 writer / handwritten x64 emitter | required | native compiler plan, `klassic-native` tests | verified | `cargo test -p klassic-native`; generated executables run on Linux x86_64 |
| REPL with `:exit` and `:history` | required | `tests/cli_smoke.rs` | verified | `cargo test` |
| `--deny-trust` / `--warn-trust` | required | `tests/cli_smoke.rs`, `tests/language_regressions.rs` | verified | `cargo test`, CLI smoke |
| Line comments | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Nested block comments | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Arithmetic precedence and associativity | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Unary `+` / `-` on integers | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Integer literals | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Long / float / double literals | required | `test-programs/numeric-literals.kl`, `tests/language_regressions.rs` | verified | `cargo test`, sample-program harness |
| Sized numeric types (`Int8` .. `UInt64`, `Float32`, `Float64`), checked arithmetic, conversions | required | `tests/numeric_types.rs`, `tests/cross-exec/49-numeric-types.kl` | verified | `cargo test`, cross-exec CI |
| Boolean / string / unit literals | required | `tests/language_regressions.rs` | verified | `cargo test` |
| List literals with comma / space / newline separators | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Map literals with comma / space / newline separators | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Set literals with comma / space / newline separators | required | `tests/language_regressions.rs` | verified | `cargo test` |
| String interpolation | required | `test-programs/string-interpolation.kl`, `tests/language_regressions.rs` | verified | `cargo test`, sample-program harness |
| `val` / `mutable` / assignment / compound assignment | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Lambdas and named recursive `def` | required | `README.md`, `tests/language_regressions.rs` | verified | `cargo test` |
| `if`, `while`, `foreach`, ternary | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Cleanup expressions (`cleanup`, `finally`) and resource blocks (`using`) | required | `test-programs/cleanup-expression.kl`, `tests/language_regressions.rs`, `tests/using.rs` | verified | `cargo test`, sample-program harness |
| Placeholder desugaring (`_`) | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Records and record field selection | required | `test-programs/record.kl`, `tests/language_regressions.rs` | verified | `cargo test` |
| Row polymorphism and record typing | required | `test-programs/future-features/record_inference.kl`, `tests/language_regressions.rs`, `crates/klassic-types/src/lib.rs` unit tests | verified | `cargo test`; nominal records can satisfy structural row field functions, and row field type mismatches after numeric use are rejected |
| Hindley-Milner inference / schemes / annotations | required | `tests/language_regressions.rs`, `crates/klassic-types/src/lib.rs` unit tests | verified | `cargo test`; generalized lambda results are resolved before annotation checks, contextual lambda checking handles `foldLeft` reducers, and polymorphic annotation mismatches are rejected |
| Dynamic escape hatch `*` | required | `test-programs/type-cast.kl`, `tests/language_regressions.rs` | verified | `cargo test`, sample-program harness |
| Type classes and instances | required | `tests/language_regressions.rs`, `test-programs/future-features/typeclass-*.kl` | verified | `cargo test`, sample-program harness |
| Higher-kinded type classes / kind annotations | required | `tests/language_regressions.rs`, `test-programs/higher-kinded-typeclass.kl` | verified | `cargo test`, sample-program harness |
| Modules / imports / aliases / selective imports | required | `tests/language_regressions.rs` | verified | `cargo test` |
| User-defined module persistence across evaluations | required | `tests/language_regressions.rs` | verified | `cargo test` |
| File input module | required | `test-programs/file-input.kl`, `tests/language_regressions.rs` | verified | `cargo test`, sample-program harness |
| File output module | required | `test-programs/file-output.kl`, `tests/language_regressions.rs` | verified | `cargo test`, sample-program harness |
| Directory module | required | `tests/language_regressions.rs` | verified | `cargo test` |
| String helper builtins | required | `tests/language_regressions.rs` | verified | `cargo test` |
| List / map / set helper builtins | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Thread / sleep / stopwatch builtins | required | `test-programs/builtin_functions-thread.kl` | verified | `cargo test`, sample-program harness |
| Runtime error helpers (`assert`, `assertResult`, `ToDo`) | required | `tests/language_regressions.rs` | verified | `cargo test` |
| Macro PEG subsystem | required | `klassic-macro-peg`, `tests/language_regressions.rs` | verified | `cargo test -p klassic-macro-peg`, `cargo test` |
| Theorem / trust / axiom surface | required | `tests/cli_smoke.rs`, `tests/language_regressions.rs` | verified | `cargo test`, CLI smoke |
| Promoted future-feature programs | optional | `test-programs/future-features/*` | verified | `cargo test --test sample_programs`; native build/run coverage is included for all 4 promoted programs |

## Current Milestone

The repository contains a Rust-native language implementation with:

- native `klassic` binary via Cargo
- expression/file/REPL execution
- source spans and diagnostics
- parser, rewrite pass, typechecker, builtins, modules, and macro PEG
- a native compiler with one code generator for Linux on x86-64 and arm64, Windows
  x86-64 and Apple Silicon macOS; `docs/native-coverage.md` lists what it refuses
- sample-program and integration-test coverage for the supported language surface

Required behavior identified in this matrix is implemented and backed by Cargo tests.
