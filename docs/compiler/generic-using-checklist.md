# Generic declarations and separate compilation

A declaration binds its type parameters before checking any requirement.
An instance key consists of the resolved class identity and the ordered
vector of argument types. Method binders are local to the method. Associated
types belong to the selected instance. A checked client must validate both
the selected evidence and the lookup that produced it against the current
visible candidates. Changes to unrelated classes must leave that lookup valid.

## Acceptance checklist

- [x] Common scoped declarations and legacy syntax. Test four isolated
      compilations per target with only module objects between processes.
- [x] Generic instances, extensions, method binders and constructor kinds.
- [x] Multi-argument inference, explicit applications, specialization,
      overlap diagnostics and lookup invalidation.
- [x] Associated types, prerequisite closure and cycle checks.
- [x] Library, examples, tools and migration notes.
- [x] Formatting and Clippy with warnings denied.

The accompanying pull request tracks the full native and Wasm test runs
and CI results for each revision.

## Additional acceptance criteria for associated type equalities

- [x] Named equalities such as Mul<A, A, Output = A> constrain the selected
  instance without changing its key. Support multiple and nested types.
- [x] Check all declaration forms, inherited assumptions, concrete calls,
  contradictions, unknown names, duplicates and cycles with source spans.
- [x] Persist equality evidence in .klo and cache dependencies. Exercise
  positive and negative clients using binary-only providers and relays on
  native and Wasm, including equality, prerequisite, output and unrelated edits.
- [x] Document syntax, check tooling and include the results in the PR.

## Verification log

- The syntax and type tests cover scoped binders, old spellings, type
  constructor arity, method signatures, missing instances, cycles and
  constrained record and enum uses. The Book examples run as programs.
- The interface test reads the public prefix alone and resolves associated
  types for distinct arguments. Version 7 rejects older module objects.
- The three generic_evidence tests in tests/build_cache.rs pass for Linux
  x86-64, WASI, core Wasm and web. Each producer runs in a separate process.
  The tests delete dependency sources and discard the working cache before
  building the client. Linux and the two standalone Wasm targets also run
  the linked client when the host supports it.
- Cached and clean builds agree when a specialization appears or disappears,
  two candidates become incomparable, a prerequisite changes, or an
  associated type changes. An unrelated instance keeps the old choice valid.
- Library publication passed for 79 Linux, 78 WASI, 80 core Wasm and 80 web
  modules. The excluded GUI and browser modules depend on host facilities.
  During cross-target testing, the automatic import of Array.map exposed a
  lowercase-only receiver check. The corrected lookup reads the binders of
  the extension. The everyday_modules example now runs without imports.

- The associated_equalities build test exercises four source-free processes,
  including multiple named equalities, an inherited equality, and a change to
  Output alone. A change in a prerequisite invalidates a compiled relay.
  Both clean and cached builds check the same diagnostics and linked bytes.
- The generic_evidence execution fixture exercises square and viaNumeric.
  The type checker tests cover contradictory, duplicate, unknown and cyclic
  equalities. The formatter keeps the spaces around the equality sign.
