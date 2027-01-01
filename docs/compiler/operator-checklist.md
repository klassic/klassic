# Operator classes and separate compilation

## Object contract

Use ordinary class heads for both derived and explicit instances. The standard
class and method have stable identities distinct from user declarations.
The head contains the ordered operand types. Output is a member, never a key.
Carry method references, visibility, source location, prerequisites and the
associated type definitions through the module interface. Keep primitive
operations as instruction nodes in checked bodies. Record candidate scopes
alongside the selected implementation so a more specific instance invalidates
the old choice. Reject objects that predate this representation.

## Acceptance

- [x] Resolve operators and Numeric through the standard classes.
- [x] Derive instances from operator methods and compatible extensions.
- [x] Keep built-in behavior and allow heterogeneous operands.
- [x] Check Index and IndexSet independently and evaluate compound updates once.
- [x] Support bounded and open integer ranges and stepped iteration.
- [x] Check view lifetimes, mutations, copies and overlapping assignments.
- [x] Support matrix multiplication, image regions and user-defined examples.
- [x] Compare cached and fresh builds and run source-free tests on all targets.
- [x] Update the formatter, editor support, debugger and migration guide.
- [x] Check formatting and Clippy across all targets and features.
- [ ] Record the full test suite and hosted CI results on the pull request.

## Verification log

- The four-process operator tests use Linux x86-64, WASI, standalone Wasm
  and web. Standalone targets execute where the test host supports them.
  They cover class calls, derived operators, mixed operand types, negative
  cases, wide keys, range loops and borrowed views crossing module boundaries.
- Replacing a method body or adding an unrelated head preserves a relay.
  Adding or deleting a specialization rejects an incompatible binary relay.
  Rebuilding that relay restores the same output in clean and cached builds.
- Native and standalone Wasm both returned the same four pixels through
  image and region indexing. The operator_classes fixture also records
  compound-assignment order, NaN comparison and invalidated views.

- A second specialization test starts with a direct multiply instruction.
  Replacing the selected operation with an explicit Int implementation
  invalidates the relay, including when only binary dependencies remain.
- The standard library publication test covers 79 Linux modules, 78 WASI
  modules and 80 each for standalone Wasm and web. The test checks the
  expected rejection of unsupported browser and GUI modules.
- The debugger reads the low half of the native array size word. Existing
  variable display tests cover arrays that have grown since allocation.
