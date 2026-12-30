# The compilation unit is a module

Design decision for sections 2, 3, 5 and 6 of One Language, Everywhere.
This document defines the boundary to implement. The [ledger](separate-compilation-checklist.md)
tracks the evidence for each stage.

## Start with three independent invocations

A exports a function and a record. B imports the function and publishes
another function. C imports B. Each invocation has a fresh process, an
empty cache and only the source of the unit being built.

1. Build A without a program entry point. The choice of C cannot affect A.
2. Resolve and check B with access restricted to the public contracts
   of imports. Private declarations in A cannot bind a name in B.
   A checked template is an input to specialization after checking B.
3. Link C using the artifacts for A and B. Replace A with a compatible
   build that changes a private helper. Keep the original B artifact,
   deny compiler access to both sources and check the changed result.
4. Change an unused declaration in A. Continue using B. Change a
   declaration actually required by B. Validate the recorded requirement
   before using B. With B source, rebuild the affected definitions. With
   only B's binary, report the unsatisfied requirement and the import
   site. Never interpret old private code as newly written client source.

Cold builds, incremental builds and binary distribution use this same
boundary. A cache is optional storage for successful phase results. Cache
eviction cannot change the set of valid modules.

## Where the old pipeline crosses the boundary

In revision 2132c27e, BuildSession::parse decodes the imported Expr.
inline_module_imports appends its declarations to the client block.
CheckedProgram::check_written_in sees the combined block, and lower_checked
can invoke the checker again. LibraryStore flattens the symbol directory
into a lookup by cache kind and key. The native producer tries to recover
a symbol graph from the state of an executable emitter. Consequently a
new process may need the producer's private inference environment, label
allocation order or tables of specialized functions. A larger table of
recognized expressions cannot establish independence.

## Phase inputs and outputs

| Phase | Reads | Produces |
| --- | --- | --- |
| Discovery and parsing | Source and embedded resources of the current unit, package resolution | Local declarations, ordered imports and module-local ranges |
| Import resolution | Local declarations and imported public interfaces | Qualified identities, visibility checks, selected and negative name lookups |
| Type checking | Resolved local declarations and imported type schemes and schemas | Checked definitions, exported schemes and obligations, use edges |
| Shared lowering | Checked definitions, selected instances and requested typed templates | Typed calls, captures, data, cleanup edges and initializers |
| Code generation | Lowered definitions and target ABI | Fragments with symbolic operands, definitions and requirements |
| Publication | Completed phase products owned by this unit | Validated module with independently readable sections |
| Link | Root set, compatible modules and runtime | Reachable definitions, ordered initialization, assigned addresses or Wasm indices and final image |

No executable is an input to these stages. A patch of a previous image
is an optional optimization after the dependency checks.

## Ownership and identity

A declaration belongs to the package and module that introduced it.
Its identity contains the declaration kind and local name, plus the
receiver or class and instance head where needed. Generated functions
belong to a parent definition and a lowering site. A local ordinal is
meaningful only inside its parent. A specialization refers to its
template, normalized type arguments, evidence and ABI. Two calls with
the same requirements share one specialization. Module resolution,
visibility and definition identity remain separate.

The following numbers are local to one compiler invocation and cannot
identify a definition across builds. They include expression addresses,
inference counters, global byte offsets, label numbers, closure IDs,
dispatch table indices and the order in which a backend discovered a
helper. Publish references using module identities and section-relative
indices. Number final slots only during linking.

## Artifact contract

* The public interface includes exported type schemes with quantified
  variables, constraints, records, enum cases, aliases, classes,
  instances, extensions, defaults and visibility. It describes private
  types exposed opaquely by identity. The interface reader has no API for
  opening implementation bodies.
* Checked definitions own their resolved operations, types, selected
  evidence, captures and source map. Preserve each bound's diagnostic
  origin separately from the semantic signature. Number variables in
  the enclosing scheme, retaining shared variables and recursive groups.
  A new specialization consumes checked IR. An ordinary direct call
  needs a signature, a calling convention and a symbol.
* Every emitted fragment owns its text or Wasm instructions, constants,
  debug and GC maps and a list of relocation sites. The operation that
  creates a symbolic reference records its target. A local label must
  be defined in that fragment. A cross-fragment reference names a
  declaration, specialization, initializer or runtime service, with
  its required ABI. There is no provisional executable address to
  reverse engineer. The same rule covers data, error sites and callbacks.
* The dependency table records the precise fact read by a phase.
  Distinguish visible signatures, layouts, calling conventions,
  method and instance searches, embedded data, inline bodies and
  specialization inputs. Record absence when it affects selection.
  A direct call without inlining has no implementation-body edge.
* A versioned directory maps owners and section kinds to bounded byte
  ranges. An interface can be read without decoding checked code. A
  linker can read a fragment without opening other bodies. Validate
  owner, target, toolchain, checksums, section bounds and unique keys.
  Publish atomically only after all required definitions, references
  and template obligations have been accounted for.

## Link and update rules

Walk ordered imports and reject cycles, missing providers and ambiguous
definitions. Seed reachability from the program entry or library exports
and effectful initializers. Resolve each dependency against the selected
provider. Allocate and patch only after validation. Initialize a diamond
dependency once. Missing target services matter only for reachable calls.

Recompute local products on source or external input changes. Propagate
only changed facts through reverse edges. Link new code for an unchanged
calling convention without rechecking ordinary callers. Revisit readers
of changed layouts, selected evidence, inline bodies and specializations.
A malformed disposable cache entry may be regenerated from an authorized
input. An incompatible explicit binary dependency produces a diagnostic.
Preserve the last good output on error.

## Verification order

1. Exercise the public reader in isolation with the implementation bytes
   physically absent. Check positive and negative imports and type errors.
2. Build A, B and C in separate processes as above. Check the semantic
   result, traces of work by phase and equivalence with a fresh build.
3. Apply the same test to generic and recursive groups, closures, shared
   state, classes, methods, FFI, errors and initialization. Vary layout
   and discovery order. Compare native and Wasm results and diagnostics.
4. Run the library inventory, existing language programs, application
   changes, graph edits and reproducible builds across supported targets.
5. Measure the entire build through linking and output publication on the
   reference host. Record launch separately. Verify the final revision
   with automated regression tests and hosted CI.
