# Native GC access inventory

`python3 tools/gc_access_inventory.py` regenerates `access-inventory.json`.
`--check` fails if the indexed sources changed. The index groups all candidates
by source file, function and access category, with exact line numbers and source
SHA-256. It intentionally includes stack and static memory instructions as well
as heap instructions. It is an audit navigation aid, not an automated proof of
barrier coverage; full value-provenance classification remains open.

## Where compiled code touches the heap

All of it is in `generator.rs`, for every target:

| Function | Access |
| --- | --- |
| `emit_gc_alloc_object`, `emit_alloc_raw_string` | allocation, which may collect |
| `emit_gc_load_ptr` | a reference field, through the load barrier |
| `emit_gc_store_field` | a reference field, through the store barrier |
| `emit_gc_init_field` | the same for an empty field of an object no other thread has seen, without the CAS where the processor orders stores |
| `emit_unbox_scalar` of a number that is not in place, `emit_enum_tag`, string loops | raw words and bytes, which never change once written |

The collector's own accesses are in `portable_asm.rs` (legacy) and
`gc_codegen/production/` (generational).

## Known audit limitations

The scanner indexes current instruction/helper spellings; it is not a Rust/C parser or a pointer-provenance analysis. Adding a
new memory instruction spelling requires updating its rules. Multiline emitted
statements are indexed at their emission/ABI-reference lines. Enclosing function
names are navigation hints; source line numbers and hashes are authoritative.
The lifetime emitter's private metadata-expression builder is indexed at both
its machine-memory lowering and its expression construction calls; these are
conservative candidates, not a proof of the expression's runtime provenance.

## Source discovery

The inventory discovers all Rust sources under `klassic-native/src` and
`klassic-runtime/src`, and the test-only C reference sources and headers
under `klassic-native/tests/gc_reference`, in
stable path order. This includes test fixtures deliberately: file presence and
candidate counts are not production integration evidence. Each source receives
a content hash even when no access pattern matches. New helper files therefore
invalidate `--check` without requiring an allowlist update. The matcher remains
a conservative lexical index, not a proof of complete access classification.
