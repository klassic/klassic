# Disposable implementation checks

| Requirement | Validation |
| --- | --- |
| Lexical lifetime and class dispatch | `tests/using.rs` exercises generic constraints, nested acquisition, reassignment, exits, partial acquisition and disposal failures. |
| Reference flow | `tests/using.rs` covers aliases, global state, containers, closures, immediate callbacks, instance selection, recursion, receiver effects and the disposer itself. |
| Public interface | `interface::module_type_tests` serializes only public types and verifies acceptance, rejection and changed requirements. The library reader rejects version 4. |
| Separate compilation | `resource_contracts_cross_binary_boundaries_and_invalidate_relays` deletes provider and relay sources and caches between processes. It checks a body-only change with and without the client cache. |
| Standard library | The cleanup tour and `examples/disposable.kl` show migration. The file test checks flushing. `tests/gui/surfaces.kl` exercises retained drawing after disposal. |
| Backends | `tests/wasm/resources.kl` compares native, WASI and core output. The binary boundary tests also build browser modules. |

The pull request tracks formatting, lint, the complete Cargo test run and
CI results. Merge is outside this change.
