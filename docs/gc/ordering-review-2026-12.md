# GC memory ordering review, December 2026

This review follows section 5.5 of `klassic-generational-zgc-instructions.md`
at `7277165` and step 9 of [completion-plan.md](completion-plan.md).
It covers selected production synchronization paths at `f684a2d1` and the
C11 reference in `crates/klassic-native/tests/gc_reference`. The reference
tests native operations against C contracts. The C and LLVM compiler
backends were retired in #799. Paths below are relative to
`crates/klassic-native/src`, with production files in `gc_codegen/production`.

## Publication and ownership

- **Phase and thread state.** In C, `gc_mark_phase.h` changes the phase
  under the registry lock and `gc_worker.h` release-stores the adopted
  phase. `gc_barrier.h` checks it with acquire. Direct code updates
  per-thread masks and field color in `masks::publish` during the
  rendezvous. In `x64_runtime.rs` and `macos_mutators.rs`, re-entry
  publishes the running word, fences, and checks the pause request.
  The stopper fences between publishing the request and checking running
  words. The registry gate serializes admission with shutdown.
- **Forwarding and page ownership.** C publishes readiness with release
  in `gc_initialization.h` and uses acquire/release CAS in `gc_forward.h`.
  In `copy.rs`, each copier fills private storage before claiming the source
  descriptor by CAS. A losing copy becomes a filler. Release stores publish
  the completed page top or promoted state to scanners. The owner uses
  its own TLAB until close. `threads::close_all_tlabs` requires a stop.
- **Slots and roots.** `gc_roots.h` and `gc_barrier.h` operate on atomic
  cells. Concurrent healing in `fields.rs` and `roots.rs` compares against
  the observed word so a later store wins. The instruction contract assumes
  naturally aligned shared words. A fence alone cannot prevent tearing of
  an unaligned operand.
- **Mark termination.** `gc_mark.h` commits stamp and queue insertion under
  the caller's lock. `gc_mark_end.h` checks private producers and pending
  buffers. Direct tracing sets bits by CAS in `mark_bits.rs` and pushes
  work under the collector lock in `mark.rs`. `mark_help.rs` records its
  in-flight batch before unlocking, reacquires the lock to publish children
  and clears the lease last. `mark_trace.rs` checks these leases before
  reporting an empty queue.
- **Lock order.** `worker::finish_with_rendezvous` releases the collector
  lock before requesting a stop. The worker-only path
  `worker::finish_while_blocked` tries the registry gate without waiting
  and abandons the stop if any mutator is running.

## Findings checked during integration

- The C fixtures could read a source payload before joining writers and
  access one initialization word non-atomically. In `8cf3277f`,
  `gc_forward_concurrency.h` checks the published copy against immutable
  expected bytes, then checks the source after joining. In
  `gc_mark_initializing_race.h` both actors use relaxed atomics for all
  three words. The header still supplies the publication ordering.
- In `c730a9e9`, `young_lane::at_flip` refuses a cut with pending work.
  In `collect.rs` the retry path releases the worker lock and resumes
  mutators before tracing again. A stale page plan also causes a retry
  before closing TLABs.
- **Exit statistics.** The original report read live counters between
  writes to stderr. A concurrent mark batch could split related values.
  Commit `af972653` captures them in `stats::emit_snapshot` under the worker lock
  in `mark::emit_summary`, after joining mutators and settling relocation.
  One reclamation worker can finish a page outside the lock. The snapshot
  waits for an acquire read of zero from `PAYLOAD_INFLIGHT`. That worker
  release-clears the lease after counting bytes and pages, without taking
  the lock again. The lock prevents new claims. Text, JSON and assumption
  reports use the saved slots after unlocking. The cycle log is sealed
  separately. Collection decisions never read the report slots.

## Generated instructions and tests

In `portable_asm.rs`, x86-64 emits aligned MOV for acquire/release,
LOCK CMPXCHG for CAS and MFENCE for a full fence. `arm64_asm.rs` emits
LDAR/STLR, LDAXR/STLXR with retry and CLREX on mismatch, and DMB ISH.
The production `FlagAsm` adapter in `gc_codegen/macos_generational.rs`
also fences ordinary shared qword reads afterwards and writes beforehand.
Its private-word stores rely on subsequent publication.

- `cargo test -p klassic-native --lib -- gc_atomic` passed on Linux x86-64
  in WSL (14 tests) and Windows x86-64 (12). The tests check instruction
  widths and retry sequences for both ISAs. The two-thread C driver
  executed generated x86-64 code on each host.
- `cargo test --test gc_abi` passed all 9 tests on Linux. Five Linux
  production probes also passed with
  `cargo test -p klassic-native --lib -- bad_masks_follow_each_color_change self_heal_races_a_real_update termination_waits_for_the_helpers_inflight a_root_cell_that_loses_a_reference an_only_old_to_young_reference`.
- `exit_counters_stay_together_when_a_worker_publishes_another_batch`
  passed on Linux. The probe simulates another batch by changing live
  counters after capture, then checks the generated report offsets.

The encoding checks do not exercise a real Apple Silicon memory system.
This review does not prove every interleaving or verify arbitrary user FFI.
The reviewer also authored the foreign-thread shutdown change in
`f684a2d1`. That change still benefits from separate review.
