# Memory-ordering review (completion plan step 9)

A separate reviewer, given only the code, reviewed the mutator/collector
shared-state protocols on the x86-64 and AArch64 direct paths, the C
runtime and the LLVM backend. Each finding and its resolution:

| # | Finding | Path | Status |
|---|---------|------|--------|
| 1 | The AArch64 inline store fast path published a reference with a plain `str`, so another core could see the reference before the object's initialising stores. | `aarch64.rs` field-store fast path | Fixed: `stlr x17, [x5]`. The null-slot path already used `stlxr`. |
| 2 | `field_store` (slow path) wrote the final slot with a plain store on the direct, no-worker and locked-replacement paths. | `production/fields.rs` | Fixed: `atomic_store_release` (plain `mov` on x86-64, `stlr` on AArch64). |
| 3 | `add_shared_word` / `increment_shared_word` locked the read-modify-write only when the program could spawn mutators, but collector workers and scanners update the same words (`RT_YOUNG_SURVIVED`, heal counters) in every generational build. | `portable_asm.rs` (x86-64) | Fixed: generational builds always use `lock add` / `lock inc`. The AArch64 adapter already used exclusive pairs. |
| 4 | The C runtime published new objects with relaxed stores and CAS, and read slots with relaxed loads. | `runtime/gc/klassic_gc.c` `klassic_gc_write`, `klassic_gc_read` | Fixed: release publication (store and CAS success order), acquire read. |
| 5 | The C load-barrier and trace heals installed to-space pointers with relaxed CAS. | `klassic_gc.c` heal sites | Fixed: release on success. |
| 6 | The LLVM barrier load was `monotonic`, so it did not pair with the runtime's release publication. | `llvm.rs` `barrier_load` | Fixed: `load atomic ... acquire` (still a plain `mov` on x86-64). |
| 7 | `request_work` bumped `RT_WORK_SEQ` with a plain load/add/store; two mutators could lose a bump (latency only). | `production/worker.rs` | Fixed: `increment_shared_word`. |

Checked and found correct: the x86-64 stop/unblock handshake fences, the
collector ticket lock, the AArch64 rendezvous (`dmb` on both sides,
`stlr` stop, acquire unblock), the copy claim CAS and `OBJECT_PUBLISHED`
release stores, the AArch64 load fast path `dmb`, pins' CAS-and-fence
counters, the helper/payload lease handoffs, and the C handshake flag.

## Second round (2026-12-10)

A second reviewer, again given only the code, reviewed the changes since
`3cb8e30` (`page_help.rs` claims, `old_runs.rs` remembered-slot purge,
`remset.rs` tombstones, pins, handles, the stall loop, and
`copy::if_promotion_busy`). It found no lost object, double copy or stale
pointer. Its findings and their resolution:

| # | Finding | Path | Status |
|---|---------|------|--------|
| 1 | The stripe pre-check ran before the scan knew whether the referent moves, so an Old referent of a plain Young flip, or a stripe hash collision, ended a quantum; in the finish's closing pass that reopened the phase instead of waiting a few spins. | `scan.rs`, `copy.rs` | Fixed: the check sits just before `forward_field`, skips Old referents unless Old objects move (`RT_RO_HI` or a sparse move), and the closing pass waits (`scan_waits_for_stripes`). |
| 2 | A primary pass can report complete while a claim that started and ended between its slot reads and its DIRTY read left copies unscanned. Only the finish consumes completion, and its closing pass runs with no claim able to start. | `page_help.rs` `join` | Documented: a complete pass is a hint; only the finish's closing pass is trusted. |
| 3 | A claimer preempted between its page search and `announce` across flips re-checked only the semispace bounds, so it could take a page of the same half that is not bound in this phase; safe only through reclamation resetting `allocated_top`. | `page_help.rs` `found` | Fixed: the page must also lie below `next_page` or at or above `copy_low`. |
| 4 | `peek` read the handle-record count with a plain load; AArch64 does not order the record loads after it. Safe because a new record has no snapshot. | `threads.rs` `peek` | Fixed: acquire load, pairing with `handle_new`'s release. |
| 5 | The remembered-set purge of a dead Old run relies on the collector lock for its ordering with the flip and the remembered-set scans. | `old_runs.rs` `purge_entries` | Checked correct against lock-free appenders; no change. |
