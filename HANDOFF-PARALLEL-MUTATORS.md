# Handoff: parallel mutators for `--gc=generational` (2026-12-07)

This document hands the generational ZGC work over to the next agent. Read
it together with `AGENTS.md` / `CLAUDE.md` (repository rules),
`HANDOFF-GENERATIONAL-ZGC.md` (the long-running GC handoff),
`docs/gc/g01-g15-status.md` (the capability scoreboard) and
`docs/gc/pause-latency-2026-12-06.md` (pause measurements).

## Current implementation

Linux x86-64 direct ELF now uses parallel mutators under `--gc=generational`.
Each mutator owns its RootCells, machine stack, TLAB, and per-site data.
Mutable qword and string captures use shared GC boxes, including across
recursive activations and after the spawning frame returns. The registry
gate serializes lifecycle operations and collector slow paths. Allocation
from an owned page and managed execution proceed independently between
safepoints.

Loop and function polls, allocation, and native blocking brackets feed
the pause rendezvous. Linux mutators waiting for a pause to end sleep on
its futex. A mutator copy advances its page frontier after
finishing the copy or filler, and the collector tracks progress per page.
Linux mutators buffer SATB referents and remembered slots privately. See the
capability scoreboard for remaining work, including Windows and Mach-O
mutators, multiple GC workers, and relocation policy.
The direct allocator now preserves object identity through promotion and
full collection. Old occupancy can defer promotion from the second to
the third Young collection. Mach-O starts its GC worker on a pthread.
Apple Silicon CI verified relocation during mutator sleep; Unicorn
exercises the worker startup failure path.
An unfinished mark can now survive Young relocation with its pending
objects remapped before tracing resumes. `--gc-log` reports
`mark_young_overlaps`. `--gc-pre-touch` touches the direct heap at startup
and reports the bytes covered when logging is enabled.
Large pointer records now allocate directly in Old and register their
initial Young edges. The Linux direct heap supports explicit 2 MiB HugeTLB
mappings. `--gc-log-format=json` enables machine-readable GC data for the
direct and canonical C/LLVM builds.
Direct heap pointer fields hold relative offsets with a one-hot color for
the active Young and Old halves. Copy healing updates the offset and color.
`--gc-verify` validates headers in both generations at exit.
Sections 1-6 below describe the original handoff and pre-change baseline.

## 1. The decision that sets the direction

The owner's position, stated explicitly:

- Mutator threads that run one at a time behind a lock (a GIL) are
  **unacceptable**. Limiting multi-threaded programs to one core is the
  Ruby/Python weakness, and Klassic must not regress to it.
- **Parallel mutators are a precondition of a serious GC**, not one
  priority among others. Pause-time work on top of a GIL does not count as
  "true ZGC".
- Python and Ruby kept the GIL for historical reasons: C extension APIs,
  reference counting and interpreter-global state. Klassic has none of
  these. Every instruction is emitted by the compiler and the GC is
  precise, so the constraint can be removed now.

So the next large piece of work is **G02: N mutators running in parallel**
under `--gc=generational`. Do not extend any design that serializes
mutators.

## 2. Current state of the code

Branch `gc/generational-pause-latency`. Head `ace6204`, pushed. `main` and
`new-main` on the remote are still at `cda7c42`: the owner force-reset
`main` to this line on 2026-12-07, and the old main is kept as
`backup/main-2026-12-07`. Ask the owner before moving `main` again.

### Uncommitted: allocation stall (G11), gates green

- New `crates/klassic-native/src/gc_codegen/production/stall.rs`.
  - A collection that finds the previous cycle unfinished (open
    relocation phase, reclamation job, unfinished mark) completes that
    work before the relocation pause.
  - The work runs in steps of 1024 objects, each one hold of the
    collector lock.
  - The wait is timed as `stalls` / `total_stall_ns` / `max_stall_ns` in
    `--gc-log`, not as pause time.
- `collect.rs` now saves the interrupted allocation request first, then
  calls `stall::emit`, then `pause::begin`. The in-pause
  `finish` / `reclaim_all` / mark drain remain only as a fallback.
- Further changes:
  - `production.rs`: runtime fields `stall_*`.
  - `offsets.rs`, `stats.rs`.
  - `--gc-log` print lists in `lib.rs` and `gc_codegen/macos_generational.rs`.
  - New test `work_left_from_the_previous_cycle_is_a_stall_not_a_pause`
    in `tests/gc_generational/pauses.rs`.
  - Docs: the G04 and G11 rows of `g01-g15-status.md`, a new section in
    `pause-latency-2026-12-06.md`, `architecture-rust.md`, and the G11
    row of `HANDOFF-GENERATIONAL-ZGC.md`.
- Measured:
  - In `pause-report.sh 3` on Linux the stall never ran (`stalls=0`).
    The allocation assists already finish the previous cycle in time.
  - Under `--gc-stress` the stall runs at almost every collection. Outputs
    were correct and `mark_drains=0` on `latency-churn`,
    `latency-old-pressure`, `string-garbage-loop` and `promote-long-lived`.
- **Gates passed** on 2026-12-07: `cargo fmt --check` OK, clippy
  `-D warnings` clean, full `cargo test --no-fail-fast` 926 passed and
  0 failed (Linux x86-64, WSL). **To do:** commit the files above **by
  path** (not `HANDOFF-PARALLEL-MUTATORS.md` unless wanted) and push.
- Safety argument: one mutator runs at a time today, so doing this work
  outside the pause is as safe as the existing allocation assists. This
  argument **breaks** once mutators run in parallel. Revisit stall,
  assists and `finish` in step 4 below.

### Pause latency today (Linux x86-64, `--gc=generational`)

- Relocation pause: a few to tens of microseconds.
- Mark start: a few microseconds.
- Largest samples are mutator assist quanta. These are bounded by object
  count, not time, and read 0.1 to 1.6 ms, at the jitter floor of the
  development host.
- arm64 (CI `test-macos`, `pause-report.sh`): the Mach-O port has **no GC
  worker thread**, so every allocation runs a mutator quantum (millions
  of samples, max up to 9.5 ms). This is a known gap. A Mach-O worker was
  investigated but deferred. Notes are in section 5.

## 3. Today's thread model (what must go)

`crates/klassic-native/src/gc_codegen/production/threads.rs` (module doc)
and `lib.rs` `emit_generational_thread_leaves` (Linux x86-64 only):

- `thread(...)` starts an OS thread with its own stack and RootCell array
  (records of 16 words, at most 64 threads).
- **One mutator lock** (ticket lock `RT_GIL_NEXT` / `RT_GIL_SERVING`). It
  is handed over only at `sleep`, thread exit and `join`.
- `Runtime::cells`, `cell_top` and `cell_limit` describe the *running*
  thread. They are swapped at the hand-over.
- The backend keeps many values in **per-site static buffers**
  (RuntimeString, RuntimeList, RuntimeRecord, collection-literal cells).
  - Each thread owns an *image* of that static data. The image is swapped
    with the live data at the lock (`TH_DATA`, `thread_data_len`).
  - The `literals` routine visits literal cells in every image.
- Captured variables are copied into the thread's frame and **written back
  to the home frame** at every hand-over (`TH_HOME`, `TH_TABLE`,
  `TH_PARENT`).
- The GC worker thread (`production/worker.rs`) is separate and does run
  in parallel. It takes the collector ticket lock (`RT_LOCK_*`) per
  quantum. The mutator takes that lock only to stop the worker and on the
  SATB slow path.

Related fix (committed in `ace6204`): recursive calls now save and restore
the static buffers of the caller's frame
(`compile_call_preserving_frame_statics` in `lib.rs`). With thread-private
static regions that logic stays valid per thread.

## 4. Plan to remove the GIL (proposed, not started)

Keep tests green at every step. Steps 1 to 3 keep the GIL, so each one
lands on its own.

1. **Thread block.**
   - On Linux x86-64 each thread's FS base points at its own thread block:
     - main thread: `arch_prctl(ARCH_SET_FS)` at startup (the binary is
       static with no libc, so FS is free);
     - spawned threads: `clone` with `CLONE_SETTLS`.
   - Move every per-mutator `Runtime` field into the block:
     - RootCells and their top and limit;
     - TLAB and allocation-request scratch;
     - saved request fields and other barrier/alloc scratch;
     - `stack_floor`;
     - the current thread record.
   - Shared heap and collector state stays in `Runtime`.
   - Windows later: a TEB slot such as `gs:[0x28]` or a TLS index.
2. **Thread-private static region.**
   - Allocate every per-site static buffer, collection-literal cell and
     print/format scratch area in one contiguous region.
   - Address it through the thread block (base plus offset) instead of
     RIP-relative.
   - Each thread keeps its region permanently: drop the image swap. The
     `literals` hook walks every live thread's region.
3. **Shared captured variables.**
   - Box mutable variables captured by `thread` bodies (a heap cell or a
     non-moving cell), so both threads see one location.
   - Drop the home write-back and the parent chain.
   - The evaluator (`klassic-eval`) is the oracle for the semantics.
4. **Safepoints, N-mutator-safe collector, then remove the GIL.**
   - Safepoint poll (`cmp byte fs:[flag],0; jne slow`) at loop back-edges
     and function prologues, as well as at allocation. A non-allocating
     loop must not block a pause.
   - Blocking calls (`sleep`, reads of stdin, child processes, `join`)
     become a "blocked" state. The collector treats a blocked thread as
     stopped. On return, the thread waits if a pause is in progress.
   - Pause protocol: the initiator sets the request flag, waits until
     every running thread is at a safepoint or blocked, reads all threads'
     roots from their blocks, then releases them.
   - Collector changes for N mutators:
     - chain A (`scan.rs`) assumes one mutator TLAB chain and one
       `RT_M_COPYING` flag. Make both per thread.
     - Promotion cursor `RT_OLD_TOP`: atomic bump.
     - Page acquisition: atomic or under the collector lock.
     - Statistics counters: atomic or per thread.
     - Re-check SATB, remembered-set registration, `heal`, stall and the
       assists for multiple concurrent copiers and allocators.
   - Then delete the mutator lock. Add tests:
     - threads that allocate and mutate shared structures concurrently,
       compared with the evaluator;
     - race loops, plain and under `--gc-stress`;
     - a throughput test showing that N threads scale beyond one core
       (wall time).
5. **Windows and Mach-O threads.**
   - Windows has no generational threads yet.
   - Mach-O has neither a GC worker nor threads.
   - Mach-O also needs a memory-ordering audit (section 5).

A read-only inventory of per-mutator state is in section 7. Line numbers
are as of commit `ace6204` plus the uncommitted stall change; re-check them
before relying on them.

## 5. Notes for the Mach-O GC worker (deferred)

- `gc_codegen/macos.rs` already emits pthread leaves (`emit_start`,
  `emit_thunk`, park events). `macho::ImportSymbol` has the pthread
  functions. `aarch64.rs` implements the atomics: `ldar`/`stlr`, and CAS
  with `ldaxr`/`stlxr`.
- Hooks needed by `production::WorkerHooks`:
  - `spawn` (`pthread_create` on `entry`; return 1 on success; preserve
    x3);
  - `park` (spin while `[x5] == x4`, then sleep briefly; an import such as
    `_usleep` would have to be added);
  - `relax` (an import such as `_sched_yield`, keeping every register).
- The emulator `tools/run-macho-aarch64.py` has no threads. Make it
  answer `_pthread_create` with an error so `RT_WORKER_ALIVE` stays 0 and
  the existing single-thread path runs.
- **Risk:** the production routines were written for x86 TSO. Several
  cross-thread plain loads rely on load-load ordering. Example:
  `scan.rs` `copy_in_flight` reads `allocated_top`, then
  `RT_M_COPYING`. One mitigation is to make `FlagAsm` emit
  `ldar`/`stlr` for every `load_ptr_disp32`/`store_ptr_disp32` on
  non-stack bases when a worker exists (x17 is unused by the assembler and
  could hold the address). Only real arm64 hardware (the CI macOS runner)
  can validate this.

## 6. Environment and procedures

- Gates (WSL Ubuntu on the development host). Running other CPU-heavy
  work at the same time makes the thread tests flaky.
  ```
  export CARGO_TARGET_DIR=$HOME/.cache/klassic-target
  export PATH=$HOME/.local/llvm/LLVM-20.1.8-Linux-X64/bin:$PATH
  export KLASSIC_CLANG=$HOME/.local/llvm/LLVM-20.1.8-Linux-X64/bin/clang
  export KLASSIC_GEN_CC=$KLASSIC_CLANG
  export KLASSIC_UNICORN_PYTHON=$HOME/.cache/kz/venv/bin/python
  cargo fmt --check
  cargo clippy --all-targets --all-features -- -D warnings
  cargo test --no-fail-fast
  ```
  Use a second target directory (`~/.cache/klassic-target2`) for
  experiments while gates run.
- Pause measurements: `docs/gc/repro/pause-report.sh 3` (bash and cmp
  only) and `docs/gc/repro/pause-bench.sh 5`. Use a release build:
  `KLASSIC=target/release/klassic`.
- Push: SSH works, while the HTTPS token lacks the `workflow` scope. From
  Windows PowerShell:
  `$env:GIT_SSH_COMMAND='ssh -o BatchMode=yes -o ConnectTimeout=15'; git push origin gc/generational-pause-latency`.
- Rules:
  - **Never `git add -A`**: `.mcp.json` holds a secret. Add files by path.
  - Commit or push only when the owner asks; their GC goal has been
    taken as permission for this branch.
  - Commit subjects are imperative and under 72 characters.
  - Files under `gc_codegen/production*` stay under 800 lines.
  - The evaluator is the oracle. Unsupported constructs get a
    source-located diagnostic, never wrong code.
  - Append a sentence or two to `docs/architecture-rust.md` per native
    change.
  - Clippy with `-D warnings`.
  - The owner writes in Japanese. Code, comments and docs are in English.

## 7. Inventory: what is safe only because one mutator runs at a time

Survey of `--gc=generational` on Linux x86-64 (sub-agent report, spot-checked:
`weak.rs:27-28`, `lib.rs:5906-5911`, `threads.rs:163` confirmed).

- **Nothing stops other mutators in a pause except the mutator lock.**
  `collect` (collect.rs) and `mark_start` (mark.rs) take only the collector
  lock, which stops the worker. `threads::snapshot` (threads.rs:168-205)
  reads the running thread's `cell_top` and the other records' `TH_TOP`
  saved by `swap_out`. There is no safepoint poll anywhere: the GC is
  entered only from `gc_alloc` (alloc.rs:12-34).
- lib.rs always configures worker labels (lib.rs:40216-40228), so the
  atomic `l.worker.is_some()` variants are what production emits, even
  when the worker failed to spawn.

### Runtime fields that describe the running mutator (production.rs:91-296)

- Root stack: `cells`, `cell_top`, `cell_limit`, `current`, `adopt_slot`,
  the `frame_root` request. Swapped by `swap_in`/`swap_out`
  (lib.rs:40530-40593). Only the main thread may grow its cells
  (roots.rs:118-124).
- **One TLAB for all threads**, not swapped: `ctx: MutatorContext`
  (`tlab_top`, `tlab_end`, `allocated_bytes`), `request` (bound page,
  elements, descriptor), `alloc_size`, `alloc_tag`, `bind_page`,
  `last_ref`, `rc_pace`, `large_retry`, `force_full`, `saved_*`,
  `alloc_root`, `into`, `result`, `pending_*`, `published`, `access`,
  `publish`. These are plain read-modify-write in `alloc_raw`
  (alloc.rs:67-115).
- Mutator copier scratch used by barrier slow paths without the
  collector lock:
  - `collecting`: per-mutator flag (fields.rs:88-99, roots.rs:203-214).
  - `scan_old`, `scan_new`.
  - `m_copying`: a single flag that `scan.rs` `copy_in_flight`
    (scan.rs:269-294) reads, assuming one TLAB chain.
  - Counters `healed`, `promoted`, `mutator_copies`, `mutator_lost`.
  - `forward_cell`.
- Collector cursors used under the collector lock:
  - `budget`, `progress`, `cs_*`, `cb_*`;
  - `rs_*`, `root_*`, `mroot_*`, `m_*`, `mstack_len`, `rc_*`;
  - `lit_mark`.
- `copy_out` (production.rs:292) is a single bounce buffer for
  `write_heap_string` (lib.rs:41191-41236). It would race.

### Static data and captured variables

- All static data, constant and mutable, is one contiguous `Vec<u8>`
  (lib.rs:44893-44949). `thread_data_len` is patched to its full length
  (lib.rs:5906-5911), so a thread image covers everything, including:
  - the runtime pointer cell;
  - `stack_floor`;
  - `gc_pause_timespec`;
  - string constants and every buffer.
- Image lifecycle: made at spawn (lib.rs:40791-40822), saved by
  `swap_out` (40586-40592), restored by `swap_in` (40543-40573).
- Shared, not imaged: `random_state`, plus a `RuntimeString` captured by a
  run-once spawn (`thread_shared_data`, lib.rs:15488-15513).
- A captured non-shareable variable that the body does not assign is
  frozen. If the body assigns it, compilation fails (lib.rs:15510).
- Homes of captured variables:
  - `TH_TABLE`, `TH_HOME`, `TH_FRAME`, `TH_PARENT` are set at spawn
    (lib.rs:40874-40888).
  - `sync` (40599-40686) copies the variables.
  - Chain walks: 40691-40727. Re-homing on exit: 40949-40993. `detach`
    on function return: 41019-41058.
- Per-site buffers: about 67 zero-filled byte buffers and about 238
  `data_label_with_i64s` cells. Collection-literal cells are listed in
  `literal_root_cells` (lib.rs:12794-12811). `literals`
  (lib.rs:42086-42180) visits the live cells and every non-running
  thread's image.

### Mutator lock and other global writes

- Lock primitives (lib.rs:40466-40497):
  - `take_ticket`: `lock cmpxchg` on `gil_next`.
  - `wait_turn`: plain load, then futex wait.
  - `release`: plain read-modify-write of `gil_serving`, then futex wake.
- Taken at spawn (40891), child start (40920) and `unblock` (41079).
  Released at `exit` (41009), `block` (41067) and `join` (41100).
- Only `sleep` blocks (lib.rs:15685-15702).
- Thread bookkeeping (`live_threads`, `thread_high`, the free-record
  search, record `state`) uses plain updates that rely on the lock.
- Weak table: weak.rs:27-28 states that plain loads and stores suffice
  because mutators run one at a time.
- Pause and stall statistics are plain.
- Outside `Runtime`, these would race:
  - `stack_floor` (prologue probe, lib.rs:4750);
  - `gc_pause_timespec`;
  - `random_state`;
  - the stopwatch timespec, `stat_buffer` and the scratch cells
    (lib.rs:37216-37538).

### Atomic versus plain in `production/*.rs`

- **Atomic:**
  - `allocated_top` release (alloc.rs:112, copy.rs:350);
  - TLAB page claim CAS on `bounds` (alloc.rs:157-178). The store to
    `next_page` after it is plain (alloc.rs:208-209);
  - `old_top` CAS (alloc.rs:266-270, copy.rs:379-383);
  - header claim CAS (copy.rs:424-429);
  - heal CAS (worker.rs:314-325, roots.rs:221-224, fields.rs:108-111);
  - remset slot bits and length (remset.rs:54-117);
  - mark bits (mark.rs:55);
  - RootCell acquire/release (roots.rs, mark.rs:212);
  - the collector ticket lock (worker.rs:344-410).
- **Plain read-modify-write:**
  - TLAB fields, `published`, `healed`, copier counters (copy.rs `bump`);
  - `work_seq`, `mstack_len`, `marked` (these two under the lock);
  - remset statistics, `worker_scanned`, the weak table;
  - pause and stall statistics, `collections`.
