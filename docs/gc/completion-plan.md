# Generational ZGC completion plan (2026-12-08)

## Context

`main` (`ccde96c`) runs parallel mutators with a generational, concurrent,
moving collector on the direct ELF/PE/Mach-O backends. All fifteen
capabilities of `klassic-generational-zgc-instructions.md` section 1 are
still "partial" (`docs/gc/g01-g15-status.md`). The owner asked for a plan
that can actually be executed to completion. The draft
`docs/gc/completion-plan.md` (uncommitted) listed goals only. This plan
replaces it with PR-sized steps grounded in the current code. Each step
names its files, the existing routines it changes, the test that proves it,
and what "done" means.

Facts from the code survey that shape the plan:

- **One trace for both generations.** Young and Old share:
  - one bitmap `L.mbits`, with per-semispace epochs in `mark_bits.rs`;
  - one set of flags `mark_active` / `done` / `valid` / `cut`;
  - one arena `L.mstack` (Young stack grows up, Old stack grows down);
  - one primary cursor `m_obj` / `m_field` / `m_count`;
  - one root snapshot `TH_MSNAP` + `mroot_*`;
  - one SATB buffer per thread (`TH_SATB_SLOTS`, 16 entries).

  No routine scans the remembered set at mark time. Old-to-Young edges are
  found by walking all of Old.
- **Termination ignores the helper's batch.** `mark::drain` does not read
  `mark_help::INFLIGHT`. Only flips and phase close wait for it
  (`mark_help::wait_for_batch`).
- **No inline load-barrier fast path.** Every field load calls `field_load`
  (`fields.rs:152`).
  - x86: `compile_gc_read_qword` in `lib.rs`.
  - AArch64: `emit_gc_load_barriered` -> trampoline.
  - Admission checks `phase_open` plus the from-space ranges `RY_*` /
    `RO_*`. Color bits are never consulted.
  - Mark colors are fixed (`0x500`). `field_color` is one global word.
  - The certified remembered bit is written but never read back.
  - A stale remembered batch fails (`emit_flush_remembered`) instead of
    being re-recorded.
- **Heap size is fixed at compile time** (`production.rs:61-62,569-601`:
  `PAGES=512`, `OLD_HALF=64 MiB`). `src/main.rs:174-181` rejects heap
  bounds and uncommit on the direct path.
- **Old relocation moves exactly one sparse page.** The plan is held in
  single scalars (`OLD_CANDIDATE_PAGE`, `RT_RO_LO/HI`, `sparse_old::FREE` /
  `RETIRED`). A saturated inbound row rewinds the scan over the whole
  active Old half (`old_inbound::open`).
- **Mach-O still forwards shadow-stack roots inside pauses.**
  `collect.rs:313` and `mark.rs:1102` call `l.literals` -> `emit_root_hook`
  / `macos_mutators::emit_roots`. The push sites are `emit_foreach`,
  `emit_enum_match`, `expression_inner`, `emit_list_map`, ... in
  `aarch64.rs`.
- **Raw native writes remain.** About 64 `emit_write_data` sites,
  `emit_write_data_dynamic_len` and `emit_generational_write_heap_string`
  in `lib.rs`, plus the print paths in `aarch64.rs`.
- **Files over the 800-line rule:** `production/mark.rs` (1112),
  `production/reclaim.rs` (956), `gc_codegen/production.rs` (1060).

## Working rules (every step)

- One step = one PR to `main`. No direct pushes; one went through a rule
  bypass on 2026-12-08.
- Before opening the PR, run the gate:
  ```
  cargo fmt --check
  cargo clippy --all-targets --all-features -- -D warnings
  cargo test --workspace --no-fail-fast
  ```
  Then the step's focused tests. The PR's CI must pass all six jobs
  (Linux, macOS arm64, Windows, cross-build, cross-exec x2).
- Mutators stay parallel. No unbounded stop-the-world fallback. Never fail
  instead of re-recording or retrying.
- Every new cross-thread word is atomic (`atomic_*` in `portable_asm.rs`)
  or written under a named lock, with a one-line comment saying which.
  Plain cross-thread accesses that rely on x86 TSO are not allowed.
- Each new protocol gets both a machine-code harness test
  (`crates/klassic-native/src/gc_barrier_harness_tests/*.rs`, helpers in
  `production/test_support.rs`) and a Klassic source test
  (`tests/gc_generational/*.rs` with `build_and_run`, `run_logged`,
  `gc_stats`). It must run on all three targets where the feature exists:
  `aarch64_macho.rs` (`build_and_emulate`) and the CI macOS and Windows
  jobs.
- `production*` files stay under 800 lines. Each step updates:
  - its row in `docs/gc/g01-g15-status.md`;
  - `docs/architecture-rust.md`, with one sentence per native change.

## Step 0 - Preparation (2 PRs)

0.1 **Split the oversized files without changing behavior.**
- `mark.rs` becomes:
  - `mark.rs`: start, trigger, finish, drain;
  - `mark_trace.rs`: `mark_ref`, `mark_loop`, `mark_assist_loop`,
    `remap_pending`;
  - `mark_satb.rs`: `record_previous`, `emit_satb_flush`,
    `enqueue_barrier`.
- `reclaim.rs` becomes `reclaim.rs` and `reclaim_old.rs`
  (`walk_old_page`, `consider_old_page`, candidate save and reset).
- From `production.rs`, move the `Runtime` struct into
  `production/runtime.rs`.

Gate: the full suite and `gc_barrier_harness_tests` are unchanged.

0.2 **Record a baseline.** Write `docs/gc/baseline-2026-12.md` with:
- the pass counts of the gate and of each focused test in the handoff;
- one CI run link;
- one `gc_performance=true` dispatch link (p50/p99/p99.9/max per
  platform).

Later steps compare against this file. Commit
`docs/gc/completion-plan.md` replaced by a pointer to this plan's step
list.

## Step 1 - Independent Young mark lane (G03, G09) (6 PRs)

1.1 **Termination counts the helper batch.**
- `mark::drain` treats `mark_help::INFLIGHT != 0` as unfinished work.
- `mark_finish` waits for the batch the same way `finish` does
  (`collect.rs:416-423`).
- Harness test `termination_waits_for_the_helpers_inflight_batch`: claim a
  batch, hold it, call drain, expect not valid; release, expect valid.

1.2 **Introduce a lane descriptor (refactor only).**
- New `production/lane.rs` with `struct Lane { active, done, valid, cut,
  stack_base, stack_len, obj, field, count, snap_th, root_rec, root_scan,
  roots_pending }`, holding offsets.
- The existing trace becomes `Lane::OLD`. Every routine in
  `mark*.rs` / `worker.rs` / `stall.rs` / `mark_help.rs` takes `&Lane`.

Gate: byte-identical behavior. All existing tests pass, and the
`mark_*` counters of the acceptance run are unchanged.

1.3 **The Old lane stops tracing into Young and gets Young boundary
roots.**
- `mark_ref` under `Lane::OLD` ignores Young targets.
- At Old mark start, a concurrent worker job walks the Young pages of the
  snapshot (like `kgd_old_young` in `runtime/gc/gc_native_driver.c:695`)
  and offers every Old referent of every Young object. It reuses
  `scan.rs` `page_ptr` and the page `allocated_top`.
- Young objects allocated after the snapshot are black. Overwrites are
  covered by SATB (1.5).
- Termination requires the boundary walk to be complete.
- Tests:
  - harness `an_old_object_reachable_only_from_young_survives_the_old_mark`;
  - source test in `tests/gc_generational/old_lane.rs`: a fixture where
    Old objects are held only by Young records, while a sparse Old page
    moves. Use the `sparse_old_page.kl` pattern. Expect
    `unmarked_copied=0` and identical output.

1.4 **Young lane.**
- Add `Lane::YOUNG` with:
  - its own arena region: a second `MSTACK_ENTRIES` block at
    `L.ystack`;
  - its own cursor;
  - its own snapshot field `TH_YSNAP`;
  - roots = thread snapshot + literal cells + the **current remembered
    set** (Old->Young slots via `remset::checked_entry`).
- It marks Young objects only, using the Young-half bitmap epochs.
- It is started by the Young trigger (`mark::trigger` / `compare_trigger`)
  and finishes before `collect` opens relocation. `stall::emit` runs it
  to completion as a stall.
- Relocation consumes the Young cut:
  - `remset::scan_entry` drops entries whose Young referent is unmarked;
  - `copy.rs` counts copying an unmarked Young object as
    `unmarked_copied`.
- The primary worker alternates quanta between the active lanes. The
  helper keeps serving `Lane::OLD`.
- Tests:
  - harness `young_lane_marks_through_remembered_slots`;
  - harness `young_lane_runs_while_an_old_mark_is_active`;
  - source: the existing `native_mutator_acceptance_runs_one_two_and_eight`
    must show `young_marks_completed>0`, `mark_young_overlaps>0` (summed
    over the three runs: on a fast host every Old mark of one run can finish
    before the next flip) and `unmarked_copied=0`.

1.5 **Route SATB by generation.**
- `record_previous` keeps one per-thread buffer.
- `emit_satb_flush` routes each entry by address: a Young referent goes to
  `Lane::YOUNG` if it is active, an Old referent to `Lane::OLD` if it is
  active, and anything else is dropped.
- The root SATB gate (`roots::satb_root`, inline flag
  `root_flag_offsets`) becomes "either lane has roots pending".
- Tests:
  - harness `an_overwritten_young_reference_reaches_only_the_young_lane`;
  - harness `an_overwritten_old_reference_survives_a_young_lane_finish`;
  - the existing `without_the_prebarrier...` negative control stays.

1.6 **Bound Old-cycle completion.**
- Generalise `BACKGROUND_FLIPS` and `unless_flip_assist_due`: after K = 4
  Young cycles inside one Old mark, each further Young stall gives
  `Lane::OLD` a quantum proportional to its backlog.
- Report `old_mark_young_cycles_max`.
- Source test `an_old_mark_finishes_under_continuing_cross_generation_writes`:
  a fixture with constant Old->Young stores. Assert that an Old mark
  validates within 8 Young cycles.
- Enable the unused `docs/gc/repro/mark-young-overlap.kl` as that test's
  fixture.
- Update the G03 and G09 rows to met.

## Step 2 - Dynamic colors and fast-path barriers (G05, G06, G07) (6 PRs)

2.1 **Dynamic mark colors.**
- `publish_field_color` (`fields.rs:20`) also encodes the current Young
  mark parity (`0x100` / `0x200`) and Old mark parity (`0x400` /
  `0x800`). They flip at each lane's mark start.
- `field_offset` accepts any mark parity.
- Every bootstrap-color encode site (`alloc.rs:206,440`,
  `copy.rs:46,524,598`, `mark.rs:140`, `roots.rs:203,260`, `fields.rs:250`,
  and `require_moving` in `copy.rs:198`) switches to the published color
  or to color-agnostic comparisons.
- Harness `mark_colors_alternate_per_lane_cycle`.

2.2 **Per-thread bad masks.**
- Add `TH_LOAD_BAD` and `TH_STORE_BAD` words to the thread record
  (`threads.rs`). They are written at every rendezvous that changes colors
  (flip, Old-only open, lane start), while all mutators are parked.
- Add them to the Windows TLS (`windows_current_mutator`) and Mach-O X28
  paths.

2.3 **Inline load fast path.**
- x86 (`compile_gc_read_qword`, the boxed loads at `lib.rs:42588`): `test
  word, fs:[TH_LOAD_BAD]; jz done`, else `call field_load`.
- AArch64 (`emit_gc_load_barriered`): `ldr` + `tst` + `b.eq`.
- Windows: the TLS block pointer is cached per function.
- `field_load` keeps the range checks as the slow path and verifier.
- Tests:
  - unit test `load_fast_path_has_no_call_or_lock_on_hit`: emit the
    sequence into an `Assembler` and decode it, x86 and AArch64;
  - race tests `races.rs` and the 1/2/8 acceptance run;
  - `--gc-verify` runs.

2.4 **Store fast path.**
- Load the old word. If `old & TH_STORE_BAD == 0`, store the encoded value
  with the good color. Otherwise call the slow path: the existing
  `field_store` (SATB, remember, certify).
- The certified parity bit now means "slot already remembered this
  epoch", so the slow path is skipped for repeat stores.
- Tests:
  - harness `a_certified_slot_skips_reregistration_until_the_next_flip`;
  - the races of review focus 1 and 2 as harness tests: an only-Old->Young
    reference racing with promotion and the remset flip; self-heal racing
    with a real update of the same slot.

2.5 **Epoch leases instead of failure.**
- `emit_flush_remembered` (`remset.rs:110`): a batch stamped with a stale
  epoch re-records each slot at the current epoch, after re-reading the
  slot. It no longer fails.
- Replace `a_remembered_entry_from_the_wrong_epoch_fails_before_use` with
  `a_stale_batch_is_rerecorded_at_the_current_epoch`.

2.6 **Remap remembered slots during Old relocation, and guard wrap.**
- In `old_inbound` / `remset::scan_entry`: an entry whose slot lies in the
  moving Old pages is rewritten to the forwarded holder plus the field
  offset.
- `remset_epoch` entries use 32 bits. Add a wrap check: at 2^32 - 2, force
  a full collection that clears both sets.
- Add `--gc-epoch-stress` (diagnostic, `src/cli.rs`): start epochs near
  their wrap points. Test `colors_and_epochs_survive_wrap_under_stress`
  runs the acceptance fixture with it plus `--gc-verify`.
- Update the G05, G06 and G07 rows to met.

## Step 3 - Relocation breadth, heap bounds, progress (G04, G10, G11) (7 PRs)

3.1 **Heap geometry from configuration.**
- Replace the `production.rs` constants (`PAGES`, `OLD_HALF`, derived
  sizes, `MARK_TRIGGER_PAGES`, `REMSET_ENTRIES`, bitmap sizes) with a
  `HeapGeometry` value carried by `Labels`. It is computed at build time
  from `--gc-hard-max` (default: today's 192 MiB). The `const` asserts move
  into `HeapGeometry::new`.
- `src/main.rs:174-181` accepts `--gc-hard-max` on direct builds.
- Test `direct_build_honors_hard_max_32m_and_256m`: same fixture, both
  sizes. The OOM point moves accordingly.

3.2 **Soft max, min heap, delayed uncommit.**
- Committed pages are tracked per page state. Idle free pages older than
  `--gc-uncommit-delay-ms` are released by background reclamation:
  - Linux `madvise(DONTNEED)` (existing `discard_payload` path);
  - Windows `VirtualFree(MEM_DECOMMIT)` (`native_metadata.rs`);
  - Mach-O `madvise` import.
- Soft max lowers the mark trigger. Min heap keeps pages committed.
- Pre-touch on Windows and Mach-O (`startup.rs:210`).
- Tests on all three targets: `uncommit_returns_idle_pages_after_delay`
  (reads resident or committed bytes from the JSON summary) and
  `soft_max_starts_marks_earlier`.

3.3 **Multi-page Old relocation set.**
- `sparse_old` holds up to 16 pages: a page table of
  `{page, live_bytes, starts}` replacing `OLD_CANDIDATE_*`, plus a
  relocation bitmap per page that replaces the single `RT_RO_LO/HI`
  window.
- `require_moving` tests the page bit. `FREE` / `RETIRED` become lists.
- Selection: the pages with the lowest live ratio, up to a byte budget.
- A saturated inbound row excludes that page from selection, so the
  whole-half rewind is removed.
- Tests:
  - harness `three_old_pages_move_in_one_phase_and_are_reused`;
  - source `native_moves_several_sparse_old_pages_while_two_mutators_churn`
    (extends the existing two-mutator test).

3.4 **Free runs for every object kind.**
- `old_reuse` accepts pointer records and arrays. A reused extent gets
  descriptor publication, and remembered registration of its fields at
  the new address.
- Test `large_object_churn_reuses_runs_below_max` at 32 MiB hard max
  (section 10.2 "large-object churn").

3.5 **Relocation reserve.**
- Keep R pages (computed from the geometry) outside Young and Old
  accounting, usable only by evacuation copies.
- Promotion exhaustion follows: allocation stall -> full collection ->
  honest OOM.
- Tests: OOM subprocess for allocation, relocation and metadata
  exhaustion (extend `generational_live_data_beyond_old_is_an_honest_oom`
  and `native_allocating_child_reports_oom_for_live_old_data`).

3.6 **Time-based pacing.**
- Assist and stall quanta are budgeted by a cheap counter (`rdtsc` /
  `cntvct_el0`, frequency calibrated at startup) instead of object counts.
- A finish rendezvous is timed as one category only.
- Report `assist_max_ns` and `retire_latency_ns` (phase close -> page
  ready).
- Test: under the latency workloads, `assist_max_ns` is at most 4x the
  budget (tripwire only).

3.7 **Status.** Update the G04, G10 and G11 rows to met. Huge pages stay
environment-gated, and the row says so.

## Step 4 - Roots and native boundary (G08, G13) (4 PRs; can run beside Step 3)

4.1 **Mach-O temporaries to RootCells.**
- Convert each shadow-push site in `aarch64.rs` (`emit_foreach`,
  `emit_enum_match`, `expression_inner`, `emit_str_*`, `emit_list_map`,
  `emit_list_fold_left`, `emit_inline_lambda_call`, `emit_function`,
  `statement_inner`) to the RootCell helpers already used for locals
  (`load_binding` / `emit_store_cell`).
- Then drop the shadow walk from `collect.rs:313` / `mark.rs:1102` for
  Mach-O. `emit_root_hook` and `macos_mutators::emit_roots` keep only
  literal cells.
- Test `aarch64_deep_recursion_pause_is_independent_of_depth`: the pause
  sample max at depth 100 and 5000 is within 2x, on CI macOS.

4.2 **No raw writes.**
- Route `emit_write_data`, `emit_write_data_dynamic_len` and
  `emit_generational_write_heap_string` (lib.rs) through
  `emit_blocking_syscall` / `emit_blocking_win_call` whenever mutators can
  spawn.
- Route `emit_print_double`, `emit_print_elem`, `prepare_int_line_write`
  and `plat_write_data` (aarch64.rs) through `emit_gen_native_syscall`.
- GC-log writes at exit stay raw (no mutators remain).
- Test per output kind, like the existing
  `blocked_*_does_not_hold_up_a_collection`.

4.3 **Strong handles and scoped pins** (runtime-internal API; the
contract adds no language surface).
- New `production/handles.rs`:
  - `handle_new` / `handle_get` / `handle_free`: a growable table and a
    root source scanned concurrently like the weak table;
  - `pin_begin` / `pin_end`: a per-page pin count. A pinned page is
    excluded from relocation sets, and the pause never waits on a pin.
- The heap-string write path uses a pin instead of a managed root across
  the write.
- Harness tests `a_pinned_page_is_not_selected_and_is_released_on_every_exit`
  and `a_handle_keeps_its_referent_across_relocation`.

4.4 **Attach/detach for a foreign OS thread.**
- `attach` takes a free thread record and RootCells. `detach` publishes
  buffers and frees the record. This reuses the spawn and exit halves of
  the thread leaves.
- Harness test with a raw `clone` thread calling attach -> allocate ->
  detach.
- Update the G08 and G13 rows to met.

## Step 5 - Adaptive control and tenuring (G12, G01) (3 PRs)

5.1 **Survival-driven tenuring.**
- Per-age survived bytes (ages 1-4) are recorded at each Young flip. The
  threshold is the smallest age whose cumulative survivors fit the
  to-space reserve, replacing the 50%/75% occupancy rule.
- Test `tenuring_age_follows_survival_rate` (phase-shift fixture).

5.2 **Director.**
- Relocation (Young flip) starts when the predicted time to exhaustion
  (EWMA allocation rate x free pages) drops below the EWMA cycle time.
  It no longer waits for exhaustion.
- Young and Old capacity move within soft and hard max.
- Log the decisions in the JSON summary.
- Test `young_flip_starts_before_exhaustion_under_steady_allocation`.

5.3 **Worker count.**
- Up to `min(4, cpus)` trace or relocation helpers, generalising
  `mark_help` to an array of helper slots with claims from the existing
  queues.
- A helper is added when the backlog exceeds one quantum per worker for
  two cycles, and parks when idle.
- Test `helpers_scale_with_backlog_and_park_when_idle`.
- Update the G12 row and the tenuring part of G01 to met.

5.4 **Admission control.**
- Detect a live set or an allocation rate beyond the configured MMU
  assumptions (Step 8c): live bytes after a validated mark against L, and
  the director's EWMA allocation rate against R.
- Report it as the `assumption_violations` counter and a JSON event.
- Test `admission_control_reports_live_set_beyond_the_bound`.

## Step 6 - Weak handles and identity (G14, G01) (2 PRs; can run beside Step 5)

6.1 **Growable weak table.**
- The table grows by chunks under the registry gate. The weak-load
  keep-alive race is tested against both lanes' cuts.
- Tests on all three targets.

6.2 **Cross-platform identity workload.**
- `object_identity_survives_young_relocation_promotion_and_full_collection`
  extended to multi-page Old moves, run on ELF, PE and Mach-O.
- Remove `weakRef` / `weakGet` / `weakAlive` / `Weak<a>` from the
  language (owner decision 1).
- Update the G14 row and the identity part of G01 to met.

## Step 7 - Parity and diagnostics (G15, section 10.2) (4 PRs)

7.1 **Versioned JSON events.**
- `--gc-log-format=json` emits per-cycle events (`cycle_id`,
  `generation`, `phase`, `timestamp_ns`, plus the section 11 metrics),
  identical across ELF, PE and Mach-O and the C runtime.
- A schema test parses all four.

7.2 **C/LLVM conformance.**
- Extend the canonical C emitter so the allocation acceptance fixture
  builds (threads assigning shared locals, enum traversal). Each remaining
  construct gives a source-located diagnostic.
- Run the 1/2/8 test on the LLVM backend in the Linux job (clang is
  already provisioned).

7.3 **Section 10.2 matrix in CI.**
- Add jobs for C ASan+UBSan and a separate TSan build with no
  suppressions (`runtime/gc/run_tests.sh` variants).
- Add the deterministic model (`gc_model_generational.rs`) schedules.
- Add poison/stress/verify combinations on the three backends.
- Every job prints a non-zero test count.

7.4 **Status.** Update the G15 row to met.

## Step 8 - Latency qualification (section 11)

- Extend `docs/gc/repro/hosted-gc-report.py` to the section 11 matrix:
  - heap 32 MiB, 256 MiB and 2 GiB (needs 3.1);
  - occupancy;
  - 1/2/8 mutators;
  - stack depth;
  - the graph and allocation kinds;
  - phase overlap.
- Collect at least 10k samples per cell and report:
  - p50, p99, p99.9 and max;
  - time to safepoint, park and stall;
  - throughput versus `--gc=legacy`;
  - GC CPU and resident bytes.
- Run on the development host (owner decision 2), plus the hosted
  runners for trend.
- Publish `docs/gc/latency-report.md`. A cell that misses p99.9 <= 1 ms is
  listed as a miss.

## Step 8b - Pause-bound argument (`docs/gc/pause-bound-argument.md`)

Owner request (2026-12-08): an informal but rigorous argument that stop time
does not grow with the heap, the live set or the stack.

1. **Structural argument.**
   - Enumerate every global stop kind: mark start, relocation (Young/Full
     flip) start, mark finish, phase finish, Old-only open, and any other
     found in `pause.rs` / `threads::stop` callers.
   - For each stop, list the work done inside it with `file:line`
     references and its bound.
   - Show that every heap-, live-, stack- or remset-proportional piece of
     work (root scanning, copying, remset consumption, page reclamation)
     runs outside stops.
   - Conclude that stop time <= a * threads + b, independent of heap and
     live size.
   - Name the two known holes in the document until they are closed:
     - Mach-O processes shadow-stack roots inside the pause (closed by
       4.1);
     - assist quanta are bounded by object count, not time (closed by
       3.6).
2. **Empirical backing.**
   - Vary three things separately on the development host (owner
     decision 2), as part of Step 8:
     - heap: 32 MiB -> 2 GiB;
     - live size: small -> large;
     - stack depth: 100 -> 5000.
   - Show that stop p99.9 and max stay flat, with one table per variable.
3. Done when the document lists no open hole and the three tables are
   flat within run-to-run noise. Step 9 links it from the completion
   report.

## Step 8c - Conditional allocation-stall bound (MMU guarantee)

Owner request (2026-12-08). This extends Step 8b's document with a
Metronome-style minimum mutator utilization (MMU) claim.

1. **Claim.**
   - Assumptions:
     - live set <= L;
     - allocation rate <= R;
     - W GC workers;
     - heap headroom H.
   - Under these assumptions, every window of length T (for example
     10 ms) leaves each mutator at least U of its time (for example 70%).
   - Equivalently, each stall is either 0 or at most a bound Delta.
   - The document must state that an **unconditional** stall bound is
     impossible: a program can always allocate live data faster than any
     collector can trace it.
2. **Mechanisms.**
   - 3.6: time-based pacing, used as an allocation tax. Assist time is
     proportional to bytes allocated and is cut into time slices.
   - 5.2: the director starts each cycle early, from the allocation rate,
     so that the cycle ends before exhaustion.
   - 3.5: the relocation reserve means evacuation never stalls for lack of
     destination space.
   - **New step 5.4, admission control.** When the live set exceeds L (or
     the allocation rate exceeds R), the assumptions no longer hold. Detect
     this and report it as a `--gc-log` counter and a JSON event
     (`assumption_violation` with the measured live bytes or rate). Never
     degrade silently.
     - Test: `admission_control_reports_live_set_beyond_the_bound`.
3. **Evidence.**
   - An informal argument comparing cycle throughput with the allocation
     made during a cycle, given the headroom.
   - Measured MMU curves (utilization against window size) and stall
     p99.9 and max, on the development host.
   - Vary R and L, including runs beyond the assumptions that show the
     detection firing.
4. **Report two figures**, as section 11 requires:
   - global stop time;
   - per-mutator total time stopped (stop + park + stall + assist).

## Step 9 - Final audit (section 12)

- Independent memory-ordering review of x86-64, AArch64, C and LLVM, by a
  separate reviewer agent given only the code. Every finding is fixed or
  documented.
- A table of stop kinds asserts that no stop does O(heap), O(roots) or
  O(graph) work.
- Fast-path disassembly tests (2.3, 2.4) on all targets.
- Stale docs cleaned: `capabilities.md`, `HANDOFF-*`, the backend
  descriptions.
- Every G01-G15 row is met, with path, tests and runs. Write the
  section 12 completion report.

## Owner decisions (2026-12-08)

1. `weakRef` / `weakGet` / `weakAlive` and the `Weak<a>` type are **removed
   from the language**, as the contract asks: the weak handle stays a
   runtime-internal API (`production/weak.rs`), exercised by harness tests.
   Step 6 removes the surface from the parser, the checker, the evaluator
   and the three direct backends, and rewrites the Klassic-source weak
   tests as harness tests.
2. The section 11 reference machine is the development host (this Windows
   machine, measured through WSL for Linux x86-64 and natively for
   Windows x86-64). Apple Silicon figures come from the hosted macOS
   runner and are reported as such.
   - Amended 2026-12-11: the development host cannot be reached from the
     cloud sessions that do this work, and the owner asked for the
     qualification to be run in the session's Linux x86-64 container (4
     CPUs, shared) instead. That container is the reference machine for
     Steps 8, 8b and 8c; Windows x86-64, like Apple Silicon, is then
     measured on the hosted runners.

## Verification (end to end)

- Per PR: the gate commands above, the step's named tests, and green CI on
  all three platforms. `gc-acceptance-*` artifacts must show:
  - `unmarked_copied=0`;
  - `mark_young_overlaps>0`;
  - `mark_drains=0`.
- At the end of each Step, add to `docs/gc/baseline-2026-12.md`:
  - a `gc_performance=true` dispatch with `gc_baseline=<previous step
    SHA>`;
  - `docs/gc/repro/pause-report.sh 3` and `pause-bench.sh 5` on Linux.
  Pause p99.9 and throughput must not regress by more than 10% without a
  written reason.
- Final: section 12 checklist, every item linked to a test name and a CI
  run.
