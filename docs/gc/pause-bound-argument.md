# Pause-bound argument (completion plan Step 8b)

This document argues, informally but with references to the emitted code,
that a global stop of the direct generational collector does an amount of
work bounded by `a * threads + b`, where `b` does not grow with the live
set, the stack depth or the remembered set. It then names what is still
bounded only by the heap geometry (the heap is capped at 2 GiB), and gives
measurements that vary the heap, the live size and the stack depth one at
a time.

Line references are to `crates/klassic-native/src/gc_codegen/production/`
unless another path is given, at the commit that added this document.

## 1. What a stop is

A global stop is the interval between `threads::stop` and `threads::start`
(`threads.rs:380-397`). With `--gc-log` the call goes through
`timed_stop`/`timed_start` (`pause.rs:128`), which adds O(1) bookkeeping.

- **Request and wait.** `stop` sets `pause_requested` and walks the thread
  records `[0, high)`, waiting for each running record to acknowledge
  (`lib.rs` ELF/PE hooks; `macos_mutators.rs` on Mach-O). That is
  O(threads) iterations with `MAX_THREADS = 64` (`threads.rs:37`). Each
  wait lasts until that mutator reaches a safepoint poll (allocation,
  loop heads, function entry): this is *time to safepoint*, reported
  separately as `safepoint_ns`.
- **What a parking mutator does.** Before it acknowledges, a mutator
  publishes its own buffers: at most `REMEMBERED_CAPACITY = 16`
  remembered slots and `SATB_CAPACITY = 32` SATB entries
  (`threads.rs:100-104`). Mutators do this in parallel, so the stopping
  mutator waits O(1) per thread for it.
- **Release.** `start` decrements the count and wakes the parked threads:
  O(1) for the caller and O(threads) wake-ups in the kernel.

There are seven call sites of `threads::stop`, and no other code path
stops the world:

| # | Stop kind | Entry |
|---|---|---|
| 1 | Young or Full flip (relocation start) | `collect.rs:84` |
| 2 | Old-only relocation open | `collect.rs:322` |
| 3 | Phase finish from an allocation quantum | `collect.rs:506` |
| 4 | Phase finish with rendezvous (stall, worker hand-off) | `worker.rs:179` |
| 5 | Old mark finish | `mark.rs:581` |
| 6 | Old mark start | `mark.rs:624` |
| 7 | Young mark start | `young_lane.rs:107` |

`roots::emit_verify` (`roots.rs:330`) also stops through
`finish_with_rendezvous`, but only in `--gc-verify` builds.

## 2. Work inside each stop

"threads" below means the number of thread records ever used (`high`,
at most 64). "Constant" means a compile-time constant independent of
the heap and the program.

| Stop | Work between stop and start | Bound |
|---|---|---|
| 1 Young/Full flip | `flush_remembered` and `flush_satb_locked` of the stopping mutator (<= 16 and <= 32 entries); `worker::lock` (waits for one worker quantum); `finish` and `reclaim_all` (empty, see 3.2); `young_lane::at_flip`, `clear_scratch` O(1); `close_all_tlabs` (`threads.rs:221`) O(threads); `close_young_footprint` O(scanner count); `uncommit::at_young_flip` (one recommit call on Windows and Mach-O); `old_lab::close` per lab O(1); Full path: `mark::drain` abandon O(1); Young path: `old_window` pool <= 16, `remset::emit_flip` O(1); `masks::publish` O(threads); `sparse_old::open`, `reloc_set::open`, `note_old_moves` <= `RELOC_PAGES` = 16; `start_relocation`: `threads::snapshot` (`threads.rs:404`) records one top cell per thread, O(threads); `remset::open_scan` O(1); `emit_cheney_init` O(1); `root_window::open` (see 4.1) | a * threads + b, plus 4.1 |
| 2 Old-only open | flag rechecks; `remset_at_wrap` O(1); `sparse_old::open` <= 16 pages; `young_lane::abandon` O(1); `flush_remembered` <= 16; `emit_flip` O(1); `note_old_moves` <= 16; `masks::publish` O(threads); `weak::begin_relocation` O(1); `start_relocation` as above, where `root_window` covers only the <= 16 set pages | a * threads + b |
| 3, 4 Phase finish | `finish` (`collect.rs:513`): `flush_satb_locked` <= 32; the closing Cheney pass with `RT_BUDGET = 1024` units (`collect.rs`, "closing pass"); `weak::relocated` 128 handles per stop; `sparse_old::retire` <= 16 pages; `old_window::close` O(1); `reclaim::open_job` O(Young ranges); `root_window::close` (see 4.1); `masks::publish` O(threads) | a * threads + b, plus 4.1 |
| 5 Old mark finish | `worker::lock`; own SATB <= 32; `drain` reads lane counters and either validates or abandons the lane, no tracing (`mark.rs:447-511`) O(1); `masks::publish` O(threads); `weak::sweep_mark` 128 handles per stop (`weak.rs:274`); `reclaim::open_mark_job` O(1) | a * threads + b |
| 6 Old mark start | `try_lock` (never waits); `advance_trace_epochs` O(1); `flip_mark_color` O(1); `epoch_wrap::mark_tag` O(1) (see 4.2); `masks::publish` O(threads); `snapshot` O(threads); `old_boundary::start` O(1) | a * threads + b |
| 7 Young mark start | `flush_remembered` <= 16; `try_lock`; Young epoch advance O(1); `masks::publish`; `snapshot` O(threads) | a * threads + b |

## 3. Proportional work runs outside stops

### 3.1 Roots

No stop scans roots on any target.

- `threads::snapshot` records only each thread's top RootCell.
- The cells themselves are scanned by `roots::scan_cells`
  (`roots.rs:271-307`), which runs inside the budgeted Cheney scan,
  concurrently with the mutators. The inline root load barrier
  (`root_window.rs`) heals any cell a mutator reads before the scan
  reaches it.
- ELF and PE bind the `literals` hook to `ret` in generational builds
  (`lib.rs:42706-42716`); collection-literal cells are RootCells through
  `root_adopt`.
- Mach-O binds `literals` to `ret` (`macos_generational.rs:738-743`), and
  `aarch64.rs:15011-15020` fails the build if a generational root would
  be emitted as a shadow slot.

The first hole the completion plan named, "Mach-O processes shadow-stack
roots inside the pause", is therefore closed (step 4.1). The "starting
state" list in `completion-plan.md` that still describes it is
historical.

### 3.2 Copying, the remembered set and reclamation

- Copying, the remembered-set scan (`remset::scan_entries`) and the Old
  inbound scan run in the Cheney scan, cut into time-bounded quanta by
  the worker and by allocation assists. Assists are bounded by time:
  `pace::run` (`pace.rs`) checks a 50 us deadline (`BUDGET_NS`,
  `pace.rs:63`) every `CHUNK = 32` units. This closes the second hole the
  plan named (step 3.6).
- Inside a stop, only the closing pass of `finish` runs the scan, with a
  budget of 1024 units. Every unit is an object (one page at most), a
  block of 32 fields, a root cell, a remembered entry or an inbound row
  (`scan.rs` `spend`, `spend_field_block`; `roots.rs:289`;
  `remset.rs:344`; `old_inbound.rs:189`). If the budget runs out, `finish`
  hands the rest back to the worker and the phase stays open.
- Step 8b (this document) closed two gaps in that budget:
  - The Cheney pass skipped fully scanned pages without charging
    anything, and a pass that copies anything starts again from the first
    page. A closing pass could therefore step over every to-space page
    once per copied object: O(budget x pages). Skipped pages now cost one
    unit per 32 (`scan.rs` `charge_skip`). A pass that copies nothing
    costs at most 2 x 1024 / 32 = 64 units, so the closing pass still
    completes.
  - A build with one mutator and a worker ran its closing pass with an
    unlimited budget and relocated every weak handle in one stop. It now
    uses the same budget and the same 128-handle slices as multi-mutator
    builds (`collect.rs`, `bounded`).
- Zeroing and returning from-space is a reclamation job (`reclaim.rs`)
  run by the worker and by bounded allocation quanta, never in a stop.
- `finish` and `reclaim_all` inside the flip (stop 1) are a fallback.
  The allocation stall before the flip leaves only when, under the lock,
  no phase is open, no reclamation stage is open and the mark has no
  pending work (`stall.rs`). Only `finish` and `mark_finish` open a
  reclamation stage, and both run on a mutator that holds the registry
  gate, as `collect` does, so nothing reopens work between the stall and
  the stop. If that invariant were broken, `reclaim_all` would run a whole
  job (`reclaim.rs`, budget 1 << 60). This rests on the registry gate
  argument above; it has not been checked for every allocation entry.

### 3.3 Marking

Marking is traced by the worker and by bounded mark assists. Mark start
only advances epochs and records thread tops; mark finish only reads the
lane's counters (`mark.rs:447-511`). The weak sweep that follows a mark
runs 128 handles per stop.

## 4. What is still bounded only by the heap geometry

The heap is capped at 2 GiB (`--gc-hard-max`), so the items below are
bounded, but their bound grows with the configured heap, not with the
program's live data, stack or remembered set. Each is small next to the
1 ms target; the heap-axis measurements in section 6 bound what they
cost in practice.

### 4.1 The bad-granule table (closed)

`root_window` marks one word per 64 KiB granule of the ranges a phase
moves, so that the inline root load barrier can test an address without
touching collector state. This used to be written in the stops that open
and close a phase: up to 2048 stores in a Young flip and about 16,000 in
a Full flip at 2 GiB.

A non-zero entry for a granule that does not move only sends a root load
through `root_load`, which decides precisely, so the entries may be set
early and cleared late. With a worker, the thread that requests a Young
flip now does both before its stop (`root_window::prepare`, called in
`collect.rs` after the stall), holding the collector lock with no phase
open: it clears what the last phase left and marks the Young semispace
being allocated and, when a full flip is possible (forced, or Old cannot
take a semispace of promotions), the whole Old half in use. The opening
marks only ranges `prepare` did not cover, and the closing clears
nothing. Without a worker (no concurrent opening to order against) the
stops still mark and clear.

`--gc-log` reports `root_bad_prepared` and `root_bad_marked_in_stop`.
On the 32 MiB occupancy workload (53 of 56 collections full) and the
256 MiB churn, every flip was prepared and no opening marked a granule
(`flips_mark_the_root_window_before_their_stop`). What a stop still does
here is constant: an Old-only open marks its sparse set, at most 16
pages, and a full flip that `prepare` did not predict (an epoch-wrap
full, or Old growing past the prediction between `prepare` and the stop)
falls back to marking in the stop.

### 4.2 Epoch wraps (closed)

About once per 2^32 events (`epoch_wrap.rs`), a stop used to clear what an
epoch counter normally retires for free: a whole space's mark bitmap, the
Young scan-frontier table, the two per-Old-page mark tables, or (at a
holder incarnation wrap) the header word of every inbound row. Each of
those tables is now swept a few words per advance instead:

- `advance_mark_epoch` zeroes the next 4 bitmap words of the space whose
  tag is neither 0 nor current (`sweep_space_bitmap`);
- `scan_epoch` clears the next 2 saved frontiers with a stale tag;
- `mark_tag` zeroes the next 2 page-table words whose tag is neither 0
  nor the coming tag;
- `retire` removes the next 4 inbound row entries whose holder page's
  incarnation has moved on (`sweep_inbound`).

A pass over any table takes far fewer than 2^32 advances (the largest is
old pages * 128 / 4 inbound entries for the 2 GiB cap), so a stale tag is
gone long before its counter can come back to it, and the wrap itself
only restarts the counter. Every sweep writes with a compare-and-swap
against the stale value, so a concurrent writer of a current tag wins.
The work per advance is a constant. The harness tests
`advancing_a_mark_epoch_sweeps_stale_bitmap_words` and
`advancing_a_holder_incarnation_sweeps_stale_inbound_entries` check the
sweeps; `--gc-log` reports `old_inbound_swept`.

The remembered-set wrap is turned into an ordinary forced Full collection
(`epoch_wrap.rs`), which is the existing full-flip stop, not extra work.
`--gc-epoch-stress` starts the counters near the wrap so that these paths
are tested (`heap_bounds.rs`, `tests/gc_generational/epochs.rs`).

### 4.3 Recommit in the flip (closed)

On Windows and Mach-O, `uncommit::at_young_flip` used to recommit the idle
semispace (and `at_old_flip` the idle Old half) with one system call
inside the stop, and the kernel's cost may grow with the bytes
recommitted. On Linux the flip makes no call.

With a worker, the thread that requests a flip now recommits before the
stop, in `root_window::prepare` under the collector lock with no phase
open (`uncommit::prepare`): the idle Young semispace always, and the idle
Old half when a full flip is predicted. The region keeps its base but is
no longer idle (no deadline, not armed), so the reclamation worker
releases nothing more before the flip, and the flip finds no released
page and makes no call. A full flip that `prepare` did not predict (an
epoch-wrap full, or Old growing past the prediction) still recommits the
Old half in the stop, as do builds without a worker. `--gc-log` reports
`recommit_prepared_pages` next to `recommitted_pages`; with
`--gc-uncommit-delay-ms=0` every recommitted page was prepared
(`uncommit_recommits_released_pages_before_reuse`).

### 4.4 Zeroing an Old half that pins kept dirty (closed)

A scoped pin (`pins.rs`, step 4.3) never delays a stop: a sparse set
leaves the pinned page out, and a full flip moves the pinned object while
its old bytes stay in the half it leaves. When that phase finishes with
pins still held there, its reclamation job does not zero the half; the
first job opened after the pins end does (`pins_deferred_zeroed`).

The next full flip used to zero the half in its stop when no such job
had run yet. Now the allocation stall before a full flip treats a dirty
half as pending work (`pins::if_stall_pending`, `stall.rs`): once its
pins are gone it zeroes the half in 64 KiB steps under the collector
lock, releasing the lock between steps (`pins::stall_step`,
`pins_stall_steps`), and while pins remain it waits for them. That is
an allocation wait, not a stop. A Young flip does not wait, and leaves
the half to the next job. Since pins only end in a half that was left,
and the stall leaves only with no phase and no job open, the full flip
finds the half clean: `before_full_flip` keeps its zeroing and its
invariant failure only as a fallback that no stall path reaches.
`a_pinned_page_is_not_selected_and_is_released_on_every_exit` runs a full
flip right after the pin ends and checks `pins_flip_zeroed = 0` and
`pins_stall_steps > 0`, and a Young flip with `pins_stall_steps = 0`.

A full flip can therefore wait for a pinned write to finish. The pinned
writes are blocking heap-string writes (step 4.3); a reader that stops
reading while the program needs a full collection delays that
allocation, not other threads' safepoints.

## 5. Waits that are not work

Two delays inside a stop are waits on another thread, not work done in
the stop:

- **Time to safepoint.** `stop` waits for each running mutator to reach
  a poll. Loops and calls poll, but a builtin that walks a large value
  without allocating (for example printing a long string) delays the
  poll in proportion to that value. This is reported as `safepoint_ns`,
  separately from `stopped_ns`.
- **Worker lock.** Stops 1 and 5 take the collector lock, and wait for
  the worker to finish its current quantum. Worker quanta are bounded by
  object count, not by time.

## 6. Conclusion

Every stop does O(threads) work plus a constant, except:

- a recommit call in a full flip that `prepare` did not predict (4.3),
  a kernel cost;
- the two waits in section 5.

Nothing in a stop grows with the live set, the stack depth or the
remembered set. The measurements in `latency-report.md` vary the heap,
the live size and the stack depth one at a time.
On the 4-CPU container the stop's p99.9 stays between 27 and 75 us
across all three, with no trend (see its "Flatness" table). The
development-host run is still to do.

## 7. Status

Step 8b's holes 4.1, 4.2 and 4.3 are closed, and so is 4.4 (step 9).
`gc_stop_table_tests::every_stop_is_in_the_stop_kind_table` checks that
the table in section 1 lists every `threads::stop` call per file and that
section 2 bounds each kind by O(threads) plus a constant. What a stop can still do
beyond O(threads) plus a constant is the fallback of a full flip that
`prepare` did not predict (marking the root window and recommitting the
Old half in the stop), bounded by the 2 GiB heap cap. Step 8b is not
done: the empirical tables are flat on the container, but they still have
to be repeated on the development host.

## 8. Conditional allocation-stall bound (Step 8c)

### 8.1 Claim

Given:

- a live set of at most L bytes, with L at most half the usable bytes of
  an Old semispace (the rest is the headroom H);
- an allocation rate of at most R bytes per second;
- one collector worker plus up to two scanner threads (W);

every window of 10 ms leaves each mutator a large share of its own time,
once the live set has been built (see 8.4 for the figures). Equivalently,
each mutator's stalls and assists are short and spread out.

An **unconditional** bound is impossible. A program can always allocate
data that stays live faster than any collector can trace and copy it:
the collector can only make the mutator pay for that work (assists and
stalls) or run out of memory. The startup of every cell below shows this:
while the held tree is built, everything allocated survives, and the
mutators assist almost continuously.

### 8.2 Mechanisms

- Time-based pacing (3.6): an allocation that finds the collector behind
  pays an assist cut into 50 us quanta; the quantum is checked against a
  deadline (`pace.rs`).
- The relocation director (5.2, `director.rs`) predicts a phase late
  from the time to exhaustion and starts its assists at the opening.
- The relocation reserve (3.5) keeps evacuation from stalling for lack of
  to-space.
- Admission control (5.4, `admission.rs`) checks the assumptions and
  reports every measurement beyond them, never degrading silently:
  - L above half of an Old semispace's usable bytes is rejected at build
    time (`HeapGeometry::max_live_bound`);
  - each completed Old page walk and each full collection compares the
    live set with L;
  - each time to exhaustion compares the Young bytes the mutators
    allocated since the flip with R times that time;
  - each Young-only flip compares the bytes the completed phase copied
    out of Young (all ages) with S times the time the mutators took to
    fill the semispace they came from (`--gc-survival-rate-bound`,
    `admission::survived`); the largest rate above S is
    `assumption_survival_rate`.

  A violation counts in `assumption_violations` and adds an
  `assumption_violation` JSON event. Tests:
  `admission_control_reports_live_set_beyond_the_bound`,
  `admission_control_reports_an_allocation_rate_beyond_the_bound`,
  `admission_control_reports_a_survival_rate_beyond_the_bound`,
  `admission_bounds_require_a_direct_generational_build`.

### 8.3 Informal argument

A Young cycle relocates the survivors of one semispace while the
mutators fill the next. It finishes before exhaustion when its copying
throughput exceeds the bytes that survive per second of allocation, which
is the survival fraction times R, and which S bounds directly; the
director moves the assists to the opening when it does not. Stating S
instead of R admits programs that allocate fast but whose objects die
young, which R alone reports although they meet the claim. An Old cycle marks L bytes and
must finish before promotions fill the headroom H. With H at least L,
the promotions of a cycle have the room of a whole live set. Beyond
that, as l18 and h32-l15 show, Old cycles cannot keep up and full
collections stall the mutators whatever the rate.

### 8.4 Measurements

`docs/gc/repro/step8c.py` builds the matrix programs of
`hosted-gc-report.py` with `--gc-pause-samples`, L = 16 MiB (4 MiB for
the 32 MiB heap) and R = 1 GB/s. `--gc-pause-samples` records each
allocation stall and each pacing assist as a `stall` sample, and
`mmu.py` subtracts global stops, the mutator's parks and its stalls and
assists, so these MMU figures include collector work done on a mutator.

Container: 4 CPUs, release build, 300000 rounds, 3 runs per cell, worst
slot. These are container figures, not development-host figures. "Live"
is the measured live set. "Steady" excludes the first 0.5 s, in which
the held tree is built.

| Cell | Live / Old usable | MMU 1/10/100 ms, whole run | MMU 1/10/100 ms, steady | Stall total / max | Assist total / max | Stop max | Violations |
|---|---|---|---|---|---|---|---|
| base (l14, 2 mutators) | 4 MiB / 93 MiB | 0.84-0.94 / 0.98-0.99 / 0.997 | 0.98 / 0.996 / 0.998 | 0 | 0-0.7 ms / 0.01 ms | 19-107 us | 34-37 (rate 1.6-1.8 GB/s > R) |
| l10 | 0.3 MiB / 93 MiB | 0.93-0.96 / 0.99 / 0.998 | 0.98 / 0.996 / - | 0 | 0 | 17-41 us | 36 (rate > R) |
| l16 | 16 MiB / 93 MiB | 0-0.02 / 0.44-0.49 / 0.85-0.86 | 0.85 / 0.96 / 0.99 | 0-3 ms / 2.9 ms | 30-36 ms / 1.3 ms | 16-36 us | 72 (L, rate) |
| l17 | 32 MiB / 93 MiB | 0 / 0.37-0.40 / 0.65-0.68 | 0.82 / 0.96 / 0.99 | 0.1-5.6 ms / 5.4 ms | 68-90 ms / 1.5 ms | 20-38 us | 54 (L) |
| l18 | 65 MiB / 93 MiB | 0 / 0 / 0.17 | 0 / 0 / 0.17 | 2.0-2.3 s / 83 ms | 3.1-3.3 s / 5.2 ms | 23-30 us | 37-38 (L) |
| h32-l15 (32 MiB heap) | 9 MiB / 11.6 MiB | 0 / 0-0.07 / 0.48-0.52 | same | 0.6-2.0 s / 12 ms | 0.9-3.0 s / 2.1 ms | 26-224 us | 100 (L = 4 MiB) |
| m1 | 4 MiB / 93 MiB | 0.33-0.87 / 0.93-0.99 / 0.998 | 0.997 / 1.0 / - | 0 | 0.2-0.8 ms / 0.04 ms | 10-45 us | 16-17 (rate) |
| m8 (8 mutators, 4 CPUs) | 4 MiB / 93 MiB | 0-0.31 / 0.71-0.92 / 0.97-0.99 | same | 0 | 10-13 ms / 0.9 ms | 28-53 us | 150-152 (rate) |
| enum | 4 MiB / 93 MiB | 0.44-0.92 / 0.94-0.99 / 0.992-0.996 | 0.90 / 0.99 / 0.998 | 0 | 0 | 17-25 us | 0 (rate 0.7 GB/s) |

Reading the table:

- Within H (live at most a third of the Old usable bytes: base, l10,
  l16, l17, m1, enum), the steady MMU at 10 ms is 0.96 or more, and the
  stalls are 0 or a few milliseconds a run. The whole-run figures are
  lower because of the startup build of the live set, the case 8.1 names
  as impossible to bound.
- Beyond H (l18 at 70%, h32-l15 at 78%), full collections stall the
  mutators for seconds and MMU at 10 ms is 0. Both are now reported: the
  build rejects an L above the headroom limit, and the measured live set
  exceeds the L the heap admits.
- m8 runs 8 mutators and up to 3 collector threads on 4 CPUs. Its losses
  are parks and stops waiting for descheduled threads, not collector
  work (stalls are 0). The claim assumes W + mutators fit the CPUs.
- The rate violations in base, l10, m1 and m8 are true: those cells
  allocate 1.1-2.2 GB/s against R = 1 GB/s, and still meet the MMU,
  because their survival rate is low. R bounds total allocation, which
  is stricter than needed for low-survival programs.

### 8.4.1 Survival rates

The same matrix with `--survival-bound 1` (`step8c.py`, 2 runs per cell)
reports each cell's largest measured Young survival rate next to its
allocation rate and its whole-run MMU at 10 ms. Container figures.

| Cell | Allocation (MB/s) | Largest survival rate (MB/s) | MMU 10 ms, whole run | Stall total |
|---|---|---|---|---|
| base | 1720-1973 | 228-250 | 0.91-0.97 | 0 |
| l10 | 2129-2144 | 34-35 | 0.98-0.99 | 0 |
| l16 | 1059-1120 | 94-190 | 0.43-0.53 | 0-0.1 ms |
| l17 | 570-587 | 59-83 | 0.31-0.39 | 1.9-6.5 ms |
| l18 | 163-168 | 193-202 | 0 | 3.0 s |
| h32-l15 | 174-183 | 177-192 | 0 | 2.4-2.5 s |
| m1 | 1725-1731 | 245-246 | 0.32-0.46 | 0 |
| m8 | 2006-2147 | 279-280 | 0.93-0.98 | 0 |
| enum | 559-610 | 77-85 | 0.67-0.80 | 0 |

The largest rate is taken over every flip, the startup build of the held
tree included, where everything survives; that is why it is about the
same in most cells. With S = 300 MB/s no cell within H reports a
violation, where R = 1 GB/s reported every fast cell (base, l10, m1, m8)
although they meet the claim. l18 and h32-l15 survive at a similar rate
but fail through the live set, which L reports; S does not replace L.
The whole-run MMU of l16, l17 and m1 is low because of the startup build
(8.4 gives the steady figures).

### 8.5 Status

The claim, the mechanisms and admission control are in place, and the
measurements above support the claim on the container within H. Still
to do: repeat them on the development host. The survival-rate bound S
(8.4.1) is the rate assumption that depends on survival rather than total
allocation; R remains available for programs that state it.
