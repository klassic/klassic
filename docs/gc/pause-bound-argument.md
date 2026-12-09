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
| 1 | Young or Full flip (relocation start) | `collect.rs:72` |
| 2 | Old-only relocation open | `collect.rs:308` |
| 3 | Phase finish from an allocation quantum | `collect.rs:492` |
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

### 4.1 The bad-granule table

`root_window::open` and `close` (`root_window.rs:38`, `:107`) write one
word per 64 KiB granule of the moving ranges:

- a Young flip marks the Young from-space: at most 128 MiB / 64 KiB =
  2048 stores;
- a Full flip also marks the Old from-half: about 14,000 more stores at
  2 GiB;
- an Old-only open marks at most 16 pages.

The table is what lets the inline root load barrier test an address
without touching collector state. Writing it outside the stop would let a
mutator see a granule as not moving while it is (or the reverse while the
next phase opens), so it stays in the stop. At 2 GiB this is about 16,000
sequential word stores in a Full flip and 2,048 in a Young flip.

### 4.2 Epoch wraps

About once per 2^32 events (`epoch_wrap.rs`), a stop clears what an epoch
counter normally retires for free:

- `clear_space_bitmap` clears semispace / 512 or old_half / 512 words in
  a flip or a mark start;
- `scan_epoch` clears one word per Young page;
- `mark_tag` clears two words per Old page;
- `inbound_incarnation` visits every Old page's inbound row from
  `finish`.

The remembered-set wrap is turned into an ordinary forced Full collection
(`epoch_wrap.rs:128-136`). `--gc-epoch-stress` starts the counters near
the wrap so that these paths are tested (`heap_bounds.rs`).

### 4.3 Recommit in the flip

On Windows and Mach-O, `uncommit::at_young_flip` (`uncommit.rs:143-180`)
recommits the idle semispace with one system call. The kernel's cost may
grow with the bytes recommitted. On Linux the flip makes no call.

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

- the granule table (4.1), bounded by the heap geometry;
- the epoch wraps (4.2), once per 2^32 events, bounded by the heap
  geometry;
- the recommit call (4.3), a kernel cost;
- the two waits in section 5.

Nothing in a stop grows with the live set, the stack depth or the
remembered set. The measurements in `latency-report.md` vary the heap,
the live size and the stack depth one at a time.
On the 4-CPU container the stop's p99.9 stays between 27 and 75 us
across all three, with no trend (see its "Flatness" table). The
development-host run is still to do.

## 7. Status

Step 8b is not done. The completion plan asks for no open hole, and
4.1 to 4.3 remain. Each is bounded by the 2 GiB heap cap, but not by a
constant. The empirical tables are flat on the container, but they still
have to be repeated on the development host.
