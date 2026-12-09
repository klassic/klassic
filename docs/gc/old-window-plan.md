# Reusing dead Old page runs as a promotion window (plan)

Status: plan, 2026-12-09. Nothing below is implemented yet unless a later
section says so.

## Why

`latency-stall-burst` spends about 90% of its stall in full collections
(`pause-latency-2026-12-06.md`, "the stall is the full collections' Old
copy"). Every round leaves a dead tree of 48-byte nodes in Old, the half
fills in about two rounds, and each of the 11 full collections copies the
live tree. Old space is only ever regained by a full collection:

- the reuse paths below the frontier (`old_reuse.rs` extents, freed sparse
  pages) hand out one object at a time, take a pointer object only while
  the 128-entry `old_holes` list has room, and accept only dead RawBytes or
  evacuated pages;
- the full-collection decision (`collect.rs`, predicted by
  `stall::unless_full`) looks only at `old_top - old_base`, so reuse below
  the frontier never postpones a full collection.

## Idea

After a validated mark, the reclamation job's Old page walk already
classifies pages as "empty" (no marked byte and no live span reaching into
them). A run of empty pages whose two ends are published object starts is
dead storage with clean edges. Turn the longest such run into a second
bump region, the *window* `[win_lo, win_end)`, inside the active Old half.
Young-only relocation phases promote into it (CAS on `win_top`) before
they bump `old_top`, and the flip decision counts its free bytes as free.

## Lifecycle

One window at a time. `win_state`:

| state | entered | meaning |
|---|---|---|
| NONE | startup, full flip, window exhausted | nothing |
| CANDIDATE | page walk after a validated mark | `[win_lo, win_end)` chosen, nothing changed yet |
| RETIRING | the next Young-only flip pause | the phase that starts here drops remembered slots inside the run |
| PREPARING | that phase's finish (`reclaim::open_job`) | the job clears the run's metadata and payload |
| READY | the job's last stage | one published RawBytes filler covers the run |
| OPEN | the next Young-only flip pause | promotions bump `win_top`; the Cheney scan covers `[win_scan, win_top)` |
| PARKED | that phase's finish | the free tail `[win_top, win_end)` is a filler again; reopened at the next Young-only flip |

A full flip, a sparse move (`sparse_old::LIMIT != 0`) and an Old-only
phase never open the window; a full flip resets it to NONE in its pause.
At the PARKED transition a window with less than one page left closes
(NONE) and keeps its filler.

## Selection (CANDIDATE)

In `reclaim_old::walk_old_page`, track the current run of empty pages and
keep the longest one that

- starts at a page whose first word is a published object start
  (`starts::require` at `page + HEADER`), so no dead object crosses in;
- ends at a page boundary that is a published object start, so no dead
  object crosses out (the last run page may be trimmed until it is);
- has an unsaturated inbound row on every page (as `reloc_set` requires);
- lies below `OLD_LIVE_END`-checked pages only, inside `[old_base,
  old_mark_limit)`, and outside any OPEN/PARKED window;
- is at least `MIN_RUN_PAGES` (8) pages.

Only while `win_state == NONE`.

## RETIRING (flip pause, mutators stopped)

Taken at a Young-only flip only, only if the weak sweep is done
(`lane::OLD.cut != CUT_SWEEP_PENDING`), no sparse move is open and no
sparse page is free or retired (`sparse_old::FREE`, `RETIRED` both 0).
Otherwise the candidate waits for the next flip.

- Remove every `old_reuse` pool extent that overlaps the run (they are
  dead and inside it; the run will be zeroed anyway).
- `remset_page_moved[p] = new epoch` for the run's pages
  (`remset_lease::note_old_moves` pattern) so stale held batches drop.
- The flip makes the current remembered set the previous one; the new
  current set cannot gain a slot in the run (its holders are dead).
- `remset::scan_entry` drops a previous-set entry whose slot lies in the
  RETIRING run before it reads the slot (and `forget` clears its bit).

## PREPARING (reclamation job, after that phase closed)

New job stages, run under the collector lock like the sparse stages 7-10:

1. For every run page row: null each recorded slot whose holder lies
   outside the run and whose word still names the run (its holder is dead:
   a live holder would have marked the target). This keeps the exit verify
   and later sparse moves from seeing references into reused bytes.
2. Retire the run pages' holder incarnations (`old_inbound::retire`) and
   clear their rows, so entries in other rows naming slots in the run go
   stale.
3. Clear the run's remembered-slot bits, object-start bits and
   `old_large_extents` directory entries; forget its discard stamps.
4. Zero the payload.
5. Write one RawBytes filler (PUBLISHED, identity 0) over the run and
   publish its start. READY.

## OPEN and PARKED

- At the Young-only flip pause: `win_top = filler header`, `win_scan =
  win_top`, OPEN.
- `copy::promote_copy`, every copier kind: try `win_top` by CAS first;
  refuse a reservation that would leave 1..47 bytes; on a miss bump
  `old_top` as today. A window copy does not go through
  `old_holes::enqueue`.
- `scan::emit_cheney`: a third region `[win_scan, win_top)` with the same
  wait-for-descriptor protocol as the promoted range; a pass that leaves
  it unscanned is not complete. `old_inbound::join_helper` and
  `page_help::join` loop back on it. `page_help` does not claim from it.
- `walk_old_page` skips the window's pages while it is OPEN or PARKED (no
  discard of pages being filled, no candidate from them).
- Exit verify (`roots::emit_verify`) skips `[win_top, win_end)` while OPEN.
- Finish pause: write the tail filler (PARKED) or close.

## Accounting

While READY, OPEN or PARKED, `free = win_end - win_top - MAX_FOOTPRINT`
(floored at 0) is subtracted from `old_top - old_base` in the flip
decision (`collect.rs`), `stall::unless_full`, `adjust_promotion_age` and
`mark::old_usage`, so a full collection waits until the window is used.

## Stages of the implementation

1. Selection only, reported in `--gc-log` (`old_window_candidate_bytes`).
2. RETIRING and PREPARING, ending in READY (the window is never opened);
   `--gc-verify` runs check the filler and the cleared metadata.
3. OPEN/PARKED with promotions and the Cheney region.
4. Accounting, then measurement of `latency-stall-burst`.

Each stage is validated with the same suites and `--gc-stress
--gc-verify` builds as the bind-time zeroing change.

## Stage 1 result (2026-12-09)

`old_window.rs` selects the run during the page walk and reports
`old_window_candidates`, `old_window_candidate_bytes` and
`old_window_candidate_bytes_max`. On `latency-stall-burst` (4 cores) about
16 walks complete per run; with no length floor 3-4 of them find a run of
about 32 MiB (nearly the whole marked Old range is dead) and the rest find
none. With the 8-page floor one candidate of 32 MiB is reported per run.
So the window would be large when it exists, but it exists after only a
few marks; whether that postpones enough of the 11 full collections is
what stages 2-4 must measure.

## Notes for stage 2

- Every slot whose word names the run belongs to a dead holder: a live
  object cannot hold a reference to an object the validated mark found
  unreachable, and promotions and new objects are copies of live ones.
  So PREPARING step 1 nulls each recorded slot that still names the run
  without testing the holder's liveness.
- The exit verify walks Old linearly and checks the fields of dead
  objects too, so step 1 is required, and a run with a saturated row
  must be rejected.
- Promotions during an Old trace are born black wherever they land
  (`mark_trace.rs`); window copies must take the same path, or an Old
  mark must not run while the window is OPEN.
