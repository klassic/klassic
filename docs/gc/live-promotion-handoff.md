# Handoff: bounding a Young flip's promotions by its live bytes

Work in progress, 2026-12-12, on `gc/live-promotion-estimate` (from
`2762b92`). **Not finished:** the new source test still fails.

## Problem

On a dedicated 16-CPU Linux x86-64 host (WSL2) the global stop meets its
target in every matrix cell that runs (p99.9 14-55 us). Allocation stalls
do not: up to 94 ms in `h256M-l18` (126 ms under `step8c.py`) and 25.5 ms
in `h32M-l15`. Nearly every collection in those cells is full.

`collect.rs` flips Old too when Old's use plus the footprint of **all** of
Young reaches `old_capacity`, although most of Young is dead. In
`h256M-l14` about 33 MB is reserved per flip and about 21 KB is promoted.

## Change so far

A relocation with a valid Young cut copies marked Young objects only
(`unmarked_copied` verifies it), so their total footprint bounds what the
flip can promote.

- `mark_trace.rs`: `account_young_mark` counts each Young object at its
  first mark, by the trace or by black allocation, in `young_live_bytes`.
- `young_lane.rs`: `bound_by_live` (the flip's stop) and `drained_live`
  (before it, for `stall::unless_full`). Without a valid cut the old
  estimate stays.
- `collect.rs`, `stall.rs`: use the bound.
- `stats.rs`: `young_live_bytes`, `young_live_full_averted`.
- Tests: `young_live_bytes_count_each_marked_object_once` (passes) and
  `dead_young_garbage_does_not_force_full_collections` (**fails**; it also
  failed before the change, as intended).

## Results

After the change each cell ran once, so the stall figures are indicative
only.

| Cell | | Full / all collections | Max stall | Full averted by the bound |
|---|---|---|---|---|
| `h256M-l18` | before (2 runs) | 300 / 308 | 94 ms | - |
| | after (1 run) | 135 / 154 | 141 ms | 15 |
| `h32M-l15` | before (2 runs) | 2416 / 2424 | 25.5 ms | - |
| | after (1 run) | 1058 / 1213 | 13.6 ms | 151 |

`unmarked_copied` and `mark_drains` are 0 in both; `h256M-l14` takes 2.27 s
per run before and after.

## Why it is not enough (hypothesis, not verified)

The Young lane seems to start too early. Everything allocated while it runs
is born marked and counts as live, so an early start brings the bound back
to the whole of Young: `young_live_bytes` ended at 30.1 MB of 33 MB in
`h256M-l18`, and `mark_trigger_pages` ended at 0 in the failing test. The
Young lane shares the Old lane's trigger (`mark::compare_trigger`), which
`mark::tune_trigger` lowers when an Old mark finishes late. That may close
a loop: full collection, lower trigger, larger bound, full collection.

## Next steps

1. Log per flip the Young pages in use at the lane's start,
   `young_live_bytes` and Old's use, and check the hypothesis.
2. If it holds, give the Young lane its own trigger and start it as late
   as it can still finish.
3. `old_sparse_cycles` and `old_only_collections` are 0 in both cells: find
   out what reclaims Old once full collections are averted.
4. Check that `sparse_old.rs` (its use of `RT_YOUNG_FROM_BYTES`) does not
   over-estimate in the same way, and that `update_shared` in
   `macos_generational.rs` is atomic (the count must not lose updates).
5. Run the full gate (`cargo fmt --check`, clippy, the workspace tests,
   `gc_generational` twice). Only the focused tests have run.
6. Measure before and after alternately on an idle host, then update
   `latency-report.md`, `g01-g15-status.md` and `architecture-rust.md`.

`mark_trace.rs` has CRLF line endings; keep them.

## Acceptance, fixed before measuring

- Full collections at most a tenth of all in `h256M-l18` and `h32M-l15`.
- Max stall there under 10 ms after the first 0.5 s.
- Global stop p99.9 at most 1 ms in every cell.
- `unmarked_copied` and `mark_drains` 0.
- Wall time of the other cells at most 10% worse.
