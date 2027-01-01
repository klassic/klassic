# Concurrent marking on the direct backends

## What can run in a pause

Each lane snapshots a RootCell cursor per registered mutator. The Young
lane also saves the remembered set's length. Workers scan those ranges
after the mutators resume. A mutator publishes its bounded SATB journal before
acknowledging a stop. The allocator publishes its own journal under the
collector lock. Each entry goes to the lane for the overwritten referent's
generation. A newly discovered object clears that lane's completion flag.

Validation checks the root and field cursors, queues and pending boundary
walk. Each helper publishes its batch before releasing its claim. The
allocation path suspends new claims and waits for publication before it
parks the other mutators. If final publication adds Young work, the
allocator resumes the mutators and drains the lane in bounded steps before
retrying. Only a previously unseen referent can add work. New allocations
are already marked. If a page claim made the proposed destination stale,
the allocator also resumes the mutators before scanning the page table again.

Old tracing can continue across eight Young flips. After the eighth,
the allocating thread repeats bounded assists until the Old lane drains.
A separate validation stop can still discover new work. In that case the
allocator resumes the mutators before assisting again. A wide record can
therefore increase **allocation stall time** without adding a graph walk
to a stop. The overlap bound assumes the participating threads are
scheduled. It does not bound wall-clock time spent reaching a safepoint.

## Directed checks

On Linux x86-64 the machine-code harness executes the production collector.
Run the following from the repository root.

```sh
KLASSIC_HARNESS_DUMP=1 cargo test -p klassic-native --lib -- \
  an_underestimated_old_mark a_late_young_satb_batch \
  termination_waits_for_the_helpers_inflight_batch --nocapture
```

- The [Old test](../../crates/klassic-native/src/gc_barrier_harness_tests/satb.rs)
  validates a tiny mark, then traces a 1 MiB record without background
  workers. The tail remains pending after eight Young flips. An overwrite
  leaves another reference in the allocator's journal. Before the limit
  check, the ninth flip left the mark active and the last child unmarked.
  With the check, `max_overlaps=8`, `active_after_flip=0` and both children
  are marked. Neither a Full collection nor a discarded mark was needed.
- The [Young test](../../crates/klassic-native/src/gc_barrier_harness_tests/young_lane.rs)
  publishes a buffered edge after the Young queue drains. The failed
  validation preserves one queued item. Its child remains unmarked at that
  stop and is marked before the flip. One cut completes and none are lost.
- The [helper test](../../crates/klassic-native/src/gc_barrier_harness_tests/mark_help.rs)
  holds each of the three helper slots in turn. Completion only succeeds
  after the batch is published.

## Concurrent programs

```sh
cargo test --test gc_generational -- old_lane:: \
  native_mutator_acceptance_runs_one_two_and_eight epochs::
cargo test --test gc_generational an_old_mark_finishes_under_continuing_cross_generation_writes -- --nocapture
```

The [overlap program](repro/mark-young-overlap.kl) keeps a 262,143-node
tree while four mutators allocate strings and a fifth updates a promoted
box. The [test](../../tests/gc_generational/old_lane.rs) checks its results
against a default host build of the same program (Klassic has no
interpreter) and runs the executable with `--gc-verify`.
These are single x86-64 runs. Scheduling affects the counts.

| Counter | Windows | Linux (WSL2) |
| --- | ---: | ---: |
| `collections` | 49 | 53 |
| `young_marks_completed` | 48 | 51 |
| `old_marks_completed` | 8 | 9 |
| `mark_young_overlaps` | 40 | 43 |
| `old_mark_young_cycles_max` | 6 | 6 |
| `old_mark_overdue_assists` | 10 | 10 |
| `old_fields_traced_during_young` | 10 | 236 |
| `mark_helper_fields` | 3,606 | 51,494 |
| `promoted_bytes` | 6,808,880 | 6,846,240 |
| `old_only_collections` | 0 | 1 |
| `young_marks_abandoned` | 0 | 1 |
| `mark_drains` | 0 | 0 |
| `shadow_roots_visited` | 0 | 0 |
| `unmarked_copied` | 0 | 0 |

A separate Old-only move can invalidate a Young snapshot because it moves
holders named by the remembered set. The test checks that abandoned Young
snapshots never outnumber such moves. The one-, two- and eight-mutator runs
also check the shared tree checksum, total allocations and worker activity.

## Large buffers and allocation latency

Old marking scans the Young boundary conservatively. Even an unreachable
Young array wrapper can keep its multi-megabyte backing store alive until
a Young collection. On worker heaps with at least 96 MiB of usable Old
space, allocating a large object can start a Young collection after 48 MiB
of Old traffic, including reused extents. This happens only with Young
pages in use, outside relocation and background reclamation.

On these heaps without page discard, ordinary dead buffers and mixed runs
of at least 2 MiB are cleared on demand. The allocator clears each payload
before publishing it. Only cleared runs can supply concurrent promotion
windows. Returning a tail to the bump allocator clears its whole footprint.
A Full allocation retry can use the new half once relocation closes, while
the worker clears the retired half. Flipping back still waits for reclamation.

To measure a burst, build [byte-slices.kl](repro/byte-slices.kl) with
`--gc-log-format=json --gc-pause-samples`. Run again with
`--gc-hard-max=536870912` to exercise Full collections with a smaller heap.
Compare the program's slowest copy with `max_stall_ns` (allocation waits)
and `stopped_max_ns` (time with all mutators stopped). Check
`full_old_allocation` for actual Full collections. A Full collection that
must move a large live set still has a cost proportional to that set.
