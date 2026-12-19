# Direct generational GC pause bounds

This is the source audit for Step 8b of the [completion plan](completion-plan.md).
Its scope is the direct native collector. The C and LLVM runtime paths need
their own audit.

The interval after the last acknowledgement and before release is the
stopped interval. Time to reach the safepoint is measured separately.
Registry walks may visit the configured thread slots, including inactive
ones. Use the slot limit, not just the count of live mutators, when
bounding those walks. An individual mutator's pending remembered and SATB
logs hold at most 16 and 32 entries respectively. [Pause timing](../../crates/klassic-native/src/gc_codegen/production/pause.rs#L131),
[thread records](../../crates/klassic-native/src/gc_codegen/production/threads.rs#L102).

| Stop | Work during the stop |
| --- | --- |
| Old mark start | Try the worker lock, initialize lane state, advance bitmap epochs, publish masks and snapshot the root-list heads. The snapshot is bounded by thread slots. Trace traversal follows the snapshot after release. [mark.rs](../../crates/klassic-native/src/gc_codegen/production/mark.rs#L680) |
| Young mark start | Publish the initiator's remembered buffer, try the worker lock, initialize the lane and record the extent of the remembered slice, then snapshot root-list heads. The mark worker consumes the slice after release. [young_lane.rs](../../crates/klassic-native/src/gc_codegen/production/young_lane.rs#L111) |
| Old mark finish | Publish the initiator's SATB buffer and validate the mark cut. If publication reopens tracing, release and retry. Sweep weak slots in slices of up to 128, then publish a reclamation job. [mark.rs](../../crates/klassic-native/src/gc_codegen/production/mark.rs#L638), [weak.rs](../../crates/klassic-native/src/gc_codegen/production/weak.rs#L49) |
| Young or Full relocation open | Close allocation buffers, sample occupancy, publish space bounds, update epochs and masks, and open a relocation phase. The previous phase and reclamation drain before stopping. Destination recommit also precedes the stop, including the Old destination when a Full flip is possible. [collect.rs](../../crates/klassic-native/src/gc_codegen/production/collect.rs#L61) |
| Old-only relocation open | Check the validated mark and prepared candidate, publish sparse relocation, flip the remembered and barrier state and open the phase. The relocation selection has a fixed page-count cap. [collect.rs](../../crates/klassic-native/src/gc_codegen/production/collect.rs#L356) |
| Relocation finish by a mutator or worker | Publish outstanding buffers, check remaining leases and scan frontiers, and run the closure quantum. Production uses a 1,024-unit closure budget and slices the weak sweep. An incomplete close returns work to the concurrent phase. A second worker path closes while every mutator is already blocked. [collect.rs](../../crates/klassic-native/src/gc_codegen/production/collect.rs#L550), [worker.rs](../../crates/klassic-native/src/gc_codegen/production/worker.rs#L184), [blocked finish](../../crates/klassic-native/src/gc_codegen/production/worker.rs#L757) |

Relocation open checks under the collector lock that the previous phase and
reclamation job are idle. The stall drains both before the rendezvous.
The registry gate excludes another opener, and the worker publishes a
phase's reclamation job before clearing the open-phase flag.
[collect.rs](../../crates/klassic-native/src/gc_codegen/production/collect.rs#L80),
[phase close](../../crates/klassic-native/src/gc_codegen/production/collect.rs#L661).

Mark bitmap wrap clears tables before the mark or relocation rendezvous
once the preceding trace has no readers. Old trace retirement can also
clear a wrapping bitmap in its reclamation job. Scan-frontier and Old
mark-tag wraps prepare their tables before the stop.
[epoch_wrap.rs](../../crates/klassic-native/src/gc_codegen/production/epoch_wrap.rs#L133).

Old sparse relocation retirement invalidates aged inbound entries by
updating only each retired holder's incarnation. An exhausted incarnation
remains out of range. Future writes from that holder saturate only the
rows for the objects they reference.
[old_inbound.rs](../../crates/klassic-native/src/gc_codegen/production/old_inbound.rs).

Old destination recommit uses an upper bound on Young footprint before
requesting the rendezvous. Under the gate, mutators can fill existing
pages but cannot bind new ones, so the bound charges each open page in
full. The stopped check can still choose a Young flip using the exact
footprint and available Old extents. If a speculative Old recommit fails,
the collector reports OOM only when the flip requires Old destination
pages.
[stall.rs](../../crates/klassic-native/src/gc_codegen/production/stall.rs#L31),
[uncommit.rs](../../crates/klassic-native/src/gc_codegen/production/uncommit.rs#L124).

The root load barrier selects a map built at startup for the active
Young and Old from-spaces. Opening and closing only edit the granules of
the sparse set, at most three per selected page. Both direct root hooks
return immediately because their literal cells are already on the root
list.
[root_window.rs](../../crates/klassic-native/src/gc_codegen/production/root_window.rs),
[Mach-O root hook](../../crates/klassic-native/src/gc_codegen/macos_generational.rs#L740),
[x86-64 root hook](../../crates/klassic-native/src/lib.rs#L43107).

## Bounds still to establish

- Closure accounting bounds units. A wall-clock argument also needs an
  upper bound on the work of a unit, publication, collector-lock waits
  and OS scheduling. RootCell snapshots avoid walking each thread's
  shadow stack at snapshot time.
- The development-host sweeps met the sample minimum and p99.9 target in
  all five cells. The larger live tree increased p99.9 and the deeper
  stack increased the maximum. The results do not establish flat tails
  within run-to-run noise or the Step 8c allocation-stall guarantee.
  [Latency report](latency-report.md).
