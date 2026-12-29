# Direct GC evidence, 2026-12-29

## Which code shipped (#683)

The [original foundation](https://github.com/klassic/klassic/pull/700)
landed as `27972bee` and [passed six CI jobs](https://github.com/klassic/klassic/actions/runs/40495953246).
It preserved the partial scope and the original failure report in
`docs/gc/direct-runtime-foundation.md` at that revision. The [packaging
record](https://github.com/klassic/klassic/pull/700) includes installed
C and LLVM builds, output preservation and refusal of unsupported controls.

The current history diverged before that merge. `27972bee` is on
`backup/main-2026-12-07`. The subsequent #701 and #702 targeted
`gc/direct-foundation`, and #703 targeted `gc/issue-677-satb`.
In particular, [the #702 run failed](https://github.com/klassic/klassic/actions/runs/47772293040).
The direct implementation in the release history descends from
[PR #704](https://github.com/klassic/klassic/pull/704), commit `3984bd0d`,
with [six passing jobs](https://github.com/klassic/klassic/actions/runs/47997011671)
and [load tests on three OSes](https://github.com/klassic/klassic/actions/runs/47997025708).
Use the tests in that lineage for current behavior.

The C ASan+UBSan and TSan jobs [both passed in this historical
run](https://github.com/klassic/klassic/actions/runs/49041938805), although
its Linux test job failed. [PR #799](https://github.com/klassic/klassic/pull/799)
removed both production C and LLVM backends and the C runtime. The
remaining C harnesses compare generated leaves to a reference model.
The [pre-release base CI](https://github.com/klassic/klassic/actions/runs/52445941748)
includes the direct tests and deterministic model. It does not run the
retired sanitizer jobs. Foundation integration is independent of the
remaining G01-G15 performance and lifetime claims.

## Reproducing the two-owner failure (#676)

The original loaded workspace run reported a generational invariant
failure in the two-owner ordinary moving test. Its ELF was deleted. The
simultaneous atomic timeout had a separate pipe blockage reproduced in
[PR #690](https://github.com/klassic/klassic/pull/690).

One environmental cause of the same two-owner diagnostic is reproducible.
On WSL2 Linux x86-64, the parent `68f3c22f` and the single diagnostic
change `77b7ed39` both completed the original moving fixture without
resource limits. With the generated two-owner ELF limited to 618200,
618220 or 618268 KiB of **virtual address space**, both versions exited 1
before reporting a completed cycle. At all three limits the parent printed
`klassic gc: --gc=generational runtime invariant violated`. The diagnostic
version printed `klassic harness infrastructure: stack_map_errno=-12`.
The guarded actor stack mapping returned `ENOMEM`. The old launch sequence
branched directly to the collector's invariant failure label on any error
from that mapping. The changed sequence reports the failed operation and
errno before exiting the group.

For an x86-64 Linux checkout containing both historical commits, run this
from the repository root. The exact limit depends on the ELF and host.
The temporary directory retains both generated images and stderr logs.

```sh
set -eu
work=$(mktemp -d)
echo "$work"
for rev in 68f3c22f 77b7ed39
do
    dir="$work/$rev"
    mkdir "$dir"
    git archive "$rev" | tar -C "$dir" -xf -
    (
        cd "$dir"
        KLASSIC_HARNESS_IMAGE_DIR="$dir/images" CARGO_PROFILE_TEST_DEBUG=0 \
            cargo test --locked -p klassic-native --lib \
            production_ordinary_allocations_schedule_and_finish_physical_moving_cycles
        sha256sum images/2-*.elf
        for kb in 618200 618220 618268
        do
            rc=0
            prlimit --as=$((kb * 1024)) -- images/2-*.elf \
                >"limit-$kb.out" 2>"limit-$kb.err" || rc=$?
            cat "limit-$kb.err"
            test "$rc" = 1
        done
    )
done
```

| Commit | SHA-256 of the two-owner ELF tested |
| --- | --- |
| `68f3c22f` | `c431b5af13d8fe7d3897143338e6f24c8b15e6c9f4ab6d442e43f96ec3749a43` |
| `77b7ed39` | `5e672fd70657c61e5d1bba004701e05da62bbc6aa4dc3fa8858e56a9af4a72c3` |

At `77b7ed39`, the moving fixture (1/2/8 owners, Young and Full), injected
stack and clone errors, two-thread atomic harness and pipe-drain fixture
passed together with four Rust test threads and Clang 21. GCC 15 rejected
the historical C driver under `-Werror=misleading-indentation`.
The current barrier and atomic harnesses passed together with GCC 15.
Neither the passing reruns nor this reproduction establish which branch
the **lost original** ELF took.

The current harness has no historical actor launcher. Its
`an_unexpected_rejection_keeps_the_failing_elf_for_replay` test causes a
real invalid remembered entry and replays the retained image. Successful
and expected negative tests delete their images. Unexpected rejections
leave the executable in `KLASSIC_GC_ACCEPTANCE_LOG_DIR` (uploaded by CI)
or the system temporary directory, and report the path.

## Remembered batches (#677)

Each registered mutator holds at most 16 remembered slot addresses.
`remset::emit_flush_remembered` publishes the batch before resetting its
top. An epoch mismatch goes through `remset_lease`. Once a holder moves,
the collector has already registered the destination's Young fields and
must not dereference the previous slot. The x86-64 gate and Mach-O thread
leaves flush before parking, blocking and detaching. The initiator flushes
before the Young root snapshot and before flipping or discarding the sets.

- `partial_remembered_batches_survive_blocking_and_thread_exit` runs a
  single direct executable with 1, 2 and 8 mutators. It promotes shared
  boxes, replaces their sole referents, blocks or retires the writers,
  then allocates across Young collections. It checks every value, positive
  publication counts and zero stale batches, unmarked copies or Full flips.
- The barrier harness checks a full 16-entry batch, full discard,
  holder relocation, stale-slot replay and a sole Young edge racing
  promotion. The two-thread atomic driver checks metadata exhaustion with
  a live claim and retry against the C reference.
- Since [#884](https://github.com/klassic/klassic/pull/884), each direct
  remembered set reserves an entry for every word of an Old half. Slot-bit
  deduplication bounds admission. A count beyond that bound indicates
  corruption. A real metadata reservation failure is tested by
  `metadata_reservation_failure_is_distinct_from_a_full_heap` with a
  512 MiB child address-space limit and a 1 GiB heap setting.

## Heap pressure and helpers (#680)

The same tests of soft limits, pre-touch, uncommit/recommit, idle
completion, child live-data OOM and worker participation passed on Windows
x86-64 and Linux x86-64. Linux also ran the 16 GiB hard-limit workload,
the large live-tree spike, the array with five million live strings and
the metadata failure above. `--gc-large-pages=off`, `try` and `required`
were tested with `HugePages_Total: 0`. This exercises ordinary pages,
fallback and an explicit failure. Successful mapping on a provisioned
2 MiB HugeTLB host remains unverified.

`optional_workers_join_only_a_sustained_old_mark_backlog` measures work,
not just thread creation. The program holds either one object or 30,000
objects in an array, churns 262,144,000 bytes of strings, and checks the
last array element. An additional Linux x86-64 run of the busy workload
with processor affinity restricted by `taskset` recorded these counts.
The field counts vary with scheduling.

| CPUs visible | Scanner started | Scanner fields | Extra worker started | Extra fields |
| ---: | ---: | ---: | ---: | ---: |
| 3 | 0 | 0 | 0 | 0 |
| 4 | 1 | 20,992 | 0 | 0 |
| 5 | 1 | 30,489 | 1 | 22,832 |

The single-object control on the unrestricted host started both optional
workers and neither marked a field. The single-threaded admission test
`scanner_joins_a_sustained_mark_backlog_and_parks_when_idle` checks the
two-cycle rule, the quiet interval and readmission separately.

Young promotion uses per-age survivor cohorts. On a large heap without
an explicit soft limit or uncommit policy, `young_size.rs` changes the
active Young page count inside its reserved region. A 1 GiB run on the
same Linux host started at 256 pages and reported 824 pages for the
single-object control and 1,024 pages for the busy run. A shared physical
page pool spanning Young and Old remains [separate work](shared-pool-plan.md).

With `--gc-workers` limiting the pool on a Linux x86-64 host with at
least five available CPUs, the same workload gave the following counts.
All four limits built for all four direct targets. Windows and Linux ran
both the quiet and busy workloads and the single-worker delayed uncommit
and recommit test.

| Limit | All helper fields | Scanner fields | Extra marker fields | Old marks completed |
| ---: | ---: | ---: | ---: | ---: |
| 1 | 0 | 0 | 0 | 23 |
| 2 | 65,844 | 0 | 0 | 18 |
| 3 | 145,103 | 109,115 | 0 | 30 |
| 4 | 160,837 | 105,225 | 21,227 | 30 |

No run copied an unmarked object. Neither optional marker processed
fields in the quiet control. Counts depend on scheduling.
The emitted-code tests also exercise the boundaries deterministically.
After a burst, the promotion threshold stayed at 1 until an extra page
was free, then returned to 4. With a 1 GiB heap geometry and controlled
survivor cohorts the active Young page counts were 256, 450, 450, 256,
768, 1,024, 512 and 256. Losing one survivor page kept the 450-page size.

## Release evidence (#678, #679, #681, #682)

Use the [current capability table](g01-g15-status.md) for termination,
relocation, native calls and handle lifetimes. The old branch's actor
tests cannot establish those properties for the current code.
The [deterministic model and sanitizer jobs](https://github.com/klassic/klassic/actions/runs/52461233456)
ran separate ASan with UBSan and TSan builds of
`gc_atomic_emitted_code_two_threads`. TSan found conflicting accesses in
two C test fixtures during development. The fixtures now synchronize
those accesses. There are no suppressions. Instrumentation covers the C
reference code. Direct machine instructions are exercised by native tests,
including the poison, stress and verification combinations and the
one-, two- and eight-mutator programs. The [ordering review](ordering-review-2026-12.md)
records the publication and retirement rules.

The [0.16.0 report](release-0.16.0.md) includes the three hosted systems
and the owner's Windows and WSL2 reference machine. All 60 conditions have
at least 10,000 stops after warmup. See the report for the much longer
individual waits and the legacy throughput comparison. The
[pause analysis](pause-bound-argument.md) records the remaining limits
on a structural argument. The existing default on direct builds is unchanged.
