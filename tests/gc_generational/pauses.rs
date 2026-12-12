//! Pause accounting of `--gc=generational` (`--gc-log`): every interval in
//! which the mutator does collector work is timed, and none of them contains
//! work proportional to the heap, the remembered set or the stack depth.
//! Reclaiming the evacuated space, consuming the remembered set, relocating
//! frame roots and taking the mark root snapshot all happen outside pauses
//! (`production/{reclaim,remset,roots,mark}.rs`).
//!
//! Wall-clock bounds here are tripwires far above the measured values (a
//! few microseconds; see `docs/gc/benchmarks.md`) so a loaded CI machine
//! does not trip them; before this work the same programs paused for 70 to
//! 160 ms at every phase finish.
use super::linux_x86_64::build_and_run;
use super::*;

/// No single pause may reach this (50 ms).
const TRIPWIRE_NS: u64 = 50_000_000;

const CHURN: &str = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
    def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
    def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), Leaf(n))\n\
    def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
    val keep = build(200)\n\
    mutable i = 0\n\
    mutable acc = 0\n\
    while(i < 120000) {\n\
      acc += length(describe(\"abcdefghij\", i / 120000 + 20))\n\
      i += 1\n\
    }\n\
    println(acc)\n\
    println(total(keep))\n";

/// Every frame of a `depth`-deep recursion keeps a heap string alive while
/// the innermost frame allocates `rounds` batches of garbage.
fn deep_stack_program(depth: u64, rounds: u64) -> String {
    format!(
        "def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + \"x\", n - 1)\n\
         def churn(rounds: Int): Int = {{\n\
           mutable i = 0\n\
           mutable acc = 0\n\
           while(i < rounds) {{\n\
             acc += length(describe(\"abcdefghij\", i / rounds + 20))\n\
             i += 1\n\
           }}\n\
           acc\n\
         }}\n\
         def deep(n: Int, tag: String): Int =\n\
           if (n <= 0) churn({rounds}) else {{\n\
             val mine = tag + \"y\"\n\
             val below = deep(n - 1, \"t\")\n\
             below + length(mine)\n\
           }}\n\
         println(deep({depth}, \"t\"))\n"
    )
}

fn deep_stack_expected(depth: u64, rounds: u64) -> String {
    format!("{}\n", rounds * 30 + depth * 2)
}

fn run_logged(tag: &str, flags: &[&str], source: &str) -> (String, HashMap<String, u64>) {
    let run = build_and_run(tag, flags, source);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{flags:?} stderr:\n{stderr}");
    (
        String::from_utf8_lossy(&run.stdout).into_owned(),
        gc_stats(&stderr),
    )
}

use std::collections::HashMap;

#[test]
fn every_pause_is_timed_and_the_histogram_accounts_for_all_of_them() {
    let (stdout, stats) = run_logged("pause_log", &["--gc=generational", "--gc-log"], CHURN);
    assert_eq!(stdout, "3600000\n20101\n");
    assert!(stats["collections"] >= 3, "stats: {stats:?}");
    // One relocation pause per collection, plus mark starts and finishes.
    assert!(stats["pauses"] >= stats["collections"], "stats: {stats:?}");
    assert!(
        stats["global_stops"] >= stats["collections"],
        "stats: {stats:?}"
    );
    assert!(stats["stopped_max_ns"] > 0, "stats: {stats:?}");
    assert!(
        stats["stopped_total_ns"] >= stats["stopped_max_ns"],
        "stats: {stats:?}"
    );
    assert_eq!(stats["safepoint_total_ns"], 0, "one mutator: {stats:?}");
    let buckets = [
        "pause_le_1us",
        "pause_le_10us",
        "pause_le_100us",
        "pause_le_1ms",
        "pause_over_1ms",
    ];
    let counted: u64 = buckets.iter().map(|name| stats[*name]).sum();
    assert_eq!(counted, stats["pauses"], "stats: {stats:?}");
    assert!(stats["min_pause_ns"] > 0, "stats: {stats:?}");
    assert!(stats["min_pause_ns"] <= stats["max_pause_ns"], "{stats:?}");
    assert!(
        stats["max_pause_ns"] <= stats["total_pause_ns"],
        "{stats:?}"
    );
    // Each pause falls in exactly one kind (`production/pause.rs`).
    for kind in [
        "max_mark_start_ns",
        "max_relocate_ns",
        "max_finish_ns",
        "max_mark_finish_ns",
        "max_quantum_ns",
    ] {
        assert!(stats[kind] <= stats["max_pause_ns"], "{kind}: {stats:?}");
    }
    assert!(stats["max_relocate_ns"] > 0, "stats: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
}

#[test]
fn finishing_a_phase_does_not_reclaim_the_evacuated_space_in_a_pause() {
    // The phase finish used to zero the whole evacuated semispace and its
    // metadata on the mutator: 70-160 ms per collection for this program.
    for round in 0..3 {
        let (stdout, stats) = run_logged("pause_bound", &["--gc=generational", "--gc-log"], CHURN);
        assert_eq!(stdout, "3600000\n20101\n", "round {round}");
        assert!(stats["collections"] >= 3, "stats: {stats:?}");
        assert!(
            stats["max_pause_ns"] < TRIPWIRE_NS,
            "a pause reached the {TRIPWIRE_NS} ns tripwire: {stats:?}"
        );
        // The collections after the first reuse space the background job
        // reclaimed; a page left dirty would corrupt the heap walk.
        assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
        assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
    }
}

#[test]
fn a_deep_stack_does_not_stretch_pauses_and_its_roots_are_relocated_lazily() {
    // 6000 live frame cells at every collection. They are neither copied in
    // the relocation pause nor marked in the mark-start pause: the scan and
    // the root load barrier relocate them, the worker marks them.
    let (depth, rounds) = (3000, 200_000);
    let source = deep_stack_program(depth, rounds);
    let (stdout, stats) = run_logged("pause_deep", &["--gc=generational", "--gc-log"], &source);
    assert_eq!(stdout, deep_stack_expected(depth, rounds));
    assert!(stats["collections"] >= 3, "stats: {stats:?}");
    assert!(stats["mark_cycles"] >= 1, "stats: {stats:?}");
    assert!(
        stats["marked"] >= depth,
        "the frame roots are marked: {stats:?}"
    );
    assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
    assert!(stats["healed"] >= 1, "the root load barrier ran: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
    assert!(
        stats["max_pause_ns"] < TRIPWIRE_NS,
        "a pause reached the {TRIPWIRE_NS} ns tripwire: {stats:?}"
    );
}

#[test]
fn lazily_relocated_frame_roots_survive_a_collection_at_every_allocation() {
    // Under stress every allocation flips the spaces while hundreds of
    // frame cells still name from-space objects; each must be healed (by
    // the scan or by the load barrier) before the frame reads it again.
    let (depth, rounds) = (300, 2000);
    let source = deep_stack_program(depth, rounds);
    let (stdout, stats) = run_logged(
        "pause_deep_stress",
        &["--gc=generational", "--gc-log", "--gc-stress"],
        &source,
    );
    assert_eq!(stdout, deep_stack_expected(depth, rounds));
    assert!(stats["collections"] >= rounds, "stats: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
}

#[test]
fn work_left_from_the_previous_cycle_is_a_stall_not_a_pause() {
    // Under stress every allocation collects while the previous phase is
    // still open. The allocating thread finishes it (and the reclamation
    // and mark it leads to) in short lock holds before the relocation
    // pause, so that work is timed as a stall, and no mark is abandoned.
    let (depth, rounds) = (300, 2000);
    let source = deep_stack_program(depth, rounds);
    let (stdout, stats) = run_logged(
        "stall_stress",
        &["--gc=generational", "--gc-log", "--gc-stress"],
        &source,
    );
    assert_eq!(stdout, deep_stack_expected(depth, rounds));
    assert!(stats["stalls"] >= rounds, "stats: {stats:?}");
    assert!(stats["total_stall_ns"] > 0, "stats: {stats:?}");
    assert!(
        stats["max_stall_ns"] <= stats["total_stall_ns"],
        "{stats:?}"
    );
    // Each stall step's wait for the collector lock is stall time.
    assert!(stats["stall_lock_waits"] > 0, "stats: {stats:?}");
    assert!(
        stats["total_stall_lock_wait_ns"] <= stats["total_stall_ns"],
        "{stats:?}"
    );
    assert!(
        stats["max_stall_lock_wait_ns"] <= stats["total_stall_lock_wait_ns"],
        "{stats:?}"
    );
    assert_eq!(stats["mark_drains"], 0, "stats: {stats:?}");
    assert_eq!(stats["mark_flip_assists"], 0, "stats: {stats:?}");
    assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
}

#[test]
fn a_burst_of_live_data_is_not_relocated_inside_a_pause() {
    // The first collection finds a whole semispace alive while the mutator
    // goes on building the tree. Survivors beyond half of to-space are
    // promoted and every allocation adds a bounded quantum, so the next
    // collection does not complete the phase in its pause (that pause was
    // 30-120 ms on the development host; it is microseconds now).
    let source = include_str!("../../docs/gc/repro/latency-live-burst.kl");
    let expected = include_str!("../../docs/gc/repro/latency-live-burst.expected");
    let (stdout, stats) = run_logged("live_burst", &["--gc=generational", "--gc-log"], source);
    assert_eq!(stdout, expected);
    assert!(stats["collections"] >= 2, "stats: {stats:?}");
    assert!(stats["promoted_bytes"] > 0, "stats: {stats:?}");
    assert!(
        stats["max_quantum_ns"] > 0,
        "the mutator assisted: {stats:?}"
    );
    assert!(
        stats["max_relocate_ns"] < 10_000_000,
        "a relocation pause completed a phase: {stats:?}"
    );
    // The mutator helps the marker too, so no mark cycle is abandoned.
    assert!(stats["mark_cycles"] >= 2, "stats: {stats:?}");
    assert_eq!(stats["mark_drains"], 0, "stats: {stats:?}");
    assert_eq!(stats["unmarked_copied"], 0, "stats: {stats:?}");
    assert_eq!(stats["objects"], stats["published"], "stats: {stats:?}");
}

/// Step 3.6: every mutator quantum of collector work ends at its time
/// budget (`production/pace.rs`). The bound is a tripwire at four budgets:
/// a quantum overruns by at most one chunk of work, but a thread preempted
/// while it holds the lock overruns by its whole time off the CPU. So every
/// run must keep the mean below one budget and overruns (`assist_overruns`,
/// holds over four budgets) to a small fraction of the assists, and
/// `assist_max_ns` must be within four budgets in one of a few runs unless
/// every run was preempted (on a loaded machine; the full suite running
/// beside this test is enough to cause that). The live burst promotes into
/// Old pages no program touched before, and a first-touch page fault inside
/// a copy is the operating system's time (up to a few hundred microseconds
/// each under WSL2), so that workload runs with `--gc-pre-touch`.
#[test]
fn assist_quanta_stay_within_four_time_budgets_under_the_latency_workloads() {
    for (name, flags, source, expected) in [
        (
            "latency-live-burst",
            &["--gc=generational", "--gc-log", "--gc-pre-touch"][..],
            include_str!("../../docs/gc/repro/latency-live-burst.kl"),
            include_str!("../../docs/gc/repro/latency-live-burst.expected"),
        ),
        (
            "latency-churn",
            &["--gc=generational", "--gc-log"][..],
            include_str!("../../docs/gc/repro/latency-churn.kl"),
            include_str!("../../docs/gc/repro/latency-churn.expected"),
        ),
    ] {
        let mut seen = Vec::new();
        for _ in 0..5 {
            let (stdout, stats) = run_logged("pace_assist", flags, source);
            assert_eq!(stdout, expected, "{name}");
            let budget = stats["pace_budget_ns"];
            assert_eq!(budget, 50_000, "{name}: {stats:?}");
            assert!(stats["pace_budget_ticks"] > 0, "{name}: {stats:?}");
            // An allocation that fits its TLAB takes no quantum, so a
            // worker that keeps up (the churn) leaves nothing to assist;
            // the live burst outruns it and must be helped.
            let assists = stats["assists"];
            assert!(assists > 0 || name == "latency-churn", "{name}: {stats:?}");
            assert!(
                stats["assist_total_ns"] >= stats["assist_max_ns"],
                "{name}: {stats:?}"
            );
            assert!(
                stats["assist_total_ns"] / assists.max(1) < budget,
                "{name}: {stats:?}"
            );
            assert!(
                stats["assist_overruns"] <= assists / 50 + 2,
                "{name}: {stats:?}"
            );
            assert_eq!(
                stats["assist_overruns"] == 0,
                stats["assist_max_ns"] <= 4 * budget,
                "{name}: {stats:?}"
            );
            // Every relocation phase's space is ready for reuse before the
            // next flip needs it, and each retirement is timed.
            assert!(stats["retired_phases"] >= 1, "{name}: {stats:?}");
            assert!(stats["retire_latency_ns"] > 0, "{name}: {stats:?}");
            assert!(
                stats["retire_latency_total_ns"] >= stats["retire_latency_ns"],
                "{name}: {stats:?}"
            );
            assert_eq!(stats["unmarked_copied"], 0, "{name}: {stats:?}");
            assert_eq!(stats["objects"], stats["published"], "{name}: {stats:?}");
            seen.push((stats["assist_max_ns"], stats["assist_overruns"], assists));
            if stats["assist_max_ns"] <= 4 * budget {
                break;
            }
        }
        eprintln!("{name}: (assist_max_ns, assist_overruns, assists) per run: {seen:?}");
    }
}

/// Initializing stores into a fresh Young object (a null slot, a null or
/// Young value) take the inline store fast path's null-slot CAS, even
/// while a lane marks, so constructing enums reaches `field_store` never
/// (ZGC: an allocation needs no store barrier slow path). `--gc-verify`
/// checks every thread record's field color against the runtime's.
#[test]
fn initializing_stores_into_young_objects_skip_the_slow_path() {
    let source = include_str!("../../docs/gc/repro/latency-churn.kl");
    let expected = include_str!("../../docs/gc/repro/latency-churn.expected");
    let (stdout, stats) = run_logged("init_stores", &["--gc=generational", "--gc-log"], source);
    assert_eq!(stdout, expected);
    assert!(stats["mark_cycles"] >= 2, "stats: {stats:?}");
    assert_eq!(stats["slow_stores"], 0, "stats: {stats:?}");
    let (stdout, _) = run_logged(
        "init_stores_verify",
        &["--gc=generational", "--gc-log", "--gc-verify"],
        "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
         def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
         def bushy(d: Int, s: Int): Tree = if (d <= 0) Leaf(s) else Branch(bushy(d - 1, s + 1), bushy(d - 1, s + 2))\n\
         mutable i = 0\n\
         mutable acc = 0\n\
         while(i < 20000) {\n\
           acc += total(bushy(4, i))\n\
           i += 1\n\
         }\n\
         println(acc)\n",
    );
    assert_eq!(stdout, "3201760000\n");
}

#[test]
fn dead_young_garbage_does_not_force_full_collections() {
    // The held tree takes about 8 MiB of an 11.6 MiB Old half, so a whole
    // Young semispace (4 MiB) does not fit beside it. Nearly all of Young is
    // dead strings, though: the completed Young mark bounds what a flip can
    // promote (`young_lane::bound_by_live`), and Old need not flip too.
    const ROUNDS: u64 = 150_000;
    for mutators in [1u64, 2] {
        let thread = if mutators == 2 {
            format!("thread(() => {{ other = churn(input, {ROUNDS}) }})\n")
        } else {
            "other = churn(input, 150000)\n".to_string()
        };
        let source = format!(
            "enum Tree {{ case Leaf(value: Int); case Branch(left: Tree, right: Tree) }}\n\
             def total(t: Tree): Int = t match {{ case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }}\n\
             def build(d: Int, s: Int): Tree = if (d <= 0) Leaf(s) else Branch(build(d - 1, s + 1), build(d - 1, s + 2))\n\
             def churn(input: String, rounds: Int): Int = {{\n\
               mutable i = 0\n\
               mutable acc = 0\n\
               while (i < rounds) {{ acc += length(input + input); i += 1 }}\n\
               acc\n\
             }}\n\
             mutable seed = \"x\"\n\
             mutable n = 0\n\
             while (n < 10) {{ seed = seed + seed; n += 1 }}\n\
             val input = seed\n\
             val held = build(15, 0)\n\
             mutable other = 0\n\
             {thread}\
             val mine = churn(input, {ROUNDS})\n\
             while (other == 0) {{ sleep(1) }}\n\
             println(mine + other)\n\
             println(total(held))\n"
        );
        let (stdout, stats) = run_logged(
            "dead_young",
            &[
                "--gc=generational",
                "--gc-log",
                "--gc-verify",
                "--gc-hard-max=33554432",
            ],
            &source,
        );
        assert_eq!(stdout, format!("{}\n737280\n", 2 * ROUNDS * 2048));
        assert_eq!(stats["unmarked_copied"], 0, "{mutators}: {stats:?}");
        assert!(stats["collections"] > 100, "{mutators}: {stats:?}");
        assert!(
            stats["full_collections"] * 10 <= stats["collections"],
            "{mutators}: {stats:?}"
        );
    }
}

#[test]
fn dead_old_runs_take_promotions_that_would_have_forced_full_collections() {
    // Each round of the stall burst promotes a tree that dies in the next
    // round. The mark job after a standalone Old mark turns the dead tree's
    // pages into runs (`old_runs.rs`), and a Young flip whose promotions
    // no longer fit above the Old frontier takes them in a run's window
    // instead of flipping Old (`old_window.rs`).
    let source = include_str!("../../docs/gc/repro/latency-stall-burst.kl");
    let expected = include_str!("../../docs/gc/repro/latency-stall-burst.expected");
    let (stdout, stats) = run_logged(
        "dead_runs",
        &["--gc=generational", "--gc-log", "--gc-verify"],
        source,
    );
    assert_eq!(stdout, expected);
    assert!(stats["old_runs_formed"] > 0, "{stats:?}");
    assert!(stats["old_window_promoted_bytes"] > 0, "{stats:?}");
    assert!(stats["old_window_full_averted"] > 0, "{stats:?}");
    assert!(stats["full_collections"] < 11, "{stats:?}");
}
