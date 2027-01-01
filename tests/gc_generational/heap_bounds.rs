//! Step 3.2: soft max, min heap, delayed uncommit and pre-touch on every
//! direct target (`production/bounds.rs`, `production/uncommit.rs`). The
//! committed size comes from the `--gc-log` summary: `committed_bytes` is
//! the collector's own count of heap bytes it has not given back, so the
//! same assertions hold on Linux, Windows and macOS.
use super::*;
use std::collections::HashMap;

/// The default heap: two 32 MiB Young semispaces and two 64 MiB Old
/// halves, all committed at startup except on Windows.
const HEAP_BYTES: u64 = 192 << 20;
/// The part of it that Windows commits at startup.
const YOUNG_BYTES: u64 = 64 << 20;
const PAGE_BYTES: u64 = 128 << 10;

/// About 200 MB of short-lived strings with idle intervals. The following
/// bursts reuse Young space released during those intervals.
const CHURN_THEN_IDLE: &str = "def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)\n\
mutable i = 0\n\
mutable a = 0\n\
while (i < 3000) {\n\
  if (i == 0 || i == 1000 || i == 2000) { sleep(500) }\n\
  val s = dbl(\"abcdefgh\", 12) + \"x#{i}\"\n\
  a = a + length(s)\n\
  i = i + 1\n\
}\n\
println(a)\n\
sleep(500)\n\
sleep(200)\n\
println(\"idle\")\n";

fn build_and_run_host(tag: &str, flags: &[&str], source: &str) -> Output {
    let input = write_source(tag, source);
    let output = temp_path(tag, if cfg!(windows) { "exe" } else { "bin" });
    let result = build(flags, &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "build with {flags:?} should succeed\nstderr:\n{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = Command::new(&output)
        .output()
        .expect("the executable should run");
    let _ = fs::remove_file(output);
    run
}

/// Large buffers live in Old but the small wrappers that point to them
/// are in Young. Repeated slicing must not retain every discarded buffer
/// through an otherwise nearly empty Young generation (issue #1055).
#[test]
fn byte_slices_reuse_old_storage_before_a_full_flip() {
    let source = r#"
import std.bytes
val pixels = Array#new(3840000, 0B)
pixels[0] = 23B
pixels[3839999] = 42B
mutable sum = 0
mutable i = 0
while (i < 96) {
  val copy = pixels.slice(0, pixels.size())
  sum += int(copy[0]) + int(copy[3839999])
  copy[0] = 0B
  i += 1
}
println(sum)
"#;
    let result = build_and_run_host(
        "old_byte_slices",
        &[
            "--gc-log-format=json",
            "--gc-verify",
            "--gc-hard-max=536870912",
        ],
        source,
    );
    let stderr = String::from_utf8_lossy(&result.stderr);
    assert!(result.status.success(), "{stderr}");
    assert_eq!(result.stdout, b"6240\n");
    let gc = json_gc_summary(&stderr);
    // One buffer per copy. A second, string-sized temporary doubles this.
    assert!(gc["allocated_bytes"] < 100 * 3_840_000, "{gc:?}");
    assert!(gc["old_reused_allocations"] > 0, "{gc:?}");
    assert_eq!(gc["full_old_allocation"], 0, "{gc:?}");
}

#[test]
fn sampling_reserves_trace_space_only_in_the_metadata_mapping() {
    let run = |sampled| {
        let mut flags = vec!["--gc-log-format=json", "--gc-hard-max=33554432"];
        if sampled {
            flags.push("--gc-pause-samples");
        }
        let source = r#"
mutable i = 0
mutable n = 0
while (i < 2000) {
    val s = "x#{i}"
    mutable j = 0
    mutable t = s
    while (j < 12) { t = t + t; j += 1 }
    n += length(t)
    i += 1
}
println(n)
"#;
        let result = build_and_run_host("trace_space", &flags, source);
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{stderr}");
        let gc = json_gc_summary(&stderr);
        assert_eq!(gc["heap_reserved_bytes"], (32 << 20) + PAGE_BYTES);
        assert!(gc["metadata_reserved_bytes"] > 0);
        // Concurrent workers can finish before the next allocation needs
        // their results. A zero stall count is valid on both paths.
        assert!(gc["collections"] > 0);
        if sampled {
            assert_pause_samples(&stderr);
            assert_eq!(gc["gc_worker_cpu_failed"], 0);
            let started = gc["primary_worker_started"]
                + gc["reclaim_worker_started"]
                + gc["scanner_started"]
                + gc["mark_extra_started"];
            assert!(gc["gc_worker_cpu_sampled"] <= started);
        } else {
            assert_eq!(gc["gc_worker_cpu_sampled"], 0);
            assert_eq!(gc["gc_worker_cpu_failed"], 0);
            assert_eq!(gc["gc_worker_cpu_ns"], 0);
            assert_eq!(gc["stall_samples"], 0);
            assert_eq!(gc["stall_samples_dropped"], 0);
        }
        gc["metadata_reserved_bytes"]
    };
    assert_eq!(run(false) + (16 << 20), run(true));
}

/// Exercise the real OS workers, separately from the single-threaded
/// admission/parking probe in gc_barrier_harness_tests::mark_help. The
/// array is still live when the Old lane traces its large set of children.
#[test]
fn optional_workers_join_only_a_sustained_old_mark_backlog() {
    check_mark_backlog(None);
}

#[test]
fn worker_limits_cap_helpers_without_stopping_collection() {
    for limit in 1..=4 {
        check_mark_backlog(Some(limit));
    }
}

#[test]
fn worker_limits_reject_invalid_counts_and_legacy_collection() {
    for value in ["0", "5", "256", "-1", "two", ""] {
        let flag = format!("--gc-workers={value}");
        let stderr = build_failure_stderr("worker_range", &[&flag], "println(1)");
        assert!(
            stderr.contains(&flag) && stderr.contains("1 to 4"),
            "{stderr}"
        );
    }
    let stderr = build_failure_stderr(
        "legacy_workers",
        &["--gc=legacy", "--gc-workers=2"],
        "println(1)",
    );
    assert!(stderr.contains("--gc-workers requires"), "{stderr}");
}

#[test]
fn a_single_worker_releases_idle_pages_and_recommits_on_demand() {
    let gc = run_stats(
        "single_worker_uncommit",
        &["--gc-workers=1", "--gc-uncommit-delay-ms=50", "--gc-verify"],
        CHURN_THEN_IDLE,
        "98317890\nidle\n",
    );
    assert_eq!(gc["reclaim_worker_started"], 0);
    assert!(gc["uncommitted_pages"] > 0, "{gc:?}");
    assert!(gc["young_recommitted_pages"] > 0, "{gc:?}");
    assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
}

/// The Linux backend maps a 256 KiB stack for each new worker. Find the
/// second stack's threshold for this particular image, then leave room
/// for only the first stack. The primary should take over idle uncommit.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn the_primary_returns_idle_pages_when_reclaimer_startup_fails() {
    let input = write_source(
        "reclaimer_failure",
        "if(!isEmpty(CommandLine#args())) { sleep(300) }\nprintln(42)\n",
    );
    let output = temp_path("reclaimer_failure", "bin");
    let flags = [
        "--gc-log",
        "--gc-pause-samples",
        "--gc-hard-max=33554432",
        "--gc-workers=2",
        "--gc-uncommit-delay-ms=1",
    ];
    let built = build(&flags, &input, &output);
    let _ = fs::remove_file(input);
    assert!(built.status.success(), "{built:?}");
    let run = |kib: u64, idle: bool| {
        let mut child = Command::new("sh");
        child
            .args(["-c", "ulimit -v \"$1\" && shift && exec \"$0\" \"$@\""])
            .arg(&output)
            .arg(kib.to_string());
        if idle {
            child.arg("idle");
        }
        child.output().expect("run the memory-limited executable")
    };
    let normal = Command::new(&output).output().unwrap();
    let stats = gc_stats(&String::from_utf8_lossy(&normal.stderr));
    assert_eq!(stats["reclaim_worker_started"], 1);
    let mut low = (stats["heap_reserved_bytes"] + stats["metadata_reserved_bytes"]) / 1024;
    let mut high = low + 32768;
    while high - low > 32 {
        let mid = (low + high) / 2;
        let trial = run(mid, false);
        if trial.status.success()
            && gc_stats(&String::from_utf8_lossy(&trial.stderr))["reclaim_worker_started"] == 1
        {
            high = mid;
        } else {
            low = mid;
        }
    }
    let result = run(high - 128, true);
    let _ = fs::remove_file(output);
    assert!(result.status.success(), "{result:?}");
    assert_eq!(result.stdout, b"42\n");
    let stats = gc_stats(&String::from_utf8_lossy(&result.stderr));
    assert_eq!(stats["primary_worker_started"], 1);
    assert_eq!(stats["reclaim_worker_started"], 0);
    assert_eq!(stats["gc_worker_cpu_sampled"], 1);
    assert!(stats["uncommitted_pages"] > 0, "{stats:?}");
}

fn check_mark_backlog(limit: Option<u8>) {
    // Give helpers reference fields to trace on each queued object. On fast
    // cores the primary can clear a queue of integer-only leaves before
    // either helper wakes, even with tens of thousands of live entries.
    let source = r#"
enum Element { case Entry(value: Int, a: String, b: String, c: String) }
def read(e: Element): Int = e match { case Entry(n, _, _, _) => n }
val roots: Array<Element> = Array#empty()
mutable i = 0
val batches = size(CommandLine#args())
val count = if(batches == 0) 1 else 30000 * batches
val label = "root" + count.toString()
while (i < count) { roots.push(Entry(i, label, label, label)); i += 1 }
def double(s: String, levels: Int): String =
    if(levels <= 0) s else double(s + s, levels - 1)
val seed = double("a", 13)
i = 0
mutable total = 0
while (i < 16000) { total += length(seed + seed); i += 1 }
println(total)
println(read(roots[count - 1]))
"#;
    let input = write_source("mark_backlog", source);
    let output = temp_path("mark_backlog", if cfg!(windows) { "exe" } else { "bin" });
    let mut flags = vec![
        "--gc-log-format=json",
        "--gc-verify",
        "--gc-hard-max=33554432",
    ];
    let cap = limit.map(|n| format!("--gc-workers={n}"));
    if let Some(option) = cap.as_deref() {
        flags.push(option);
    }
    let built = build(&flags, &input, &output);
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let run = |args: &[&str], expected: &[u8]| {
        let result = run_built(&output, args, Some(std::time::Duration::from_secs(30)));
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(result.status.success(), "{stderr}");
        assert_eq!(result.stdout, expected);
        let gc = json_gc_summary(&stderr);
        assert!(gc["old_marks_completed"] >= 2, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        assert!(gc["committed_bytes"] <= 32 << 20, "{gc:?}");
        let max = limit.unwrap_or(4);
        assert_eq!(gc["reclaim_worker_started"], u64::from(max >= 2), "{gc:?}");
        if max < 3 {
            assert_eq!(gc["scanner_started"], 0, "{gc:?}");
            assert_eq!(gc["scanner_copies"], 0, "{gc:?}");
        }
        if max < 4 {
            assert_eq!(gc["mark_extra_started"], 0, "{gc:?}");
        }
        assert!(gc["mark_extra_started"] <= gc["scanner_started"], "{gc:?}");
        [
            (gc["scanner_started"], gc["mark_scanner_fields"]),
            (gc["mark_extra_started"], gc["mark_extra_fields"]),
        ]
    };
    let idle = run(&[], b"262144000\n0\n");
    assert!(idle.iter().all(|(_, fields)| *fields == 0), "{idle:?}");
    // The primary can claim all batches before a newly started helper
    // gets scheduled on a busy runner. Increase the live frontier on
    // each retry, with the same heap limit and verification on every run.
    let mut workers = idle;
    let batches = ["backlog"; 3];
    for count in 1..=batches.len() {
        let expected = format!("262144000\n{}\n", count * 30000 - 1);
        let busy = run(&batches[..count], expected.as_bytes());
        for ((started, fields), (alive, scanned)) in workers.iter_mut().zip(busy) {
            *started |= alive;
            *fields += scanned;
        }
        if workers
            .iter()
            .all(|(alive, fields)| *alive == 0 || *fields > 0)
        {
            break;
        }
    }
    let _ = fs::remove_file(output);
    for (started, fields) in workers {
        assert_eq!(fields > 0, started != 0, "{workers:?}");
    }
}

fn run_stats(tag: &str, flags: &[&str], source: &str, stdout: &str) -> HashMap<String, u64> {
    let mut all = vec!["--gc=generational", "--gc-log"];
    all.extend_from_slice(flags);
    let run = build_and_run_host(tag, &all, source);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{flags:?}: {stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), stdout, "{flags:?}");
    let stats = gc_stats(&stderr);
    let in_steps = cfg!(windows)
        && !flags
            .iter()
            .any(|flag| *flag == "--gc-pre-touch" || flag.starts_with("--gc-uncommit-delay-ms"));
    if in_steps {
        // Windows commits an Old half as it fills.
        let old = stats["committed_bytes"] - YOUNG_BYTES;
        assert!(old.is_multiple_of(2 << 20), "{flags:?}: {stats:?}");
        assert!(old <= HEAP_BYTES - YOUNG_BYTES, "{flags:?}: {stats:?}");
    } else {
        // The committed size is the heap less the pages still released.
        assert_eq!(
            stats["committed_bytes"],
            HEAP_BYTES - (stats["uncommitted_pages"] - stats["recommitted_pages"]) * PAGE_BYTES,
            "{flags:?}: {stats:?}"
        );
    }
    assert_eq!(stats["uncommit_failures"], 0, "{flags:?}: {stats:?}");
    assert_eq!(
        stats["recommitted_pages"],
        stats["young_recommitted_pages"] + stats["old_recommitted_pages"],
        "{flags:?}: {stats:?}"
    );
    stats
}

#[test]
fn gc_worker_finishes_a_native_phase_during_idle() {
    let stats = run_stats(
        "worker_finishes_idle",
        &["--gc-stress", "--gc-verify"],
        r#"
thread(() => { sleep(50) })
mutable i = 0
while (i < 12) {
    val live = "live#{i}"
    sleep(50)
    if (length(live) < 5) { println("invalid") }
    i += 1
}
println(i)
"#,
        "12\n",
    );
    assert!(stats["worker_finished_phases"] > 0, "{stats:?}");
}

/// On Windows a small program is charged for the Young generation only, and
/// the Old halves are committed as they fill, also after they change places.
#[test]
fn old_halves_are_committed_as_they_fill() {
    let small = run_stats("commit_small", &[], "println(1)\n", "1\n");
    let source = "def garbage(s: String, n: Int): Int =\n\
                    if (n <= 0) 0 else garbage(s, n - 1 + length(s + \"c\") - length(s + \"d\"))\n\
                  def churn(s: String, n: Int): Int =\n\
                    if (n <= 0) length(s) + garbage(s, 2500) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
                  println(churn(\"\", 8700))\n\
                  println(churn(\"\", 8700))\n\
                  println(churn(\"\", 8700))\n";
    let filled = run_stats(
        "commit_filled",
        &["--gc-verify"],
        source,
        "17400\n17400\n17400\n",
    );
    assert!(filled["full_collections"] >= 2, "{filled:?}");
    if cfg!(windows) {
        assert_eq!(small["committed_bytes"], YOUNG_BYTES, "{small:?}");
        assert!(filled["committed_bytes"] > YOUNG_BYTES, "{filled:?}");
    }
}

#[test]
fn uncommit_returns_idle_pages_after_delay() {
    const OUTPUT: &str = "98317890\nidle\n";
    // Without a delay every page stays committed.
    let kept = run_stats("uncommit_off", &[], CHURN_THEN_IDLE, OUTPUT);
    assert!(kept["collections"] > 0, "{kept:?}");
    if !cfg!(windows) {
        assert_eq!(kept["committed_bytes"], HEAP_BYTES, "{kept:?}");
    }
    assert_eq!(kept["uncommitted_pages"], 0, "{kept:?}");
    // With one, the idle Young semispace and the unused Old half go back
    // to the OS during the pause.
    let released = run_stats(
        "uncommit_delay",
        &["--gc-uncommit-delay-ms=50"],
        CHURN_THEN_IDLE,
        OUTPUT,
    );
    assert!(released["collections"] > 0, "{released:?}");
    assert_eq!(
        released["retired_phases"],
        released["collections"] + released["old_only_collections"],
        "{released:?}"
    );
    assert!(
        released["committed_bytes"] <= HEAP_BYTES - (64 << 20),
        "{released:?}"
    );
    // Both inactive halves are available at startup. Check the exact
    // floor while they stay idle, without a late flip recommitting pages.
    let floor = 150_000_000;
    let bounded = run_stats(
        "uncommit_floor",
        &["--gc-uncommit-delay-ms=50", "--gc-min-heap=150000000"],
        "sleep(500)\nprintln(\"idle\")\n",
        "idle\n",
    );
    assert_eq!(bounded["collections"], 0, "{bounded:?}");
    assert!(bounded["uncommitted_pages"] > 0, "{bounded:?}");
    assert!(bounded["committed_bytes"] >= floor, "{bounded:?}");
    assert!(
        bounded["committed_bytes"] < floor + PAGE_BYTES,
        "{bounded:?}"
    );
}

/// A zero delay releases each evacuated semispace as soon as reclamation
/// has zeroed it, so every flip recommits pages before allocating from
/// them (on Windows, after `MEM_DECOMMIT`). A full collection does the
/// same for the Old halves. Heap verification checks the result.
#[test]
fn uncommit_recommits_released_pages_before_reuse() {
    let young = run_stats(
        "uncommit_young_reuse",
        &["--gc-uncommit-delay-ms=0", "--gc-verify"],
        CHURN_THEN_IDLE,
        "98317890\nidle\n",
    );
    assert!(young["collections"] > 1, "{young:?}");
    assert!(young["young_recommitted_pages"] > 0, "{young:?}");
    assert_eq!(young["objects"], young["published"], "{young:?}");
    // Keep every prefix live until the recursion unwinds. Dead Old extents
    // can absorb the previous fixture's short-lived large strings, so that
    // allocation volume alone no longer forces a Full collection.
    // Then go on allocating while all of them are live: whether filling the
    // heap alone forces one depends on how the threads ran.
    let full_source = "def garbage(s: String, n: Int): Int =\n\
                         if (n <= 0) 0 else garbage(s, n - 1 + length(s + \"c\") - length(s + \"d\"))\n\
                       def churn(s: String, n: Int): Int =\n\
                         if (n <= 0) length(s) + garbage(s, 2500) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
                       sleep(500)\n\
                       println(churn(\"\", 8700))\n\
                       sleep(200)\n";
    let full = run_stats(
        "uncommit_old_reuse",
        &["--gc-uncommit-delay-ms=0", "--gc-verify"],
        full_source,
        "17400\n",
    );
    assert!(full["full_promotion_bound"] > 0, "{full:?}");
    assert!(full["old_recommitted_pages"] > 0, "{full:?}");
}

/// A soft max of a quarter of the hard max scales the first Young mark
/// trigger from 64 pages to 16. The program allocates about 10 MiB and
/// never flips, so each run starts exactly one mark, at the trigger.
#[test]
fn soft_max_starts_marks_earlier() {
    let source = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
                  def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), build(n - 1))\n\
                  def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
                  println(total(build(17)))\n";
    let default = run_stats("soft_max_off", &[], source, "131072\n");
    let soft = run_stats(
        "soft_max_on",
        &["--gc-soft-max=50331648"],
        source,
        "131072\n",
    );
    for stats in [&default, &soft] {
        assert_eq!(stats["collections"], 0, "{stats:?}");
        assert_eq!(stats["young_trigger_mark_starts"], 1, "{stats:?}");
    }
    assert!(
        soft["mark_start_young_pages"] < default["mark_start_young_pages"],
        "soft {soft:?}\ndefault {default:?}"
    );
    assert!(default["mark_start_young_pages"] >= 64, "{default:?}");
    // The adaptive trigger stays under the scaled cap (32) plus one step.
    assert!(soft["mark_trigger_pages"] <= 40, "{soft:?}");
}

#[test]
fn pre_touch_works_with_and_without_uncommit() {
    let touched = run_stats("pre_touch_host", &["--gc-pre-touch"], "println(1)\n", "1\n");
    assert_eq!(touched["pretouched_bytes"], HEAP_BYTES, "{touched:?}");
    assert_eq!(touched["committed_bytes"], HEAP_BYTES, "{touched:?}");
    let released = run_stats(
        "pre_touch_uncommit",
        &["--gc-pre-touch", "--gc-uncommit-delay-ms=10"],
        "sleep(300)\nprintln(1)\n",
        "1\n",
    );
    assert_eq!(released["pretouched_bytes"], HEAP_BYTES, "{released:?}");
    assert!(released["uncommitted_pages"] > 0, "{released:?}");
}

#[test]
fn delayed_uncommit_keeps_the_default_windows_hard_max() {
    // Bypass build(), which injects the small test heap. Validate the
    // limit at compile time without charging the CI host for 4 GiB.
    let source = write_source("default_windows_uncommit", "println(1)\n");
    let output = temp_path("default_windows_uncommit", "exe");
    for limit in [4_294_967_296_u64, 4_294_967_297] {
        let result = Command::new(klassic_bin())
            .args(["--target", "windows-x86_64", "--gc-uncommit-delay-ms=1000"])
            .arg(format!("--gc-soft-max={limit}"))
            .arg("build")
            .arg(&source)
            .arg("-o")
            .arg(&output)
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert_eq!(result.status.success(), limit == 1 << 32, "{stderr}");
        if !result.status.success() {
            assert!(stderr.contains("hard max (4294967296 bytes)"), "{stderr}");
        }
    }
    let _ = fs::remove_file(source);
    let _ = fs::remove_file(output);
}

#[test]
fn heap_bound_combinations_are_build_errors() {
    for (flags, expected) in [
        (
            &["--gc=generational", "--gc-soft-max=268435456"][..],
            "--gc-soft-max=268435456 exceeds the hard max (201326592 bytes)",
        ),
        (
            &[
                "--gc=generational",
                "--gc-soft-max=67108864",
                "--gc-min-heap=67108865",
            ],
            "--gc-min-heap=67108865 exceeds the soft max (67108864 bytes)",
        ),
        (
            &[
                "--gc=generational",
                "--gc-hard-max=33554432",
                "--gc-min-heap=33554433",
            ],
            "--gc-min-heap=33554433 exceeds the hard max (33554432 bytes)",
        ),
        (
            &[
                "--target",
                "x86_64-unknown-linux-gnu",
                "--gc=generational",
                "--gc-large-pages=try",
                "--gc-uncommit-delay-ms=5",
            ],
            "delayed GC uncommit requires a direct generational heap with ordinary pages",
        ),
        (
            &["--gc=legacy", "--gc-soft-max=67108864"],
            "GC heap bounds and delayed uncommit require a generational build",
        ),
    ] {
        let stderr = build_failure_stderr("heap_bounds", flags, "println(1)\n");
        assert!(stderr.contains(expected), "{flags:?}: {stderr}");
    }
}
