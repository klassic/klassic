//! Step 3.2: soft max, min heap, delayed uncommit and pre-touch on every
//! direct target (`production/bounds.rs`, `production/uncommit.rs`). The
//! committed size comes from the `--gc-log` summary: `committed_bytes` is
//! the collector's own count of heap bytes it has not given back, so the
//! same assertions hold on Linux, Windows and macOS.
use super::*;
use std::collections::HashMap;

/// The default heap: two 32 MiB Young semispaces and two 64 MiB Old
/// halves, all committed at startup.
const HEAP_BYTES: u64 = 192 << 20;
const PAGE_BYTES: u64 = 128 << 10;

/// About 200 MB of short-lived strings (several Young flips), then a pause
/// long enough for the reclamation worker to release what stays idle.
const CHURN_THEN_IDLE: &str = "def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)\n\
mutable i = 0\n\
mutable a = 0\n\
while (i < 3000) {\n\
  val s = dbl(\"abcdefgh\", 12) + \"x#{i}\"\n\
  a = a + length(s)\n\
  i = i + 1\n\
}\n\
println(a)\n\
sleep(500)\n\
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

fn run_stats(tag: &str, flags: &[&str], source: &str, stdout: &str) -> HashMap<String, u64> {
    let mut all = vec!["--gc=generational", "--gc-log"];
    all.extend_from_slice(flags);
    let run = build_and_run_host(tag, &all, source);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{flags:?}: {stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), stdout, "{flags:?}");
    let stats = gc_stats(&stderr);
    // The committed size is the heap less the pages still released.
    assert_eq!(
        stats["committed_bytes"],
        HEAP_BYTES - (stats["uncommitted_pages"] - stats["recommitted_pages"]) * PAGE_BYTES,
        "{flags:?}: {stats:?}"
    );
    assert_eq!(stats["uncommit_failures"], 0, "{flags:?}: {stats:?}");
    stats
}

#[test]
fn uncommit_returns_idle_pages_after_delay() {
    const OUTPUT: &str = "98317890\nidle\n";
    // Without a delay every page stays committed.
    let kept = run_stats("uncommit_off", &[], CHURN_THEN_IDLE, OUTPUT);
    assert!(kept["collections"] > 0, "{kept:?}");
    assert_eq!(kept["committed_bytes"], HEAP_BYTES, "{kept:?}");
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
    assert!(
        released["committed_bytes"] <= HEAP_BYTES - (64 << 20),
        "{released:?}"
    );
    // The min heap stops it early.
    let floor = 150_000_000;
    let bounded = run_stats(
        "uncommit_floor",
        &["--gc-uncommit-delay-ms=50", "--gc-min-heap=150000000"],
        CHURN_THEN_IDLE,
        OUTPUT,
    );
    assert!(bounded["uncommitted_pages"] > 0, "{bounded:?}");
    assert!(bounded["committed_bytes"] >= floor, "{bounded:?}");
    assert!(
        bounded["committed_bytes"] < floor + 8 * PAGE_BYTES,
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
    assert!(young["recommitted_pages"] > 0, "{young:?}");
    // The thread that requests each flip recommits before the stop
    // (Step 8b hole 4.3), so the flips themselves find nothing released.
    assert_eq!(
        young["recommit_prepared_pages"], young["recommitted_pages"],
        "{young:?}"
    );
    assert_eq!(young["objects"], young["published"], "{young:?}");
    // Short-lived Young strings first, so the run flips at least three
    // times on every host whatever the Old marks manage to reclaim.
    let full_source = "def dbl(s: String, n: Int): String = if (n <= 0) s else dbl(s + s, n - 1)\n\
                       mutable j = 0\n\
                       mutable b = 0\n\
                       while (j < 3000) {\n\
                         b = b + length(dbl(\"abcdefgh\", 12) + \"y#{j}\")\n\
                         j = j + 1\n\
                       }\n\
                       val keep = dbl(\"0123456789abcdef\", 18)\n\
                       mutable i = 0\n\
                       mutable a = b - b\n\
                       while (i < 60) {\n\
                         val s = dbl(\"abcdefgh\", 17) + \"x#{i}\"\n\
                         a = a + length(s) + length(keep)\n\
                         i = i + 1\n\
                       }\n\
                       println(a)\n\
                       println(keep == dbl(\"0123456789abcdef\", 18))\n\
                       sleep(200)\n";
    let full = run_stats(
        "uncommit_old_reuse",
        // A concurrent Old mark can reclaim the dead strings before Old
        // fills, so Old pressure alone does not force a full collection on
        // every host (macOS and Windows runners never flipped). The epoch
        // stress start makes the third flip wrap the remembered-set epoch,
        // and a wrapping flip is always full.
        &[
            "--gc-uncommit-delay-ms=0",
            "--gc-epoch-stress",
            "--gc-verify",
        ],
        full_source,
        "314572970\ntrue\n",
    );
    assert!(full["collections"] >= 3, "{full:?}");
    assert!(full["epoch_wraps"] > 0, "{full:?}");
    assert!(full["full_collections"] > 0, "{full:?}");
    assert!(full["recommitted_pages"] > 0, "{full:?}");
}

/// A soft max of a quarter of the hard max scales the first Young mark
/// trigger from 64 pages to 16. The program allocates about 8 MiB and
/// never flips, so each run starts exactly one mark, at the trigger.
#[test]
fn soft_max_starts_marks_earlier() {
    let source = "enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }\n\
                  def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), build(n - 1))\n\
                  def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }\n\
                  println(total(build(15)))\n";
    let default = run_stats("soft_max_off", &[], source, "32768\n");
    let soft = run_stats(
        "soft_max_on",
        &["--gc-soft-max=50331648"],
        source,
        "32768\n",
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

/// Direct ELF and PE start the first scanner on a host the process may
/// run on four or more CPUs of (`sched_getaffinity`,
/// `GetProcessAffinityMask`), Mach-O on a host with four or more online
/// CPUs (`sysconf`), and none below that.
#[cfg(any(
    all(
        any(target_os = "linux", target_os = "windows"),
        target_arch = "x86_64"
    ),
    all(target_os = "macos", target_arch = "aarch64")
))]
#[test]
fn the_first_scanner_starts_on_hosts_with_four_cpus() {
    const OUTPUT: &str = "98317890\nidle\n";
    let stats = run_stats("workers_four", &["--gc-workers=4"], CHURN_THEN_IDLE, OUTPUT);
    let cpus = std::thread::available_parallelism().map_or(1, usize::from);
    let expected = u64::from(cpus >= 4);
    assert_eq!(stats["scanner_started"], expected, "{cpus} CPUs: {stats:?}");
    assert_eq!(stats["reclaim_worker_started"], 1, "{stats:?}");
}

#[test]
fn gc_workers_limits_the_collector_threads() {
    const OUTPUT: &str = "98317890\nidle\n";
    // Two threads: the primary and the reclamation worker, no scanner.
    let two = run_stats("workers_two", &["--gc-workers=2"], CHURN_THEN_IDLE, OUTPUT);
    assert_eq!(two["scanner_started"], 0, "{two:?}");
    assert_eq!(two["scanner2_started"], 0, "{two:?}");
    assert_eq!(two["scanner_copies"], 0, "{two:?}");
    assert_eq!(two["reclaim_worker_started"], 1, "{two:?}");
    // Three: at most the first scanner (only on hosts that start one).
    let three = run_stats(
        "workers_three",
        &["--gc-workers=3"],
        CHURN_THEN_IDLE,
        OUTPUT,
    );
    assert_eq!(three["scanner2_started"], 0, "{three:?}");
    assert_eq!(three["scanner2_copies"], 0, "{three:?}");
    // Outside 2..=4 the build is refused with the range.
    let input = write_source("workers_bad", CHURN_THEN_IDLE);
    for flag in ["--gc-workers=1", "--gc-workers=5"] {
        let output = temp_path("workers_bad", if cfg!(windows) { "exe" } else { "bin" });
        let result = build(&["--gc=generational", flag], &input, &output);
        let _ = fs::remove_file(&output);
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(!result.status.success(), "{flag}: {stderr}");
        assert!(stderr.contains("is outside 2..=4"), "{flag}: {stderr}");
    }
    let _ = fs::remove_file(input);
}

/// G12 / completion plan step 5.2: with a soft max the Young capacity
/// follows the room it leaves beside Old. 40 MiB leaves 160 of a
/// semispace's 256 pages at startup (`latency-old-pressure` promotes
/// little and keeps about them); under `latency-stall-burst` the capacity
/// shrinks as promotions fill Old (by at most an eighth a flip, never
/// below 64 pages), returns to the whole semispace when Old alone leaves
/// no room for 64, and grows back when full collections empty Old. Without a soft max the mutators
/// claim the whole semispace and the capacity is not managed.
#[test]
fn young_capacity_follows_the_soft_max() {
    const SEMISPACE_PAGES: u64 = 256;
    let pressure = include_str!("../../docs/gc/repro/latency-old-pressure.kl");
    // A Windows checkout may give the expected file CRLF line endings.
    let pressure_out =
        &include_str!("../../docs/gc/repro/latency-old-pressure.expected").replace("\r\n", "\n");
    let default = run_stats("young_cap_off", &[], pressure, pressure_out);
    assert_eq!(default["young_capacity_pages"], 0, "{default:?}");
    let soft = run_stats(
        "young_cap_on",
        &["--gc-soft-max=41943040", "--gc-uncommit-delay-ms=50"],
        pressure,
        pressure_out,
    );
    // The mutators stop at the capacity, so the same allocation takes
    // more Young flips. Its survivors mostly stay Young, so the capacity
    // stays near the startup value (it shrinks only if a loaded host
    // makes the tenuring age promote).
    assert!(soft["collections"] > default["collections"], "{soft:?}");
    assert!(soft["young_capacity_pages"] <= 160, "{soft:?}");
    assert!(
        soft["young_capacity_min_pages"] <= soft["young_capacity_pages"]
            && soft["young_capacity_min_pages"] >= SEMISPACE_PAGES / 4,
        "{soft:?}"
    );

    let burst = include_str!("../../docs/gc/repro/latency-stall-burst.kl");
    // A Windows checkout may give the expected file CRLF line endings.
    let burst_out =
        &include_str!("../../docs/gc/repro/latency-stall-burst.expected").replace("\r\n", "\n");
    let soft = run_stats(
        "young_cap_burst",
        &["--gc-soft-max=41943040"],
        burst,
        burst_out,
    );
    assert!(soft["full_collections"] > 0, "{soft:?}");
    assert!(soft["young_capacity_shrinks"] > 0, "{soft:?}");
    assert!(soft["young_capacity_grows"] > 0, "{soft:?}");
    assert!(soft["young_capacity_min_pages"] < 160, "{soft:?}");
    assert!(
        soft["young_capacity_min_pages"] >= SEMISPACE_PAGES / 4,
        "{soft:?}"
    );
    // When Old alone leaves less than the smallest capacity, the soft max
    // cannot be met and the capacity is the whole semispace again.
    assert!(soft["young_capacity_pages"] <= SEMISPACE_PAGES, "{soft:?}");
}
