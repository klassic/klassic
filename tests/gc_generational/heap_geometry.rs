//! Step 3.1: the direct generational heap is sized at build time by
//! `--gc-hard-max` (`production/geometry.rs`). The same fixture moves its
//! out-of-memory point with the hard max, the largest supported heap runs
//! a full collection with verification, and sizes outside the supported
//! range are build errors.
use super::*;

/// Every string the recursion builds stays live until it returns: about
/// 110 MB of live data. That fits a 256 MiB heap (Young 2 x 32 MiB, Old
/// 2 x 96 MiB), but neither the 192 MiB heap (Old halves of 64 MiB)
/// nor a 32 MiB one.
const LIVE_110MB: &str = "def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
mutable k = 0\n\
while(k < 1) {\n\
  println(churn(\"\", k + 10500))\n\
  k += 1\n\
}\n";

const OLD_OOM: &str = "out of memory (--gc=generational live data exceeds an Old semispace)";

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

/// The two remembered sets alone reserve a word per word of an Old half
/// each. Restrict just this child below that requirement. Startup must
/// report the failed metadata mapping before the heap or user code runs.
#[cfg(target_os = "linux")]
#[test]
fn metadata_reservation_failure_is_distinct_from_a_full_heap() {
    let input = write_source("metadata_oom", "println(42)\n");
    let output = temp_path("metadata_oom", "bin");
    let result = build(
        &["--gc=generational", "--gc-hard-max=1073741824"],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let run = Command::new("sh")
        .args(["-c", "ulimit -v 524288 && exec \"$0\""])
        .arg(&output)
        .output()
        .expect("run the executable with a bounded address space");
    let _ = fs::remove_file(output);
    assert_eq!(run.status.code(), Some(1), "{run:?}");
    assert!(run.stdout.is_empty());
    assert_eq!(
        run.stderr,
        b"klassic gc: out of memory (--gc=generational could not allocate collector metadata)\n"
    );
}

#[test]
fn direct_build_honors_hard_max_32m_and_256m() {
    for (hard_max, fits) in [
        (Some("--gc-hard-max=33554432"), false),
        (None, false),
        (Some("--gc-hard-max=268435456"), true),
    ] {
        let mut flags = vec!["--gc=generational"];
        flags.extend(hard_max);
        let run = build_and_run_host("hard_max_live", &flags, LIVE_110MB);
        let stderr = String::from_utf8_lossy(&run.stderr);
        if fits {
            assert!(run.status.success(), "{flags:?}: {stderr}");
            assert_eq!(run.stdout, b"21000\n", "{flags:?}");
        } else {
            assert_eq!(run.status.code(), Some(1), "{flags:?}: {stderr}");
            assert!(stderr.contains(OLD_OOM), "{flags:?}: {stderr}");
        }
    }
}

#[test]
fn hard_max_outside_the_supported_range_is_a_build_error() {
    for value in ["16777216", "33554431", "17179869185", "34359738368"] {
        let flag = format!("--gc-hard-max={value}");
        let stderr = build_failure_stderr(
            "hard_max_range",
            &["--gc=generational", &flag],
            "println(1)\n",
        );
        assert!(
            stderr.contains(&format!("--gc-hard-max={value} is outside the range"))
                && stderr.contains("32 MiB")
                && stderr.contains("16 GiB"),
            "{value}: {stderr}"
        );
    }
    // A legacy build has no heap geometry to size.
    let stderr = build_failure_stderr(
        "hard_max_mix",
        &["--gc=legacy", "--gc-hard-max=268435456"],
        "println(1)\n",
    );
    assert!(stderr.contains("require a generational build"), "{stderr}");
}

/// The largest supported heap: two 128 MiB Young semispaces and two Old
/// halves of almost 8 GiB. About 1.3 GB of
/// strings pass through Old, so the run collects Old (in practice with a
/// full collection into the upper half) under `--gc-verify`. Run on Linux
/// only: Windows commits the whole heap and its metadata at startup.
#[cfg(target_os = "linux")]
#[test]
fn direct_build_runs_at_the_largest_hard_max() {
    let source = "def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
mutable k = 0\n\
mutable total = 0\n\
while(k < 5) {\n\
  total += churn(\"\", 16000)\n\
  k += 1\n\
}\n\
println(total)\n";
    let run = build_and_run_host(
        "hard_max_largest",
        &[
            "--gc=generational",
            "--gc-hard-max=17179869184",
            "--gc-verify",
            "--gc-log",
        ],
        source,
    );
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"160000\n");
    let stats = gc_stats(&stderr);
    assert!(stats["collections"] > 0, "{stats:?}");
    assert_eq!(stats["objects"], stats["published"], "{stats:?}");
}

/// Every direct target encodes the largest geometry (immediates, AArch64
/// displacement ranges) without running it.
#[test]
fn every_direct_target_builds_at_the_largest_hard_max() {
    for target in [
        "x86_64-unknown-linux-gnu",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
    ] {
        let input = write_source("hard_max_targets", "println(1)\n");
        let output = temp_path("hard_max_targets", "out");
        let result = build(
            &[
                "--target",
                target,
                "--gc=generational",
                "--gc-hard-max=17179869184",
                "--gc-verify",
            ],
            &input,
            &output,
        );
        let _ = fs::remove_file(input);
        let _ = fs::remove_file(output);
        assert!(
            result.status.success(),
            "{target}: {}",
            String::from_utf8_lossy(&result.stderr)
        );
    }
}

/// More objects gray at once than the Old mark stack had entries (4 million)
/// while its size was fixed.
#[test]
fn an_array_of_five_million_strings_survives_old_marking() {
    let run = build_and_run_host(
        "many_gray_objects",
        &["--gc=generational", "--gc-log", "--gc-hard-max=1073741824"],
        "val texts: Array<String> = Array#empty()\n\
             mutable i = 0\n\
             while(i < 5000000) { texts.push(\"#{i}\"); i += 1 }\n\
             mutable size = 0\n\
             i = 0\n\
             while(i < 25000000) { size += (\"x\" + i.toString()).length(); if(i % 1000 == 0) texts[i / 1000] = \"ab\" + i.toString(); i += 1 }\n\
             println(size)\n",
    );
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"213888890\n");
    // A collection leaves gaps no larger than the relocation reserve (and a
    // last chunk per collector thread). In full ones they once took up to 100 MB
    // of it, depending on how the threads ran: enough to run out of memory.
    let stats = gc_stats(&stderr);
    let gaps = stats["reserve_bytes"] + 3 * 8192;
    assert!(
        stats["old_lab_tail_bytes"] <= stats["collections"] * gaps,
        "{stats:?}"
    );
}

/// A program that fills the Young semispace while the collector still traces
/// it gets more pages instead of waiting, and a large array finds a place in
/// Old while a Young collection moves objects.
#[test]
fn allocation_goes_on_while_a_large_tree_is_traced_and_moved() {
    // Give the first Young trace four million remembered slots in an Old
    // array to visit. With only the trees, the worker can consistently
    // finish tracing before the mutator fills the initial semispace.
    let run = || {
        let run = build_and_run_host(
            "allocation_beside_collection",
            &[
                "--gc=generational",
                "--gc-log",
                "--gc-verify",
                "--gc-hard-max=2147483648",
            ],
            "enum Tree { case Leaf; case Node(left: Tree, right: Tree, value: Int) }\n\
             def make(depth: Int): Tree = if(depth == 0) Leaf else Node(make(depth - 1), make(depth - 1), depth)\n\
             def sum(t: Tree): Int = t match { case Leaf => 0; case Node(l, r, v) => v + sum(l) + sum(r) }\n\
             val roots = Array#new(4000000, make(15))\n\
             val more = range(0, 64).map((n) => make(15))\n\
             val kept = make(20)\n\
             val arrays: Array<Array<Tree>> = Array#empty()\n\
             mutable total = 0\n\
             mutable i = 0\n\
             while(i < 6000) {\n\
               val small = make(9)\n\
               total += sum(small)\n\
               if(i % 100 == 0) arrays.push(Array#new(20000, small))\n\
               i += 1\n\
             }\n\
             foreach(a in arrays) { total += sum(a[0]) + sum(a[19999]) }\n\
             println(\"#{total} #{sum(kept)} #{more.size()} #{sum(roots[3999999])}\")\n",
        );
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(run.stdout, b"6199560 2097130 64 65519\n");
        gc_stats(&stderr)["young_extensions"]
    };
    // How far the trace is by then depends on how the threads ran.
    assert!((0..5).any(|_| run() > 0), "no semispace was extended");
}

/// Every slot of a large Old array refers to one Young string: more than the
/// remembered set had entries (a million) while its size was fixed.
#[test]
fn a_young_string_can_fill_an_array_of_twenty_million() {
    let run = build_and_run_host(
        "many_remembered_slots",
        &["--gc=generational", "--gc-hard-max=1073741824"],
        "val one = \"o\" + \"ne\"\n\
             val texts = Array#new(20000000, one)\n\
             mutable size = 0\n\
             mutable i = 0\n\
             while(i < 20000000) { size += texts[i].length(); i += 1000 }\n\
             println(size)\n",
    );
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(run.stdout, b"60000\n");
}
