//! Step 3.1: the direct generational heap is sized at build time by
//! `--gc-hard-max` (`production/geometry.rs`). The same fixture moves its
//! out-of-memory point with the hard max, the largest supported heap runs
//! a full collection with verification, and sizes outside the supported
//! range are build errors.
use super::*;

/// Every string the recursion builds stays live until it returns: about
/// 110 MB of live data. That fits a 256 MiB heap (Young 2 x 32 MiB, Old
/// 2 x 96 MiB), but neither the default 192 MiB heap (Old halves of 64 MiB)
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
    for value in ["16777216", "33554431", "2147483649", "4294967296"] {
        let flag = format!("--gc-hard-max={value}");
        let stderr = build_failure_stderr(
            "hard_max_range",
            &["--gc=generational", &flag],
            "println(1)\n",
        );
        assert!(
            stderr.contains(&format!("--gc-hard-max={value} is outside the range"))
                && stderr.contains("32 MiB")
                && stderr.contains("2 GiB"),
            "{value}: {stderr}"
        );
    }
    // The other heap bounds stay C/LLVM-only on the direct path, and a
    // legacy build has no heap geometry to size.
    for flags in [
        &[
            "--gc=generational",
            "--gc-hard-max=268435456",
            "--gc-soft-max=134217728",
        ][..],
        &["--gc=legacy", "--gc-hard-max=268435456"],
    ] {
        let stderr = build_failure_stderr("hard_max_mix", flags, "println(1)\n");
        assert!(
            stderr.contains("require a generational C/LLVM build"),
            "{flags:?}: {stderr}"
        );
    }
}

/// The largest supported heap: two 128 MiB Young semispaces and two Old
/// halves of 894 MiB, the heap just under 2^31 bytes. About 1.3 GB of
/// strings pass through Old, so the run collects Old (in practice with a
/// full collection into the upper half) under `--gc-verify`. Run on Linux
/// only: Windows commits the whole heap and its metadata at startup.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn direct_build_runs_at_the_2g_hard_max() {
    let source = "def churn(s: String, n: Int): Int = if (n <= 0) length(s) else churn(s + \"ab\", n - 1) + length(s) - length(s)\n\
mutable k = 0\n\
mutable total = 0\n\
while(k < 5) {\n\
  total += churn(\"\", 16000)\n\
  k += 1\n\
}\n\
println(total)\n";
    let run = build_and_run_host(
        "hard_max_2g",
        &[
            "--gc=generational",
            "--gc-hard-max=2147483648",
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
fn every_direct_target_builds_at_the_2g_hard_max() {
    for target in [
        "x86_64-unknown-linux-gnu",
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
                "--gc-hard-max=2147483648",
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
