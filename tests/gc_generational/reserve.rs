//! Step 3.5: the relocation reserve (G11). The last pages of each Old half
//! (`production/reserve.rs`) are left out of the Old accounting: large
//! allocations and the Young flip's promotion reservation stop before
//! them, and only relocation copies use them.
use super::*;

const HARD_MAX_32M: &str = "--gc-hard-max=33554432";

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn build_32m(tag: &str, flags: &[&str], source: &str) -> PathBuf {
    let input = write_source(tag, source);
    let executable = temp_path(tag, if cfg!(windows) { "exe" } else { "bin" });
    let mut all = vec!["--gc=generational", HARD_MAX_32M];
    all.extend_from_slice(flags);
    let built = build(&all, &input, &executable);
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    executable
}

#[test]
fn the_reserve_size_follows_the_hard_max() {
    for (hard_max, reserve) in [(Some(HARD_MAX_32M), 384 << 10), (None, 2 << 20)] {
        let mut flags = vec!["--gc=generational", "--gc-log"];
        flags.extend(hard_max);
        let input = write_source("reserve_size", "println(1)\n");
        let executable = temp_path("reserve_size", if cfg!(windows) { "exe" } else { "bin" });
        let built = build(&flags, &input, &executable);
        let _ = fs::remove_file(input);
        assert!(built.status.success(), "{flags:?}");
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let _ = fs::remove_file(executable);
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{flags:?}: {stderr}");
        let stats = gc_stats(&stderr);
        assert_eq!(stats["reserve_bytes"], reserve, "{flags:?}");
        assert_eq!(stats["reserve_phases"], 0, "{flags:?}");
    }
}

/// Forty live 256 KiB strings leave the 32 MiB heap's Old half about a
/// megabyte of room, and a tree of small strings then outgrows Young, so
/// every flip is a full collection. The Young survivors that do not fit
/// to-space are promoted past the accounted capacity into the reserve, and
/// the program finishes with the evaluator's output under `--gc-verify`.
///
/// How much a full collection keeps in Young depends on how much the
/// mutator allocated while it ran, so the Old bytes it copies vary by a few
/// hundred KiB from run to run: a run may stay below the capacity, and one
/// may (as before the reserve existed) need more than the whole half and
/// end with the out-of-memory error. Every run must be one of those
/// outcomes, and one of a few runs must finish through the reserve.
///
/// Linux only: the split is calibrated for its worker timing. A PE build of
/// the same fixture runs every flip as a full collection that keeps more of
/// the tree in Young and stays below the capacity (same output).
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn a_full_relocation_past_old_capacity_finishes_in_the_reserve() {
    let source = include_str!("reserve_spill.kl");
    let expected = evaluate("reserve_spill_eval", source);
    assert_eq!(
        expected,
        "10485830
1291040
"
    );
    let executable = build_32m("reserve_spill", &["--gc-verify", "--gc-log"], source);
    let mut outcomes = Vec::new();
    for _ in 0..10 {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(60)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        if run.status.code() == Some(1) {
            assert!(run.stdout.is_empty(), "{stderr}");
            assert!(
                stderr.contains(
                    "out of memory (--gc=generational live data exceeds an Old semispace)"
                ),
                "{stderr}"
            );
            outcomes.push(None);
            continue;
        }
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{stderr}");
        let stats = gc_stats(&stderr);
        assert!(stats["full_collections"] > 0, "{stats:?}");
        assert_eq!(stats["objects"], stats["published"], "{stats:?}");
        assert_eq!(stats["unmarked_copied"], 0, "{stats:?}");
        assert!(
            stats["reserve_used_max"] <= stats["reserve_bytes"],
            "{stats:?}"
        );
        assert_eq!(
            stats["reserve_phases"] > 0,
            stats["reserve_used_max"] > 0,
            "{stats:?}"
        );
        outcomes.push(Some(stats["reserve_used_max"]));
        if stats["reserve_phases"] > 0 {
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(
        outcomes
            .iter()
            .any(|used| used.is_some_and(|bytes| bytes > 0)),
        "{outcomes:?}"
    );
}
