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

/// Forty live 256 KiB strings leave the 32 MiB heap's Old half about one
/// and a half MiB of room below its capacity, and a balanced tree of small
/// strings then outgrows Young, so every flip is a full collection. The
/// Young survivors that do not fit to-space are promoted past the accounted
/// capacity into the reserve, and the program finishes with the
/// evaluator's output under `--gc-verify`.
///
/// How much a full collection keeps in Young depends on how many to-space
/// pages the mutator takes while the phase runs. Within one host that
/// varies by about a page from run to run, but between hosts it shifts by
/// more than the 384 KiB reserve: the tree that reaches the reserve on one
/// machine stays below the capacity on a slower CI runner, and a tree a
/// few hundred leaves larger needs more than the whole half and ends with
/// the honest out-of-memory error. The Old bytes grow with the tree, so the
/// test searches the fixture's tree size: a run below the capacity grows
/// the tree and an out-of-memory run shrinks it, by a doubling step until
/// both outcomes were seen and then to halfway between the latest of each.
/// Every run must be one of those outcomes, and the search must reach a
/// run that finishes through the reserve.
///
/// Linux only: the split is calibrated for its worker timing. A PE build of
/// the same fixture runs every flip as a full collection that keeps more of
/// the tree in Young and stays below the capacity (same output).
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn a_full_relocation_past_old_capacity_finishes_in_the_reserve() {
    const ATTEMPTS: usize = 40;
    const LEAVES: (u64, u64) = (8_000, 40_000);
    const MAX_STEP: u64 = 3_200;
    let source = include_str!("reserve_spill.kl");
    assert_eq!(
        evaluate("reserve_spill_eval", source),
        spill_output(SPILL_LEAVES)
    );
    let mut executables = std::collections::HashMap::new();
    let mut leaves = SPILL_LEAVES;
    // The latest tree sizes that stayed below the capacity and that ran
    // out of memory.
    let (mut below, mut above) = (None, None);
    let mut step = 400;
    let mut walk = Vec::new();
    let mut reached = None;
    for _ in 0..ATTEMPTS {
        let executable = executables.entry(leaves).or_insert_with(|| {
            build_32m(
                "reserve_spill",
                &["--gc-verify", "--gc-log"],
                &spill_source(source, leaves),
            )
        });
        let run = run_built(executable, &[], Some(std::time::Duration::from_secs(60)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        let used = if run.status.code() == Some(1) {
            // A worker can exhaust the reserve after the program has
            // printed its first result. Any emitted prefix must be correct.
            assert!(
                spill_output(leaves).as_bytes().starts_with(&run.stdout),
                "{leaves}: {:?}\n{stderr}",
                String::from_utf8_lossy(&run.stdout)
            );
            assert!(
                stderr.contains(
                    "out of memory (--gc=generational live data exceeds an Old semispace)"
                ),
                "{leaves}: {stderr}"
            );
            None
        } else {
            assert!(run.status.success(), "{leaves}: {stderr}");
            assert_eq!(
                String::from_utf8_lossy(&run.stdout),
                spill_output(leaves),
                "{leaves}: {stderr}"
            );
            let stats = gc_stats(&stderr);
            assert!(stats["full_collections"] > 0, "{leaves}: {stats:?}");
            assert_eq!(stats["objects"], stats["published"], "{leaves}: {stats:?}");
            assert_eq!(stats["unmarked_copied"], 0, "{leaves}: {stats:?}");
            assert!(
                stats["reserve_used_max"] <= stats["reserve_bytes"],
                "{leaves}: {stats:?}"
            );
            assert_eq!(
                stats["reserve_phases"] > 0,
                stats["reserve_used_max"] > 0,
                "{leaves}: {stats:?}"
            );
            Some(stats["reserve_used_max"])
        };
        walk.push((leaves, used));
        if used.is_some_and(|bytes| bytes > 0) {
            reached = Some(leaves);
            break;
        }
        // Below the capacity: grow the tree. Out of memory: shrink it.
        if used.is_some() {
            below = Some(leaves);
        } else {
            above = Some(leaves);
        }
        leaves = match (below, above) {
            (Some(below), Some(above)) => (below + above) / 2,
            (Some(below), None) => below + step,
            (None, Some(above)) => above.saturating_sub(step),
            (None, None) => unreachable!("every run is one of the outcomes"),
        }
        .clamp(LEAVES.0, LEAVES.1);
        step = (step * 2).min(MAX_STEP);
    }
    for executable in executables.values() {
        let _ = fs::remove_file(executable);
    }
    eprintln!("(leaves, reserve bytes used): {walk:?}");
    let leaves = reached.unwrap_or_else(|| panic!("(leaves, reserve bytes used): {walk:?}"));
    // The run through the reserve printed what the evaluator prints.
    if leaves != SPILL_LEAVES {
        assert_eq!(
            evaluate("reserve_spill_eval", &spill_source(source, leaves)),
            spill_output(leaves),
            "{walk:?}"
        );
    }
}

/// The tree size `reserve_spill.kl` declares.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
const SPILL_LEAVES: u64 = 15_300;

/// `reserve_spill.kl` with a tree of `leaves` leaves.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn spill_source(source: &str, leaves: u64) -> String {
    let line = format!("val leaves = {SPILL_LEAVES}\n");
    assert!(source.contains(&line), "the fixture declares {line}");
    source.replace(&line, &format!("val leaves = {leaves}\n"))
}

/// What `reserve_spill.kl` prints with a tree of `leaves` leaves: the
/// chain's forty 256 KiB strings with the suffixes 0 to 39, then the
/// leaves `"s#{lo}"` doubled four times.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn spill_output(leaves: u64) -> String {
    let digits = |n: u64| n.to_string().len() as u64;
    let chain: u64 = (0..40).map(|i| (256 << 10) + digits(i)).sum();
    let tree: u64 = (0..leaves).map(|lo| 16 * (1 + digits(lo))).sum();
    format!("{chain}\n{tree}\n")
}
