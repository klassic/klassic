//! Step 3.4: free Old runs serve every object kind. Dead large strings
//! leave cleared extents in Old; the worker promotes surviving pointer
//! records into them (scanned from the phase's list, `old_holes.rs`) and
//! later large strings reuse them, so a 32 MiB heap absorbs many times its
//! size in large allocations without a full collection per cycle.
use super::*;

#[test]
fn large_object_churn_reuses_runs_below_max() {
    let source = include_str!("large_object_churn.kl");
    let expected = evaluate("large_object_churn_eval", source);
    assert_eq!(expected, "269849760\n0\n");
    let input = write_source("large_object_churn", source);
    let executable = temp_path(
        "large_object_churn",
        if cfg!(windows) { "exe" } else { "bin" },
    );
    let built = build(
        &[
            "--gc=generational",
            "--gc-hard-max=33554432",
            "--gc-verify",
            "--gc-log",
        ],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    // Only the GC worker copies into a reused run (`old_holes.rs`). On a
    // contended arm64 macOS runner the worker can be starved for a whole
    // run, leaving the mutator to do nearly every copy through its stall
    // steps (observed: 7442 mutator copies, 236 worker copies, no hole
    // promotion). An emulation that schedules the worker gives the same
    // pointer reuse with and without RootCell temporaries, so on macOS one
    // of three runs must show it; elsewhere the only run must.
    let attempts = if cfg!(target_os = "macos") { 3 } else { 1 };
    let mut runs = Vec::new();
    for _ in 0..attempts {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(60)));
        let stderr = String::from_utf8_lossy(&run.stderr).into_owned();
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{stderr}");
        let stats = gc_stats(&stderr);
        // About 150 MiB of large strings went through a 12 MiB Old half.
        assert!(stats["allocated_bytes"] > 8 * (32 << 20), "{stats:?}");
        assert!(stats["collections"] >= 8, "{stats:?}");
        assert!(
            stats["full_collections"] * 4 <= stats["collections"],
            "{stats:?}"
        );
        assert!(stats["old_reused_allocations"] > 0, "{stats:?}");
        assert_eq!(stats["unmarked_copied"], 0, "{stats:?}");
        assert_eq!(stats["objects"], stats["published"], "{stats:?}");
        let reused_pointers = stats["old_reuse_pointer_objects"] > 0;
        runs.push(stats);
        if reused_pointers {
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(
        runs.iter()
            .any(|stats| stats["old_reuse_pointer_objects"] > 0),
        "{runs:?}"
    );
}
