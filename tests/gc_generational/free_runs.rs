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
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(60)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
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
    assert!(stats["old_reuse_pointer_objects"] > 0, "{stats:?}");
    assert_eq!(stats["unmarked_copied"], 0, "{stats:?}");
    assert_eq!(stats["objects"], stats["published"], "{stats:?}");
}
