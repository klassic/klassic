//! Step 1.6 (G09) on every direct target: an Old mark finishes within a
//! bounded number of Young cycles under continuing cross-generation writes.
use super::*;

/// Step 1.6: an Old mark finishes within a bounded number of Young cycles
/// while mutators keep storing fresh Young objects into a promoted shared
/// box. Three threads and the main mutator churn Young strings over a
/// 262,143-node Old tree, and a writer thread stores a new Young tree into
/// the shared box on every iteration. Without the backlog-sized stall quanta
/// (`old_assist.rs`) one Old mark spanned about 21 Young flips here.
#[test]
fn an_old_mark_finishes_under_continuing_cross_generation_writes() {
    let source = include_str!("../../docs/gc/repro/mark-young-overlap.kl");
    let expected = evaluate("old_mark_bound_eval", source);
    assert_eq!(expected, "786432000\n3342336\n42\n");
    let input = write_source("old_mark_bound", source);
    let executable = temp_path("old_mark_bound", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &["--gc-log-format=json", "--gc-verify"],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    // Whether an Old mark crosses a Young flip depends on how fast the
    // host marks: a fast runner can finish every mark between two flips.
    // Every run must keep the bound; at least one of up to `RUNS` must
    // show the overlap the bound is about.
    const RUNS: usize = 5;
    let mut overlapped = false;
    for _ in 0..RUNS {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(60)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        eprintln!("{gc:?}");
        assert!(gc["old_marks_completed"] > 0, "{gc:?}");
        // A host fast enough to finish every Old mark within the background
        // flips never needs the backlog-sized quanta; a mark that crossed a
        // fifth flip was overdue at the stall before it.
        if gc["old_mark_young_cycles_max"] >= 5 {
            assert!(gc["old_mark_overdue_assists"] > 0, "{gc:?}");
        }
        assert!(gc["old_mark_young_cycles_max"] <= 8, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        // Old marks ran across Young cycles and the writes were remembered.
        if gc["mark_young_overlaps"] > 0 && gc["remset_flipped"] > 0 {
            overlapped = true;
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(
        overlapped,
        "no Old mark crossed a Young flip in {RUNS} runs"
    );
}

/// Under `--gc-stress` every allocation is a Young flip. A stress flip gets
/// the same Old quantum and forced completion as an exhaustion flip, so an
/// Old mark still finishes within eight Young flips; before, it spanned
/// about 100,000 of them here.
#[test]
fn an_old_mark_finishes_within_eight_stress_flips() {
    let source = include_str!("old_mark_stress.kl");
    let expected = evaluate("old_mark_stress_eval", source);
    let input = write_source("old_mark_stress", source);
    let executable = temp_path("old_mark_stress", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(
        &["--gc-stress", "--gc-log-format=json"],
        &input,
        &executable,
    );
    let _ = fs::remove_file(input);
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    // Whether an Old mark starts depends on the worker's progress: every
    // run must keep the bound, and one of up to `RUNS` must complete one.
    const RUNS: usize = 5;
    let mut completed = false;
    for _ in 0..RUNS {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(120)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        assert!(gc["old_mark_young_cycles_max"] <= 8, "{gc:?}");
        if gc["old_marks_completed"] > 0 {
            completed = true;
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(completed, "no Old mark completed in {RUNS} runs");
}
