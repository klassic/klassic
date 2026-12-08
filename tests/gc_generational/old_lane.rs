//! Step 1.3 through an ordinary program: the Old lane no longer traces into
//! Young, so an Old string held only by Young boxes must be found by the
//! boundary walk over the Young pages of the snapshot. The main mutator
//! re-boxes the string on every iteration (the box never ages out of Young)
//! while a second mutator churns and the string's sparse Old page moves; an
//! indexed Old record holds a sibling string on the same page. The directed
//! case is the machine-code harness test
//! `an_old_object_reachable_only_from_young_survives_the_old_mark`.
use super::*;

#[test]
fn old_objects_held_only_by_young_boxes_survive_a_sparse_old_move() {
    use std::fmt::Write;

    let extra_fields = 16_385;
    let mut holder = String::from("enum OldHolder { case Wide(link: String");
    for field in 0..extra_fields {
        write!(holder, ", f{field}: Int").unwrap();
    }
    holder.push_str(") }\ndef hold(link: String): OldHolder = Wide(link");
    holder.push_str(&", 1".repeat(extra_fields));
    holder.push_str(")\ndef kept(holder: OldHolder): String = holder match { case Wide(link");
    holder.push_str(&", _".repeat(extra_fields));
    holder.push_str(") => link }");
    let source = include_str!("old_lane.kl.in")
        .replace("@HOLDER@", &holder)
        .replace("@SEED@", &"s".repeat(8192))
        .replace("@FILLER@", &"f".repeat(122548));
    let expected = evaluate("old_lane_eval", &source);
    let input = write_source("old_lane", &source);
    let executable = temp_path("old_lane", "bin");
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
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
    let gc = json_gc_summary(&stderr);
    eprintln!("{gc:?}");
    assert_eq!(gc["full_collections"], 0, "{gc:?}");
    assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
    assert!(gc["old_boundary_objects"] > 0, "{gc:?}");
    assert!(gc["old_sparse_cycles"] > 0, "{gc:?}");
    assert!(gc["old_sparse_moved_objects"] >= 2, "{gc:?}");
}

/// A 9 MiB string allocated directly in Old is reachable only through a
/// Young box that the churn loop rebuilds on every iteration, beside a
/// genuinely dead extent of the same size. Reclamation clears and reuses
/// only extents the Old mark did not reach, so a missed Young edge would
/// clear the boxed string (or hand its extent to the replacement).
#[test]
fn a_large_old_string_held_only_by_a_young_box_is_not_reclaimed() {
    let source = include_str!("old_lane_extent.kl");
    // The evaluator agrees but needs most of a minute on these strings.
    let expected = "150732800\n150732800\n9175040\ntrue\n9175040\ntrue\ntrue\n";
    let input = write_source("old_lane_extent", source);
    let executable = temp_path("old_lane_extent", "bin");
    let built = build(
        &[
            "--gc-log-format=json",
            "--gc-verify",
            "--gc-uncommit-delay-ms=0",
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
    let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
    let _ = fs::remove_file(executable);
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
    let gc = json_gc_summary(&stderr);
    eprintln!("{gc:?}");
    assert_eq!(gc["full_collections"], 0, "{gc:?}");
    assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
    assert!(gc["old_boundary_objects"] > 0, "{gc:?}");
    assert!(gc["old_reused_allocations"] > 0, "{gc:?}");
}
