//! Step 1.3 through an ordinary program: the Old lane no longer traces into
//! Young, so an Old string held only by Young boxes must be found by the
//! boundary walk over the Young pages of the snapshot. The main mutator
//! re-boxes the string on every iteration (the box never ages out of Young)
//! while a second mutator churns and the string's sparse Old page moves; an
//! indexed Old record holds a sibling string on the same page. The directed
//! case is the machine-code harness test
//! `an_old_object_reachable_only_from_young_survives_the_old_mark`.
use super::*;

/// `old_lane.kl.in` with its wide Old holder record.
fn old_lane_source() -> String {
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
    include_str!("old_lane.kl.in")
        .replace("@HOLDER@", &holder)
        .replace("@SEED@", &"s".repeat(8192))
        .replace("@FILLER@", &"f".repeat(122548))
}

#[test]
fn old_objects_held_only_by_young_boxes_survive_a_sparse_old_move() {
    let source = old_lane_source();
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
    assert!(gc.contains_key("old_boundary_holds"), "{gc:?}");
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

/// Step 2.6: the same program, but the main mutator re-boxes on every
/// fifth iteration. The `holder` cell is promoted onto the sparse Old page
/// that moves, and between flips it holds the only reference to the
/// latest Young box, so the remembered set's previous half names a slot
/// inside the moving page when the relocation opens. The scan rewrites that
/// entry to the cell's copy (`remset_remap.rs`) instead of dropping it.
/// The directed case is the harness test
/// `a_remembered_slot_in_a_moving_old_page_is_remapped_to_the_forwarded_holder`.
#[test]
fn an_old_holder_on_a_moving_page_keeps_its_only_young_referent() {
    let source = old_lane_source().replace("i / 500 * 500", "i / 5 * 5");
    let expected = evaluate("old_lane_remap_eval", &source);
    let input = write_source("old_lane_remap", &source);
    let executable = temp_path("old_lane_remap", "bin");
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
    // Whether an Old mark selects the holder's page before the program
    // ends depends on thread timing (on a hosted runner one run in several
    // ended without a sparse move), so every run is checked and the move
    // and remap must happen in at least one of up to five.
    let mut remapped = false;
    for _ in 0..5 {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        assert_eq!(gc["full_collections"], 0, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        if gc["old_sparse_cycles"] > 0 && gc["remset_remapped"] > 0 {
            remapped = true;
            break;
        }
        eprintln!("no sparse move with a remapped slot: {gc:?}");
    }
    let _ = fs::remove_file(executable);
    assert!(remapped, "five runs without a remapped slot");
}

/// An Old mark is validated from a mutator: before, only from an
/// allocation's slow path, so one still tracing when the program went to
/// sleep stayed unvalidated (its dead extents unoffered) until the next
/// allocation. `sleep` now helps it first and, while it stays active,
/// sleeps in one-millisecond slices that validate it once the workers
/// drained it (`alloc::emit_idle_assist`). The fixture's Old marks take
/// tens of milliseconds and its sleeps 80.
#[test]
fn an_old_mark_active_at_sleep_is_validated_during_the_sleep() {
    let input = write_source("old_mark_sleep", include_str!("old_mark_sleep.kl"));
    let executable = temp_path("old_mark_sleep", if cfg!(windows) { "exe" } else { "bin" });
    let built = build(&["--gc-log", "--gc-verify"], &input, &executable);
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
    assert_eq!(String::from_utf8_lossy(&run.stdout), "0\n1638400\n");
    let gc = gc_stats(&stderr);
    assert!(gc["old_marks_completed"] > 0, "{gc:?}");
    assert!(gc["idle_old_finishes"] > 0, "{gc:?}");
    assert!(
        gc["idle_old_finishes"] <= gc["old_marks_completed"],
        "{gc:?}"
    );
}
