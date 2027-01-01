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
}

#[test]
fn old_objects_held_only_by_young_boxes_survive_a_sparse_old_move() {
    let source = old_lane_source();
    let expected = evaluate("old_lane_eval", &source);
    let input = write_source("old_lane", &source);
    let executable = temp_path("old_lane", if cfg!(windows) { "exe" } else { "bin" });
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
    // Now and then threads are held up so that no page is worth moving: one run in a
    // hundred. Each run has to be right, and one of them has to move the strings.
    let mut moved = false;
    for _ in 0..5 {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        eprintln!("{gc:?}");
        assert_eq!(gc["full_collections"], 0, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        assert!(gc["old_boundary_objects"] > 0, "{gc:?}");
        moved = gc["old_sparse_cycles"] > 0 && gc["old_sparse_moved_objects"] >= 2;
        if moved {
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(moved, "no run moved a sparse page");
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
    let executable = temp_path("old_lane_extent", if cfg!(windows) { "exe" } else { "bin" });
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
    // On a busy machine the threads allocate so slowly that every Old mark can
    // finish before the next Young flip: 40 overlaps on an idle machine, 3 with
    // thirty of these programs at once. Such a run says nothing about the bound,
    // so run until marks and flips did overlap. Each run has to be correct.
    let mut overlapped = false;
    for _ in 0..5 {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(60)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        eprintln!("{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        assert_eq!(gc["shadow_roots_visited"], 0, "{gc:?}");
        assert_eq!(gc["mark_drains"], 0, "{gc:?}");
        assert!(gc["promoted_bytes"] > 0, "{gc:?}");
        assert!(gc["young_marks_completed"] > 0, "{gc:?}");
        // Only an Old-only move can invalidate a Young snapshot. Late
        // journal entries at a Young flip have to be traced before it.
        assert!(
            gc["young_marks_abandoned"] <= gc["old_only_collections"],
            "{gc:?}"
        );
        assert!(gc["old_marks_completed"] > 0, "{gc:?}");
        assert!(gc["remset_flipped"] > 0, "{gc:?}");
        // A host fast enough to finish every Old mark within the background
        // flips never needs the backlog-sized quanta; a mark that crossed a
        // fifth flip was overdue at the stall before it.
        if gc["old_mark_young_cycles_max"] >= 5 {
            assert!(gc["old_mark_overdue_assists"] > 0, "{gc:?}");
        }
        assert!(gc["old_mark_young_cycles_max"] <= 8, "{gc:?}");
        if gc["mark_young_overlaps"] > 0 {
            overlapped = true;
            break;
        }
    }
    let _ = fs::remove_file(executable);
    assert!(overlapped, "no Old mark ran across a Young flip");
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
    let executable = temp_path("old_lane_remap", if cfg!(windows) { "exe" } else { "bin" });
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
    // Mark timing can leave no sparse page worth moving, or move one
    // without the holder. Check correctness on every run and require a
    // move with a remapped slot in the same run.
    let remapped = (0..3).any(|_| {
        let run = run_built(&executable, &[], Some(std::time::Duration::from_secs(30)));
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let gc = json_gc_summary(&stderr);
        eprintln!("{gc:?}");
        assert_eq!(gc["full_collections"], 0, "{gc:?}");
        assert_eq!(gc["unmarked_copied"], 0, "{gc:?}");
        gc["old_sparse_cycles"] > 0 && gc["remset_remapped"] > 0
    });
    let _ = fs::remove_file(executable);
    assert!(remapped, "no remembered slot was on a page that moved");
}
