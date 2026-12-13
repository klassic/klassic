//! G11 / completion plan step 3.5: the relocation reserve, observed on the
//! real emitted runtime.
use super::{H, Src};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
use crate::gc_codegen::production::HeapGeometry;
use crate::gc_codegen::production::test_support::{Counter, emit_collection};
use crate::portable_asm::{PortableAsm, Reg as R};

const PAGE: u64 = HEAP_PAGE_BYTES;
const HEADER: u64 = size_of::<ObjectHeader>() as u64;
/// Odd, so the exit verifier reads it as a scalar, not a reference.
const SCALAR: u64 = 101;
const SOURCES: u32 = 3;
/// Each source is a pointer record this large; with its filler it fills
/// one integral Old page.
const SOURCE_BYTES: u64 = 4096;
/// How far below the Old capacity the ballast leaves the bump frontier:
/// more than the dead Young footprint of a flip, less than the set's copies.
const SLACK: u64 = 4096;
const HOLDER: u32 = 4;
const BALLAST: u32 = 5;
const FIRST_SOURCE: u32 = 6;
const FIRST_FILLER: u32 = 10;
const LATE: u32 = 14;
const SEPARATOR: u32 = 15;

fn collect(h: &mut H) {
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

/// Three sparse Old pages as in `reloc_set.rs`, then a live ballast fills
/// Old to `SLACK` bytes below its capacity. The flip that opens the set
/// still fits its promotion reservation, and the three copies end past the
/// capacity, inside the reserve. A later large allocation needs to trace
/// and reclaim the dropped ballast before it can fit.
fn probe(g: &mut NativeCodeGenerator, mode: u64) {
    let geometry = HeapGeometry::default();
    let separated = matches!(mode, 2 | 3);
    let mut h = H::begin(g);
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        if i == 1 && separated {
            h.alloc(1, PAGE - HEADER, SEPARATOR);
            h.root(SEPARATOR);
        }
        h.alloc(2, SOURCE_BYTES, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.alloc(1, PAGE - 2 * HEADER - SOURCE_BYTES, FIRST_FILLER + i);
        h.root(FIRST_FILLER + i);
    }
    collect(&mut h);
    collect(&mut h);
    for i in 0..SOURCES {
        h.store(Src::Root(HOLDER), i, Src::Root(FIRST_SOURCE + i), true);
    }
    if separated {
        h.store(Src::Root(HOLDER), SOURCES, Src::Root(SEPARATOR), true);
    }
    for _ in 0..2 * SOURCES + u32::from(separated) {
        h.pop_root();
    }
    // Holder (two pages) and three source pages precede the ballast.
    let used = (2 + u64::from(SOURCES) + u64::from(separated)) * PAGE;
    h.alloc(1, geometry.old_capacity() - used - HEADER - SLACK, BALLAST);
    h.root(BALLAST);
    h.report("ballast", |h| h.value(Src::Root(BALLAST)));
    h.mark_start();
    h.drain_marks();
    collect(&mut h);
    h.report_counter("candidate", Counter::OldCandidatePage);
    h.report_counter("phases_before", Counter::ReservePhases);
    if mode == 5 {
        h.alloc(2, 2 * SLACK, LATE);
        h.set_scalar(Src::Raw(LATE), 1, SCALAR);
        h.root(LATE);
        h.g.call_label(h.l.close_tlab);
        collect(&mut h);
        h.report_counter("old_only", Counter::OldOnlyCollections);
        h.report_counter("window_averted", Counter::OldWindowAverted);
        h.report_counter("full_after_promotion", Counter::FullCollections);
        h.report("young_value", |h| h.load(Src::Root(LATE), 1));
        return;
    }
    if (1..=3).contains(&mode) {
        let payload = if mode == 3 { 2 * PAGE - HEADER } else { PAGE };
        h.alloc(1, payload, LATE);
        h.root(LATE);
        h.report("cleared_payload", |h| h.load(Src::Root(LATE), 0));
        h.set_scalar(Src::Root(LATE), 0, SCALAR);
        h.report("late_payload", |h| h.load(Src::Root(LATE), 0));
        h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
        h.report_counter("free_extents", Counter::OldSparseFree);
        h.report_counter("full_after_large", Counter::FullCollections);
        return;
    }
    // The next flip opens the set together with a Young relocation.
    emit_collection(h.g, &h.l);
    h.report_counter("limit_open", Counter::SparseLimit);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
    h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
    h.report_counter("phases", Counter::ReservePhases);
    h.report_counter("used_max", Counter::ReserveUsedMax);
    h.report_counter("full_after_move", Counter::FullCollections);
    h.report_counter("unmarked", Counter::Unmarked);
    for i in 0..SOURCES {
        h.report(&format!("value{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
    if mode == 4 {
        // Old already extends into the reserve. The next Young flip
        // needs the evacuated run to meet its promotion bound.
        h.alloc(2, 16, LATE);
        h.set_scalar(Src::Raw(LATE), 1, SCALAR);
        h.root(LATE);
        for _ in 0..5 {
            collect(&mut h);
        }
        h.report_counter("window_averted", Counter::OldWindowAverted);
        h.report_counter("window_promoted", Counter::OldWindowPromoted);
        h.report_counter("full_after_promotion", Counter::FullCollections);
        h.report("promoted_value", |h| h.load(Src::Root(LATE), 1));
        return;
    }
    // Four pages exceed even the merged extent. The pressure trace can
    // reclaim the ballast without moving the live Old objects again.
    h.pop_root();
    h.alloc(1, 4 * PAGE, LATE);
    h.root(LATE);
    h.settle();
    h.report_counter("full_after_large", Counter::FullCollections);
    for i in 0..SOURCES {
        h.report(&format!("kept{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
}

#[test]
fn old_allocation_can_reuse_a_sparse_relocation_run_without_a_full_flip() {
    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 1, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("full_after_large"), 0, "{text}");
        assert_eq!(output.get("cleared_payload"), 0, "{text}");
        assert_eq!(output.get("late_payload"), SCALAR as i64, "{text}");
    }
}

#[test]
fn old_allocation_skips_a_sparse_run_that_is_too_small() {
    for discard in [false, true] {
        // A split leaves both runs in the pool. Consuming the exact fit
        // removes only the later run.
        for (mode, remaining) in [(2, 2), (3, 1)] {
            let output = super::observe(super::run_configured(probe, mode, false, true, discard));
            let text = output.text();
            assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
            assert_eq!(output.get("full_after_large"), 0, "{text}");
            assert_eq!(output.get("free_extents"), remaining, "{text}");
            assert_eq!(output.get("cleared_payload"), 0, "{text}");
            assert_eq!(output.get("late_payload"), SCALAR as i64, "{text}");
        }
    }
}

#[test]
fn young_promotion_reserves_a_run_evacuated_by_old_relocation() {
    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 4, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("full_after_promotion"), 0, "{text}");
        assert!(output.get("window_averted") > 0, "{text}");
        assert!(output.get("window_promoted") > 0, "{text}");
        assert_eq!(output.get("promoted_value"), SCALAR as i64, "{text}");
    }
}

#[test]
fn young_promotion_exhaustion_can_evacuate_old_first() {
    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 5, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("old_only"), 1, "{text}");
        assert_eq!(output.get("window_averted"), 1, "{text}");
        assert_eq!(output.get("full_after_promotion"), 0, "{text}");
        assert_eq!(output.get("young_value"), SCALAR as i64, "{text}");
    }
}

#[test]
fn young_promotion_exhaustion_can_trace_and_reclaim_old_first() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        let geometry = HeapGeometry::default();
        h.alloc(1, geometry.old_capacity() - HEADER - SLACK, BALLAST);
        h.alloc(2, 2 * SLACK, LATE);
        h.set_scalar(Src::Raw(LATE), 1, SCALAR);
        h.root(LATE);
        h.g.call_label(h.l.close_tlab);
        h.report_counter("marks_before", Counter::MarkCycles);
        collect(&mut h);
        h.report_counter("marks_after", Counter::MarkCycles);
        h.report_counter("full", Counter::FullCollections);
        h.report("value", |h| h.load(Src::Root(LATE), 1));
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("marks_before"), 0, "{text}");
        assert_eq!(output.get("marks_after"), 1, "{text}");
        assert_eq!(output.get("full"), 0, "{text}");
        assert_eq!(output.get("value"), SCALAR as i64, "{text}");
    }
}

#[test]
fn a_relocation_past_old_capacity_finishes_in_the_reserve() {
    let g = HeapGeometry::default();
    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        assert_ne!(output.get("candidate"), 0, "{text}");
        assert_eq!(output.get("phases_before"), 0, "{text}");
        assert_ne!(output.get("limit_open"), 0, "{text}");
        assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("phases"), 1, "{text}");
        // The three copies overrun the capacity by all but SLACK bytes.
        // Without the reserve the opening pause would have dropped them.
        let copies = i64::from(SOURCES) * (SOURCE_BYTES + HEADER) as i64;
        let used = output.get("used_max");
        assert_eq!(used, copies - SLACK as i64, "{text}");
        assert!(used <= g.reserve_bytes() as i64, "{text}");
        assert_eq!(output.get("full_after_move"), 0, "{text}");
        assert_eq!(output.get("unmarked"), 0, "{text}");
        assert_eq!(output.get("full_after_large"), 0, "{text}");
        for i in 0..SOURCES {
            let expected = SCALAR as i64 + 2 * i64::from(i);
            assert_eq!(output.get(&format!("value{i}")), expected, "{text}");
            assert_eq!(output.get(&format!("kept{i}")), expected, "{text}");
        }
    }
}

/// More distinct Old slots than the default remembered set holds, with
/// room for the slots a mutator buffers before it publishes them.
const REMEMBERED_SLOTS: u64 = (1 << 20) + 4096;
const WIDE: u32 = 4;
const YOUNG: u32 = 5;

/// An Old pointer record wider than the remembered set receives the same
/// Young record in every field through the real store barrier. No
/// allocation intervenes, so no flip can retire an entry.
fn remembered_overflow(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    h.alloc(2, REMEMBERED_SLOTS * 8, WIDE);
    h.root(WIDE);
    h.alloc(2, 16, YOUNG);
    h.set_scalar(Src::Raw(YOUNG), 1, SCALAR);
    h.root(YOUNG);
    h.report("stores", |h| h.g.mov_imm64(R::V0, REMEMBERED_SLOTS));
    h.repeat(REMEMBERED_SLOTS, |h| {
        h.value(Src::Root(YOUNG));
        h.g.mov_reg_reg(R::V6, R::V0);
        h.value(Src::Root(WIDE));
        // Field `count - 1` of the countdown in the loop slot.
        h.g.load_rbp_slot(R::V1, super::slot_offset(super::LOOP_SLOT));
        h.g.shl_reg_imm8(R::V1, 3);
        h.g.add_reg_reg(R::V0, R::V1);
        h.g.sub_reg_imm8(R::V0, 8);
        h.g.mov_reg_reg(R::V7, R::V0);
        h.g.call_label(h.l.field_store);
    });
    h.report("survived", |h| h.g.mov_imm64(R::V0, 1));
}

#[test]
fn a_full_remembered_set_is_an_honest_metadata_oom() {
    let output = super::run_configured(remembered_overflow, 0, false, false, false);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stdout}\n{stderr}");
    assert!(stdout.contains("stores="), "{stdout}");
    assert!(!stdout.contains("survived="), "{stdout}");
    assert!(
        stderr.contains(
            "out of memory (--gc=generational remembered set is full: too many Old slots refer to Young objects)"
        ),
        "{stderr}"
    );
}
