//! Step 2.6: remembered slots of a moving Old holder are remapped
//! (`production/remset_remap.rs`), and every 32-bit collector epoch
//! survives its wrap (`production/epoch_wrap.rs`).
use super::{H, Src, observe, run_configured, run_epoch_stressed};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_mark_epoch, emit_permute_young_slots,
    emit_reassigned_mark_page_wrap, emit_root_filter_byte, emit_scan_budget,
    emit_young_source_membership,
};
use crate::portable_asm::{PortableAsm, Reg as R};
use std::mem::size_of;

const PAGE: u64 = HEAP_PAGE_BYTES;
const HEADER: u64 = size_of::<ObjectHeader>() as u64;
const MAGIC: u64 = 0x4d41_4743;

fn collect(h: &mut H) {
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

#[test]
fn mark_epoch_wrap_clears_pages_by_domain_membership() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.report("wrapped", |h| emit_reassigned_mark_page_wrap(h.g));
    }
    let output = observe(run_configured(probe, 0, false, true, false));
    assert_eq!(output.get("wrapped"), 1, "{}", output.text());
}

#[test]
fn young_from_space_contains_only_bound_pages_of_the_evacuated_epoch() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        // Leave the tested source beyond the first pages of the half
        // so the fixture can revisit its granule without rebinding it.
        h.alloc(1, PAGE - HEADER, 2);
        h.alloc(1, PAGE - HEADER, 2);
        h.alloc(1, 16, 0);
        h.value(Src::Raw(0));
        h.keep(1);
        h.root(0);
        emit_collection(h.g, &h.l);
        h.report("source", |h| {
            h.value(Src::Raw(1));
            emit_young_source_membership(h.g);
        });
        h.report("source_filter", |h| {
            h.value(Src::Raw(1));
            emit_root_filter_byte(h.g);
        });
        h.report("unbound_filter", |h| {
            h.value(Src::Raw(1));
            h.g.add_reg_imm32(R::V0, (2 * PAGE) as i32);
            emit_root_filter_byte(h.g);
        });
        h.report("unbound", |h| {
            h.value(Src::Raw(1));
            h.g.add_reg_imm32(R::V0, PAGE as i32);
            emit_young_source_membership(h.g);
        });
        h.report("destination", |h| {
            h.value(Src::Root(0));
            emit_young_source_membership(h.g);
        });
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("retired", |h| {
            h.value(Src::Raw(1));
            emit_young_source_membership(h.g);
        });
        h.report("closed_filter", |h| {
            h.value(Src::Raw(1));
            emit_root_filter_byte(h.g);
        });
        h.pop_root();
        collect(&mut h);
        emit_collection(h.g, &h.l);
        h.report("reused_filter", |h| {
            h.value(Src::Raw(1));
            emit_root_filter_byte(h.g);
        });
        h.report("reused_source", |h| {
            h.value(Src::Raw(1));
            emit_young_source_membership(h.g);
        });
        h.settle();
    }

    let output = observe(run_configured(probe, 0, false, true, false));
    let text = output.text();
    assert_eq!(output.get("source"), 1, "{text}");
    assert_ne!(output.get("source_filter"), 0, "{text}");
    assert_eq!(output.get("unbound_filter"), 0, "{text}");
    assert_eq!(output.get("unbound"), 0, "{text}");
    assert_eq!(output.get("destination"), 0, "{text}");
    assert_eq!(output.get("retired"), 0, "{text}");
    assert_eq!(output.get("closed_filter"), 0, "{text}");
    assert_eq!(output.get("reused_filter"), 0, "{text}");
    assert_eq!(output.get("reused_source"), 0, "{text}");
}

#[test]
fn young_flip_can_bind_a_free_page_in_the_previous_physical_half() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, 0);
        h.report("source", |h| h.value(Src::Raw(0)));
        emit_collection(h.g, &h.l);
        h.alloc(1, 16, 1);
        h.report("destination", |h| h.value(Src::Raw(1)));
        h.settle();
    }

    let output = observe(run_configured(probe, 0, false, true, false));
    assert_eq!(
        output.get("destination") - output.get("source"),
        PAGE as i64,
        "{}",
        output.text()
    );
}

#[test]
fn noncontiguous_young_slots_are_scanned_and_reclaimed_by_physical_page() {
    fn probe(g: &mut NativeCodeGenerator, cross_halves: u64) {
        let mut h = H::begin(g);
        emit_permute_young_slots(h.g, cross_halves != 0);
        h.alloc(1, PAGE - HEADER, 0);
        h.set_scalar(Src::Raw(0), 0, MAGIC);
        h.root(0);
        h.alloc(2, 16, 1);
        h.set_scalar(Src::Raw(1), 1, MAGIC + 2);
        h.store(Src::Raw(1), 0, Src::Root(0), true);
        h.root(1);
        h.report("first", |h| h.value(Src::Root(0)));
        h.report("second", |h| h.value(Src::Root(1)));
        h.young_mark_start();
        h.drain_young();
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.worker_cheney);
        h.g.call_label(h.l.unlock);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        collect(&mut h);
        h.alloc(1, PAGE - HEADER, 2);
        h.report("cleared", |h| h.load(Src::Raw(2), 0));
        h.report("first_value", |h| h.deref_field(Src::Root(1), 0, 0));
        h.report("second_value", |h| h.load(Src::Root(1), 1));
        h.report_counter("unmarked", Counter::Unmarked);
    }

    let pages = crate::gc_codegen::production::HeapGeometry::default().pages;
    for (cross_halves, distance) in [(0, 4), (1, pages - 7)] {
        for discard in [false, true] {
            let output = observe(run_configured(probe, cross_halves, false, true, discard));
            let text = output.text();
            assert_eq!(
                output.get("first") - output.get("second"),
                (distance * PAGE) as i64,
                "{text}"
            );
            assert_eq!(output.get("cleared"), 0, "{text}");
            assert_eq!(output.get("first_value"), MAGIC as i64, "{text}");
            assert_eq!(output.get("second_value"), (MAGIC + 2) as i64, "{text}");
            assert_eq!(output.get("unmarked"), 0, "{text}");
        }
    }
}

/// The sparse-page layout of
/// `evacuates_an_old_page_and_reuses_it_after_healing_references`: SOURCE
/// (a 16-byte record) is the only live object of its Old page once the
/// filler's root is dropped. A marked cycle selects the page; the next
/// Young flip moves it. Before that flip SOURCE.0 is made the only
/// reference to a fresh Young record CHILD, so the previous remembered set
/// holds a slot inside the moving page.
#[test]
fn a_remembered_slot_in_a_moving_old_page_is_remapped_to_the_forwarded_holder() {
    const HOLDER: u32 = 4;
    const DEAD_HOLDER: u32 = 5;
    const SOURCE: u32 = 6;
    const FILLER: u32 = 7;
    const BOUNDARY: u32 = 8;
    const CHILD: u32 = 9;
    const BEFORE: u32 = 10;

    fn probe(g: &mut NativeCodeGenerator, stressed: u64) {
        let mut h = H::begin(g);
        if stressed == 1 {
            // Advance the other stressed epochs before this layout.
            h.gc_more(4);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        }
        h.report_counter("wraps_start", Counter::EpochWraps);
        h.alloc(2, 2 * PAGE - HEADER, HOLDER);
        h.root(HOLDER);
        h.alloc(2, 2 * PAGE - HEADER, DEAD_HOLDER);
        h.alloc(2, 16, SOURCE);
        h.root(SOURCE);
        h.store(Src::Root(HOLDER), 0, Src::Root(SOURCE), true);
        h.alloc(1, PAGE - 2 * HEADER - 16, FILLER);
        h.root(FILLER);
        collect(&mut h);
        collect(&mut h);
        h.pop_root();
        h.alloc(2, PAGE, BOUNDARY);
        h.root(BOUNDARY);
        h.value(Src::Root(SOURCE));
        h.keep(BEFORE);
        h.mark_start();
        h.drain_marks();
        if stressed == 2 {
            h.g.call_label(h.l.mark_finish);
            h.g.call_label(h.l.reclaim_all);
        } else {
            collect(&mut h);
        }
        h.report_counter("candidate", Counter::OldCandidatePage);
        h.report("source_old", |h| h.is_old(Src::Root(SOURCE)));
        h.alloc(2, 16, CHILD);
        h.set_scalar(Src::Raw(CHILD), 1, MAGIC);
        h.store(Src::Root(SOURCE), 0, Src::Raw(CHILD), true);
        h.report_counter("remapped_before", Counter::RemsetRemapped);
        h.report_counter("sparse_cycles_before", Counter::Collections);
        h.report_counter("remset_before", Counter::RemsetEpoch);
        if stressed == 2 {
            h.g.call_label(h.l.collect_old);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        } else {
            collect(&mut h);
        }
        h.report_counter("remset_after", Counter::RemsetEpoch);
        h.report_counter("old_only", Counter::OldOnlyCollections);
        h.report_counter("remapped", Counter::RemsetRemapped);
        h.report("before", |h| h.value(Src::Raw(BEFORE)));
        h.report("after", |h| h.value(Src::Root(SOURCE)));
        h.report("child_old", |h| h.field_is_old(Src::Root(SOURCE), 0));
        h.report("child", |h| h.deref_field(Src::Root(SOURCE), 0, 1));
        // Across further Young flips the edge lives on in the remembered
        // set at the holder's new address (or in Old, if promoted).
        h.gc_more(2);
        h.settle();
        h.report("child_later", |h| h.deref_field(Src::Root(SOURCE), 0, 1));
        h.report_counter("unmarked_copied", Counter::Unmarked);
        h.report_counter("full", Counter::FullCollections);
        h.report_counter("wraps", Counter::EpochWraps);
    }

    for stressed in [0, 1, 2] {
        let output = if stressed == 0 {
            observe(run_configured(probe, 0, false, true, false))
        } else {
            observe(run_epoch_stressed(probe, stressed, false, true))
        };
        let text = output.text();
        assert!(output.get("candidate") > 0, "{text}");
        assert_eq!(output.get("source_old"), 1, "{text}");
        assert!(
            output.get("remapped") > output.get("remapped_before"),
            "{text}"
        );
        assert_ne!(output.get("before"), output.get("after"), "{text}");
        assert_eq!(output.get("child"), MAGIC as i64, "{text}");
        assert_eq!(output.get("child_later"), MAGIC as i64, "{text}");
        assert_eq!(output.get("unmarked_copied"), 0, "{text}");
        assert_eq!(output.get("full"), 0, "{text}");
        if stressed == 0 {
            assert_eq!(output.get("wraps"), 0, "{text}");
        } else {
            // The moved page's holder incarnation started at 2^32 - 1, so
            // its retirement wrapped it as well.
            assert!(output.get("wraps") > output.get("wraps_start"), "{text}");
        }
        if stressed == 2 {
            assert_eq!(output.get("remset_before"), u32::MAX as i64, "{text}");
            assert_eq!(output.get("remset_after"), 1 << 32, "{text}");
            assert_eq!(output.get("old_only"), 1, "{text}");
        }
    }
}

/// Under `--gc-epoch-stress` every epoch starts just below its wrap. An
/// Old record keeps a Young record only through a remembered slot while
/// Old marks, Young marks and collections carry each epoch across its wrap:
/// the remembered set rotates normally, the mark epochs and the liveness
/// tag restart after clearing their tables, and the scan frontiers clear.
#[test]
fn colors_and_epochs_survive_wrap_harness() {
    const X: u32 = 0;
    const Y: u32 = 1;
    const U32_MAX: i64 = u32::MAX as i64;

    fn epochs(h: &mut H, suffix: &str) {
        h.report_counter(&format!("remset_{suffix}"), Counter::RemsetEpoch);
        h.report_counter(&format!("tag_{suffix}"), Counter::MarkTag);
        h.report_counter(&format!("scan_{suffix}"), Counter::YoungScanEpoch);
        for space in 0..4 {
            h.report(&format!("space{space}_{suffix}"), |h| {
                emit_mark_epoch(h.g, space)
            });
        }
    }

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        epochs(&mut h, "start");
        h.alloc(2, 16, X);
        h.root(X);
        h.gc_until(2);
        h.settle();
        h.alloc(2, 16, Y);
        h.set_scalar(Src::Raw(Y), 1, MAGIC);
        h.store(Src::Root(X), 0, Src::Raw(Y), true);
        h.repeat(4, |h| {
            h.mark_start();
            h.drain_marks();
            h.gc_more(1);
            h.settle();
            h.young_mark_start();
            h.drain_young();
            h.gc_more(1);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        });
        h.report("x_old", |h| h.is_old(Src::Root(X)));
        h.report("retained", |h| h.deref_field(Src::Root(X), 0, 1));
        epochs(&mut h, "end");
        h.report_counter("wraps", Counter::EpochWraps);
        h.report_counter("full", Counter::FullCollections);
        h.report_counter("unmarked_copied", Counter::Unmarked);
    }

    let output = observe(run_epoch_stressed(probe, 0, false, true));
    let text = output.text();
    assert_eq!(output.get("remset_start"), (1 << 32) - 3, "{text}");
    assert_eq!(output.get("tag_start"), U32_MAX - 2, "{text}");
    assert_eq!(output.get("scan_start"), ((1 << 32) - 3) << 32, "{text}");
    for space in 0..4 {
        assert_eq!(output.get(&format!("space{space}_start")), U32_MAX - 2);
    }
    assert_eq!(output.get("x_old"), 1, "{text}");
    assert_eq!(output.get("retained"), MAGIC as i64, "{text}");
    assert_eq!(output.get("unmarked_copied"), 0, "{text}");
    // Every counter crossed its wrap and restarted low.
    assert!(output.get("remset_end") > 1 << 32, "{text}");
    assert_eq!(output.get("full"), 0, "{text}");
    assert!(output.get("tag_end") < 16, "{text}");
    assert!(output.get("scan_end") < 16 << 32, "{text}");
    for space in 0..4 {
        assert!(
            output.get(&format!("space{space}_end")) < 16,
            "space {space}: {text}"
        );
    }
    // Remembered set, scan frontiers, the tag and four mark epochs.
    assert!(output.get("wraps") >= 7, "{text}");
}
