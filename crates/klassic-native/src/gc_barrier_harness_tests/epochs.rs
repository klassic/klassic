//! Step 2.6: remembered slots of a moving Old holder are remapped
//! (`production/remset_remap.rs`), and every 32-bit collector epoch
//! survives its wrap (`production/epoch_wrap.rs`).
use super::{H, Src, observe, run_configured, run_epoch_stressed};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
use crate::gc_codegen::production::test_support::{
    Counter, emit_advance_mark_epoch, emit_collection, emit_inbound_entry, emit_mark_epoch,
    emit_mark_word, emit_set_inbound_incarnation, emit_set_mark_epoch, emit_sweep_inbound,
};
use crate::portable_asm::PortableAsm;
use std::mem::size_of;

const PAGE: u64 = HEAP_PAGE_BYTES;
const HEADER: u64 = size_of::<ObjectHeader>() as u64;
const MAGIC: u64 = 0x4d41_4743;

fn collect(h: &mut H) {
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

/// The sparse-page layout of
/// `evacuates_an_old_page_and_reuses_it_after_healing_references`: SOURCE
/// (a 16-byte record) is the only live object of its Old page once the
/// filler's root is dropped. A marked cycle selects the page; the next
/// Young flip moves it. Before that flip SOURCE.0 is made the only
/// reference to a fresh Young record CHILD, so the previous remembered set
/// holds a slot inside the moving page.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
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
        if stressed != 0 {
            // Cross the remembered-set wrap (a forced full collection)
            // before the layout below depends on Young-only flips.
            h.gc_more(4);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        }
        h.report_counter("wraps_start", Counter::EpochWraps);
        h.alloc(2, 2 * PAGE - HEADER, HOLDER);
        h.root(HOLDER);
        // One page: two whole dead pages would form a dead run whose
        // retirement under the epoch stress would change the layout the
        // sparse selection below depends on.
        h.alloc(2, PAGE - HEADER, DEAD_HOLDER);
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
        collect(&mut h);
        h.report_counter("candidate", Counter::OldCandidatePage);
        h.report("source_old", |h| h.is_old(Src::Root(SOURCE)));
        h.alloc(2, 16, CHILD);
        h.set_scalar(Src::Raw(CHILD), 1, MAGIC);
        h.store(Src::Root(SOURCE), 0, Src::Raw(CHILD), true);
        h.report_counter("remapped_before", Counter::RemsetRemapped);
        h.report_counter("sparse_cycles_before", Counter::Collections);
        collect(&mut h);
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

    for stressed in [0, 1] {
        let output = if stressed == 0 {
            observe(run_configured(probe, 0, false, true, false))
        } else {
            observe(run_epoch_stressed(probe, 1, false, true))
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
        if stressed == 0 {
            assert_eq!(output.get("full"), 0, "{text}");
            assert_eq!(output.get("wraps"), 0, "{text}");
        } else {
            // The moved page's holder incarnation started at 2^32 - 1, so
            // its retirement wrapped it as well.
            assert!(output.get("wraps") > output.get("wraps_start"), "{text}");
        }
    }
}

/// Under `--gc-epoch-stress` every epoch starts just below its wrap. An
/// Old record keeps a Young record only through a remembered slot while
/// Old marks, Young marks and collections carry each epoch across its wrap:
/// the remembered set's wrap is a forced full collection, the mark epochs
/// and the liveness tag restart after clearing their tables, and the
/// relocation scan's frontiers are cleared.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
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
    assert!(output.get("full") >= 1, "{text}");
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

/// Step 8b, hole 4.2: advancing a mark epoch zeroes the next few bitmap
/// words whose tag is not the new epoch, keeps current ones, and the wrap
/// only restarts the epoch at 1.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn advancing_a_mark_epoch_sweeps_stale_bitmap_words() {
    const OLD_SPACE: usize = 2;
    const TOP: u64 = u32::MAX as u64;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.report("setup", |h| {
            emit_set_mark_epoch(h.g, OLD_SPACE, TOP - 1);
            emit_mark_word(h.g, OLD_SPACE, 0, Some((3 << 32) | 1));
            emit_mark_word(h.g, OLD_SPACE, 1, Some((TOP << 32) | 2));
            emit_mark_word(h.g, OLD_SPACE, 2, Some(5));
            emit_mark_word(h.g, OLD_SPACE, 6, Some((7 << 32) | 4));
            emit_advance_mark_epoch(h.g, OLD_SPACE);
            emit_mark_epoch(h.g, OLD_SPACE);
        });
        h.report("stale", |h| emit_mark_word(h.g, OLD_SPACE, 0, None));
        h.report("current", |h| emit_mark_word(h.g, OLD_SPACE, 1, None));
        h.report("untagged", |h| emit_mark_word(h.g, OLD_SPACE, 2, None));
        h.report("unvisited", |h| emit_mark_word(h.g, OLD_SPACE, 6, None));
        h.report_counter("wraps_before", Counter::EpochWraps);
        h.report("wrapped", |h| {
            emit_advance_mark_epoch(h.g, OLD_SPACE);
            emit_mark_epoch(h.g, OLD_SPACE);
        });
        h.report_counter("wraps_after", Counter::EpochWraps);
        h.report("swept_late", |h| emit_mark_word(h.g, OLD_SPACE, 6, None));
    }

    let output = observe(run_configured(probe, 0, false, false, false));
    let text = output.text();
    assert_eq!(output.get("setup"), TOP as i64, "{text}");
    assert_eq!(output.get("stale"), 0, "{text}");
    assert_eq!(output.get("current"), ((TOP << 32) | 2) as i64, "{text}");
    assert_eq!(output.get("untagged"), 5, "{text}");
    assert_eq!(output.get("unvisited"), (7 << 32) | 4, "{text}");
    assert_eq!(output.get("wrapped"), 1, "{text}");
    assert_eq!(
        output.get("wraps_after"),
        output.get("wraps_before") + 1,
        "{text}"
    );
    // The second advance visited words 4 to 7.
    assert_eq!(output.get("swept_late"), 0, "{text}");
}

/// A holder incarnation advance removes the next four inbound entries
/// whose holder page has moved on, so the incarnation's wrap needs no
/// pass over the rows (`epoch_wrap::sweep_inbound`).
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn advancing_a_holder_incarnation_sweeps_stale_inbound_entries() {
    const HOLDER: u64 = 3;
    const NOW: u64 = 9;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.report("setup", |h| {
            emit_set_inbound_incarnation(h.g, HOLDER, NOW);
            emit_inbound_entry(h.g, 0, 0, Some((HOLDER, NOW)));
            emit_inbound_entry(h.g, 0, 1, Some((HOLDER, NOW - 1)));
            emit_inbound_entry(h.g, 0, 3, Some((HOLDER, u32::MAX as u64)));
            emit_inbound_entry(h.g, 0, 5, Some((HOLDER, 0)));
            emit_sweep_inbound(h.g);
            h.g.mov_imm64(crate::portable_asm::Reg::V0, 0);
        });
        h.report("current", |h| emit_inbound_entry(h.g, 0, 0, None));
        h.report("stale", |h| emit_inbound_entry(h.g, 0, 1, None));
        h.report("empty", |h| emit_inbound_entry(h.g, 0, 2, None));
        h.report("before_wrap", |h| emit_inbound_entry(h.g, 0, 3, None));
        h.report("unvisited", |h| emit_inbound_entry(h.g, 0, 5, None));
        h.report_counter("swept_first", Counter::OldInboundSwept);
        h.report("second", |h| {
            emit_sweep_inbound(h.g);
            emit_inbound_entry(h.g, 0, 5, None);
        });
        h.report_counter("swept_second", Counter::OldInboundSwept);
    }

    let output = observe(run_configured(probe, 0, false, false, false));
    let text = output.text();
    assert_eq!(output.get("current") as u64 >> 32, NOW, "{text}");
    assert_eq!(output.get("stale"), 0, "{text}");
    assert_eq!(output.get("empty"), 0, "{text}");
    assert_eq!(output.get("before_wrap"), 0, "{text}");
    assert_ne!(output.get("unvisited"), 0, "{text}");
    assert_eq!(output.get("swept_first"), 2, "{text}");
    assert_eq!(output.get("second"), 0, "{text}");
    assert_eq!(output.get("swept_second"), 3, "{text}");
}
