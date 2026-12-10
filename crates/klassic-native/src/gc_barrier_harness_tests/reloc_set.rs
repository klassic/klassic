//! G04 / completion plan step 3.3: a multi-page Old relocation set,
//! observed on the real emitted runtime.
use super::{H, Src};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_full_collection, emit_scan_budget,
};
use crate::portable_asm::{PortableAsm, Reg as R};

const PAGE: u64 = HEAP_PAGE_BYTES;
const HEADER: u64 = size_of::<ObjectHeader>() as u64;
/// Odd, so the exit verifier reads it as a scalar, not a reference.
const SCALAR: u64 = 101;
const SOURCES: u32 = 3;
const HOLDER: u32 = 4;
const BOUNDARY: u32 = 5;
const FIRST_SOURCE: u32 = 6;
const FIRST_FILLER: u32 = 10;
const FIRST_REPLACEMENT: u32 = 14;

fn collect(h: &mut H) {
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

/// Three Old pages each hold one small live source and a dead filler; an
/// Old holder keeps the sources through one inbound slot per page. One
/// sparse phase must move all three, heal the slots through the pages'
/// rows, and then offer the cleared pages, in order, to page-sized RawBytes.
fn probe(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    // An integral two-page block aligns the sources' pages.
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        h.alloc(2, 16, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER + i);
        h.root(FIRST_FILLER + i);
    }
    collect(&mut h);
    collect(&mut h);
    for i in 0..SOURCES {
        h.store(Src::Root(HOLDER), i, Src::Root(FIRST_SOURCE + i), true);
    }
    // Only the holder keeps the sources now; the fillers die.
    for _ in 0..2 * SOURCES {
        h.pop_root();
    }
    h.alloc(2, PAGE, BOUNDARY);
    h.root(BOUNDARY);
    h.report("old_holder", |h| h.value(Src::Root(HOLDER)));
    for i in 0..SOURCES {
        h.report(&format!("before{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i)
        });
    }
    h.mark_start();
    h.drain_marks();
    collect(&mut h);
    h.report_counter("candidate", Counter::OldCandidatePage);
    // The next flip opens the set together with a Young relocation.
    emit_collection(h.g, &h.l);
    h.report_counter("limit_open", Counter::SparseLimit);
    h.settle();
    h.report_counter("limit_closed", Counter::SparseLimit);
    h.g.call_label(h.l.reclaim_all);
    h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
    h.report_counter("indexed", Counter::OldSparseIndexedCycles);
    h.report_counter("indexed_slots", Counter::OldSparseIndexedSlots);
    h.report_counter("free", Counter::OldSparseFree);
    h.report_counter("unmarked", Counter::Unmarked);
    for i in 0..SOURCES {
        h.report(&format!("after{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i)
        });
        h.report(&format!("value{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
    // Each cleared page takes one page-sized RawBytes, oldest first.
    for i in 0..SOURCES {
        h.alloc(1, PAGE - HEADER, FIRST_REPLACEMENT + i);
        h.root(FIRST_REPLACEMENT + i);
    }
    // The worker copier promotes the RawBytes into the cleared pages.
    collect(&mut h);
    emit_collection(h.g, &h.l);
    h.g.call_label(h.l.lock);
    emit_scan_budget(h.g, u64::MAX);
    h.g.call_label(h.l.worker_cheney);
    h.g.call_label(h.l.unlock);
    h.settle();
    h.report_counter("free_after", Counter::OldSparseFree);
    for i in 0..SOURCES {
        h.report(&format!("replacement{i}"), |h| {
            h.value(Src::Root(FIRST_REPLACEMENT + i))
        });
    }
    collect(&mut h);
    for i in 0..SOURCES {
        h.report(&format!("kept{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
    h.report_counter("full", Counter::FullCollections);
}

#[test]
fn three_old_pages_move_in_one_phase_and_are_reused() {
    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        let holder = output.get("old_holder");
        // The sources' pages follow the two-page holder.
        let page = |i: u32| holder - HEADER as i64 + ((2 + i as u64) * PAGE) as i64;
        assert_ne!(output.get("candidate"), 0, "{text}");
        for i in 0..SOURCES {
            assert_eq!(output.get(&format!("before{i}")), page(i) + HEADER as i64);
            assert_ne!(
                output.get(&format!("before{i}")),
                output.get(&format!("after{i}")),
                "{text}"
            );
            assert_eq!(
                output.get(&format!("value{i}")),
                SCALAR as i64 + 2 * i64::from(i)
            );
            assert_eq!(
                output.get(&format!("kept{i}")),
                SCALAR as i64 + 2 * i64::from(i)
            );
            assert_eq!(
                output.get(&format!("replacement{i}")),
                page(i) + HEADER as i64,
                "{text}"
            );
        }
        assert_ne!(output.get("limit_open"), 0, "{text}");
        assert_eq!(output.get("limit_closed"), 0, "{text}");
        assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
        // One phase indexed the three pages' rows: one slot each.
        assert_eq!(output.get("indexed"), 1, "{text}");
        assert_eq!(output.get("indexed_slots"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("free"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("free_after"), 0, "{text}");
        assert_eq!(output.get("unmarked"), 0, "{text}");
        assert_eq!(output.get("full"), 0, "{text}");
    }
}

const PIN_ROOT: u32 = 20;
const PINNED: u32 = 21;
const YOUNG: u32 = 22;
const PINNED_AGAIN: u32 = 23;

/// V0 = `pin_begin` of the RootCell in `slot` for `bytes` read bytes.
fn pin(h: &mut H, slot: u32, bytes: u64) {
    h.g.load_rbp_slot(R::V0, super::slot_offset(slot));
    h.g.mov_imm64(R::V1, bytes);
    h.g.call_label(h.l.pin_begin);
}

fn unpin(h: &mut H, slot: u32) {
    h.value(Src::Raw(slot));
    h.g.call_label(h.l.pin_end);
}

/// Step 4.3: as `probe`, but a scoped pin holds the middle source's page.
/// The sparse set opens without that page (the other two still move),
/// a Young object and a span across a page are not pinnable, and a full
/// flip leaves the pinned bytes alone until the pin ends: the half it
/// left stays dirty, and the next reclamation job zeroes it.
fn pinned_probe(g: &mut NativeCodeGenerator, full_after_unpin: u64) {
    let mut h = H::begin(g);
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        h.alloc(2, 16, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER + i);
        h.root(FIRST_FILLER + i);
    }
    collect(&mut h);
    collect(&mut h);
    for i in 0..SOURCES {
        h.store(Src::Root(HOLDER), i, Src::Root(FIRST_SOURCE + i), true);
    }
    for _ in 0..2 * SOURCES {
        h.pop_root();
    }
    h.alloc(2, PAGE, BOUNDARY);
    h.root(BOUNDARY);
    h.load_barriered(Src::Root(HOLDER), 1);
    h.keep(PIN_ROOT);
    h.root(PIN_ROOT);
    pin(&mut h, PIN_ROOT, 16);
    h.keep(PINNED);
    h.report("pinned", |h| h.value(Src::Raw(PINNED)));
    h.report("held", |h| h.value(Src::Imm(0)));
    h.report_counter("held_count", Counter::PinsHeld);
    // Not pinnable: a Young object, and a span across a page boundary.
    h.alloc(2, 16, YOUNG);
    h.root(YOUNG);
    h.report("young", |h| pin(h, YOUNG, 16));
    h.report("spanning", |h| pin(h, HOLDER, 2 * PAGE));
    for i in 0..SOURCES {
        h.report(&format!("before{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i)
        });
    }
    h.mark_start();
    h.drain_marks();
    collect(&mut h);
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
    h.report_counter("excluded", Counter::PinsExcluded);
    h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
    for i in 0..SOURCES {
        h.report(&format!("after{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i)
        });
    }
    unpin(&mut h, PINNED);
    h.report_counter("held_after", Counter::PinsHeld);
    // A full flip moves the pinned object; its old bytes stay until the
    // pin ends.
    pin(&mut h, PIN_ROOT, 16);
    h.keep(PINNED_AGAIN);
    h.report("pinned_again", |h| h.value(Src::Raw(PINNED_AGAIN)));
    emit_full_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
    h.report_counter("deferred", Counter::PinsDeferred);
    h.report_counter("dirty", Counter::PinsDirtyHalf);
    h.report("kept_bytes", |h| {
        h.value(Src::Raw(PINNED_AGAIN));
        h.g.load_ptr_disp32(R::V0, R::V0, 8);
    });
    h.report("moved", |h| {
        h.value(Src::Root(PIN_ROOT));
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Raw(PINNED_AGAIN));
        h.g.sub_reg_reg(R::V0, R::V1);
    });
    unpin(&mut h, PINNED_AGAIN);
    if full_after_unpin == 0 {
        collect(&mut h);
    } else {
        // The next flip is full and no job has zeroed the dirty half yet:
        // the allocation stall zeroes it before the stop.
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
    }
    h.report_counter("deferred_zeroed", Counter::PinsDeferredZeroed);
    h.report_counter("dirty_after", Counter::PinsDirtyHalf);
    h.report_counter("flip_zeroed", Counter::PinsFlipZeroed);
    h.report_counter("stall_steps", Counter::PinsStallSteps);
    if full_after_unpin == 0 {
        h.report("zeroed_bytes", |h| {
            h.value(Src::Raw(PINNED_AGAIN));
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
    h.report("value", |h| {
        h.value(Src::Root(PIN_ROOT));
        h.g.load_ptr_disp32(R::V0, R::V0, 8);
    });
    h.report_counter("taken", Counter::PinsTaken);
    h.report_counter("refused", Counter::PinsRefused);
    h.report_counter("held_end", Counter::PinsHeld);
    h.report_counter("held_end_second", Counter::PinsHeldSecond);
}

#[test]
fn a_pinned_page_is_not_selected_and_is_released_on_every_exit() {
    for full_after_unpin in [0, 1] {
        check_pinned(full_after_unpin);
    }
}

fn check_pinned(full_after_unpin: u64) {
    let output = super::observe(super::run_configured(
        pinned_probe,
        full_after_unpin,
        false,
        true,
        false,
    ));
    let text = output.text();
    assert_eq!(output.get("pinned"), output.get("before1"), "{text}");
    assert_eq!(output.get("held_count"), 1, "{text}");
    assert_eq!(output.get("young"), 0, "{text}");
    assert_eq!(output.get("spanning"), 0, "{text}");
    assert!(output.get("excluded") >= 1, "{text}");
    assert_eq!(output.get("after1"), output.get("before1"), "{text}");
    assert_ne!(output.get("after0"), output.get("before0"), "{text}");
    assert_ne!(output.get("after2"), output.get("before2"), "{text}");
    assert_eq!(output.get("held_after"), 0, "{text}");
    assert_eq!(output.get("pinned_again"), output.get("after1"), "{text}");
    assert_eq!(output.get("deferred"), 1, "{text}");
    assert_ne!(output.get("dirty"), 0, "{text}");
    assert_eq!(output.get("kept_bytes"), SCALAR as i64 + 2, "{text}");
    assert_ne!(output.get("moved"), 0, "{text}");
    assert_eq!(output.get("deferred_zeroed"), 1, "{text}");
    assert_eq!(output.get("dirty_after"), 0, "{text}");
    // No stop zeroes the dirty half.
    assert_eq!(output.get("flip_zeroed"), 0, "{text}");
    if full_after_unpin == 0 {
        assert_eq!(output.get("zeroed_bytes"), 0, "{text}");
        // A Young flip leaves the half to the reclamation job.
        assert_eq!(output.get("stall_steps"), 0, "{text}");
    } else {
        assert!(output.get("stall_steps") > 0, "{text}");
    }
    assert_eq!(output.get("value"), SCALAR as i64 + 2, "{text}");
    assert_eq!(output.get("taken"), 2, "{text}");
    assert_eq!(output.get("refused"), 2, "{text}");
    assert_eq!(output.get("held_end"), 0, "{text}");
    assert_eq!(output.get("held_end_second"), 0, "{text}");
}

const RACE_ROOT: u32 = 24;
const RACE_PINNED: u32 = 25;

/// Section 6 of the instructions: a pin requested just after selection.
/// As `probe`, but a RootCell also names the middle source, and the pin is
/// requested while the sparse set holding its page is open and before the
/// source has been copied. `pin_begin` reads the cell through the root load
/// barrier, which copies the object, so the pin counts the canonical
/// destination's page, never the selected source's.
fn pin_after_selection_probe(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        h.alloc(2, 16, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER + i);
        h.root(FIRST_FILLER + i);
    }
    collect(&mut h);
    collect(&mut h);
    for i in 0..SOURCES {
        h.store(Src::Root(HOLDER), i, Src::Root(FIRST_SOURCE + i), true);
    }
    for _ in 0..2 * SOURCES {
        h.pop_root();
    }
    h.alloc(2, PAGE, BOUNDARY);
    h.root(BOUNDARY);
    h.load_barriered(Src::Root(HOLDER), 1);
    h.keep(RACE_ROOT);
    h.root(RACE_ROOT);
    h.report("before", |h| h.load_barriered(Src::Root(HOLDER), 1));
    h.mark_start();
    h.drain_marks();
    collect(&mut h);
    // The next flip opens the set; the pin comes before any copy.
    emit_collection(h.g, &h.l);
    h.report_counter("limit_open", Counter::SparseLimit);
    pin(&mut h, RACE_ROOT, 16);
    h.keep(RACE_PINNED);
    h.report("pinned", |h| h.value(Src::Raw(RACE_PINNED)));
    h.report_counter("held", Counter::PinsHeld);
    h.report("pinned_value", |h| {
        h.value(Src::Raw(RACE_PINNED));
        h.g.load_ptr_disp32(R::V0, R::V0, 8);
    });
    h.settle();
    h.g.call_label(h.l.reclaim_all);
    h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
    h.report_counter("excluded", Counter::PinsExcluded);
    h.report("after", |h| h.load_barriered(Src::Root(HOLDER), 1));
    h.report("root_after", |h| h.value(Src::Root(RACE_ROOT)));
    unpin(&mut h, RACE_PINNED);
    h.report_counter("held_end", Counter::PinsHeld);
    h.report_counter("taken", Counter::PinsTaken);
    h.report_counter("refused", Counter::PinsRefused);
    h.report_counter("unmarked", Counter::Unmarked);
}

#[test]
fn a_pin_after_selection_holds_the_canonical_destination() {
    let output = super::observe(super::run_configured(
        pin_after_selection_probe,
        0,
        false,
        true,
        false,
    ));
    let text = output.text();
    assert_ne!(output.get("limit_open"), 0, "{text}");
    // The selected source was never handed out: the pin names the copy
    // that every later load returns.
    assert_ne!(output.get("pinned"), output.get("before"), "{text}");
    assert_eq!(output.get("pinned"), output.get("after"), "{text}");
    assert_eq!(output.get("pinned"), output.get("root_after"), "{text}");
    assert_eq!(output.get("pinned_value"), SCALAR as i64 + 2, "{text}");
    assert_eq!(output.get("held"), 1, "{text}");
    assert_eq!(output.get("taken"), 1, "{text}");
    assert_eq!(output.get("refused"), 0, "{text}");
    // The set was chosen before the pin: all three pages moved.
    assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
    assert_eq!(output.get("excluded"), 0, "{text}");
    assert_eq!(output.get("held_end"), 0, "{text}");
    assert_eq!(output.get("unmarked"), 0, "{text}");
}

const YOUNG_REF: u32 = 30;
const SOURCE_WORD: u32 = 31;

/// The three-page layout of `probe`, plus a Young record created after
/// the selecting flip whose field names the first source. At the flip
/// that opens the sparse set together with the Young relocation, the
/// record's to-space copy is claimed by the second worker's page claimer
/// (no collector lock), which must copy the source out of its page and
/// heal the field before the primary's pass runs.
fn claimer_probe(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        h.alloc(2, 16, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER + i);
        h.root(FIRST_FILLER + i);
    }
    collect(&mut h);
    collect(&mut h);
    for i in 0..SOURCES {
        h.store(Src::Root(HOLDER), i, Src::Root(FIRST_SOURCE + i), true);
    }
    for _ in 0..2 * SOURCES {
        h.pop_root();
    }
    h.alloc(2, PAGE, BOUNDARY);
    h.root(BOUNDARY);
    h.report("before", |h| h.load_barriered(Src::Root(HOLDER), 0));
    h.mark_start();
    h.drain_marks();
    collect(&mut h);
    h.report_counter("candidate", Counter::OldCandidatePage);
    h.alloc(2, 16, YOUNG_REF);
    h.root(YOUNG_REF);
    h.load_barriered(Src::Root(HOLDER), 0);
    h.g.store_rbp_slot(super::slot_offset(SOURCE_WORD), R::V0);
    h.store(Src::Root(YOUNG_REF), 0, Src::Raw(SOURCE_WORD), true);
    emit_collection(h.g, &h.l);
    h.report_counter("limit_open", Counter::SparseLimit);
    // The barrier copies the record into a to-space page it leaves
    // unscanned; the claimer then scans that page.
    h.value(Src::Root(YOUNG_REF));
    h.report("claimed", |h| h.g.call_label(h.l.page_help));
    h.report_counter("sparse_helps", Counter::SparsePageHelps);
    h.report("healed", |h| h.load_address(Src::Root(YOUNG_REF), 0));
    h.settle();
    h.g.call_label(h.l.reclaim_all);
    h.report("after", |h| h.load_barriered(Src::Root(HOLDER), 0));
    h.report("young_after", |h| h.load_barriered(Src::Root(YOUNG_REF), 0));
    h.report("value", |h| {
        h.load_barriered(Src::Root(YOUNG_REF), 0);
        h.g.load_ptr_disp32(R::V0, R::V0, 8);
    });
    h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
    h.report_counter("unmarked", Counter::Unmarked);
    h.report_counter("full", Counter::FullCollections);
}

#[test]
fn a_page_claimer_moves_sparse_sources_during_a_young_flip() {
    let output = super::observe(super::run_configured(claimer_probe, 0, false, true, false));
    let text = output.text();
    assert_ne!(output.get("candidate"), 0, "{text}");
    assert_ne!(output.get("limit_open"), 0, "{text}");
    assert_eq!(output.get("claimed"), 1, "{text}");
    assert_eq!(output.get("sparse_helps"), 1, "{text}");
    // The claimer healed the field to the source's copy outside its page.
    assert_ne!(output.get("healed"), output.get("before"), "{text}");
    assert_eq!(output.get("healed"), output.get("after"), "{text}");
    assert_eq!(output.get("young_after"), output.get("after"), "{text}");
    assert_eq!(output.get("value"), SCALAR as i64, "{text}");
    assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
    assert_eq!(output.get("unmarked"), 0, "{text}");
    assert_eq!(output.get("full"), 0, "{text}");
}
