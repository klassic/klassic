//! G04 / completion plan step 3.3: a multi-page Old relocation set,
//! observed on the real emitted runtime.
use super::{H, Src};
use crate::X64Runtime;
use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_has_object_start, emit_object_identity, emit_old_pin_count,
    emit_scan_budget,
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

const PLAIN: u64 = 0;
const PIN_BEFORE_WALK: u64 = 1;
const PIN_BEFORE_OPEN: u64 = 2;
const WALK_TWICE: u64 = 3;

fn collect(h: &mut H) {
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

/// Three Old pages each hold one small live source and a dead filler; an
/// Old holder keeps the sources through one inbound slot per page. One
/// sparse phase must move all three, heal the slots through the pages'
/// rows, and then offer the cleared pages, in order, to page-sized RawBytes.
/// The modes pin a page before the walk or before the set opens, or let a
/// Young flip adopt a mark that was finished, and walked, on its own.
fn probe(g: &mut X64Runtime, mode: u64) {
    let mut h = H::begin(g);
    // An integral two-page block aligns the sources' pages.
    h.alloc(2, 2 * PAGE - HEADER, HOLDER);
    h.root(HOLDER);
    for i in 0..SOURCES {
        h.alloc(2, 16, FIRST_SOURCE + i);
        h.set_scalar(Src::Raw(FIRST_SOURCE + i), 1, SCALAR + 2 * u64::from(i));
        h.root(FIRST_SOURCE + i);
        h.report(&format!("young_id{i}"), |h| {
            h.value(Src::Root(FIRST_SOURCE + i));
            emit_object_identity(h.g);
        });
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
        h.report(&format!("old_id{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            emit_object_identity(h.g);
        });
    }
    if mode == PIN_BEFORE_WALK {
        h.load_barriered(Src::Root(HOLDER), 0);
        emit_old_pin_count(h.g, 1);
    }
    h.mark_start();
    h.drain_marks();
    if mode == WALK_TWICE {
        h.g.call_label(h.l.mark_finish);
        h.g.call_label(h.l.reclaim_all);
        h.report_counter("walked", Counter::OldCandidatePage);
    }
    collect(&mut h);
    h.report_counter("candidate", Counter::OldCandidatePage);
    if mode == PIN_BEFORE_OPEN {
        h.load_barriered(Src::Root(HOLDER), 0);
        emit_old_pin_count(h.g, 1);
    }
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
        h.report(&format!("moved_id{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            emit_object_identity(h.g);
        });
        h.report(&format!("value{i}"), |h| {
            h.load_barriered(Src::Root(HOLDER), i);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
    }
    if matches!(mode, PIN_BEFORE_WALK | PIN_BEFORE_OPEN) {
        h.load_barriered(Src::Root(HOLDER), 0);
        emit_old_pin_count(h.g, 0);
        return;
    }
    // The merged extent takes one page-sized RawBytes at a time from
    // its high end.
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
        h.report(&format!("replacement_id{i}"), |h| {
            h.value(Src::Root(FIRST_REPLACEMENT + i));
            emit_object_identity(h.g);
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
fn sparse_relocation_excludes_old_pages_pinned_before_walk_or_open() {
    for mode in [PIN_BEFORE_WALK, PIN_BEFORE_OPEN] {
        let output = super::run(probe, mode, false);
        let text = output.text();
        assert_eq!(output.get("before0"), output.get("after0"), "{text}");
        assert_eq!(output.get("value0"), SCALAR as i64, "{text}");
        assert_ne!(output.get("before1"), output.get("after1"), "{text}");
        assert_ne!(output.get("before2"), output.get("after2"), "{text}");
        assert_eq!(output.get("moved_max"), 2, "{text}");
    }
}

#[test]
fn three_old_pages_move_in_one_phase_and_are_reused() {
    for (mode, discard) in [
        (PLAIN, false),
        (PLAIN, true),
        (WALK_TWICE, false),
        (WALK_TWICE, true),
    ] {
        let output = super::observe(super::run_configured(probe, mode, false, true, discard));
        let text = output.text();
        if mode == WALK_TWICE {
            assert_ne!(output.get("walked"), 0, "{text}");
        }
        let holder = output.get("old_holder");
        // The sources' pages follow the two-page holder.
        let page = |i: u32| holder - HEADER as i64 + ((2 + i as u64) * PAGE) as i64;
        assert_ne!(output.get("candidate"), 0, "{text}");
        for i in 0..SOURCES {
            let identity = output.get(&format!("young_id{i}"));
            assert!(identity > 0, "{text}");
            assert_eq!(output.get(&format!("old_id{i}")), identity, "{text}");
            assert_eq!(output.get(&format!("moved_id{i}")), identity, "{text}");
            assert_ne!(
                output.get(&format!("replacement_id{i}")),
                identity,
                "{text}"
            );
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
                page(SOURCES - 1 - i) + HEADER as i64,
                "{text}"
            );
        }
        assert_ne!(output.get("limit_open"), 0, "{text}");
        assert_eq!(output.get("limit_closed"), 0, "{text}");
        assert_eq!(output.get("moved_max"), i64::from(SOURCES), "{text}");
        // One phase indexed the three pages' rows: one slot each.
        assert_eq!(output.get("indexed"), 1, "{text}");
        assert_eq!(output.get("indexed_slots"), i64::from(SOURCES), "{text}");
        assert_eq!(output.get("free"), 1, "{text}");
        assert_eq!(output.get("free_after"), 0, "{text}");
        assert_eq!(output.get("unmarked"), 0, "{text}");
        assert_eq!(output.get("full"), 0, "{text}");
    }
}

#[test]
fn thirty_two_old_pages_can_move_in_one_phase() {
    const PAGES: u32 = 32;

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 2 * PAGE - HEADER, HOLDER);
        h.root(HOLDER);
        for i in 0..PAGES {
            h.alloc(2, 16, FIRST_SOURCE);
            h.set_scalar(Src::Raw(FIRST_SOURCE), 1, SCALAR + 2 * u64::from(i));
            h.store(Src::Root(HOLDER), 2 * i, Src::Raw(FIRST_SOURCE), true);
            h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER);
            h.store(Src::Root(HOLDER), 2 * i + 1, Src::Raw(FIRST_FILLER), true);
        }
        collect(&mut h);
        collect(&mut h);
        for i in 0..PAGES {
            h.store(Src::Root(HOLDER), 2 * i + 1, Src::Null, true);
        }
        h.alloc(2, PAGE, BOUNDARY);
        h.root(BOUNDARY);
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        collect(&mut h);
        h.report_counter("moved", Counter::OldSparsePagesMovedMax);
        h.report_counter("full", Counter::FullCollections);
        h.report_counter("unmarked", Counter::Unmarked);
        for i in 0..PAGES {
            h.report(&format!("value{i}"), |h| {
                h.load_barriered(Src::Root(HOLDER), 2 * i);
                h.g.load_ptr_disp32(R::V0, R::V0, 8);
            });
        }
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("moved"), i64::from(PAGES), "{text}");
        assert_eq!(output.get("unmarked"), 0, "{text}");
        assert_eq!(output.get("full"), 0, "{text}");
        for i in 0..PAGES {
            assert_eq!(
                output.get(&format!("value{i}")),
                (SCALAR + 2 * u64::from(i)) as i64
            );
        }
    }
}

/// The header of free storage that a sparse move left is not published as
/// an object start: a run of dead pages in front of it must end there, also
/// when a small object lives at the end of the same page. A start published
/// inside such storage would outlive it, and a later move would take the
/// middle of an object for the first object of a page.
#[test]
fn a_dead_run_stops_before_free_storage_with_a_live_object_behind_it() {
    const DEAD_PAGES: u32 = 4;
    const DEAD_FIELD: u32 = 16;
    const SMALL: u32 = 14;

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 2 * PAGE - HEADER, HOLDER);
        h.root(HOLDER);
        for i in 0..=DEAD_PAGES {
            h.alloc(2, 16, FIRST_SOURCE);
            h.set_scalar(Src::Raw(FIRST_SOURCE), 1, SCALAR);
            let field = DEAD_FIELD + 2 * i;
            h.store(Src::Root(HOLDER), field, Src::Raw(FIRST_SOURCE), true);
            h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER);
            h.store(Src::Root(HOLDER), field + 1, Src::Raw(FIRST_FILLER), true);
        }
        collect(&mut h);
        collect(&mut h);
        // The last page is nearly empty: it moves and becomes free storage.
        let last = DEAD_FIELD + 2 * DEAD_PAGES;
        h.store(Src::Root(HOLDER), last + 1, Src::Null, true);
        h.alloc(2, PAGE, BOUNDARY);
        h.root(BOUNDARY);
        h.report("page", |h| h.load_barriered(Src::Root(HOLDER), last));
        h.load_barriered(Src::Root(HOLDER), last);
        h.keep(FIRST_FILLER);
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        collect(&mut h);
        h.report_counter("moved", Counter::OldSparsePagesMovedMax);
        h.report_counter("free", Counter::OldSparseFree);
        // The worker promotes a small object to the end of that storage.
        h.alloc(2, 16, SMALL);
        h.set_scalar(Src::Raw(SMALL), 1, SCALAR);
        h.root(SMALL);
        collect(&mut h);
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.worker_cheney);
        h.g.call_label(h.l.unlock);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("small", |h| h.value(Src::Root(SMALL)));
        // Now the pages in front of it die, and a mark finds them.
        for field in DEAD_FIELD..last {
            h.store(Src::Root(HOLDER), field, Src::Null, true);
        }
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        h.report("published", |h| {
            h.g.load_rbp_slot(R::V0, super::slot_offset(FIRST_FILLER));
            emit_has_object_start(h.g);
        });
        h.report("small_published", |h| {
            h.value(Src::Root(SMALL));
            emit_has_object_start(h.g);
        });
        h.report_counter("full", Counter::FullCollections);
    }

    let output = super::observe(super::run_configured(probe, 0, false, true, false));
    let text = output.text();
    assert_eq!(output.get("moved"), 1, "{text}");
    assert_eq!(output.get("free"), 1, "{text}");
    let distance = output.get("small") - output.get("page");
    assert!(distance > 0 && distance < PAGE as i64, "{text}");
    assert_eq!(output.get("full"), 0, "{text}");
    assert_eq!(output.get("small_published"), 1, "{text}");
    assert_eq!(output.get("published"), 0, "{text}");
}

/// Two moves free neighbouring pages, one object fills both, and dies
/// together with the pages in front of it. The second move's page list still
/// names the page in the middle of that object: the run of dead pages must
/// take in the whole object, not end inside it.
#[test]
fn a_dead_run_takes_in_an_object_over_pages_that_a_move_left() {
    const DEAD_PAGES: u32 = 3;
    const MOVED_PAGES: u32 = 2;
    const FIELD: u32 = 16;
    const LARGE: u32 = 14;

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 2 * PAGE - HEADER, HOLDER);
        h.root(HOLDER);
        for i in 0..DEAD_PAGES + MOVED_PAGES {
            h.alloc(2, 16, FIRST_SOURCE);
            h.set_scalar(Src::Raw(FIRST_SOURCE), 1, SCALAR);
            let field = FIELD + 2 * i;
            h.store(Src::Root(HOLDER), field, Src::Raw(FIRST_SOURCE), true);
            h.alloc(1, PAGE - 2 * HEADER - 16, FIRST_FILLER);
            h.store(Src::Root(HOLDER), field + 1, Src::Raw(FIRST_FILLER), true);
        }
        collect(&mut h);
        collect(&mut h);
        h.alloc(2, PAGE, BOUNDARY);
        h.root(BOUNDARY);
        let first = FIELD + 2 * DEAD_PAGES;
        h.report("page", |h| h.load_barriered(Src::Root(HOLDER), first));
        for i in 0..MOVED_PAGES {
            h.store(Src::Root(HOLDER), first + 2 * i + 1, Src::Null, true);
            h.mark_start();
            h.drain_marks();
            collect(&mut h);
            collect(&mut h);
            h.report_counter(&format!("free{i}"), Counter::OldSparseFree);
        }
        h.alloc(2, 2 * PAGE - HEADER, LARGE);
        h.root(LARGE);
        h.report("large", |h| h.value(Src::Root(LARGE)));
        h.report_counter("free", Counter::OldSparseFree);
        h.pop_root();
        for field in FIELD..first {
            h.store(Src::Root(HOLDER), field, Src::Null, true);
        }
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        h.report_counter("run_bytes", Counter::OldRunBytes);
        h.report_counter("moved_max", Counter::OldSparsePagesMovedMax);
        h.report_counter("full", Counter::FullCollections);
    }

    let output = super::observe(super::run_configured(probe, 0, false, true, false));
    let text = output.text();
    assert_eq!(output.get("free0"), 1, "{text}");
    assert_eq!(output.get("free1"), 1, "{text}");
    assert_eq!(output.get("moved_max"), 1, "{text}");
    assert_eq!(output.get("large"), output.get("page"), "{text}");
    assert_eq!(output.get("free"), 0, "{text}");
    assert_eq!(output.get("full"), 0, "{text}");
    assert_eq!(
        output.get("run_bytes"),
        (u64::from(DEAD_PAGES + MOVED_PAGES) * PAGE) as i64,
        "{text}"
    );
}
