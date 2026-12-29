//! G06/G03: the SATB pre-barrier in `field_store`, observed on the real
//! emitted runtime.
use super::{H, Src, run};
use crate::X64Runtime;
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::gc_codegen::production::ObjectHeader;
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_corrupt_old_candidate_start, emit_finish_with_mark_lease,
    emit_full_collection, emit_mark_finish_sample, emit_mark_validation, emit_marked,
    emit_old_candidate_start, emit_old_mark_page_bytes, emit_old_mark_span_end, emit_old_pin_count,
    emit_scan_budget,
};
use crate::portable_asm::PortableAsm;

const A: u32 = 0;
const B: u32 = 1;
const C: u32 = 2;
const B_AGAIN: u32 = 3;
const MAGIC_B: u64 = 0x1b1b;

#[test]
fn old_reclamation_does_not_reuse_an_extent_with_a_pinned_header_page() {
    const BYTES: u64 = HEAP_PAGE_BYTES * 2 + 64;
    fn probe(g: &mut X64Runtime, pins: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.value(Src::Raw(A));
        emit_old_pin_count(h.g, pins);
        h.alloc(1, BYTES, B);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.alloc(1, BYTES, C);
        h.report("pinned_address", |h| h.value(Src::Raw(A)));
        h.report("new_address", |h| h.value(Src::Raw(C)));
        h.report("pinned_payload", |h| h.load(Src::Raw(A), 0));
        h.report_counter("full", Counter::FullCollections);
    }
    let unpinned = run(probe, 0, false);
    assert_eq!(unpinned.get("pinned_address"), unpinned.get("new_address"));
    assert_eq!(unpinned.get("pinned_payload"), 0);

    let output = run(probe, 1, false);
    assert_ne!(output.get("pinned_address"), output.get("new_address"));
    assert_eq!(output.get("pinned_payload"), MAGIC_B as i64);
    assert_eq!(output.get("full"), 0);
}

#[test]
fn independent_old_mark_prepares_reusable_extents_with_physical_discard() {
    const BYTES: u64 = HEAP_PAGE_BYTES * 2 + 64;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, A);
        h.alloc(1, BYTES, B);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        h.g.call_label(h.l.mark_finish);
        h.g.call_label(h.l.reclaim_all);
        h.alloc(1, BYTES, C);
        h.report("dead", |h| h.value(Src::Raw(A)));
        h.report("reused", |h| h.value(Src::Raw(C)));
        h.report_counter("young_collections", Counter::Collections);
    }
    let output = super::run_with_discard(probe);
    assert_eq!(output.get("reused"), output.get("dead"));
    assert_eq!(output.get("young_collections"), 0);
}

#[test]
fn a_large_raw_allocation_reuses_a_cleared_old_extent_without_reviving_its_weak_handle() {
    use crate::portable_asm::Reg as R;

    const BYTES: u64 = HEAP_PAGE_BYTES * 2 + 64;
    const HANDLE: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, A);
        h.set_scalar(Src::Raw(A), 0, 99);
        h.set_scalar(Src::Raw(A), (BYTES / 8 - 1) as u32, 77);
        h.report("dead_address", |h| h.value(Src::Raw(A)));
        h.weak_new(Src::Raw(A));
        h.keep(HANDLE);
        h.alloc(1, BYTES, B);
        h.set_scalar(Src::Raw(B), 0, 42);
        h.root(B);
        for _ in 0..2 {
            h.mark_start();
            h.drain_marks();
            emit_collection(h.g, &h.l);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        }
        h.alloc(1, BYTES, C);
        h.report("reused_address", |h| h.value(Src::Raw(C)));
        for (name, object, word) in [
            ("first_word", Src::Raw(C), 0),
            ("last_word", Src::Raw(C), (BYTES / 8 - 1) as i32),
            ("live_word", Src::Root(B), 0),
        ] {
            h.report(name, |h| {
                h.value(object);
                h.g.load_ptr(R::V0, R::V0, word * 8);
            });
        }
        h.report("dead_weak", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        h.report_counter("full", Counter::FullCollections);
        // C is now dead and makes the same address eligible once more.
        // A Full flip must empty that pool before this size is requested.
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.alloc(1, BYTES, C);
        h.report("post_full_address", |h| h.value(Src::Raw(C)));
        h.report_counter("after_full", Counter::FullCollections);
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("reused_address"), output.get("dead_address"));
    assert_eq!(output.get("first_word"), 0);
    assert_eq!(output.get("last_word"), 0);
    assert_eq!(output.get("live_word"), 42);
    assert_eq!(output.get("dead_weak"), 0);
    assert_eq!(output.get("full"), 0);
    assert_eq!(output.get("after_full"), 1);
    assert_ne!(output.get("post_full_address"), output.get("dead_address"));
}

#[test]
fn low_promotion_headroom_starts_at_most_one_extra_old_mark_per_interval() {
    use crate::gc_codegen::production::test_support::emit_low_headroom_pressure_probe;

    fn probe(g: &mut X64Runtime, started: u64) {
        let mut h = H::begin(g);
        emit_low_headroom_pressure_probe(h.g, started);
        // The Old allocation latches pressure; the next Young allocation
        // enters the ordinary mark trigger.
        h.alloc(1, HEAP_PAGE_BYTES, A);
        h.alloc(1, 16, B);
        h.report_counter("pressure_starts", Counter::OldPressureStarts);
        h.report_counter("full", Counter::FullCollections);
    }
    let fresh = run(probe, 0, false);
    assert_eq!(fresh.get("pressure_starts"), 1);
    assert_eq!(fresh.get("full"), 0);

    let already_started = run(probe, 1, false);
    assert_eq!(already_started.get("pressure_starts"), 0);
    assert_eq!(already_started.get("full"), 0);
}

#[test]
fn promotion_capacity_uses_the_largest_prepared_run() {
    use crate::gc_codegen::production::test_support::{
        emit_add_promotion_run, emit_promotion_window_room,
    };

    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 4 * HEAP_PAGE_BYTES - HEADER, A);
        h.alloc(1, 2 * HEAP_PAGE_BYTES - HEADER, B);
        for (index, slot) in [(0, A), (1, B)] {
            h.value(Src::Raw(slot));
            emit_add_promotion_run(h.g, index);
        }
        h.report("promotion_room", |h| emit_promotion_window_room(h.g));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("promotion_room"), (3 * HEAP_PAGE_BYTES) as i64);
}

#[test]
fn reusing_an_old_extent_triggers_an_old_mark_without_moving_the_frontier() {
    use crate::gc_codegen::production::test_support::emit_arm_old_pressure_probe;

    const BYTES: u64 = HEAP_PAGE_BYTES * 2 + 64;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, A);
        h.alloc(1, BYTES, B);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report_counter("frontier_before", Counter::OldTop);
        h.report_counter("pressure_before", Counter::OldPressureStarts);
        emit_arm_old_pressure_probe(h.g, HEAP_PAGE_BYTES as u32);
        h.alloc(1, BYTES, C);
        h.root(C);
        h.alloc(1, 16, B_AGAIN);
        h.report_counter("frontier_after", Counter::OldTop);
        h.report_counter("pressure_after", Counter::OldPressureStarts);
        h.report_counter("reused", Counter::OldReusedAllocations);
        h.report_counter("full", Counter::FullCollections);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("reused"), 1);
    assert_eq!(output.get("full"), 0);
    assert_eq!(output.get("frontier_before"), output.get("frontier_after"));
    assert_eq!(output.get("pressure_before"), 0);
    assert_eq!(output.get("pressure_after"), 1);
}

/// The pool is filled and a relocation is open when a large allocation
/// arrives. The allocation closes that phase itself, which opens a
/// reclamation job; it has to finish the job to take the extent instead
/// of moving the Old frontier.
#[test]
fn a_large_allocation_that_closes_a_phase_still_reaches_a_filled_pool() {
    const BYTES: u64 = HEAP_PAGE_BYTES * 2 + 64;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, A);
        h.report("dead", |h| h.value(Src::Raw(A)));
        h.alloc(1, BYTES, B);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        emit_collection(h.g, &h.l);
        h.alloc(1, BYTES, C);
        h.report("reused_at", |h| h.value(Src::Raw(C)));
        h.report_counter("reused", Counter::OldReusedAllocations);
        h.report_counter("full", Counter::FullCollections);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("reused"), 1);
    assert_eq!(output.get("reused_at"), output.get("dead"));
    assert_eq!(output.get("full"), 0);
}

#[test]
fn a_dead_old_extent_can_supply_three_smaller_allocations() {
    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    // The middle object's 32-byte header straddles a page boundary.
    const PART: u64 = HEAP_PAGE_BYTES * 2 - HEADER - 16;
    const FOOTPRINT: u64 = PART + HEADER;
    const HANDLE: u32 = 4;
    const LIVE: u32 = 5;
    const PARTS: [(u32, &str, &str, &str); 3] = [
        (A, "tail", "tail_zero", "tail_value"),
        (B, "middle", "middle_zero", "middle_value"),
        (C, "head", "head_zero", "head_value"),
    ];

    fn probe(g: &mut X64Runtime, _: u64) {
        fn mark_and_reclaim(h: &mut H) {
            h.mark_start();
            h.drain_marks();
            emit_collection(h.g, &h.l);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        }

        let mut h = H::begin(g);
        h.alloc(1, FOOTPRINT * 3 - HEADER, A);
        h.report("dead_address", |h| h.value(Src::Raw(A)));
        h.weak_new(Src::Raw(A));
        h.keep(HANDLE);
        for index in 0..3 {
            h.set_scalar(Src::Raw(A), ((index * FOOTPRINT + PART) / 8 - 1) as u32, 99);
        }
        h.alloc(1, PART, LIVE);
        h.set_scalar(Src::Raw(LIVE), 0, 42);
        h.root(LIVE);
        mark_and_reclaim(&mut h);

        for (slot, addr, zero, _) in PARTS {
            h.alloc(1, PART, slot);
            h.report(addr, |h| h.value(Src::Raw(slot)));
            h.report(zero, |h| h.load(Src::Raw(slot), (PART / 8 - 1) as u32));
            h.set_scalar(Src::Raw(slot), 0, 100 + u64::from(slot));
            h.root(slot);
            mark_and_reclaim(&mut h);
        }
        h.report_counter("full_before", Counter::FullCollections);
        h.report("dead_weak", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        for (slot, _, _, value) in PARTS {
            h.report(value, |h| h.load(Src::Root(slot), 0));
        }
        h.report("neighbor_value", |h| h.load(Src::Root(LIVE), 0));
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        for (index, (slot, addr, zero, value)) in PARTS.into_iter().enumerate() {
            let expected = output.get("dead_address") + (2 - index as i64) * FOOTPRINT as i64;
            assert_eq!(output.get(addr), expected, "{}", output.text());
            assert_eq!(output.get(zero), 0, "{}", output.text());
            assert_eq!(
                output.get(value),
                100 + i64::from(slot),
                "{}",
                output.text()
            );
        }
        assert_eq!(output.get("neighbor_value"), 42);
        assert_eq!(output.get("dead_weak"), 0);
        assert_eq!(output.get("full_before"), 0);
    }
}

#[test]
fn adjacent_dead_old_extents_can_supply_one_larger_allocation() {
    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    // The right header begins 16 bytes before a page boundary.
    const PART: u64 = HEAP_PAGE_BYTES * 2 - HEADER - 16;
    const COMBINED: u64 = PART * 2 + HEADER;
    const LEFT_WEAK: u32 = 4;
    const RIGHT_WEAK: u32 = 5;

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        for (object, weak, address) in [
            (A, LEFT_WEAK, "left_address"),
            (B, RIGHT_WEAK, "right_address"),
        ] {
            h.alloc(1, PART, object);
            h.set_scalar(Src::Raw(object), 0, 99);
            h.set_scalar(Src::Raw(object), (PART / 8 - 1) as u32, 77);
            h.report(address, |h| h.value(Src::Raw(object)));
            h.weak_new(Src::Raw(object));
            h.keep(weak);
        }
        h.alloc(1, PART, C);
        h.set_scalar(Src::Raw(C), 0, 42);
        h.root(C);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);

        h.alloc(1, COMBINED, A);
        h.report("reused_address", |h| h.value(Src::Raw(A)));
        for (name, word) in [
            ("left_payload", 0),
            ("former_header_size", PART / 8),
            ("former_header_state", (PART + HEADER) / 8 - 1),
            ("right_payload", COMBINED / 8 - 1),
        ] {
            h.report(name, |h| h.load(Src::Raw(A), word as u32));
        }
        for (weak, name) in [(LEFT_WEAK, "left_alive"), (RIGHT_WEAK, "right_alive")] {
            h.report(name, |h| {
                h.value(Src::Raw(weak));
                h.g.call_label(h.l.weak_alive);
            });
        }
        h.report_counter("full_before", Counter::FullCollections);
        h.set_scalar(Src::Raw(A), (PART / 8) as u32, 113);
        h.root(A);
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("merged_value", |h| h.load(Src::Root(A), (PART / 8) as u32));
        h.report("neighbor_value", |h| h.load(Src::Root(C), 0));
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        assert_eq!(
            output.get("right_address") - output.get("left_address"),
            (PART + HEADER) as i64,
        );
        assert_eq!(
            output.get("reused_address"),
            output.get("left_address"),
            "{}",
            output.text()
        );
        for name in [
            "left_payload",
            "former_header_size",
            "former_header_state",
            "right_payload",
            "left_alive",
            "right_alive",
            "full_before",
        ] {
            assert_eq!(output.get(name), 0, "{}", output.text());
        }
        assert_eq!(output.get("merged_value"), 113);
        assert_eq!(output.get("neighbor_value"), 42);
    }
}

#[test]
fn worker_promotes_a_survivor_into_a_cleared_old_extent() {
    use crate::gc_codegen::production::test_support::emit_object_size;

    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    const LARGE: u64 = HEAP_PAGE_BYTES * 2;
    const SMALL: u64 = 64;
    const HOLDER: u32 = 5;
    fn probe(g: &mut X64Runtime, validated: u64) {
        let mut h = H::begin(g);
        h.alloc(1, LARGE, A);
        h.report("hole", |h| h.value(Src::Raw(A)));
        h.alloc(1, SMALL, B);
        h.set_scalar(Src::Raw(B), 0, 113);
        h.set_scalar(Src::Raw(B), (SMALL / 8 - 1) as u32, 127);
        h.root(B);
        h.alloc(2, LARGE, HOLDER);
        h.store(Src::Raw(HOLDER), 0, Src::Root(B), true);
        h.root(HOLDER);
        h.report("before_size", |h| {
            h.value(Src::Root(B));
            emit_object_size(h.g);
        });

        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        if validated != 0 {
            h.mark_start();
            h.drain_marks();
            h.g.call_label(h.l.mark_finish);
            h.g.call_label(h.l.reclaim_all);
        }
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.worker_cheney);
        h.g.call_label(h.l.unlock);
        h.report("promoted_marked", |h| h.marked(Src::Root(B)));
        h.settle();
        h.g.call_label(h.l.reclaim_all);

        h.report("promoted", |h| h.value(Src::Root(B)));
        h.report("first_word", |h| h.load(Src::Root(B), 0));
        h.report("last_word", |h| {
            h.load(Src::Root(B), (SMALL / 8 - 1) as u32)
        });
        h.report("after_size", |h| {
            h.value(Src::Root(B));
            emit_object_size(h.g);
        });
        h.report("holder_remapped", |h| {
            h.field_is(Src::Root(HOLDER), 0, Src::Root(B))
        });
        h.alloc(1, LARGE - SMALL - HEADER, C);
        h.report("prefix", |h| h.value(Src::Raw(C)));
        h.set_scalar(Src::Raw(C), 0, 221);
        h.root(C);
        h.report_counter("full_before", Counter::FullCollections);

        emit_full_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("survivor_after_full", |h| h.load(Src::Root(B), 0));
        h.report("prefix_after_full", |h| h.load(Src::Root(C), 0));
        h.report("holder_after_full", |h| {
            h.field_is(Src::Root(HOLDER), 0, Src::Root(B))
        });
    }

    for (validated, discard) in [(0, false), (0, true), (1, false), (1, true)] {
        let output = super::observe(super::run_configured(
            probe, validated, false, true, discard,
        ));
        assert_eq!(
            output.get("promoted_marked"),
            validated as i64,
            "{}",
            output.text()
        );
        assert_eq!(
            output.get("promoted"),
            output.get("hole") + (LARGE - SMALL) as i64,
            "{}",
            output.text()
        );
        assert_eq!(
            output.get("prefix"),
            output.get("hole"),
            "{}",
            output.text()
        );
        assert_eq!(output.get("before_size"), output.get("after_size"));
        assert_eq!(output.get("first_word"), 113);
        assert_eq!(output.get("last_word"), 127);
        assert_eq!(output.get("holder_remapped"), 1);
        assert_eq!(output.get("full_before"), 0);
        assert_eq!(output.get("survivor_after_full"), 113);
        assert_eq!(output.get("prefix_after_full"), 221);
        assert_eq!(output.get("holder_after_full"), 1);
    }
}

#[test]
fn full_worker_relocation_ignores_holes_in_the_source_old_half() {
    const DEAD: u64 = HEAP_PAGE_BYTES * 4;
    const LIVE: u64 = HEAP_PAGE_BYTES * 2;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, DEAD, A);
        h.report("dead", |h| h.value(Src::Raw(A)));
        h.alloc(1, LIVE, B);
        h.set_scalar(Src::Raw(B), 0, 153);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);

        emit_full_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.worker_cheney);
        h.g.call_label(h.l.unlock);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("moved", |h| h.value(Src::Root(B)));
        h.report("value", |h| h.load(Src::Root(B), 0));
        h.report_counter("full", Counter::FullCollections);
    }

    let output = super::observe(super::run_output(probe, 0, false, true));
    let source_hole = output.get("dead");
    assert!(
        !(source_hole..source_hole + DEAD as i64).contains(&output.get("moved")),
        "{}",
        output.text()
    );
    assert_eq!(output.get("value"), 153);
    assert_eq!(output.get("full"), 1);
}

#[test]
fn a_cleared_old_tail_restores_bump_capacity_without_a_full_flip() {
    const MIB: u64 = 1024 * 1024;
    const LATE_HOLDER: u32 = 4;

    fn probe(g: &mut X64Runtime, mode: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 31 * MIB, A);
        h.set_scalar(Src::Raw(A), 0, 149);
        h.root(A);
        h.report("live_before", |h| h.value(Src::Root(A)));
        h.alloc(1, 25 * MIB, B);
        h.report("old_tail", |h| h.value(Src::Raw(B)));
        h.set_scalar(Src::Raw(B), 0, 251);
        h.weak_new(Src::Raw(B));
        h.keep(B_AGAIN);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);

        if mode == 0 {
            // Young's footprint exceeds the original 6 MiB Old headroom
            // (64 MiB less 2 MiB of relocation reserve, less 56 MiB).
            h.repeat(100, |h| h.alloc(1, 96 * 1024, C));
            emit_collection(h.g, &h.l);
            h.settle();
            h.report_counter("young_footprint", Counter::YoungFromBytes);
        } else if mode == 2 {
            // A later live object turns the prepared tail into an interior
            // hole before the new request reaches the slow path.
            h.alloc(2, MIB, LATE_HOLDER);
            h.store(Src::Raw(LATE_HOLDER), 0, Src::Root(A), true);
            h.root(LATE_HOLDER);
        }
        // This request fits neither the original tail room nor the cleared
        // extent by itself. Bumping from their combined start can fit it.
        h.alloc(1, 29 * MIB, C);
        h.report("new_allocation", |h| h.value(Src::Raw(C)));
        h.report("initial_word", |h| h.load(Src::Raw(C), 0));
        h.root(C);
        h.report("live_after", |h| h.value(Src::Root(A)));
        h.report("live_value", |h| h.load(Src::Root(A), 0));
        h.report("old_weak", |h| {
            h.value(Src::Raw(B_AGAIN));
            h.g.call_label(h.l.weak_alive);
        });
        h.report_counter("full", Counter::FullCollections);
        if mode == 2 {
            h.report("late_holder_edge", |h| {
                h.field_is(Src::Root(LATE_HOLDER), 0, Src::Root(A))
            });
        }
    }

    for mode in [0, 1, 2] {
        let output = super::observe(super::run_configured(probe, mode, false, true, true));
        if mode == 0 {
            assert!(
                output.get("young_footprint") > (8 * MIB) as i64,
                "{}",
                output.text()
            );
        }
        if mode == 2 {
            assert_eq!(output.get("full"), 1, "{}", output.text());
            assert_eq!(output.get("late_holder_edge"), 1);
            assert_ne!(output.get("old_tail"), output.get("new_allocation"));
        } else {
            assert_eq!(output.get("full"), 0, "{}", output.text());
            assert_eq!(output.get("live_before"), output.get("live_after"));
            assert_eq!(output.get("old_tail"), output.get("new_allocation"));
        }
        assert_eq!(output.get("live_value"), 149);
        assert_eq!(output.get("initial_word"), 0);
        assert_eq!(output.get("old_weak"), 0);
    }
}

#[test]
fn old_reuse_discards_a_newly_prepared_extent_again() {
    fn probe(g: &mut X64Runtime, _: u64) {
        const BYTES: u64 = HEAP_PAGE_BYTES * 2;
        const POOL_SIZE: u32 = 16;
        fn mark_and_reclaim(h: &mut H) {
            h.mark_start();
            h.drain_marks();
            emit_collection(h.g, &h.l);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        }

        let mut h = H::begin(g);
        for _ in 0..=POOL_SIZE {
            h.alloc(1, BYTES, A);
            // Live objects keep the dead extents separate and fill the pool.
            h.alloc(1, BYTES, B);
            h.root(B);
        }
        mark_and_reclaim(&mut h);
        h.report_counter("initial_discard", Counter::DiscardedDeadOldBytes);

        // Consume and keep the earlier candidates. The first mark discarded
        // the final extent's continuation even though the pool was full.
        for slot in 0..POOL_SIZE {
            h.alloc(1, BYTES, slot);
            h.root(slot);
        }
        mark_and_reclaim(&mut h);
        h.report_counter("later_discard", Counter::DiscardedDeadOldBytes);
    }
    let output = super::run_with_discard(probe);
    let initial = output.get("initial_discard");
    let later = output.get("later_discard");
    assert!(initial >= HEAP_PAGE_BYTES as i64 * 17);
    assert_eq!(later - initial, HEAP_PAGE_BYTES as i64);
}

#[test]
fn another_mutator_cannot_load_a_recycled_weak_entry_through_a_stale_handle() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    const REPLACEMENT: u32 = 4;
    const SOURCE: u32 = 5;
    fn probe(g: &mut X64Runtime, _: u64) {
        let threads = g.gc_gen.as_ref().unwrap().threads.unwrap();
        let mut h = H::begin(g);
        h.alloc(1, 16, REPLACEMENT);
        h.set_scalar(Src::Raw(REPLACEMENT), 0, MAGIC_B + 1);
        h.root(REPLACEMENT);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.root(A);
        h.weak_new(Src::Root(A));
        h.keep(B);

        let ready = h.g.asm.data_label_with_i64s(&[0]);
        let reused = h.g.asm.data_label_with_i64s(&[0]);
        let captures = h.g.asm.data_label_with_i64s(&[0]);
        let reader = h.g.create_text_label();
        let wait = h.g.create_text_label();
        let retry = h.g.create_text_label();
        let stale = h.g.create_text_label();
        let fail = h.g.create_text_label();
        let done = h.g.create_text_label();
        h.g.asm.lea_text_addr(crate::Reg::Rdi, reader);
        h.g.mov_imm64(R::V6, 2048);
        h.g.mov_data_addr(R::V2, captures);
        h.g.call_label(threads.spawn);
        h.g.bind_text_label(wait);
        h.g.mov_data_addr(R::V1, ready);
        h.g.atomic_load_acquire(R::V0, R::V1);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, wait);
        // The reader's output cell is the only strong root left for A.
        h.pop_root();
        h.mark_start();
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("collections", Counter::Collections);
        h.report_counter("unmarked", Counter::Unmarked);
        h.report("released", |h| {
            h.value(Src::Raw(B));
            h.g.call_label(h.l.weak_release);
        });
        h.report("replacement_handle", |h| {
            h.weak_new(Src::Root(REPLACEMENT));
        });
        h.g.mov_data_addr(R::V1, reused);
        h.g.mov_imm64(R::V0, 1);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.call_label(threads.join);
        h.report("reader_state", |h| {
            h.g.mov_data_addr(R::V1, ready);
            h.g.atomic_load_acquire(R::V0, R::V1);
        });
        h.g.jmp_label(done);

        h.g.bind_text_label(reader);
        h.g.mov_reg_reg(R::V4, R::V5);
        h.g.sub_reg_imm32(R::V4, 2048);
        h.value(Src::Null);
        h.keep(C);
        h.root(C);
        h.weak_load_into(B, C);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, fail);
        h.value(Src::Root(C));
        h.keep(SOURCE);
        h.g.mov_data_addr(R::V1, ready);
        h.g.mov_imm64(R::V0, 1);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.bind_text_label(retry);
        h.g.emit_mutator_poll();
        h.weak_value(B);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, stale);
        h.g.load_ptr(R::V0, R::V0, 0);
        h.g.cmp_reg_imm32(R::V0, MAGIC_B as i32);
        h.g.jcc_label(Cc::NotEqual, fail);
        h.g.jmp_label(retry);
        h.g.bind_text_label(fail);
        h.g.plat_exit(1);
        h.g.bind_text_label(stale);
        let wait_for_reuse = h.g.create_text_label();
        h.g.bind_text_label(wait_for_reuse);
        h.g.mov_data_addr(R::V1, reused);
        h.g.atomic_load_acquire(R::V0, R::V1);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, wait_for_reuse);
        h.weak_value(B);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::NotEqual, fail);
        h.value(Src::Raw(SOURCE));
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Root(C));
        h.g.cmp_reg_reg(R::V0, R::V1);
        h.g.jcc_label(Cc::Equal, fail);
        h.g.load_ptr(R::V0, R::V0, 0);
        h.g.cmp_reg_imm32(R::V0, MAGIC_B as i32);
        h.g.jcc_label(Cc::NotEqual, fail);
        h.pop_root();
        h.g.mov_data_addr(R::V1, ready);
        h.g.mov_imm64(R::V0, 2);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.jmp_label(threads.exit);
        h.g.bind_text_label(done);
    }
    let output = super::run_with_mutators(probe);
    assert_eq!(output.get("released"), 1);
    assert_eq!(output.get("replacement_handle"), 1_i64 << 32);
    assert_eq!(output.get("reader_state"), 2);
    assert_eq!(output.get("collections"), 1);
    assert_eq!(output.get("unmarked"), 0);
}

#[test]
fn single_mutator_finishes_weak_relocation_in_bounded_slices() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.root(A);
        h.repeat(256, |h| {
            h.weak_new(Src::Root(A));
            h.keep(B);
        });
        emit_collection(h.g, &h.l);
        h.settle();
        h.value(Src::Null);
        h.keep(C);
        h.root(C);
        h.report("loaded", |h| h.weak_load_into(B, C));
        h.report("payload", |h| h.load(Src::Root(C), 0));
        h.report_counter("yields", Counter::WeakRelocationYields);
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("loaded"), 1);
    assert_eq!(output.get("payload"), MAGIC_B as i64);
    assert!(output.get("yields") > 0);
}

#[test]
fn weak_creation_heals_a_registered_source_during_relocation() {
    const SOURCE: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.report("empty_handle", |h| h.weak_new(Src::Null));
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.value(Src::Raw(A));
        h.keep(SOURCE);
        h.root(A);
        h.report("source", |h| h.value(Src::Root(A)));
        emit_collection(h.g, &h.l);
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.report("still_source", |h| h.cell_names(A, Src::Raw(SOURCE)));
        h.weak_new(Src::Root(A));
        h.keep(B);
        h.report("healed_source", |h| h.cell_names(A, Src::Raw(SOURCE)));
        h.settle();
        h.report("root", |h| h.value(Src::Root(A)));
        h.report("weak_value", |h| h.weak_value(B));
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("empty_handle"), -1);
    assert_eq!(output.get("phase_open"), 1);
    assert_eq!(output.get("still_source"), 1);
    assert_eq!(output.get("healed_source"), 0);
    assert_ne!(output.get("source"), output.get("root"));
    assert_eq!(output.get("weak_value"), output.get("root"));
    assert_eq!(output.get("payload"), MAGIC_B as i64);
}

#[test]
fn weak_table_grows_across_chunks_and_reuses_a_retired_slot() {
    const FIRST: u32 = 3;
    const LAST: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.root(A);
        h.weak_new(Src::Root(A));
        h.keep(FIRST);
        h.repeat(4095, |h| h.weak_new(Src::Root(A)));
        h.weak_new(Src::Root(A));
        h.keep(LAST);
        emit_collection(h.g, &h.l);
        h.settle();
        h.report("first_value", |h| h.weak_value(FIRST));
        h.report("last_value", |h| h.weak_value(LAST));
        h.report("last_index", |h| h.value(Src::Raw(LAST)));
        h.report("released", |h| {
            h.value(Src::Raw(LAST));
            h.g.call_label(h.l.weak_release);
        });
        h.report("reused", |h| h.weak_new(Src::Root(A)));
        h.report("stale_value", |h| h.weak_value(LAST));
    }
    let output = run(probe, 0, false);
    assert_ne!(output.get("first_value"), 0);
    assert_eq!(output.get("first_value"), output.get("last_value"));
    assert_eq!(output.get("last_index"), 4096);
    assert_eq!(output.get("released"), 1);
    assert_eq!(output.get("reused"), (1_i64 << 32) | 4096);
    assert_eq!(output.get("stale_value"), 0);
}

#[test]
fn weak_release_recycles_the_entry_and_preserves_a_loaded_root() {
    const NEW_HANDLE: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.weak_new(Src::Raw(A));
        h.keep(B);
        h.value(Src::Null);
        h.keep(C);
        h.root(C);
        h.report("loaded", |h| h.weak_load_into(B, C));
        h.report("released", |h| {
            h.value(Src::Raw(B));
            h.g.call_label(h.l.weak_release);
        });
        h.weak_new(Src::Root(C));
        h.keep(NEW_HANDLE);
        h.report("new_handle", |h| h.value(Src::Raw(NEW_HANDLE)));
        h.report("stale_release", |h| {
            h.value(Src::Raw(B));
            h.g.call_label(h.l.weak_release);
        });
        emit_collection(h.g, &h.l);
        h.settle();
        h.report("stale_lookup", |h| h.weak_value(B));
        h.report("new_lookup", |h| h.weak_value(NEW_HANDLE));
        h.report("payload", |h| h.load(Src::Root(C), 0));
        h.report_counter("swept", Counter::WeakCleared);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("loaded"), 1);
    assert_eq!(output.get("released"), 1);
    assert_eq!(output.get("new_handle"), 1_i64 << 32);
    assert_eq!(output.get("stale_release"), 0);
    assert_eq!(output.get("stale_lookup"), 0);
    assert_ne!(output.get("new_lookup"), 0);
    assert_eq!(output.get("payload"), MAGIC_B as i64);
    assert_eq!(output.get("swept"), 0);
}

#[test]
fn weak_load_publishes_a_root_before_young_relocation_during_old_mark() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_B);
        h.weak_new(Src::Raw(A));
        h.keep(B);
        h.value(Src::Null);
        h.keep(C);
        h.root(C);
        h.mark_start();
        h.report("loaded", |h| h.weak_load_into(B, C));
        h.report("source", |h| h.value(Src::Raw(A)));
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("overlaps", Counter::MarkYoungOverlaps);
        h.report("destination", |h| h.value(Src::Root(C)));
        h.report("payload", |h| h.load(Src::Root(C), 0));
        h.report_counter("unmarked", Counter::Unmarked);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("loaded"), 1);
    assert!(output.get("overlaps") > 0);
    assert_ne!(output.get("source"), output.get("destination"));
    assert_eq!(output.get("payload"), MAGIC_B as i64);
    assert_eq!(output.get("unmarked"), 0);
}

#[test]
fn weak_lookup_honors_the_completed_mark_before_the_table_is_swept() {
    const DEAD_HANDLE: u32 = 4;
    const LIVE_HANDLE: u32 = 5;
    const NEW_HANDLE: u32 = 6;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        // The Old mark judges only Old referents.
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.weak_new(Src::Raw(A));
        h.keep(DEAD_HANDLE);
        h.alloc(2, HEAP_PAGE_BYTES, B);
        h.root(B);
        h.weak_new(Src::Root(B));
        h.keep(LIVE_HANDLE);
        h.mark_start();
        h.drain_marks();
        emit_mark_validation(h.g);
        h.report_counter("before_sweep", Counter::WeakCleared);
        h.report("dead_alive", |h| {
            h.value(Src::Raw(DEAD_HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        h.report("dead_get", |h| {
            h.weak_value(DEAD_HANDLE);
        });
        h.report("live_alive", |h| {
            h.value(Src::Raw(LIVE_HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        h.alloc(2, 16, C);
        h.root(C);
        h.weak_new(Src::Root(C));
        h.keep(NEW_HANDLE);
        h.report("born_after_mark", |h| {
            h.value(Src::Raw(NEW_HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        emit_collection(h.g, &h.l);
        h.report("live_get_during_relocation", |h| {
            h.weak_value(LIVE_HANDLE);
        });
        h.report("live_alive_after_heal", |h| {
            h.value(Src::Raw(LIVE_HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
        h.settle();
        h.report_counter("after_sweep", Counter::WeakCleared);
        h.report("new_after_sweep", |h| {
            h.value(Src::Raw(NEW_HANDLE));
            h.g.call_label(h.l.weak_alive);
        });
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("before_sweep"), 0);
    assert_eq!(output.get("dead_alive"), 0);
    assert_eq!(output.get("dead_get"), 0);
    assert_eq!(output.get("live_alive"), 1);
    assert_eq!(output.get("born_after_mark"), 1);
    assert_ne!(output.get("live_get_during_relocation"), 0);
    assert_eq!(output.get("live_alive_after_heal"), 1);
    assert_eq!(output.get("after_sweep"), 1);
    assert_eq!(output.get("new_after_sweep"), 1);
}

#[test]
fn a_swept_mark_can_restart_without_clearing_the_heap_bitmap() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, HEAP_PAGE_BYTES + 64, A);
        h.alloc(1, 16, B);
        h.root(A);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        h.g.call_label(h.l.mark_finish);
        h.g.call_label(h.l.reclaim_all);
        h.report_counter("cycles_after_sweep", Counter::MarkCycles);
        h.report("old_first_mark", |h| h.marked(Src::Root(A)));
        h.report("young_first_mark", |h| h.marked(Src::Root(B)));

        h.mark_start();
        h.report_counter("cycles_on_restart", Counter::MarkCycles);
        h.report("old_before_revisit", |h| h.marked(Src::Root(A)));
        h.report("young_before_revisit", |h| h.marked(Src::Root(B)));
        h.drain_marks();
        h.report("old_second_mark", |h| h.marked(Src::Root(A)));
        h.report("young_second_mark", |h| h.marked(Src::Root(B)));
        h.report_counter("no_relocation", Counter::Collections);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("cycles_after_sweep"), 1);
    assert_eq!(output.get("old_first_mark"), 1);
    // The Old lane ignores Young targets, even rooted ones.
    assert_eq!(output.get("young_first_mark"), 0);
    assert_eq!(output.get("cycles_on_restart"), 2);
    assert_eq!(output.get("old_before_revisit"), 0);
    assert_eq!(output.get("young_before_revisit"), 0);
    assert_eq!(output.get("old_second_mark"), 1);
    assert_eq!(output.get("young_second_mark"), 0);
    assert_eq!(output.get("no_relocation"), 0);
}

/// The Old lane leaves Young unmarked, and reusing a Young half does not
/// disturb its Old marks. A survivor promoted while it traces is black.
#[test]
fn an_old_trace_keeps_its_marks_across_young_half_reuse() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, 8192, B);
        h.value(Src::Raw(B));
        h.keep(B_AGAIN);
        h.root(A);
        h.root(B);
        h.mark_start();
        h.mark_step(3); // Both roots are visited, and the Old record is partial.
        h.report("young_before_flip", |h| h.marked(Src::Raw(B_AGAIN)));
        emit_collection(h.g, &h.l);
        h.settle();
        h.report("young_copy_mark", |h| h.marked(Src::Root(B)));
        emit_collection(h.g, &h.l);
        h.report_counter("same_mark_cycle", Counter::MarkCycles);
        h.report_counter("mark_still_active", Counter::MarkActive);
        h.report("reused_half_mark", |h| h.marked(Src::Raw(B_AGAIN)));
        h.report("old_mark_after_two_flips", |h| h.marked(Src::Root(A)));
        h.settle();
        h.report("promoted_mark", |h| h.marked(Src::Root(B)));
        h.report("promoted", |h| h.is_old(Src::Root(B)));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("young_before_flip"), 0);
    assert_eq!(output.get("young_copy_mark"), 0);
    assert_eq!(output.get("same_mark_cycle"), 1);
    assert_eq!(output.get("mark_still_active"), 1);
    assert_eq!(output.get("reused_half_mark"), 0);
    assert_eq!(output.get("old_mark_after_two_flips"), 1);
    assert_eq!(output.get("promoted_mark"), 1);
    assert_eq!(output.get("promoted"), 1);
}

#[test]
fn old_mark_charges_each_object_once_and_reuses_page_entries_by_epoch() {
    const PAYLOAD: u64 = HEAP_PAGE_BYTES + 64;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, PAYLOAD, A);
        h.value(Src::Raw(A));
        h.keep(B);
        h.root(A);
        h.root(B);
        h.mark_start();
        h.drain_marks();
        h.report("first_mark", |h| {
            h.value(Src::Root(A));
            emit_old_mark_page_bytes(h.g);
        });
        h.report("span_end", |h| {
            h.value(Src::Root(A));
            emit_old_mark_span_end(h.g);
        });
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.mark_start();
        h.report("before_revisit", |h| {
            h.value(Src::Root(A));
            emit_old_mark_page_bytes(h.g);
        });
        h.report("prior_epoch_span", |h| {
            h.value(Src::Root(A));
            emit_old_mark_span_end(h.g);
        });
        h.drain_marks();
        h.report("second_mark", |h| {
            h.value(Src::Root(A));
            emit_old_mark_page_bytes(h.g);
        });
    }
    let output = run(probe, 0, false);
    let bytes = (PAYLOAD + size_of::<ObjectHeader>() as u64) as i64;
    assert_eq!(output.get("first_mark"), bytes);
    let g = crate::gc_codegen::production::HeapGeometry::default();
    assert_eq!(
        output.get("span_end"),
        (g.young_end - HEAP_PAGE_BYTES) as i64 + bytes
    );
    assert_eq!(output.get("before_revisit"), 0);
    assert_eq!(output.get("prior_epoch_span"), 0);
    assert_eq!(output.get("second_mark"), bytes);
}

#[test]
fn selects_the_sparsest_old_page_without_moving_a_spanning_object() {
    use crate::portable_asm::Reg as R;

    const PAGE: u64 = HEAP_PAGE_BYTES;
    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    const DENSE: u32 = 4;
    const SPARSE: u32 = 5;
    const TIE: u32 = 6;
    const OUTGOING: u32 = 7;

    fn collect(h: &mut H) {
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
    }

    fn promote(h: &mut H, bytes: u64, slot: u32) {
        h.alloc(2, bytes, slot);
        h.root(slot);
        collect(h);
        collect(h);
    }

    fn dead_extent(h: &mut H, footprint: u64) {
        h.alloc(1, footprint - HEADER, C);
    }

    fn probe(g: &mut X64Runtime, mode: u64) {
        let mut h = H::begin(g);
        h.alloc(1, PAGE + 16, A);
        h.root(A);
        // Page 1 has a small live header and the end of a live object
        // owned by page 0. Page 9 has a live object that extends into
        // page 10.
        promote(&mut h, 16, B);
        dead_extent(&mut h, 2 * PAGE - 2 * (HEADER + 16));
        promote(&mut h, 128, DENSE);
        dead_extent(&mut h, 2 * PAGE - (HEADER + 128));
        promote(&mut h, 64, SPARSE);
        // The unrooted extent's header shares the selected page.
        dead_extent(&mut h, 2 * PAGE - (HEADER + 64));
        h.value(Src::Raw(C));
        h.keep(B_AGAIN);
        promote(&mut h, 64, TIE);
        dead_extent(&mut h, 3 * PAGE - (HEADER + 64) - 16);
        promote(&mut h, 16, OUTGOING);

        h.report_counter("before_mark", Counter::OldCandidatePage);
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        h.report_counter("selected_page", Counter::OldCandidatePage);
        h.report_counter("selected_bytes", Counter::OldCandidateLiveBytes);
        h.report("start_selected", |h| {
            h.value(Src::Root(SPARSE));
            emit_old_candidate_start(h.g);
        });
        h.report("mark_cleared", |h| h.marked(Src::Root(SPARSE)));
        h.report("dead_start_selected", |h| {
            h.value(Src::Raw(B_AGAIN));
            emit_old_candidate_start(h.g);
        });
        h.report("sparse_offset", |h| {
            h.value(Src::Root(SPARSE));
            h.g.mov_reg_reg(R::V6, R::V0);
            super::emit_field_bits(h.g);
            h.g.mov_reg_reg(R::V0, R::V6);
            h.g.shr_reg_imm8(R::V0, 16);
        });
        match mode {
            0 => {
                // Only the live span and the object behind it survive.
                for _ in 0..4 {
                    h.pop_root();
                }
                h.mark_start();
                h.drain_marks();
                collect(&mut h);
            }
            1 => h.alloc(1, PAGE, C),
            2 => {
                emit_full_collection(h.g, &h.l);
                h.settle();
                h.g.call_label(h.l.reclaim_all);
            }
            3 => {
                // Reuse after validation also invalidates a snapshot
                // that the page walk has yet to visit.
                h.mark_start();
                h.drain_marks();
                emit_mark_validation(h.g);
                h.alloc(1, PAGE, C);
                collect(&mut h);
            }
            4 => {}
            5 => emit_corrupt_old_candidate_start(h.g),
            _ => unreachable!(),
        }
        h.report_counter("remaining_page", Counter::OldCandidatePage);
        h.report_counter("remaining_bytes", Counter::OldCandidateLiveBytes);
    }

    for discard in [false, true] {
        for mode in 0..5 {
            let output = super::observe(super::run_configured(probe, mode, false, true, discard));
            assert_eq!(output.get("before_mark"), 0, "{}", output.text());
            assert_eq!(
                output.get("selected_page"),
                output.get("sparse_offset") - HEADER as i64,
                "{}",
                output.text()
            );
            assert_eq!(output.get("selected_bytes"), (HEADER + 64) as i64);
            assert_eq!(output.get("start_selected"), 1, "{}", output.text());
            assert_eq!(output.get("mark_cleared"), 0, "{}", output.text());
            assert_eq!(output.get("dead_start_selected"), 0, "{}", output.text());
            let (page, bytes) = if mode == 4 {
                (output.get("selected_page"), (HEADER + 64) as i64)
            } else {
                (0, 0)
            };
            assert_eq!(output.get("remaining_page"), page, "{}", output.text());
            assert_eq!(output.get("remaining_bytes"), bytes, "{}", output.text());
        }
        let invalid = super::run_configured(probe, 5, false, true, discard);
        let stderr = String::from_utf8_lossy(&invalid.stderr);
        assert_eq!(invalid.status.code(), Some(1), "{stderr}");
        assert!(stderr.contains("runtime invariant violated"), "{stderr}");
    }
}

#[test]
fn evacuates_an_old_page_and_reuses_it_after_healing_references() {
    use crate::gc_codegen::production::test_support::{
        emit_object_size, emit_old_copy_lease_probe,
    };
    use crate::portable_asm::Reg as R;

    const PAGE: u64 = HEAP_PAGE_BYTES;
    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    const HOLDER: u32 = 4;
    const DEAD_HOLDER: u32 = 5;
    const SOURCE: u32 = 6;
    const FILLER: u32 = 7;
    const BOUNDARY: u32 = 8;
    const YOUNG_HOLDER: u32 = 9;
    const CHILD: u32 = 10;
    const WEAK: u32 = 11;
    const REPLACEMENT: u32 = 12;
    const EARLIER: u32 = 13;
    const BEFORE: u32 = 14;
    const SECOND: u32 = 15;
    const SECOND_FILLER: u32 = 16;
    const RAW_WORD: u32 = 17;
    const DEAD_YOUNG: u32 = 18;
    const DEAD_OLD_TARGET: u32 = 19;

    fn collect(h: &mut H) {
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
    }

    fn probe(g: &mut X64Runtime, mode: u64) {
        let mut h = H::begin(g);
        if mode == 1 {
            // This equally sparse page has an earlier address, but both
            // cuts lie inside dead large objects. Prefer the usable page.
            h.alloc(1, PAGE + 16, C);
            h.alloc(2, 16, EARLIER);
            h.root(EARLIER);
            collect(&mut h);
            collect(&mut h);
            h.alloc(1, 2 * PAGE - 3 * HEADER - 32, C);
        }
        // Two integral-page blocks let the tested source and its dead
        // neighbor occupy a whole Old page between published headers.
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
        h.store(Src::Root(HOLDER), 1, Src::Root(SOURCE), true);
        if mode == 2 || mode == 6 {
            // Force the relocation to walk the Old holders.
            for field in 2..160 {
                h.store(Src::Root(HOLDER), field, Src::Root(SOURCE), true);
            }
        }
        h.store(Src::Raw(DEAD_HOLDER), 0, Src::Root(FILLER), true);
        h.pop_root();
        if mode == 3 || mode == 5 {
            // SECOND's page stays dense until its filler dies after the
            // first move, so only the second cycle moves it.
            h.alloc(2, 16, SECOND);
            h.root(SECOND);
            h.alloc(1, PAGE - 2 * HEADER - 16, SECOND_FILLER);
            h.store(Src::Root(SECOND), 0, Src::Raw(SECOND_FILLER), true);
            collect(&mut h);
            collect(&mut h);
            h.store(Src::Root(SOURCE), 1, Src::Root(SECOND), true);
        }
        h.alloc(2, PAGE, BOUNDARY);
        h.root(BOUNDARY);
        h.report("old_holder", |h| h.value(Src::Root(HOLDER)));
        h.report("before", |h| h.value(Src::Root(SOURCE)));
        h.value(Src::Root(SOURCE));
        h.keep(BEFORE);
        h.report("size_before", |h| {
            h.value(Src::Root(SOURCE));
            emit_object_size(h.g);
        });
        h.weak_new(Src::Root(SOURCE));
        h.keep(WEAK);
        if mode == 4 {
            // This surviving Young holder will have been scanned during
            // the flip that prepares the Old candidate.
            h.alloc(2, 16, YOUNG_HOLDER);
            h.store(Src::Raw(YOUNG_HOLDER), 0, Src::Root(SOURCE), true);
            h.root(YOUNG_HOLDER);
            h.load_address(Src::Raw(DEAD_HOLDER), 0);
            h.keep(DEAD_OLD_TARGET);
        }
        h.mark_start();
        h.drain_marks();
        collect(&mut h);
        h.report_counter("candidate", Counter::OldCandidatePage);

        if mode == 4 {
            h.report("young_before", |h| h.value(Src::Root(YOUNG_HOLDER)));
            h.report_counter("young_cycles_before", Counter::Collections);
            // Leave a stale edge in a dead Young record. Old-only repair
            // must clear it even though Young objects stay in place.
            h.alloc(2, 16, DEAD_YOUNG);
            h.store(Src::Raw(DEAD_YOUNG), 0, Src::Raw(DEAD_OLD_TARGET), true);
        } else {
            h.alloc(2, 16, YOUNG_HOLDER);
            h.store(Src::Raw(YOUNG_HOLDER), 0, Src::Root(SOURCE), true);
            h.root(YOUNG_HOLDER);
        }
        h.alloc(2, 16, CHILD);
        h.set_scalar(Src::Raw(CHILD), 0, 83);
        h.store(Src::Root(SOURCE), 0, Src::Raw(CHILD), true);
        if mode == 4 {
            super::masks::report_masks(&mut h, "pre_old_only");
            h.g.call_label(h.l.collect_old);
            super::masks::report_masks(&mut h, "old_only");
            h.report("old_helper_work", |h| h.g.call_label(h.l.old_help));
            h.repeat(2, |h| h.g.call_label(h.l.old_help));
            h.report_counter("old_helper_copies", Counter::OldHelperCopies);
            h.report("scan_with_old_lease", |h| {
                emit_old_copy_lease_probe(h.g, &h.l)
            });
            h.report_counter("phase_with_old_lease", Counter::PhaseOpen);
        } else if mode == 6 {
            h.g.call_label(h.l.collect_old);
        } else {
            emit_collection(h.g, &h.l);
        }
        h.store(Src::Root(HOLDER), 160, Src::Raw(BEFORE), true);
        h.report("barriered", |h| h.load_barriered(Src::Root(HOLDER), 1));
        h.report("during", |h| h.value(Src::Root(SOURCE)));
        h.settle();
        if mode == 4 {
            super::masks::report_masks(&mut h, "old_only_closed");
        }
        h.g.call_label(h.l.reclaim_all);
        h.report("after", |h| h.value(Src::Root(SOURCE)));
        h.report("size_after", |h| {
            h.value(Src::Root(SOURCE));
            emit_object_size(h.g);
        });
        h.report("stable_holder", |h| h.value(Src::Root(HOLDER)));
        h.report("old_edge", |h| {
            h.field_is(Src::Root(HOLDER), 0, Src::Root(SOURCE))
        });
        h.report("late_edge", |h| {
            h.field_is(Src::Root(HOLDER), 160, Src::Root(SOURCE))
        });
        if mode == 2 || mode == 6 {
            for index in [0, 159] {
                h.report(&format!("raw_edge_{index}"), |h| {
                    h.load(Src::Root(HOLDER), index);
                    h.g.shr_reg_imm8(R::V0, 16);
                });
            }
            h.report_counter("old_only_count", Counter::OldOnlyCollections);
        }
        h.report("young_edge", |h| {
            h.field_is(Src::Root(YOUNG_HOLDER), 0, Src::Root(SOURCE))
        });
        h.report("dead_edge", |h| h.load(Src::Raw(DEAD_HOLDER), 0));
        h.report("weak_after", |h| {
            h.weak_value(WEAK);
        });
        h.report("child_value", |h| {
            h.load_address(Src::Root(SOURCE), 0);
            h.g.load_ptr(R::V0, R::V0, 0);
        });
        if mode == 4 {
            h.report("young_after", |h| h.value(Src::Root(YOUNG_HOLDER)));
            h.report_counter("young_cycles_after", Counter::Collections);
            h.report_counter("old_only", Counter::OldOnlyCollections);
            h.report("dead_young_edge", |h| h.load(Src::Raw(DEAD_YOUNG), 0));
            collect(&mut h);
            h.report("child_after_young", |h| {
                h.load_address(Src::Root(SOURCE), 0);
                h.g.load_ptr(R::V0, R::V0, 0);
            });
        }

        if mode < 5 {
            h.alloc(1, PAGE - HEADER, REPLACEMENT);
            h.root(REPLACEMENT);
            collect(&mut h);
            emit_collection(h.g, &h.l);
            h.g.call_label(h.l.lock);
            emit_scan_budget(h.g, u64::MAX);
            h.g.call_label(h.l.worker_cheney);
            h.g.call_label(h.l.unlock);
            h.settle();
            h.report("replacement", |h| h.value(Src::Root(REPLACEMENT)));
        }
        h.report_counter("indexed", Counter::OldSparseIndexedCycles);
        h.report_counter("indexed_slots", Counter::OldSparseIndexedSlots);
        h.report_counter("full", Counter::FullCollections);
        if mode == 3 || mode == 5 {
            h.report("second_before", |h| h.value(Src::Root(SECOND)));
            h.report_counter("free_before_second", Counter::OldSparseFree);
            if mode == 3 {
                h.value(Src::Root(SECOND));
                super::emit_field_bits(h.g);
                h.g.mov_reg_reg(R::V0, R::V6);
                h.keep(RAW_WORD);
                h.value(Src::Raw(BEFORE));
                h.g.mov_reg_reg(R::V7, R::V0);
                h.value(Src::Raw(RAW_WORD));
                // This address used to be SOURCE.field[1]. It now belongs
                // to a RawBytes object and happens to contain pointer bits.
                h.g.store_ptr(R::V7, 8, R::V0);
            }
            h.store(Src::Root(SECOND), 0, Src::Null, true);
            h.mark_start();
            h.drain_marks();
            collect(&mut h);
            collect(&mut h);
            h.report("second_after", |h| h.value(Src::Root(SECOND)));
            h.report("second_edge", |h| {
                h.field_is(Src::Root(SOURCE), 1, Src::Root(SECOND))
            });
            h.report_counter("free_after_second", Counter::OldSparseFree);
            if mode == 3 {
                h.report("raw_expected", |h| h.value(Src::Raw(RAW_WORD)));
                h.report("raw_actual", |h| h.load(Src::Raw(BEFORE), 1));
            }
            h.report_counter("second_indexed", Counter::OldSparseIndexedCycles);
            h.report_counter("second_indexed_slots", Counter::OldSparseIndexedSlots);
            if mode == 5 {
                h.alloc(1, PAGE, REPLACEMENT);
                h.root(REPLACEMENT);
                h.report("merged_allocation", |h| h.value(Src::Root(REPLACEMENT)));
                h.report("absorbed_header", |h| h.load(Src::Root(REPLACEMENT), 0));
            }
            emit_full_collection(h.g, &h.l);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
            h.report("full_edge", |h| {
                h.field_is(Src::Root(SOURCE), 1, Src::Root(SECOND))
            });
        }
    }

    for mode in 0..7 {
        for discard in [false, true] {
            let output = super::observe(super::run_configured(probe, mode, false, true, discard));
            assert!(output.get("candidate") > 0, "{}", output.text());
            assert_ne!(
                output.get("before"),
                output.get("after"),
                "{}",
                output.text()
            );
            if mode < 5 {
                assert_eq!(
                    output.get("replacement"),
                    output.get("old_holder") + (4 * PAGE) as i64
                );
            }
            assert_eq!(
                output.get("after"),
                output.get("during"),
                "{}",
                output.text()
            );
            assert_eq!(
                output.get("after"),
                output.get("weak_after"),
                "{}",
                output.text()
            );
            assert_eq!(output.get("size_before"), output.get("size_after"));
            assert_eq!(output.get("after"), output.get("barriered"));
            assert_eq!(output.get("old_holder"), output.get("stable_holder"));
            assert_eq!(output.get("old_edge"), 1);
            assert_eq!(output.get("late_edge"), 1);
            assert_eq!(output.get("young_edge"), 1);
            let fallback = mode == 2 || mode == 6;
            if !fallback || discard {
                // The move repaired the dead holder's slot.
                assert_eq!(output.get("dead_edge"), 0);
            }
            assert_eq!(output.get("child_value"), 83);
            assert_eq!(output.get("full"), 0);
            if fallback {
                assert_eq!(output.get("raw_edge_0"), output.get("raw_edge_159"));
                assert_eq!(output.get("old_only_count"), i64::from(mode == 6));
            }
            let (cycles, slots) = if fallback { (0, 0) } else { (1, 3) };
            assert_eq!(output.get("indexed"), cycles, "{}", output.text());
            assert_eq!(output.get("indexed_slots"), slots, "{}", output.text());
            if mode == 3 || mode == 5 {
                assert_ne!(output.get("second_before"), output.get("second_after"));
                assert_eq!(output.get("second_edge"), 1);
                if mode == 3 {
                    assert_eq!(output.get("raw_actual"), output.get("raw_expected"));
                } else {
                    let before = output.get("before");
                    assert_eq!(
                        output.get("second_before"),
                        before + PAGE as i64,
                        "{}",
                        output.text()
                    );
                    assert_eq!(output.get("free_before_second"), 1, "{}", output.text());
                    assert_eq!(output.get("free_after_second"), 1, "{}", output.text());
                    assert_eq!(
                        output.get("merged_allocation"),
                        before + (PAGE - HEADER) as i64,
                        "{}",
                        output.text()
                    );
                    assert_eq!(output.get("absorbed_header"), 0, "{}", output.text());
                }
                assert_eq!(output.get("second_indexed"), 2);
                assert_eq!(output.get("second_indexed_slots"), 4);
                assert_eq!(output.get("full_edge"), 1);
            }
            if mode == 4 {
                assert_eq!(output.get("old_helper_work"), 1, "{}", output.text());
                assert_eq!(output.get("old_helper_copies"), 1, "{}", output.text());
                assert_eq!(output.get("scan_with_old_lease"), 0, "{}", output.text());
                assert_eq!(output.get("phase_with_old_lease"), 1, "{}", output.text());
                assert_eq!(output.get("young_before"), output.get("young_after"));
                assert_eq!(
                    output.get("young_cycles_before"),
                    output.get("young_cycles_after")
                );
                assert_eq!(output.get("dead_young_edge"), 0);
                assert_eq!(output.get("old_only"), 1);
                // An Old-only relocation keeps the remap color and advances
                // the remembered-set epoch. While the page moves every
                // remap color is bad for loads (step 2.3); the close
                // restores the load mask.
                let before = super::masks::assert_masks(&output, "pre_old_only");
                let after = super::masks::assert_masks(&output, "old_only");
                let closed = super::masks::assert_masks(&output, "old_only_closed");
                let every_remap = u64::from(crate::gc_abi::REMAP_MASK) | 1;
                assert_ne!(before.0, every_remap, "{}", output.text());
                assert_eq!(after.0, every_remap, "{}", output.text());
                assert_eq!(closed.0, before.0, "{}", output.text());
                assert_ne!(before.1, after.1, "{}", output.text());
                assert_eq!(output.get("child_after_young"), 83);
            }
        }
    }
}

#[test]
fn a_full_satb_buffer_publishes_without_losing_referents() {
    use crate::gc_codegen::production::test_support::SATB_CAPACITY;
    const FIELDS: u32 = SATB_CAPACITY + 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, u64::from(FIELDS) * 8, A);
        h.root(A);
        // The referents are Old: the Old lane records no Young referent.
        for field in 0..FIELDS {
            h.alloc(1, HEAP_PAGE_BYTES, B);
            h.store(Src::Root(A), field, Src::Raw(B), true);
        }
        h.mark_start();
        for field in 0..FIELDS {
            h.store(Src::Root(A), field, Src::Null, true);
        }
        h.report_counter("published_on_overflow", Counter::Marked);
        h.g.call_label(h.l.flush_satb);
        h.report_counter("published_after_flush", Counter::Marked);
    }
    let output = run(probe, 0, false);
    assert_eq!(
        output.get("published_on_overflow"),
        i64::from(SATB_CAPACITY)
    );
    assert_eq!(output.get("published_after_flush"), i64::from(FIELDS));
}

#[test]
fn collection_publishes_satb_without_a_parallel_mutator_rendezvous() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, A);
        h.alloc(1, HEAP_PAGE_BYTES, B); // an Old referent
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.root(A);
        h.mark_start();
        h.store(Src::Root(A), 0, Src::Null, true);
        h.report("private", |h| h.marked(Src::Raw(B)));
        emit_collection(h.g, &h.l);
        h.report("published", |h| h.marked(Src::Raw(B)));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("private"), 0);
    assert_eq!(output.get("published"), 1);
}

#[test]
fn an_unfinished_old_mark_survives_a_young_collection() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 8192, A);
        h.alloc(2, 16, C);
        h.store(Src::Raw(A), 1000, Src::Raw(C), true);
        h.root(A);
        h.gc_until(2);
        h.settle();
        h.report("holder_is_old", |h| h.is_old(Src::Root(A)));

        h.mark_start();
        h.mark_step(2); // suspend inside the Old holder, before field 1000
        emit_collection(h.g, &h.l);
        h.report_counter("collections", Counter::Collections);
        h.report_counter("full_collections", Counter::FullCollections);
        h.report_counter("mark_after_flip", Counter::MarkActive);
        h.report_counter("overlaps", Counter::MarkYoungOverlaps);
        h.settle();
        h.drain_marks();
        h.report("child_is_marked", |h| {
            h.load_address(Src::Root(A), 1000);
            emit_marked(h.g);
        });
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("holder_is_old"), 1);
    assert_eq!(output.get("collections"), 3);
    assert_eq!(output.get("full_collections"), 0);
    assert_eq!(output.get("mark_after_flip"), 1);
    assert_eq!(output.get("overlaps"), 1);
    assert_eq!(output.get("child_is_marked"), 1);
}

#[test]
fn a_third_young_flip_makes_progress_on_the_existing_old_mark() {
    fn probe(g: &mut X64Runtime, field: u64) {
        let mut h = H::begin(g);
        h.alloc(2, (field + 1) * 8, A);
        h.alloc(1, 16, B);
        h.store(Src::Raw(A), field as u32, Src::Raw(B), true);
        h.root(A);
        h.gc_until(2);
        h.settle();
        h.report("old_holder", |h| h.is_old(Src::Root(A)));

        // Run without background threads to model repeated flips while
        // the workers are busy or descheduled.
        h.mark_start();
        h.mark_step(2);
        for _ in 0..2 {
            emit_collection(h.g, &h.l);
            h.settle();
        }
        h.report("child_before_assist", |h| {
            h.load_address(Src::Root(A), field as u32);
            emit_marked(h.g);
        });
        h.report_counter("assists_after_two_flips", Counter::MarkFlipAssists);
        emit_collection(h.g, &h.l);
        h.report("child_after_assist", |h| {
            h.load_address(Src::Root(A), field as u32);
            emit_marked(h.g);
        });
        h.report_counter("assists_after_three_flips", Counter::MarkFlipAssists);
        h.report_counter("mark_after_three_flips", Counter::MarkActive);
        h.settle();
        emit_collection(h.g, &h.l);
        h.report("child_after_next_flip", |h| {
            h.load_address(Src::Root(A), field as u32);
            emit_marked(h.g);
        });
        h.report_counter("assists_after_four_flips", Counter::MarkFlipAssists);
        h.report_counter("overlaps", Counter::MarkYoungOverlaps);
        h.report_counter("max_overlaps", Counter::MarkMaxYoungOverlaps);
        h.report_counter("full_collections", Counter::FullCollections);
    }
    for (field, assists) in [(1000, 1), (9000, 2)] {
        let output = run(probe, field, false);
        assert_eq!(output.get("old_holder"), 1);
        assert_eq!(output.get("child_before_assist"), 0);
        assert_eq!(output.get("assists_after_two_flips"), 0);
        assert_eq!(output.get("assists_after_three_flips"), 1);
        assert_eq!(output.get("child_after_assist"), 2 - assists);
        assert_eq!(output.get("mark_after_three_flips"), assists - 1);
        if assists == 2 {
            assert_eq!(output.get("child_after_next_flip"), 1);
        }
        assert_eq!(output.get("assists_after_four_flips"), assists);
        assert_eq!(output.get("overlaps"), assists + 1);
        assert_eq!(output.get("max_overlaps"), assists + 1);
        assert_eq!(output.get("full_collections"), 0);
    }
}

/// A tiny previous mark cannot predict the field count of a newly allocated
/// wide record. With the workers descheduled, its last edge is still pending
/// after eight Young flips. The ninth must wait for validation, not abandon it.
#[test]
fn an_underestimated_old_mark_cannot_span_a_ninth_young_flip() {
    const LAST: u32 = (1 << 17) - 1;
    const BUFFERED: u32 = 4;
    const CHILD: u32 = 5;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, HEAP_PAGE_BYTES, A);
        h.root(A);
        h.mark_start();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.settle();

        h.alloc(2, (u64::from(LAST) + 1) * 8, B);
        h.root(B);
        h.alloc(1, HEAP_PAGE_BYTES, C);
        h.store(Src::Root(B), LAST, Src::Raw(C), true);
        h.alloc(2, HEAP_PAGE_BYTES, BUFFERED);
        h.alloc(1, HEAP_PAGE_BYTES, CHILD);
        h.store(Src::Raw(BUFFERED), 0, Src::Raw(CHILD), true);
        h.store(Src::Root(B), LAST - 1, Src::Raw(BUFFERED), true);
        h.mark_start();
        h.repeat(8, |h| {
            emit_collection(h.g, &h.l);
            h.settle();
        });
        h.report_counter("active_at_limit", Counter::MarkActive);
        h.report("pending_child", |h| h.marked(Src::Raw(C)));
        // The first mark-finish attempt publishes this buffer. A second
        // pass has to trace its child before the mark can validate.
        h.store(Src::Root(B), LAST - 1, Src::Null, true);
        h.report("pending_buffer", |h| h.marked(Src::Raw(BUFFERED)));
        emit_collection(h.g, &h.l);
        h.report_counter("max_overlaps", Counter::MarkMaxYoungOverlaps);
        h.report_counter("active_after_flip", Counter::MarkActive);
        h.report_counter("drains", Counter::MarkDrains);
        h.report_counter("full", Counter::FullCollections);
        h.report("marked_child", |h| h.marked(Src::Raw(C)));
        h.report("buffered_child", |h| h.marked(Src::Raw(CHILD)));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("active_at_limit"), 1);
    assert_eq!(output.get("pending_child"), 0);
    assert_eq!(output.get("pending_buffer"), 0);
    assert_eq!(output.get("max_overlaps"), 8);
    assert_eq!(output.get("active_after_flip"), 0);
    assert_eq!(output.get("drains"), 0);
    assert_eq!(output.get("full"), 0);
    assert_eq!(output.get("marked_child"), 1);
    assert_eq!(output.get("buffered_child"), 1);
}

/// The Old lane ignores a Young root, so either slice order traces the Old
/// holder and no order marks the Young child.
#[test]
fn the_old_lane_queues_no_young_holder_in_either_slice_order() {
    const YOUNG_HOLDER: u32 = 4;
    fn probe(g: &mut X64Runtime, assist: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, A);
        h.alloc(1, 16, B);
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.root(A);
        h.gc_until(2);
        h.settle();
        h.report("old_holder", |h| h.is_old(Src::Root(A)));
        h.alloc(2, 16, YOUNG_HOLDER);
        h.alloc(1, 16, C);
        h.store(Src::Raw(YOUNG_HOLDER), 0, Src::Raw(C), true);
        h.root(YOUNG_HOLDER);

        h.mark_start();
        h.mark_step(2); // Both roots are visited; only the Old one is queued.
        // One holder fits in this slice.
        if assist != 0 {
            h.g.call_label(h.l.lock);
            emit_scan_budget(h.g, 1);
            h.g.call_label(h.l.mark_assist_loop);
            h.g.call_label(h.l.unlock);
        } else {
            h.mark_step(1);
        }
        h.report("old_child_marked", |h| {
            h.load_address(Src::Root(A), 0);
            emit_marked(h.g);
        });
        h.report("young_child_marked", |h| h.marked(Src::Raw(C)));
        h.drain_marks();
        h.report("young_child_after_drain", |h| h.marked(Src::Raw(C)));
    }
    for assist in [0, 1] {
        let output = run(probe, assist, false);
        assert_eq!(output.get("old_holder"), 1);
        assert_eq!(output.get("old_child_marked"), 1);
        assert_eq!(output.get("young_child_marked"), 0);
        assert_eq!(output.get("young_child_after_drain"), 0);
    }
}

/// Y (Young, rooted) holds C (Young). The Old lane never traces Y, so the
/// promotions of Y and C during the trace must be black: the boundary walk
/// read their fields before the flip, and nothing will trace them later.
/// The partial Old record A keeps the trace active across both flips.
#[test]
fn a_promotion_during_an_old_trace_is_born_black() {
    const Y: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, 16, Y);
        h.alloc(2, 16, C);
        h.store(Src::Raw(Y), 0, Src::Raw(C), true);
        h.root(A);
        h.root(Y);
        h.mark_start();
        h.mark_step(3); // both roots and the beginning of A
        h.report("child_marked_while_young", |h| h.marked(Src::Raw(C)));
        for _ in 0..2 {
            emit_collection(h.g, &h.l);
            h.settle();
        }
        h.report_counter("mark_active", Counter::MarkActive);
        h.report_counter("overlaps", Counter::MarkYoungOverlaps);
        h.report_counter("full_collections", Counter::FullCollections);
        h.report("holder_promoted", |h| h.is_old(Src::Root(Y)));
        h.report("child_promoted", |h| h.field_is_old(Src::Root(Y), 0));
        h.report("holder_marked", |h| h.marked(Src::Root(Y)));
        h.report("child_marked", |h| {
            h.load_address(Src::Root(Y), 0);
            emit_marked(h.g);
        });
        h.drain_marks();
        h.report_counter("unmarked_copied", Counter::Unmarked);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("child_marked_while_young"), 0);
    assert_eq!(output.get("mark_active"), 1, "{}", output.text());
    assert_eq!(output.get("overlaps"), 2);
    assert_eq!(output.get("full_collections"), 0);
    assert_eq!(output.get("holder_promoted"), 1);
    assert_eq!(output.get("child_promoted"), 1);
    assert_eq!(output.get("holder_marked"), 1);
    assert_eq!(output.get("child_marked"), 1);
    assert_eq!(output.get("unmarked_copied"), 0);
}

#[test]
fn an_overwritten_young_referent_is_not_kept_by_the_old_lane_during_remap() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 8192, A);
        h.root(A);
        h.gc_until(2);
        h.settle();
        h.alloc(2, 16, B);
        h.weak_new(Src::Raw(B));
        h.keep(B_AGAIN);
        h.store(Src::Root(A), 1000, Src::Raw(B), true);
        h.mark_start();
        h.mark_step(2);
        emit_collection(h.g, &h.l);

        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, 2); // the frame root and suspended cursor
        h.g.call_label(h.l.cheney);
        h.g.call_label(h.l.unlock);
        h.report("source_address", |h| h.value(Src::Raw(B)));
        h.report("field_before_overwrite", |h| {
            h.load_address(Src::Root(A), 1000)
        });
        h.store(Src::Root(A), 1000, Src::Null, true);
        h.settle();
        h.report("weak_after_relocation", |h| {
            h.weak_value(B_AGAIN);
        });
    }
    let output = run(probe, 0, false);
    assert_eq!(
        output.get("field_before_overwrite"),
        output.get("source_address")
    );
    // The Old lane records no Young referent, so the overwrite leaves B
    // only weakly reachable. Its from-space source is never handed out.
    assert_eq!(output.get("weak_after_relocation"), 0);
}

#[test]
fn the_old_marker_publishes_cross_generation_edges_during_young_relocation() {
    const OTHER_YOUNG: u32 = 4;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, A);
        h.alloc(2, 16, C);
        h.store(Src::Raw(A), 1, Src::Raw(C), true);
        h.root(A);
        h.gc_until(2);
        h.settle();
        h.load_address(Src::Root(A), 1);
        h.keep(C);
        h.report("old_holder", |h| h.is_old(Src::Root(A)));
        h.report("old_target", |h| h.is_old(Src::Raw(C)));
        h.alloc(2, 16, B);
        h.weak_new(Src::Raw(B));
        h.keep(B_AGAIN);
        h.store(Src::Root(A), 0, Src::Raw(B), true);
        h.alloc(1, 16, OTHER_YOUNG);
        h.root(OTHER_YOUNG);

        h.mark_start();
        h.mark_step(2); // Queue both roots and leave the Old holder's fields untraced.
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, 2); // The two frame roots; the Old lane queues no Young root.
        h.g.call_label(h.l.cheney);
        h.g.call_label(h.l.unlock);
        h.report_counter("young_phase_open", Counter::PhaseOpen);
        h.report("young_word_at_source", |h| h.load_address(Src::Root(A), 0));
        h.report("young_source", |h| h.value(Src::Raw(B)));
        h.g.call_label(h.l.mark_help);
        h.report("old_mark_during_young", |h| h.marked(Src::Raw(C)));
        h.report("young_mark_at_source", |h| h.marked(Src::Raw(B)));
        h.report_counter("young_phase_after_mark", Counter::PhaseOpen);
        h.report_counter(
            "old_fields_during_young",
            Counter::OldFieldsMarkedDuringYoung,
        );

        // Drop the remembered edge before the collector scans it.
        h.store(Src::Root(A), 0, Src::Null, true);
        h.g.call_label(h.l.lock);
        emit_finish_with_mark_lease(h.g, &h.l);
        h.g.call_label(h.l.unlock);
        h.report_counter("young_phase_while_batch_leased", Counter::PhaseOpen);
        h.settle();
        h.report_counter("young_phase_after_publication", Counter::PhaseOpen);
        h.drain_marks();
        h.report("young_target_after_relocation", |h| {
            h.weak_value(B_AGAIN);
        });
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("old_holder"), 1);
    assert_eq!(output.get("old_target"), 1);
    assert_eq!(output.get("young_phase_open"), 1);
    assert_eq!(
        output.get("young_word_at_source"),
        output.get("young_source")
    );
    assert_eq!(output.get("old_mark_during_young"), 1);
    // The helper publishes the Young edge too, and the Old lane ignores it.
    assert_eq!(output.get("young_mark_at_source"), 0);
    assert_eq!(output.get("young_phase_after_mark"), 1);
    assert_eq!(output.get("old_fields_during_young"), 2);
    assert_eq!(output.get("young_phase_while_batch_leased"), 1);
    assert_eq!(output.get("young_phase_after_publication"), 0);
    // Nothing kept B once its only edge was dropped before the scan.
    assert_eq!(output.get("young_target_after_relocation"), 0);
}

#[test]
fn mark_trigger_adjusts_with_headroom_and_has_bounds() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.report_counter("initial", Counter::MarkTriggerPages);
        for (name, pages, steps) in [
            ("finished_early", 96, 1),
            ("middle_band", 180, 1),
            ("finished_late", 240, 1),
            ("later_bound", 96, 20),
            ("earlier_bound", 240, 20),
        ] {
            for _ in 0..steps {
                h.mark_start();
                h.drain_marks();
                h.g.call_label(h.l.lock);
                emit_mark_finish_sample(h.g, pages);
                emit_mark_validation(h.g);
                h.g.call_label(h.l.unlock);
            }
            h.report_counter(name, Counter::MarkTriggerPages);
        }
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("initial"), 64);
    assert_eq!(output.get("finished_early"), 72);
    assert_eq!(output.get("middle_band"), 72);
    assert_eq!(output.get("finished_late"), 64);
    assert_eq!(output.get("later_bound"), 128);
    assert_eq!(output.get("earlier_bound"), 16);
}

#[test]
fn a_mark_quantum_can_resume_inside_a_large_object() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A); // Old records and referents
        h.alloc(1, HEAP_PAGE_BYTES, B);
        h.alloc(1, HEAP_PAGE_BYTES, C);
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.store(Src::Raw(A), 1000, Src::Raw(C), true);
        h.root(A);
        h.mark_start();
        h.mark_step(2); // one root and the beginning of its object
        h.report("near_after_first_step", |h| h.marked(Src::Raw(B)));
        h.report("far_after_first_step", |h| h.marked(Src::Raw(C)));
        h.drain_marks();
        h.report("far_after_resume", |h| h.marked(Src::Raw(C)));
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("near_after_first_step"), 1);
    assert_eq!(output.get("far_after_first_step"), 0);
    assert_eq!(output.get("far_after_resume"), 1);
}

#[test]
fn the_second_mark_worker_resumes_its_cursor_across_young_flips() {
    fn probe(g: &mut X64Runtime, primary_takes_over: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A); // Old records and referents
        h.alloc(1, HEAP_PAGE_BYTES, B);
        h.alloc(1, HEAP_PAGE_BYTES, C);
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.store(Src::Raw(A), 1000, Src::Raw(C), true);
        h.root(A);
        h.mark_start();
        h.mark_step(1); // queue A without starting its field scan
        h.g.call_label(h.l.mark_help);
        h.report_counter("first_batch", Counter::MarkHelperFields);
        h.report("marked_near", |h| h.marked(Src::Raw(B)));
        h.report("marked_far_before_move", |h| h.marked(Src::Raw(C)));

        for _ in 0..2 {
            emit_collection(h.g, &h.l);
            h.settle();
        }
        h.report_counter("helper_remaps", Counter::MarkHelperRemaps);
        h.report("old_holder", |h| h.is_old(Src::Root(A)));
        if primary_takes_over != 0 {
            h.drain_marks();
        } else {
            h.repeat(15, |h| h.g.call_label(h.l.mark_help));
        }
        h.report_counter("fields_after_resume", Counter::MarkHelperFields);
        h.report("marked_far_after_resume", |h| {
            h.load_address(Src::Root(A), 1000);
            emit_marked(h.g);
        });
    }
    for (primary_takes_over, fields) in [(0, 1024), (1, 64)] {
        let output = run(probe, primary_takes_over, false);
        assert_eq!(output.get("first_batch"), 64);
        assert_eq!(output.get("marked_near"), 1);
        assert_eq!(output.get("marked_far_before_move"), 0);
        assert_eq!(output.get("helper_remaps"), 2);
        assert_eq!(output.get("old_holder"), 1);
        assert_eq!(output.get("fields_after_resume"), fields);
        assert_eq!(output.get("marked_far_after_resume"), 1);
    }
}

#[test]
fn an_empty_mark_stack_cannot_hide_a_partially_scanned_object() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 8192, A);
        h.alloc(2, 16, C);
        h.store(Src::Raw(A), 1000, Src::Raw(C), true);
        h.root(A);
        h.mark_start();
        h.mark_step(2);
        // A has been popped, and its only child lies beyond the cursor.
        h.g.call_label(h.l.lock);
        emit_mark_validation(h.g);
        h.g.call_label(h.l.unlock);
        h.report_counter("mark_valid", Counter::MarkValid);
        h.report_counter("mark_drains", Counter::MarkDrains);
        h.report_counter("mark_trigger", Counter::MarkTriggerPages);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("mark_valid"), 0);
    assert_eq!(output.get("mark_drains"), 1);
    assert_eq!(output.get("mark_trigger"), 56);
}

/// A.f0 = B (B reachable only through A); a mark cycle starts; the mutator
/// picks B up through A.f0 into a *new* root (created after the snapshot, so
/// the cycle never scans it); then A.f0 is overwritten with C. `arg` 0 uses
/// the real `field_store`; 1 is the negative control, a plain store that
/// skips the SATB pre-barrier. The marker is then drained and a real full
/// collection follows, which counts any live object the mark missed.
fn overwrite_while_marking(g: &mut X64Runtime, arg: u64) {
    let barrier = arg == 0;
    let mut h = H::begin(g);
    h.alloc(2, HEAP_PAGE_BYTES, A); // Old: the Old lane marks these
    h.alloc(2, HEAP_PAGE_BYTES, B);
    h.alloc(2, HEAP_PAGE_BYTES, C);
    h.set_scalar(Src::Raw(B), 1, MAGIC_B);
    h.store(Src::Raw(A), 0, Src::Raw(B), true);
    h.root(A);
    h.root(C);
    h.mark_start();
    h.report("b_marked_at_start", |h| h.marked(Src::Raw(B)));
    h.report_counter("marked_at_start", Counter::Marked);
    h.report_counter("requests_at_start", Counter::WorkRequests);
    h.report_counter("mark_active", Counter::MarkActive);
    h.load_address(Src::Root(A), 0);
    h.keep(B_AGAIN);
    h.root(B_AGAIN);
    h.store(Src::Root(A), 0, Src::Root(C), barrier);
    h.report("b_marked_before_flush", |h| h.marked(Src::Raw(B)));
    h.g.call_label(h.l.flush_satb);
    h.report("b_marked_after_store", |h| h.marked(Src::Raw(B)));
    h.report_counter("marked_after_store", Counter::Marked);
    h.report_counter("requests_after_store", Counter::WorkRequests);
    h.drain_marks();
    h.report("b_marked_after_drain", |h| h.marked(Src::Raw(B)));
    h.report("c_marked_after_drain", |h| h.marked(Src::Root(C)));
    h.report("a_marked_after_drain", |h| h.marked(Src::Root(A)));
    // A full collection copies Old objects, so it can count a missed one.
    emit_full_collection(h.g, &h.l);
    h.settle();
    h.report_counter("collections", Counter::Collections);
    h.report_counter("unmarked_copied", Counter::Unmarked);
    h.report("b_magic_after_gc", |h| {
        h.load(Src::Root(B_AGAIN), 1);
    });
    h.report("a_f0_is_c", |h| h.field_is(Src::Root(A), 0, Src::Root(C)));
}

#[test]
fn satb_prebarrier_marks_the_overwritten_referent() {
    let o = run(overwrite_while_marking, 0, false);
    assert_eq!(o.get("mark_active"), 1, "{}", o.text());
    // B is only reachable through A.f0 and A has not been traced yet.
    assert_eq!(o.get("b_marked_at_start"), 0);
    assert_eq!(o.get("b_marked_before_flush"), 0);
    // Publishing the mutator's batch marks B once.
    assert_eq!(o.get("b_marked_after_store"), 1);
    assert_eq!(
        o.get("requests_after_store"),
        o.get("requests_at_start") + 1
    );
    assert_eq!(
        o.get("marked_after_store"),
        o.get("marked_at_start") + 1,
        "the SATB mark is counted exactly once: {}",
        o.text()
    );
    assert_eq!(o.get("b_marked_after_drain"), 1);
    assert_eq!(o.get("a_marked_after_drain"), 1);
    assert_eq!(o.get("c_marked_after_drain"), 1);
    // The relocation that follows copies no object the mark missed.
    assert!(o.get("collections") >= 1);
    assert_eq!(o.get("unmarked_copied"), 0, "{}", o.text());
    assert_eq!(o.get("b_magic_after_gc"), MAGIC_B as i64);
    assert_eq!(o.get("a_f0_is_c"), 1);
}

#[test]
fn without_the_prebarrier_the_same_overwrite_loses_the_object() {
    // Negative control: identical program, but the store bypasses
    // `field_store`. B is live (a post-snapshot root holds it) yet the mark
    // never reaches it, and the relocation pause counts the violation.
    let o = run(overwrite_while_marking, 1, false);
    assert_eq!(o.get("b_marked_at_start"), 0);
    assert_eq!(o.get("b_marked_after_store"), 0, "{}", o.text());
    assert_eq!(o.get("marked_after_store"), o.get("marked_at_start"));
    assert_eq!(o.get("b_marked_after_drain"), 0, "{}", o.text());
    assert_eq!(o.get("c_marked_after_drain"), 1);
    assert!(o.get("collections") >= 1);
    assert!(
        o.get("unmarked_copied") >= 1,
        "a live, unmarked object must be reported: {}",
        o.text()
    );
    // Copying is reachability-driven, so the data itself still survives.
    assert_eq!(o.get("b_magic_after_gc"), MAGIC_B as i64);
}

/// Overwrites that must not mark: null, an external/scalar word, and any
/// overwrite while no mark cycle is active.
fn overwrites_that_do_not_mark(g: &mut X64Runtime, _arg: u64) {
    let mut h = H::begin(g);
    h.alloc(2, 16, A);
    h.alloc(2, 16, B);
    h.alloc(2, 16, C);
    h.store(Src::Raw(A), 0, Src::Raw(B), true);
    h.store(Src::Raw(A), 1, Src::Imm(0x1235), true);
    h.root(A);
    h.root(C);
    // No mark cycle: the overwrite of B does not mark it.
    h.store(Src::Root(A), 0, Src::Root(C), true);
    h.report("b_marked_without_cycle", |h| h.marked(Src::Raw(B)));
    h.report_counter("marked_without_cycle", Counter::Marked);
    h.mark_start();
    // The root snapshot is taken by the marker, not by the pause: let it
    // visit the roots (A and C) before the stores below.
    h.drain_marks();
    h.report_counter("marked_at_start", Counter::Marked);
    h.report_counter("requests_at_start", Counter::WorkRequests);
    // Previous value null: nothing to mark.
    h.store(Src::Root(A), 0, Src::Null, true);
    h.report_counter("tickets_before_null_store", Counter::MarkLockTickets);
    h.store(Src::Root(A), 0, Src::Root(C), true);
    h.report_counter("tickets_after_null_store", Counter::MarkLockTickets);
    h.report("a_f0_is_c", |h| h.field_is(Src::Root(A), 0, Src::Root(C)));
    // Previous value a scalar outside the heap: nothing to mark.
    h.store(Src::Root(A), 1, Src::Null, true);
    h.report_counter("marked_after_stores", Counter::Marked);
    h.report_counter("requests_after_stores", Counter::WorkRequests);
    h.report("b_marked_after_stores", |h| h.marked(Src::Raw(B)));
}

#[test]
fn overwriting_null_scalars_or_outside_a_cycle_marks_nothing() {
    let o = run(overwrites_that_do_not_mark, 0, false);
    assert_eq!(o.get("b_marked_without_cycle"), 0, "{}", o.text());
    assert_eq!(o.get("marked_without_cycle"), 0);
    assert_eq!(o.get("requests_after_stores"), o.get("requests_at_start"));
    assert_eq!(o.get("a_f0_is_c"), 1);
    assert_eq!(
        o.get("tickets_after_null_store"),
        o.get("tickets_before_null_store")
    );
    // Overwriting A.f0 (= C, already marked as a root) during the cycle is
    // the only SATB mark candidate, and it is already marked.
    assert_eq!(
        o.get("marked_after_stores"),
        o.get("marked_at_start"),
        "{}",
        o.text()
    );
    assert_eq!(o.get("b_marked_after_stores"), 0);
}

/// O (Old) is reachable only through the Young record Y. The Old lane does
/// not trace Y, so O must come from the boundary walk of the Young pages
/// present at the mark start. D (Old) is unreachable and stays unmarked.
/// The mark then drives Old reclamation, which must keep O intact.
///
/// `mode` 1 flips Young right after the mark start. Modes 2 and 3 first
/// walk a few objects with a tiny budget, so Y is still unwalked, then
/// flip. The flip does not run the walk: it stays pending over the
/// snapshot pages (now from-space), and the relocation phase stays open
/// until the walk is complete. In mode 3 the mutator first moves O into a
/// new root and drops Y, so Y dies at the flip: only the from-space walk
/// of Y still offers O.
/// Mode 4 settles through the exit verification path instead of allocating
/// to advance the boundary walk.
#[test]
fn an_old_object_reachable_only_from_young_survives_the_old_mark() {
    use crate::portable_asm::Reg as R;
    const O: u32 = 4;
    const D: u32 = 5;
    const Y: u32 = 6;
    const R2: u32 = 7;
    const FILLER: u32 = 8;
    fn probe(g: &mut X64Runtime, mode: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, O);
        h.set_scalar(Src::Raw(O), 1, MAGIC_B);
        h.alloc(2, HEAP_PAGE_BYTES, D);
        // Young records ahead of Y keep a tiny walk budget away from it.
        for _ in 0..8 {
            h.alloc(2, 16, FILLER);
        }
        h.alloc(2, 16, Y);
        h.store(Src::Raw(Y), 0, Src::Raw(O), true);
        h.root(Y);
        h.report("holder_young", |h| h.is_old(Src::Root(Y)));
        h.report("referent_old", |h| h.is_old(Src::Raw(O)));
        h.mark_start();
        h.report_counter("walk_pending_at_start", Counter::OldBoundaryPending);
        if mode >= 2 {
            h.boundary_step(1);
            h.report_counter("walk_pending_after_step", Counter::OldBoundaryPending);
            h.report("referent_marked_after_step", |h| {
                h.load_address(Src::Root(Y), 0);
                emit_marked(h.g);
            });
        }
        if mode == 3 {
            // O moves to a root made after the snapshot, and Y dies.
            h.load_barriered(Src::Root(Y), 0);
            h.keep(R2);
            h.root(R2);
            h.g.mov_imm64(R::V0, 0);
            h.set_root(Y);
        }
        if mode != 0 {
            emit_collection(h.g, &h.l);
            h.report_counter("walk_pending_after_flip", Counter::OldBoundaryPending);
            h.report_counter("phase_open_after_flip", Counter::PhaseOpen);
            h.report_counter("mark_active_after_flip", Counter::MarkActive);
            if mode == 4 {
                let verify = h.g.gc_gen.as_ref().unwrap().labels.verify;
                h.g.call_label(verify);
                h.report_counter("phase_open_after_verify", Counter::PhaseOpen);
            } else {
                h.settle();
            }
            h.report_counter("walk_pending_after_settle", Counter::OldBoundaryPending);
            // From-space is reclaimed once the phase has closed.
            h.g.call_label(h.l.reclaim_all);
        }
        h.drain_marks();
        h.report_counter("walk_pending_after_drain", Counter::OldBoundaryPending);
        h.report_counter("walked_objects", Counter::OldBoundaryObjects);
        let holder = if mode == 3 { R2 } else { Y };
        if mode != 3 {
            h.report("holder_marked", |h| h.marked(Src::Root(Y)));
            h.report("referent_marked", |h| {
                h.load_address(Src::Root(Y), 0);
                emit_marked(h.g);
            });
        } else {
            h.report("referent_marked", |h| h.marked(Src::Root(R2)));
        }
        h.report("dead_marked", |h| h.marked(Src::Raw(D)));
        h.g.call_label(h.l.mark_finish);
        h.g.call_label(h.l.reclaim_all);
        h.report_counter("mark_cut", Counter::MarkCut);
        if mode == 3 {
            h.report("referent_magic", |h| {
                h.value(Src::Root(holder));
                h.g.load_ptr(R::V0, R::V0, 8);
            });
        } else {
            h.report("referent_magic", |h| h.deref_field(Src::Root(holder), 0, 1));
        }
        h.report_counter("unmarked_copied", Counter::Unmarked);
    }
    for mode in [0, 1, 2, 3, 4] {
        let output = run(probe, mode, false);
        let text = output.text();
        assert_eq!(output.get("holder_young"), 0, "{text}");
        assert_eq!(output.get("referent_old"), 1, "{text}");
        assert_eq!(output.get("walk_pending_at_start"), 1, "{text}");
        if mode >= 2 {
            assert_eq!(output.get("walk_pending_after_step"), 1, "{text}");
            assert_eq!(output.get("referent_marked_after_step"), 0, "{text}");
        }
        if mode != 0 {
            assert_eq!(output.get("walk_pending_after_flip"), 1, "{text}");
            assert_eq!(output.get("phase_open_after_flip"), 1, "{text}");
            assert_eq!(output.get("mark_active_after_flip"), 1, "{text}");
            assert_eq!(output.get("walk_pending_after_settle"), 0, "{text}");
        }
        if mode == 4 {
            assert_eq!(output.get("phase_open_after_verify"), 0, "{text}");
        }
        assert_eq!(output.get("walk_pending_after_drain"), 0, "{text}");
        assert!(output.get("walked_objects") >= 1, "{text}");
        if mode != 3 {
            assert_eq!(output.get("holder_marked"), 0, "{text}");
        }
        assert_eq!(output.get("referent_marked"), 1, "{text}");
        assert_eq!(output.get("dead_marked"), 0, "{text}");
        assert_eq!(output.get("mark_cut"), 2, "{text}");
        assert_eq!(output.get("referent_magic"), MAGIC_B as i64, "{text}");
        assert_eq!(output.get("unmarked_copied"), 0, "{text}");
    }
}
