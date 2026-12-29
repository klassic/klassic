//! Completion-plan steps 1.4 and 1.5: the Young mark lane and the SATB
//! routing by generation, observed on the real emitted runtime.
use super::{H, Src, run};
use crate::X64Runtime;
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_full_collection, emit_is_old, emit_marked,
    emit_sample_old_pressure, emit_tenuring_collection, emit_young_mark_retry,
    emit_young_prediction, emit_young_size_sample,
};
use crate::portable_asm::{PortableAsm, Reg as R};

const A: u32 = 0;
const B: u32 = 1;
const C: u32 = 2;
const B_AGAIN: u32 = 3;
const Y: u32 = 4;
const Z: u32 = 5;
const D: u32 = 6;
const MAGIC: u64 = 0x5eed;

#[test]
fn retry_can_tenure_fresh_young_objects_without_moving_old() {
    fn probe(g: &mut X64Runtime, pressure: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 2 * HEAP_PAGE_BYTES, A);
        h.root(A);
        h.report("old_before", |h| h.value(Src::Root(A)));
        if pressure != 0 {
            let geometry = crate::gc_codegen::production::HeapGeometry::default();
            let header = size_of::<crate::gc_codegen::production::ObjectHeader>() as u64;
            let ballast = geometry.old_capacity() - 2 * HEAP_PAGE_BYTES - 2 * header - 16;
            h.alloc(1, ballast, B);
            h.root(B);
        }
        h.alloc(2, 16, Y);
        h.set_scalar(Src::Raw(Y), 1, MAGIC);
        h.store(Src::Root(A), 0, Src::Raw(Y), true);
        h.report("young_before", |h| h.field_is_old(Src::Root(A), 0));
        emit_tenuring_collection(h.g, &h.l);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("old_after", |h| h.value(Src::Root(A)));
        h.report("promoted", |h| h.field_is_old(Src::Root(A), 0));
        h.report("value", |h| h.deref_field(Src::Root(A), 0, 1));
        h.report_counter("full", Counter::FullCollections);
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("age_after_retry", Counter::YoungPromotionAge);
    }

    let output = super::observe(super::run_configured(probe, 0, false, true, false));
    let text = output.text();
    assert_eq!(output.get("young_before"), 0, "{text}");
    assert_eq!(output.get("promoted"), 1, "{text}");
    assert_eq!(output.get("old_before"), output.get("old_after"), "{text}");
    assert_eq!(output.get("value"), MAGIC as i64, "{text}");
    assert_eq!(output.get("full"), 0, "{text}");
    assert!(output.get("age_after_retry") >= 1, "{text}");

    let output = super::observe(super::run_configured(probe, 1, false, true, false));
    let text = output.text();
    assert_eq!(output.get("full"), 1, "{text}");
    assert_eq!(output.get("value"), MAGIC as i64, "{text}");
}

#[test]
fn young_flip_starts_before_exhaustion_when_prediction_is_due() {
    fn probe(g: &mut X64Runtime, cycle_ns: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC);
        h.root(A);
        emit_young_prediction(h.g, cycle_ns);
        // This binds about 235 of the 256 available Young pages.
        h.repeat(470, |h| h.alloc(1, 60_000, D));
        h.settle();
        h.report_counter("early", Counter::YoungEarlyCollections);
        h.report_counter("early_free_bytes", Counter::YoungEarlyFreeBytes);
        h.report_counter("collections", Counter::Collections);
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }

    let short = run(probe, 1_000, true);
    assert_eq!(short.get("early"), 0);
    assert_eq!(short.get("early_free_bytes"), 0);
    assert_eq!(short.get("collections"), 0);
    assert_eq!(short.get("payload"), MAGIC as i64);

    let long = run(probe, 100_000_000, true);
    assert_eq!(long.get("early"), 1);
    let free_bytes = long.get("early_free_bytes");
    assert!((HEAP_PAGE_BYTES as i64..=4 * 1024 * 1024).contains(&free_bytes));
    assert_eq!(free_bytes % HEAP_PAGE_BYTES as i64, 0);
    assert_eq!(long.get("collections"), 1);
    assert_eq!(long.get("payload"), MAGIC as i64);
}

#[test]
fn occupied_old_space_reduces_the_young_soft_target() {
    const MIB: u64 = 1 << 20;
    fn probe(g: &mut X64Runtime, old_bytes: u64) {
        g.gc_gen.as_mut().unwrap().labels.geo =
            crate::gc_codegen::production::HeapGeometry::for_config(&crate::NativeCompilerConfig {
                gc_soft_max: 24 * MIB,
                ..Default::default()
            })
            .unwrap();
        let mut h = H::begin(g);
        if old_bytes != 0 {
            h.alloc(1, old_bytes, A);
            h.root(A);
        }
        emit_young_prediction(h.g, 1_000);
        h.repeat(360, |h| h.alloc(1, 60_000, D));
        h.settle();
        h.report_counter("target", Counter::YoungSoftTargetBytes);
    }

    // A flip also requires the concurrent mark and reclamation work to
    // be ready. Check the target here and exercise the flip separately.
    let empty = run(probe, 0, true);
    assert_eq!(empty.get("target"), (24 * MIB) as i64);
    let occupied = run(probe, 8 * MIB, true);
    assert_eq!(occupied.get("target"), (16 * MIB) as i64);
}

#[test]
fn occupied_young_space_advances_the_old_soft_mark() {
    fn probe(g: &mut X64Runtime, young_pages: u64) {
        g.gc_gen.as_mut().unwrap().labels.geo =
            crate::gc_codegen::production::HeapGeometry::for_config(&crate::NativeCompilerConfig {
                gc_soft_max: 24 << 20,
                ..Default::default()
            })
            .unwrap();
        let mut h = H::begin(g);
        let runtime = h.g.gc_gen.take().unwrap();
        h.report("old_pressure", |h| {
            emit_sample_old_pressure(h.g, &runtime.labels, young_pages)
        });
        h.g.gc_gen = Some(runtime);
    }

    assert_eq!(run(probe, 0, false).get("old_pressure"), 0);
    assert_eq!(run(probe, 128, false).get("old_pressure"), 1);
}

#[test]
fn tenuring_age_follows_the_young_copy_budget() {
    fn probe(g: &mut X64Runtime, post_snapshot_objects: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC);
        h.root(A);
        emit_collection(h.g, &h.l);
        h.settle();

        h.young_mark_start();
        h.drain_young();
        if post_snapshot_objects != 0 {
            h.repeat(post_snapshot_objects, |h| h.alloc(1, 60_000, D));
        }
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("cut_allocated_bytes", Counter::YoungCutAllocatedBytes);
        h.report_counter("threshold", Counter::YoungPromotionAge);
        h.report("promoted", |h| h.is_old(Src::Root(A)));
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }

    let room = run(probe, 0, false);
    assert_eq!(room.get("cut_allocated_bytes"), 0);
    assert_eq!(room.get("threshold"), 4);
    assert_eq!(room.get("promoted"), 0);
    assert_eq!(room.get("payload"), MAGIC as i64);

    // More than half of the default 32 MiB Young semispace is allocated
    // after the snapshot. The estimate reserves room for all of it.
    let burst = run(probe, 300, false);
    assert!(burst.get("cut_allocated_bytes") > 16 << 20);
    assert_eq!(burst.get("threshold"), 1);
    assert_eq!(burst.get("promoted"), 1);
    assert_eq!(burst.get("payload"), MAGIC as i64);
}

#[test]
fn tenuring_requires_headroom_to_raise_the_threshold_after_a_burst() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        for (name, count) in [("quiet", 0), ("burst", 280), ("near", 277), ("room", 272)] {
            h.young_mark_start();
            h.drain_young();
            if count > 0 {
                h.repeat(count, |h| h.alloc(1, 60_000, D));
            }
            emit_collection(h.g, &h.l);
            h.settle();
            h.report_counter(name, Counter::YoungPromotionAge);
        }
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("quiet"), 4);
    assert_eq!(output.get("burst"), 1);
    // The 277 objects fit with less than one spare page. At 272 there
    // is enough headroom to retain survivors longer again.
    assert_eq!(output.get("near"), 1, "{}", output.text());
    assert_eq!(output.get("room"), 4);
}

#[test]
fn young_capacity_ignores_small_dips_and_tracks_sustained_demand() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        let mut labels = h.g.gc_gen.as_ref().unwrap().labels.clone();
        labels.geo = crate::gc_codegen::production::HeapGeometry::new(1 << 30).unwrap();
        for (name, pages) in [
            ("floor", 0),
            ("growth", 50),
            ("dip", 49),
            ("quiet", 0),
            ("busy", 256),
            ("cap", 520),
            ("cooling", 0),
            ("back_to_floor", 0),
        ] {
            h.report(name, |h| emit_young_size_sample(h.g, &labels, pages));
        }
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("floor"), 256);
    // Eight allocation pages plus a copy page per page of survivors.
    assert_eq!(output.get("growth"), 450);
    assert_eq!(output.get("dip"), 450, "{}", output.text());
    assert_eq!(output.get("quiet"), 256);
    assert_eq!(output.get("busy"), 768);
    assert_eq!(output.get("cap"), 1024);
    assert_eq!(output.get("cooling"), 512);
    assert_eq!(output.get("back_to_floor"), 256);
}

#[test]
fn copy_budget_promotes_the_first_cohort_that_does_not_fit() {
    fn probe(g: &mut X64Runtime, source_age: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 60_000, A);
        h.root(A);
        for _ in 0..source_age {
            h.young_mark_start();
            h.drain_young();
            emit_collection(h.g, &h.l);
            h.settle();
        }
        h.young_mark_start();
        h.drain_young();
        // These objects fit in the estimated copy budget on their own,
        // but one more object of the same size exceeds the budget.
        h.repeat(277, |h| h.alloc(1, 60_000, D));
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("threshold", Counter::YoungPromotionAge);
        h.report("promoted", |h| h.is_old(Src::Root(A)));
    }

    for age in [2, 3] {
        let output = run(probe, age, false);
        assert_eq!(output.get("threshold"), age as i64, "{}", output.text());
        assert_eq!(output.get("promoted"), 1);
    }
}

#[test]
fn a_small_survivor_cohort_can_stay_young_for_four_flips() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC);
        h.root(A);
        for age in 0..=4 {
            h.young_mark_start();
            h.drain_young();
            emit_collection(h.g, &h.l);
            h.settle();
            h.report_counter(&format!("age_{age}_bytes"), Counter::YoungCutAgeBytes(age));
            h.report(&format!("old_after_age_{age}"), |h| h.is_old(Src::Root(A)));
        }
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }

    let output = run(probe, 0, false);
    for age in 0..=4 {
        let footprint = 16 + size_of::<crate::gc_codegen::production::ObjectHeader>() as i64;
        assert_eq!(output.get(&format!("age_{age}_bytes")), footprint);
        assert_eq!(
            output.get(&format!("old_after_age_{age}")),
            i64::from(age == 4)
        );
    }
    assert_eq!(output.get("payload"), MAGIC as i64);
}

/// O (Old, rooted) holds Y (Young) through a remembered slot, and Y holds Z.
/// Nothing else reaches Y or Z. D (Young) is unreachable. The Young lane
/// marks Y and Z through the remembered set, leaves D and every Old object
/// unmarked, and its cut is validated by the next flip and consumed by the
/// relocation: no copied Young object is unmarked and no entry is dropped.
#[test]
fn young_lane_marks_through_remembered_slots() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, 16, Y);
        h.alloc(2, 16, Z);
        h.alloc(2, 16, D);
        h.set_scalar(Src::Raw(Z), 1, MAGIC);
        h.store(Src::Raw(Y), 0, Src::Raw(Z), true);
        h.store(Src::Raw(A), 0, Src::Raw(Y), true);
        h.root(A);
        h.report("holder_old", |h| h.is_old(Src::Root(A)));
        h.young_mark_start();
        h.report_counter("remset_len", Counter::RemsetLen);
        h.report_counter("young_active", Counter::YoungMarkActive);
        h.report_counter("started", Counter::YoungMarksStarted);
        h.report_counter("roots_pending_at_start", Counter::RootsAnyPending);
        h.report_counter("old_active", Counter::MarkActive);
        h.report("y_marked_at_start", |h| {
            h.load_address(Src::Root(A), 0);
            emit_marked(h.g);
        });
        h.drain_young();
        h.report_counter("roots_pending_after_drain", Counter::RootsAnyPending);
        h.report("y_marked", |h| {
            h.load_address(Src::Root(A), 0);
            emit_marked(h.g);
        });
        h.report("z_marked", |h| h.marked(Src::Raw(Z)));
        h.report("dead_marked", |h| h.marked(Src::Raw(D)));
        h.report("holder_marked", |h| h.marked(Src::Root(A)));
        h.report_counter("young_marked", Counter::YoungMarked);
        h.report_counter("old_marked", Counter::Marked);
        h.alloc(1, 16, D);
        emit_collection(h.g, &h.l);
        h.report_counter("young_valid_after_flip", Counter::YoungMarkValid);
        h.report_counter("young_active_after_flip", Counter::YoungMarkActive);
        h.report_counter("completed", Counter::YoungMarksCompleted);
        h.report_counter("abandoned", Counter::YoungMarksAbandoned);
        h.report_counter("cut_age_0_bytes", Counter::YoungCutAgeBytes(0));
        h.report_counter("cut_allocated_bytes", Counter::YoungCutAllocatedBytes);
        h.settle();
        h.report_counter("young_valid_after_settle", Counter::YoungMarkValid);
        h.report_counter("unmarked_copied", Counter::Unmarked);
        h.report_counter("remset_dropped", Counter::RemsetDropped);
        h.report("z_magic", |h| {
            // A.f0 = Y, then Y.f0 = Z, both through the load barrier.
            h.load_barriered(Src::Root(A), 0);
            h.g.mov_reg_reg(R::V10, R::V0);
            h.g.load_ptr(R::V0, R::V10, 0);
            h.g.call_label(h.l.field_load);
            h.g.load_ptr(R::V0, R::V0, 8);
        });
        h.young_mark_start();
        h.drain_young();
        emit_collection(h.g, &h.l);
        h.report_counter("next_cut_age_0_bytes", Counter::YoungCutAgeBytes(0));
        h.report_counter("next_cut_age_1_bytes", Counter::YoungCutAgeBytes(1));
        h.settle();
        h.report("holder_child_old", |h| {
            h.load_address(Src::Root(A), 0);
            emit_is_old(h.g);
        });
        h.young_mark_start();
        h.drain_young();
        emit_collection(h.g, &h.l);
        h.report_counter("third_cut_age_2_bytes", Counter::YoungCutAgeBytes(2));
        h.settle();
        for _ in 0..2 {
            h.young_mark_start();
            h.drain_young();
            emit_collection(h.g, &h.l);
            h.settle();
        }
        h.report("holder_child_promoted", |h| {
            h.load_address(Src::Root(A), 0);
            emit_is_old(h.g);
        });
    }
    let output = run(probe, 0, false);
    let text = output.text();
    assert_eq!(output.get("holder_old"), 1, "{text}");
    assert_eq!(output.get("remset_len"), 1, "{text}");
    assert_eq!(output.get("young_active"), 1, "{text}");
    assert_eq!(output.get("started"), 1, "{text}");
    assert_eq!(output.get("roots_pending_at_start"), 1, "{text}");
    assert_eq!(output.get("old_active"), 0, "{text}");
    assert_eq!(output.get("y_marked_at_start"), 0, "{text}");
    assert_eq!(output.get("roots_pending_after_drain"), 0, "{text}");
    assert_eq!(output.get("y_marked"), 1, "{text}");
    assert_eq!(output.get("z_marked"), 1, "{text}");
    assert_eq!(output.get("dead_marked"), 0, "{text}");
    assert_eq!(output.get("holder_marked"), 0, "{text}");
    assert_eq!(output.get("young_marked"), 2, "{text}");
    assert_eq!(output.get("old_marked"), 0, "{text}");
    assert_eq!(output.get("young_valid_after_flip"), 1, "{text}");
    assert_eq!(output.get("young_active_after_flip"), 0, "{text}");
    assert_eq!(output.get("completed"), 1, "{text}");
    assert_eq!(output.get("abandoned"), 0, "{text}");
    let footprint = 16 + size_of::<crate::gc_codegen::production::ObjectHeader>() as i64;
    assert_eq!(output.get("cut_age_0_bytes"), 2 * footprint, "{text}");
    assert_eq!(output.get("cut_allocated_bytes"), footprint, "{text}");
    assert_eq!(output.get("next_cut_age_0_bytes"), 0, "{text}");
    assert_eq!(output.get("next_cut_age_1_bytes"), 2 * footprint, "{text}");
    assert_eq!(output.get("holder_child_old"), 0, "{text}");
    assert_eq!(output.get("third_cut_age_2_bytes"), 2 * footprint, "{text}");
    assert_eq!(output.get("holder_child_promoted"), 1, "{text}");
    assert_eq!(output.get("young_valid_after_settle"), 0, "{text}");
    assert_eq!(output.get("unmarked_copied"), 0, "{text}");
    assert_eq!(output.get("remset_dropped"), 0, "{text}");
    assert_eq!(output.get("z_magic"), MAGIC as i64, "{text}");
}

/// The Old lane traces A (Old) -> P (Old) while the Young lane traces the
/// Young object Y that A holds. Neither lane marks the other generation or
/// touches the other's stacks or counters. The flip validates the Young
/// lane and the Old trace continues across it.
#[test]
fn young_lane_runs_while_an_old_mark_is_active() {
    const P: u32 = 7;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, HEAP_PAGE_BYTES, P);
        h.alloc(2, 16, Y);
        h.store(Src::Raw(A), 0, Src::Raw(P), true);
        h.store(Src::Raw(A), 1, Src::Raw(Y), true);
        h.root(A);
        h.mark_start();
        h.young_mark_start();
        h.report_counter("old_active", Counter::MarkActive);
        h.report_counter("young_active", Counter::YoungMarkActive);
        h.report_counter("old_marked_before", Counter::Marked);
        h.drain_young();
        h.report_counter("old_marked_after_young", Counter::Marked);
        h.report_counter("old_stack_after_young", Counter::OldStackLen);
        h.report("y_marked", |h| {
            h.load_address(Src::Root(A), 1);
            emit_marked(h.g);
        });
        h.report("p_marked_by_young", |h| h.marked(Src::Raw(P)));
        h.report_counter("young_marked", Counter::YoungMarked);
        // A partial Old trace: the root A only.
        h.mark_step(1);
        h.report_counter("young_marked_after_old_step", Counter::YoungMarked);
        emit_collection(h.g, &h.l);
        h.report_counter("old_active_after_flip", Counter::MarkActive);
        h.report_counter("overlaps", Counter::MarkYoungOverlaps);
        h.report_counter("completed", Counter::YoungMarksCompleted);
        h.settle();
        h.drain_marks();
        h.report("p_marked", |h| {
            h.load_address(Src::Root(A), 0);
            emit_marked(h.g);
        });
        h.report_counter("unmarked_copied", Counter::Unmarked);
    }
    let output = run(probe, 0, false);
    let text = output.text();
    assert_eq!(output.get("old_active"), 1, "{text}");
    assert_eq!(output.get("young_active"), 1, "{text}");
    assert_eq!(
        output.get("old_marked_after_young"),
        output.get("old_marked_before"),
        "{text}"
    );
    assert_eq!(output.get("old_stack_after_young"), 0, "{text}");
    assert_eq!(output.get("y_marked"), 1, "{text}");
    assert_eq!(output.get("p_marked_by_young"), 0, "{text}");
    assert_eq!(output.get("young_marked"), 1, "{text}");
    assert_eq!(output.get("young_marked_after_old_step"), 1, "{text}");
    assert_eq!(output.get("old_active_after_flip"), 1, "{text}");
    assert_eq!(output.get("overlaps"), 1, "{text}");
    assert_eq!(output.get("completed"), 1, "{text}");
    assert_eq!(output.get("p_marked"), 1, "{text}");
    assert_eq!(output.get("unmarked_copied"), 0, "{text}");
}

/// A (Young, rooted) holds B (Young); both lanes are active. The mutator
/// moves B into a root made after both snapshots and overwrites A.f0. The
/// SATB record of B reaches the Young lane only: the Old lane's mark count
/// and stacks do not change. `barrier` 0 is the negative control, a plain
/// store: B stays unmarked and the relocation reports it.
fn overwrite_young_while_both_lanes_trace(g: &mut X64Runtime, arg: u64) {
    let barrier = arg == 0;
    let mut h = H::begin(g);
    h.alloc(2, 16, A);
    h.alloc(2, 16, B);
    h.alloc(2, 16, C);
    h.set_scalar(Src::Raw(B), 1, MAGIC);
    h.store(Src::Raw(A), 0, Src::Raw(B), true);
    h.root(A);
    h.root(C);
    h.mark_start();
    h.young_mark_start();
    h.report_counter("old_marked_at_start", Counter::Marked);
    h.load_address(Src::Root(A), 0);
    h.keep(B_AGAIN);
    h.root(B_AGAIN);
    h.store(Src::Root(A), 0, Src::Root(C), barrier);
    h.report("b_marked_before_flush", |h| h.marked(Src::Raw(B)));
    h.g.call_label(h.l.flush_satb);
    h.report("b_marked_after_flush", |h| h.marked(Src::Raw(B)));
    h.report_counter("young_marked_after_flush", Counter::YoungMarked);
    h.report_counter("young_stack_after_flush", Counter::YoungStackLen);
    h.report_counter("old_marked_after_flush", Counter::Marked);
    h.report_counter("old_stack_after_flush", Counter::OldStackLen);
    h.drain_young();
    h.report("b_marked_after_drain", |h| h.marked(Src::Raw(B)));
    emit_collection(h.g, &h.l);
    h.report_counter("completed", Counter::YoungMarksCompleted);
    h.settle();
    h.report_counter("unmarked_copied", Counter::Unmarked);
    h.report("b_magic", |h| h.load(Src::Root(B_AGAIN), 1));
}

#[test]
fn an_overwritten_young_reference_reaches_only_the_young_lane() {
    let o = run(overwrite_young_while_both_lanes_trace, 0, false);
    let text = o.text();
    assert_eq!(o.get("b_marked_before_flush"), 0, "{text}");
    assert_eq!(o.get("b_marked_after_flush"), 1, "{text}");
    assert_eq!(o.get("young_marked_after_flush"), 1, "{text}");
    assert_eq!(o.get("young_stack_after_flush"), 1, "{text}");
    assert_eq!(
        o.get("old_marked_after_flush"),
        o.get("old_marked_at_start"),
        "{text}"
    );
    assert_eq!(o.get("old_stack_after_flush"), 0, "{text}");
    assert_eq!(o.get("completed"), 1, "{text}");
    assert_eq!(o.get("unmarked_copied"), 0, "{text}");
    assert_eq!(o.get("b_magic"), MAGIC as i64, "{text}");
}

#[test]
fn without_the_prebarrier_the_young_lane_loses_an_overwritten_referent() {
    let o = run(overwrite_young_while_both_lanes_trace, 1, false);
    let text = o.text();
    assert_eq!(o.get("b_marked_after_flush"), 0, "{text}");
    assert_eq!(o.get("b_marked_after_drain"), 0, "{text}");
    assert_eq!(o.get("completed"), 1, "{text}");
    assert!(o.get("unmarked_copied") >= 1, "{text}");
    // Copying follows reachability, so B itself still survives.
    assert_eq!(o.get("b_magic"), MAGIC as i64, "{text}");
}

/// Model a mutator publishing its SATB buffer only when it parks. A has
/// already been scanned after losing B. The stop can record B, but scanning
/// B's field to find C must wait for the mutators to resume.
#[test]
fn a_late_young_satb_batch_reopens_tracing_outside_the_stop() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, A);
        h.alloc(2, 16, B);
        h.alloc(1, 16, C);
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.store(Src::Raw(B), 0, Src::Raw(C), true);
        h.root(A);
        h.young_mark_start();
        h.store(Src::Root(A), 0, Src::Null, true);
        h.young_mark_step(u64::MAX);
        h.report_counter("drained", Counter::YoungStackLen);
        h.report("buffered", |h| h.marked(Src::Raw(B)));
        h.g.call_label(h.l.flush_satb);
        h.report("retry", |h| emit_young_mark_retry(h.g));
        h.report_counter("still_active", Counter::YoungMarkActive);
        h.report_counter("queued", Counter::YoungStackLen);
        h.report("child_at_stop", |h| h.marked(Src::Raw(C)));
        emit_collection(h.g, &h.l);
        h.report("child_at_flip", |h| h.marked(Src::Raw(C)));
        h.report_counter("completed", Counter::YoungMarksCompleted);
        h.report_counter("abandoned", Counter::YoungMarksAbandoned);
    }
    let output = run(probe, 0, false);
    assert_eq!(output.get("drained"), 0);
    assert_eq!(output.get("buffered"), 0);
    assert_eq!(output.get("retry"), 1);
    assert_eq!(output.get("still_active"), 1);
    assert_eq!(output.get("queued"), 1);
    assert_eq!(output.get("child_at_stop"), 0);
    assert_eq!(output.get("child_at_flip"), 1);
    assert_eq!(output.get("completed"), 1);
    assert_eq!(output.get("abandoned"), 0);
}

/// A (Old, rooted) holds B (Old); both lanes are active. The mutator moves
/// B into a root made after both snapshots and overwrites A.f0. Its SATB
/// record is still buffered when the Young lane finishes at the flip: the
/// flush routes it to the Old lane, which marks B once drained.
#[test]
fn an_overwritten_old_reference_survives_a_young_lane_finish() {
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, HEAP_PAGE_BYTES, B);
        h.alloc(2, HEAP_PAGE_BYTES, C);
        h.set_scalar(Src::Raw(B), 1, MAGIC);
        h.store(Src::Raw(A), 0, Src::Raw(B), true);
        h.root(A);
        h.root(C);
        h.mark_start();
        h.young_mark_start();
        h.load_address(Src::Root(A), 0);
        h.keep(B_AGAIN);
        h.root(B_AGAIN);
        h.store(Src::Root(A), 0, Src::Root(C), true);
        h.report("b_marked_before_flip", |h| h.marked(Src::Raw(B)));
        h.report_counter("young_marked_before_flip", Counter::YoungMarked);
        // The Young lane drains without publishing the buffer.
        h.young_mark_step(u64::MAX);
        emit_collection(h.g, &h.l);
        h.report_counter("completed", Counter::YoungMarksCompleted);
        h.report_counter("old_active_after_flip", Counter::MarkActive);
        h.report("b_marked_after_flip", |h| h.marked(Src::Root(B_AGAIN)));
        h.settle();
        h.drain_marks();
        h.report("b_marked_after_drain", |h| h.marked(Src::Root(B_AGAIN)));
        h.report_counter("young_marked", Counter::YoungMarked);
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report_counter("unmarked_copied", Counter::Unmarked);
        h.report("b_magic", |h| h.load(Src::Root(B_AGAIN), 1));
    }
    let o = run(probe, 0, false);
    let text = o.text();
    assert_eq!(o.get("b_marked_before_flip"), 0, "{text}");
    assert_eq!(o.get("young_marked_before_flip"), 0, "{text}");
    assert_eq!(o.get("completed"), 1, "{text}");
    assert_eq!(o.get("old_active_after_flip"), 1, "{text}");
    assert_eq!(o.get("b_marked_after_flip"), 1, "{text}");
    assert_eq!(o.get("b_marked_after_drain"), 1, "{text}");
    assert_eq!(o.get("young_marked"), 0, "{text}");
    assert_eq!(o.get("unmarked_copied"), 0, "{text}");
    assert_eq!(o.get("b_magic"), MAGIC as i64, "{text}");
}
