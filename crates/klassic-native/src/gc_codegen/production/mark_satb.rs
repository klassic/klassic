//! SATB recording for the concurrent mark: the pre-barrier that keeps an
//! overwritten referent and the per-mutator buffer flush. One buffer holds
//! the referents of both generations; each is routed by its address to the
//! lane of its generation (completion-plan step 1.5). Split from `mark.rs`.
use super::{HeapGeometry, Labels, d, lane, worker::WorkerLabels};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

pub(super) use super::mark_bits::test as test_mark;
use super::threads::{SATB_CAPACITY, TH_SATB_SLOTS, TH_SATB_TOP, TH_SELF};

/// Jump to `skip` unless the lane of the referent's generation (V2 =
/// payload offset, preserved) is active: a Young referent belongs to the
/// Young lane and an Old one to the Old lane. Clobbers V0.
fn unless_lane_active<E: PortableAsm>(a: &mut E, g: &HeapGeometry, skip: E::TextLabel) {
    let old = a.create_text_label();
    let gated = a.create_text_label();
    super::scan::page_generation(a, g, R::V2, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, old);
    a.load_ptr_disp32(R::V0, R::V3, d(lane::YOUNG.active));
    a.jmp_label(gated);
    a.bind_text_label(old);
    a.load_ptr_disp32(R::V0, R::V3, d(lane::OLD.active));
    a.bind_text_label(gated);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
}

/// Mark an overwritten or weakly loaded reference (V2 = payload offset)
/// in the lane of its generation, or drop it when that lane is not
/// active (it finished, was abandoned, or never started). Rearm a drained
/// lane only if it has work. The caller holds the collector lock.
pub(super) fn enqueue_barrier<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    w: &WorkerLabels<E::TextLabel>,
) {
    let known = a.create_text_label();
    let old = a.create_text_label();
    super::scan::page_generation(a, g, R::V2, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, old);
    for (lane, mark_ref, next) in [
        (&lane::YOUNG, w.young_mark_ref, Some(old)),
        (&lane::OLD, w.mark_ref, None),
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(lane.active));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, known);
        a.call_label(mark_ref);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, known);
        super::store_rt_imm(a, lane.done, 0);
        super::worker::request_work(a);
        if let Some(next) = next {
            a.jmp_label(known);
            a.bind_text_label(next);
        }
    }
    a.bind_text_label(known);
}

/// Keep a previous referent (V2) before the overwrite, for the active lane
/// of its generation. On Linux the mutator owns a private buffer, which it
/// publishes before a rendezvous; the flush routes each entry by address.
/// The caller holds the collector lock.
pub(super) fn record_previous<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    record_previous_in(a, l, true);
}

/// Whether `record_previous_unlocked` can run without the collector lock:
/// only a mutator with a private SATB buffer can.
pub(super) fn records_without_lock<E: PortableAsm>(a: &E, l: &Labels<E::TextLabel>) -> bool {
    l.worker.is_some() && a.mutator_uses_tls()
}

/// `record_previous` without the collector lock (only where
/// `records_without_lock`). The append touches only this mutator's buffer,
/// and lanes start and finish only while this mutator is stopped or is the
/// one running the pause, so the gate cannot change under it. A stale
/// unmarked read of the mark bit only buffers a referent twice. A full
/// buffer is published through `flush_satb`, which takes the lock.
pub(super) fn record_previous_unlocked<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    debug_assert!(records_without_lock(a, l));
    record_previous_in(a, l, false);
}

fn record_previous_in<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, locked: bool) {
    let g = &l.geo;
    let Some(w) = &l.worker else {
        return;
    };
    if !a.mutator_uses_tls() {
        enqueue_barrier(a, g, w);
        return;
    }
    let done = a.create_text_label();
    unless_lane_active(a, g, done);
    let append = a.create_text_label();
    test_mark(a, g, R::V2, R::V6, R::V7);
    a.jcc_label(C::NotEqual, done);
    a.load_mutator_word(R::V1, R::V3, 0, TH_SATB_TOP);
    a.cmp_reg_imm32(R::V1, SATB_CAPACITY);
    a.jcc_label(C::Below, append);
    a.call_label(if locked {
        l.flush_satb_locked
    } else {
        l.flush_satb
    });
    a.mov_imm64(R::V1, 0);
    a.bind_text_label(append);
    a.load_mutator_word(R::V9, R::V3, 0, TH_SELF);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V9, R::V0);
    a.store_ptr_disp32(R::V9, TH_SATB_SLOTS, R::V2);
    a.add_reg_imm32(R::V1, 1);
    a.store_mutator_word(R::V3, 0, TH_SATB_TOP, R::V1);
    a.bind_text_label(done);
}

/// The mutator either flushes before becoming blocked or, on overflow,
/// inside the barrier that already owns the worker lock. Both entry
/// points preserve all registers.
pub(super) fn emit_satb_flush<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    a.bind_text_label(l.flush_satb);
    let Some(worker) = l.worker.as_ref().filter(|_| a.mutator_uses_tls()) else {
        a.bind_text_label(l.flush_satb_locked);
        a.ret();
        return;
    };
    a.push_reg(R::V0);
    a.push_reg(R::V3);
    super::load_runtime(a, runtime);
    let empty = a.create_text_label();
    a.load_mutator_word(R::V0, R::V3, 0, TH_SATB_TOP);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    if l.timing {
        // The wait for the lock is mutator time lost to the collector
        // outside any pause: report it (`barrier_waits`).
        let regs = [R::V1, R::V2, R::V6, R::V7, R::V8, R::V9, R::V10, R::V11];
        for reg in regs {
            a.push_reg(reg);
        }
        a.plat_read_monotonic_ns();
        a.push_reg(R::V0);
        a.call_label(worker.lock);
        a.plat_read_monotonic_ns();
        a.pop_reg(R::V1);
        a.sub_reg_reg(R::V0, R::V1);
        let waits = std::mem::offset_of!(super::Runtime, barrier_waits);
        let total = std::mem::offset_of!(super::Runtime, barrier_wait_total);
        let max = std::mem::offset_of!(super::Runtime, barrier_wait_max);
        a.increment_shared_word(R::V3, d(waits), R::V1);
        a.add_shared_word(R::V3, d(total), R::V0, R::V1);
        let keep = a.create_text_label();
        a.load_ptr_disp32(R::V1, R::V3, d(max));
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, keep);
        a.store_ptr_disp32(R::V3, d(max), R::V0);
        a.bind_text_label(keep);
        for reg in regs.into_iter().rev() {
            a.pop_reg(reg);
        }
    } else {
        a.call_label(worker.lock);
    }
    a.call_label(l.flush_satb_locked);
    a.call_label(worker.unlock);
    a.bind_text_label(empty);
    a.pop_reg(R::V3);
    a.pop_reg(R::V0);
    a.ret();

    a.bind_text_label(l.flush_satb_locked);
    let regs = [
        R::V0,
        R::V1,
        R::V2,
        R::V6,
        R::V7,
        R::V8,
        R::V9,
        R::V10,
        R::V11,
    ];
    for reg in regs {
        a.push_reg(reg);
    }
    a.load_mutator_word(R::V11, R::V3, 0, TH_SATB_TOP);
    a.load_mutator_word(R::V10, R::V3, 0, TH_SELF);
    a.add_reg_imm32(R::V10, TH_SATB_SLOTS);
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(next);
    a.test_reg_reg(R::V11, R::V11);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V2, R::V10, 0);
    enqueue_barrier(a, g, worker);
    a.add_reg_imm32(R::V10, 8);
    a.sub_reg_imm8(R::V11, 1);
    a.jmp_label(next);
    a.bind_text_label(done);
    a.store_mutator_word(R::V3, 0, TH_SATB_TOP, R::V11);
    for reg in regs.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}
