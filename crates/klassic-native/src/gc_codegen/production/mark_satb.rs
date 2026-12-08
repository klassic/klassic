//! SATB recording for the concurrent mark: the pre-barrier that keeps an
//! overwritten referent and the per-mutator buffer flush. Split from
//! `mark.rs`.
use super::{Labels, lane};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

pub(super) use super::mark_bits::test as test_mark;
use super::threads::{SATB_CAPACITY, TH_SATB_SLOTS, TH_SATB_TOP, TH_SELF};

/// Mark an overwritten or weakly loaded reference. Rearm a drained
/// marker only if it has work. The caller holds the collector lock.
pub(super) fn enqueue_barrier<E: PortableAsm>(a: &mut E, mark_ref: E::TextLabel) {
    let known = a.create_text_label();
    a.call_label(mark_ref);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, known);
    super::store_rt_imm(a, lane::OLD.done, 0);
    super::worker::request_work(a);
    a.bind_text_label(known);
}

/// Keep a previous referent (V2) before the overwrite. On Linux the
/// mutator owns a private buffer, which it publishes before a rendezvous.
/// The caller holds the collector lock.
pub(super) fn record_previous<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    mark_ref: E::TextLabel,
) {
    if !a.mutator_uses_tls() {
        enqueue_barrier(a, mark_ref);
        return;
    }
    let append = a.create_text_label();
    let done = a.create_text_label();
    if lane::OLD.ignores_young {
        // `mark_ref` would ignore a Young referent: do not buffer it.
        a.cmp_reg_imm32(R::V2, super::YOUNG_END as i32);
        a.jcc_label(C::Below, done);
    }
    test_mark(a, R::V2, R::V6, R::V7);
    a.jcc_label(C::NotEqual, done);
    a.load_mutator_word(R::V1, R::V3, 0, TH_SATB_TOP);
    a.cmp_reg_imm32(R::V1, SATB_CAPACITY);
    a.jcc_label(C::Below, append);
    a.call_label(l.flush_satb_locked);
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
    a.call_label(worker.lock);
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
    enqueue_barrier(a, worker.mark_ref);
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
