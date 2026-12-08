//! Allocation stall: what an allocation does when it finds its semispace
//! full while the previous cycle still has work left.
//!
//! The next collection cannot flip the semispaces until the open relocation
//! phase is finished and the space it evacuated is reclaimed. A full
//! collection also finishes marking before recycling Old addresses.
//! The allocating thread does that work in bounded steps, each a short hold
//! of the collector lock, before it opens the relocation pause; the worker
//! keeps working in between. A mark that spans several Young flips gets a
//! tracing quantum when Young subsequently exhausts, sized by its backlog
//! once it is overdue (`old_assist.rs`). The wait is timed as one stall
//! (`stalls`, `total_stall_ns`, `max_stall_ns` in `--gc-log`). With parallel
//! mutators the final rendezvous is also counted in the pause histogram,
//! so the stall and pause totals can overlap.
use super::{
    HeapGeometry, Labels, RT_MARK_ACTIVE, RT_MARK_DONE, RT_PHASE_OPEN, RT_RC_STAGE, RT_STALL_COUNT,
    RT_STALL_MAX, RT_STALL_START, RT_STALL_TOTAL, d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Objects relocated or traced per lock hold.
const STEP_OBJECTS: u64 = 1024;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Cause {
    LargeAllocation,
    YoungExhausted,
    StressFlip,
}

/// Jump to `target` when this allocation can carry a mark into a Young flip.
/// Call after any pending phase has finished adding promotions to Old.
pub(super) fn unless_full<E: PortableAsm>(a: &mut E, g: &HeapGeometry, target: E::TextLabel) {
    let full = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, full);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    // Closed pages have exact sizes. Each registered mutator can still
    // contribute at most one open page. Allow for the bootstrap mutator and
    // the primary worker even when there is no parallel mutator registry.
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_THREAD_HIGH));
    a.add_reg_imm32(R::V1, 2);
    let no_helper_page = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(super::copy::HELPER_PAGE));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, no_helper_page);
    a.add_reg_imm32(R::V1, 1);
    a.bind_text_label(no_helper_page);
    a.shl_reg_imm8(R::V1, crate::gc_abi::HEAP_PAGE_SHIFT);
    for field in [
        super::RT_YOUNG_MUTATOR_CLOSED_BYTES,
        super::RT_YOUNG_WORKER_CLOSED_BYTES,
        super::copy::HELPER_CLOSED_BYTES,
    ] {
        a.load_ptr_disp32(R::V2, R::V3, d(field));
        a.add_reg_reg(R::V1, R::V2);
    }
    let sized = a.create_text_label();
    a.cmp_reg_imm32(R::V1, super::imm(g.young_semi_bytes));
    a.jcc_label(C::Below, sized);
    a.mov_imm64(R::V1, g.young_semi_bytes);
    a.bind_text_label(sized);
    a.add_reg_reg(R::V0, R::V1);
    // As the flip decides: against the capacity, not the reserve.
    a.cmp_reg_imm32(R::V0, super::imm(g.old_capacity));
    a.jcc_label(C::Below, target);
    a.bind_text_label(full);
}

/// Jump to `target` when the flip can proceed without waiting. The allocator
/// holds the registry gate, and the worker cannot open a new phase.
fn unless_pending<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    cause: Cause,
    target: E::TextLabel,
) {
    let g = &l.geo;
    let pending = a.create_text_label();
    if cause != Cause::LargeAllocation && l.worker.is_some() {
        super::lea_rt(a, R::V1, super::lane::OLD.helper_inflight);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, pending);
    }
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, pending);
    }
    if l.worker.is_some() {
        // The Young lane must be drained before the flip decides its cut,
        // including what this mutator's SATB buffer still holds.
        super::young_lane::flush_own_satb(a, l);
        super::young_lane::if_unfinished(a, pending);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, target);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, target);
        if cause == Cause::YoungExhausted {
            let young = a.create_text_label();
            unless_full(a, g, young);
            a.jmp_label(pending);
            a.bind_text_label(young);
            super::old_assist::unless_due(a, target);
        } else {
            unless_full(a, g, target);
        }
    } else {
        a.jmp_label(target);
    }
    a.bind_text_label(pending);
}

/// In `collect`, before the relocation pause opens. V3 = runtime; clobbers
/// the caller-saved registers and the allocation request fields (the
/// caller saved them).
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, cause: Cause) {
    let g = &l.geo;
    let done = a.create_text_label();
    let step = a.create_text_label();
    let finished = a.create_text_label();
    if cause != Cause::LargeAllocation {
        super::mark_help::pause_claims(a, l);
    }
    unless_pending(a, l, cause, done);
    if l.timing {
        a.plat_read_monotonic_ns();
        a.store_ptr_disp32(R::V3, d(RT_STALL_START), R::V0);
    }
    if cause != Cause::LargeAllocation {
        super::mark_help::wait_for_batch(a, l);
    }
    super::old_assist::reset(a);
    a.bind_text_label(step);
    super::worker::lock(a, l);
    let reclaim = a.create_text_label();
    let mark = a.create_text_label();
    let next = a.create_text_label();
    // The open relocation phase first: its end opens the reclamation job.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, reclaim);
    // The phase stays open while the Old boundary walk reads from-space.
    super::old_boundary::step(a, l, STEP_OBJECTS, next);
    a.mov_imm64(R::V0, STEP_OBJECTS);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(l.cheney);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    if l.mutators.is_some() {
        super::pause::begin(a, l);
    }
    super::worker::finish_with_rendezvous(a, l);
    if l.mutators.is_some() {
        super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
    }
    super::worker::request_work(a);
    a.jmp_label(next);
    a.bind_text_label(reclaim);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, mark);
    super::reclaim::set_budget(a, super::reclaim::WORKER_CHUNK);
    a.call_label(l.reclaim_step);
    a.jmp_label(next);
    a.bind_text_label(mark);
    // The Young lane runs to completion: the flip consumes its cut.
    super::young_lane::stall_step(a, l, STEP_OBJECTS, next);
    if let Some(w) = &l.worker {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, finished);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, finished);
        // A Full flip needs the completed trace. A Young flip gives an
        // overdue trace one bounded quantum, sized by its backlog and spent
        // in chunks between lock holds, while mutators still run.
        if cause == Cause::YoungExhausted {
            let young = a.create_text_label();
            let traced = a.create_text_label();
            unless_full(a, g, young);
            trace_mark(a, w.mark_loop, STEP_OBJECTS);
            a.jmp_label(traced);
            a.bind_text_label(young);
            super::old_assist::unless_due(a, finished);
            super::old_assist::take_chunk(a, STEP_OBJECTS, finished);
            a.call_label(w.mark_assist_loop);
            a.bind_text_label(traced);
        } else {
            unless_full(a, g, finished);
            trace_mark(a, w.mark_loop, STEP_OBJECTS);
        }
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, next);
        super::mark::complete(a, g, &super::lane::OLD);
        a.jmp_label(finished);
    } else {
        a.jmp_label(finished);
    }
    a.bind_text_label(next);
    super::worker::unlock(a, l);
    a.jmp_label(step);
    a.bind_text_label(finished);
    super::worker::unlock(a, l);
    if l.timing {
        a.plat_read_monotonic_ns();
        a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_START));
        a.sub_reg_reg(R::V0, R::V1);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_TOTAL));
        a.add_reg_reg(R::V1, R::V0);
        a.store_ptr_disp32(R::V3, d(RT_STALL_TOTAL), R::V1);
        let keep = a.create_text_label();
        a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_MAX));
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, keep);
        a.store_ptr_disp32(R::V3, d(RT_STALL_MAX), R::V0);
        a.bind_text_label(keep);
        if cause == Cause::YoungExhausted {
            let keep = a.create_text_label();
            let young_max = d(std::mem::offset_of!(super::Runtime, young_stall_max));
            a.load_ptr_disp32(R::V1, R::V3, young_max);
            a.cmp_reg_reg(R::V1, R::V0);
            a.jcc_label(C::AboveOrEqual, keep);
            a.store_ptr_disp32(R::V3, young_max, R::V0);
            a.bind_text_label(keep);
        }
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_STALL_COUNT));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_STALL_COUNT), R::V0);
    a.bind_text_label(done);
}

fn trace_mark<E: PortableAsm>(a: &mut E, mark_loop: E::TextLabel, budget: u64) {
    a.mov_imm64(R::V0, budget);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(mark_loop);
}
