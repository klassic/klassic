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
//! once it is overdue (`old_assist.rs`). Each lock hold is one quantum of
//! the time budget (`pace.rs`). The wait is timed as one stall (`stalls`,
//! `total_stall_ns`, `max_stall_ns` in `--gc-log`). A phase finish
//! rendezvous inside the stall is a finish pause (`pause.rs`) and its time
//! is excluded from the stall, so no stop is counted twice.
use super::{
    HeapGeometry, Labels, RT_MARK_ACTIVE, RT_MARK_DONE, RT_PHASE_OPEN, RT_RC_STAGE, RT_STALL_COUNT,
    RT_STALL_MAX, RT_STALL_START, RT_STALL_TOTAL, d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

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
    let scanners = (0..super::scanner::MAX).map(super::copy::scanner_page);
    for page in [super::copy::HELPER_PAGE].into_iter().chain(scanners) {
        let unbound = a.create_text_label();
        a.load_ptr_disp32(R::V2, R::V3, d(page));
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, unbound);
        a.add_reg_imm32(R::V1, 1);
        a.bind_text_label(unbound);
    }
    a.shl_reg_imm8(R::V1, crate::gc_abi::HEAP_PAGE_SHIFT);
    // A drained Young lane bounds the promotions by what it marked, plus
    // what the open pages can still take.
    a.push_reg(R::V1);
    super::young_lane::drained_live(a, R::V1, R::V2, g.young_semi_bytes);
    a.pop_reg(R::V2);
    a.push_reg(R::V1);
    a.mov_reg_reg(R::V1, R::V2);
    let scanners = (0..super::scanner::MAX).map(super::copy::scanner_closed_bytes);
    for field in [
        super::RT_YOUNG_MUTATOR_CLOSED_BYTES,
        super::RT_YOUNG_WORKER_CLOSED_BYTES,
        super::copy::HELPER_CLOSED_BYTES,
    ]
    .into_iter()
    .chain(scanners)
    {
        a.load_ptr_disp32(R::V2, R::V3, d(field));
        a.add_reg_reg(R::V1, R::V2);
    }
    let sized = a.create_text_label();
    a.cmp_reg_imm32(R::V1, super::imm(g.young_semi_bytes));
    a.jcc_label(C::Below, sized);
    a.mov_imm64(R::V1, g.young_semi_bytes);
    a.bind_text_label(sized);
    let bounded = a.create_text_label();
    a.pop_reg(R::V2);
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, bounded);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(bounded);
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
    // An Old half that scoped pins kept dirty is zeroed here, not in the
    // flip's stop (`pins.rs`).
    super::pins::if_stall_pending(a, g, pending);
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
        // A stress flip is a Young flip too: it gets the Old quantum and
        // the forced completion that bound an Old mark's Young flips.
        if matches!(cause, Cause::YoungExhausted | Cause::StressFlip) {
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
/// Take the collector lock for a stall step. With timing, the wait is
/// stall time spent behind another lock holder (a worker's scan step or
/// another mutator's), not copying: report it (`stall_lock_waits`).
fn lock_timed<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing || l.worker.is_none() {
        super::worker::lock(a, l);
        return;
    }
    a.plat_read_monotonic_ns();
    a.push_reg(R::V0);
    a.push_reg(R::V0);
    super::worker::lock(a, l);
    a.plat_read_monotonic_ns();
    a.pop_reg(R::V1);
    a.pop_reg(R::V1);
    a.sub_reg_reg(R::V0, R::V1);
    let waits = std::mem::offset_of!(super::Runtime, stall_lock_waits);
    let total = std::mem::offset_of!(super::Runtime, stall_lock_wait_total);
    let max = std::mem::offset_of!(super::Runtime, stall_lock_wait_max);
    // The lock is held: plain updates are ordered by it.
    a.load_ptr_disp32(R::V1, R::V3, d(waits));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(waits), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(total));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(total), R::V1);
    let keep = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(max));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, keep);
    a.store_ptr_disp32(R::V3, d(max), R::V0);
    a.bind_text_label(keep);
}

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
    if let Some(w) = &l.worker {
        // A bounded claim scans beside the worker, without the lock.
        a.call_label(w.page_help_mutator);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, step);
    }
    lock_timed(a, l);
    // Each lock hold is one quantum of the time budget (`pace.rs`).
    super::pace::arm(a);
    super::pace::assist_begin(a, l, super::pace::Kind::StallRelocation);
    let reclaim = a.create_text_label();
    let mark = a.create_text_label();
    let next = a.create_text_label();
    let released = a.create_text_label();
    let scanned = a.create_text_label();
    // The open relocation phase first: its end opens the reclamation job.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, reclaim);
    // The phase stays open while the Old boundary walk reads from-space.
    super::old_boundary::paced_step(a, l, super::pace::STALL_CAP, next);
    let cheney = l.cheney;
    super::pace::run(
        a,
        super::RT_BUDGET,
        Some(super::pace::STALL_CAP),
        super::pace::CHUNK,
        |a| a.call_label(cheney),
        scanned,
    );
    // A step that spent nothing of its chunk waits for a copy another
    // thread has not published: give the CPU away once the lock is free.
    if let Some(w) = &l.worker {
        a.load_ptr_disp32(R::V0, R::V3, d(super::RT_BUDGET));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, next);
        super::pace::assist_end(a, l);
        super::worker::unlock(a, l);
        a.call_label(w.hooks.relax);
        a.jmp_label(step);
    }
    a.jmp_label(next);
    a.bind_text_label(scanned);
    // The finish is a pause of its own, not part of this assist or of the
    // stall's time.
    super::pace::assist_end(a, l);
    if l.mutators.is_some() {
        super::pause::begin(a, l);
    }
    super::worker::finish_with_rendezvous(a, l);
    if l.mutators.is_some() {
        super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
        exclude_from_stall(a, l);
    }
    super::worker::request_work(a);
    a.jmp_label(released);
    a.bind_text_label(reclaim);
    super::pace::assist_kind(a, l, super::pace::Kind::StallReclamation);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, mark);
    let reclaim_step = l.reclaim_step;
    super::pace::run(
        a,
        super::RT_RC_BUDGET,
        Some(super::pace::STALL_RECLAIM_CAP),
        super::pace::RECLAIM_CHUNK,
        |a| a.call_label(reclaim_step),
        next,
    );
    a.jmp_label(next);
    a.bind_text_label(mark);
    super::pace::assist_kind(a, l, super::pace::Kind::StallYoung);
    super::pins::stall_step(a, l, next);
    // The Young lane runs to completion: the flip consumes its cut.
    super::young_lane::stall_step(a, l, super::pace::STALL_CAP, next);
    if let Some(w) = &l.worker {
        let complete = a.create_text_label();
        super::pace::assist_kind(a, l, super::pace::Kind::StallOld);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, finished);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, finished);
        // A Full flip needs the completed trace. A Young flip gives an
        // overdue trace one bounded quantum, sized by its backlog and spent
        // in time-bounded lock holds, while mutators still run.
        // A stress flip is a Young flip too: it gets the Old quantum and
        // the forced completion that bound an Old mark's Young flips.
        if matches!(cause, Cause::YoungExhausted | Cause::StressFlip) {
            let young = a.create_text_label();
            unless_full(a, g, young);
            trace_mark(a, w.mark_loop, Some(super::pace::STALL_CAP), complete);
            a.jmp_label(next);
            a.bind_text_label(young);
            super::old_assist::unless_due(a, finished);
            super::old_assist::take_chunk(a, super::pace::STALL_CAP, finished);
            trace_mark(a, w.mark_assist_loop, None, complete);
            super::old_assist::refund(a);
            a.jmp_label(next);
        } else {
            unless_full(a, g, finished);
            trace_mark(a, w.mark_loop, Some(super::pace::STALL_CAP), complete);
            a.jmp_label(next);
        }
        a.bind_text_label(complete);
        super::mark::complete(a, g, &super::lane::OLD);
        a.jmp_label(finished);
    } else {
        a.jmp_label(finished);
    }
    a.bind_text_label(next);
    super::pace::assist_end(a, l);
    a.bind_text_label(released);
    super::worker::unlock(a, l);
    a.jmp_label(step);
    a.bind_text_label(finished);
    super::pace::assist_end(a, l);
    super::worker::unlock(a, l);
    if l.timing {
        a.plat_read_monotonic_ns();
        a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_START));
        a.sub_reg_reg(R::V0, R::V1);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_TOTAL));
        a.add_reg_reg(R::V1, R::V0);
        a.store_ptr_disp32(R::V3, d(RT_STALL_TOTAL), R::V1);
        if l.pause_samples {
            a.call_label(l.stall_sample);
        }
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

/// One time-bounded step of an Old trace through `mark_loop`, capped at
/// `cap` units or, without one, at the chunk `old_assist::take_chunk`
/// sized. Jumps to `complete` when the trace drained.
fn trace_mark<E: PortableAsm>(
    a: &mut E,
    mark_loop: E::TextLabel,
    cap: Option<u64>,
    complete: E::TextLabel,
) {
    super::pace::run(
        a,
        super::RT_BUDGET,
        cap,
        super::pace::CHUNK,
        |a| a.call_label(mark_loop),
        complete,
    );
}

/// Right after `pause::end` (V0 = the finish's duration): move the stall's
/// start forward by it, so the stall excludes the finish rendezvous.
fn exclude_from_stall<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_STALL_START));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_STALL_START), R::V1);
}
