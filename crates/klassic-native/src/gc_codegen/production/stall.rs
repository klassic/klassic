//! Allocation stall: what an allocation does when it finds its semispace
//! full while the previous cycle still has work left.
//!
//! The next collection cannot flip the semispaces until the open relocation
//! phase is finished and the space it evacuated is reclaimed, and its mark
//! is only usable once complete. That work used to be done inside the
//! relocation pause (`finish`, `reclaim_all`, and an abandoned mark), so the
//! pause grew with the live data. ZGC instead stalls the allocating thread:
//! it waits for the collector outside any pause. Here the allocating thread
//! does the remaining work itself, in bounded steps, each one a short hold
//! of the collector lock, before it opens the relocation pause; the worker
//! keeps working in between. The whole wait is timed as one stall
//! (`stalls`, `total_stall_ns`, `max_stall_ns` in `--gc-log`). With parallel
//! mutators the final rendezvous is also counted in the pause histogram,
//! so the stall and pause totals can overlap.
use super::{
    Labels, RT_MARK_ACTIVE, RT_MARK_DONE, RT_PHASE_OPEN, RT_RC_STAGE, RT_STALL_COUNT, RT_STALL_MAX,
    RT_STALL_START, RT_STALL_TOTAL, d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Objects relocated or traced per lock hold.
const STEP_OBJECTS: u64 = 1024;

/// Jump to `target` if no relocation phase, reclamation job or unfinished
/// mark is left. Read without the lock: only the mutator opens a phase or
/// starts a mark, and the worker only ever ends them. Clobbers V0.
fn unless_pending<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, target: E::TextLabel) {
    let pending = a.create_text_label();
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, pending);
    }
    if l.worker.is_some() {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, target);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, target);
    } else {
        a.jmp_label(target);
    }
    a.bind_text_label(pending);
}

/// In `collect`, before the relocation pause opens. V3 = runtime; clobbers
/// the caller-saved registers and the allocation request fields (the
/// caller saved them).
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let done = a.create_text_label();
    let step = a.create_text_label();
    let finished = a.create_text_label();
    unless_pending(a, l, done);
    if l.timing {
        a.plat_read_monotonic_ns();
        a.store_ptr_disp32(R::V3, d(RT_STALL_START), R::V0);
    }
    a.bind_text_label(step);
    super::worker::lock(a, l);
    let reclaim = a.create_text_label();
    let mark = a.create_text_label();
    let next = a.create_text_label();
    // The open relocation phase first: its end opens the reclamation job.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, reclaim);
    a.mov_imm64(R::V0, STEP_OBJECTS);
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(l.cheney);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    if l.mutators.is_some() {
        super::pause::begin(a, l);
    }
    a.call_label(l.finish);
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
    if let Some(w) = &l.worker {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, finished);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, finished);
        a.mov_imm64(R::V0, STEP_OBJECTS);
        a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
        a.call_label(w.mark_loop);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, next);
        a.store_ptr_disp32(R::V3, d(RT_MARK_DONE), R::V0);
        a.jmp_label(next);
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
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_STALL_COUNT));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_STALL_COUNT), R::V0);
    a.bind_text_label(done);
}
