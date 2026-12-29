//! Completion-plan step 1.6: bound how many Young cycles one Old mark spans.
//!
//! An Old trace normally runs in the background: the workers advance it
//! between Young flips and the helper traces it during Young relocation.
//! Under continuing allocation and cross-generation stores that progress
//! can fall behind the Young cycle rate. After `BACKGROUND_FLIPS` Young
//! flips inside one Old mark, a Young-exhausted allocation stall gives the
//! Old lane a tracing quantum before it stops the mutators for the flip
//! (`stall.rs`): `ASSIST_BUDGET` units, as before step 1.6. From
//! `OVERDUE_FLIPS` (K) flips on, the quantum is proportional to the Old
//! lane's backlog, paced to finish by `TARGET_FLIPS`:
//!
//! ```text
//! estimate = objects the previous validated Old mark marked
//!            (or Old bytes in use / 32 before the first one)
//! backlog  = estimate - marked so far in this mark
//!            (half the marked count once the mark outgrows its estimate)
//!          + pending Old work-stack entries
//!          + PENDING_SHARE if the root snapshot is still being scanned
//!          + PENDING_SHARE if the Young boundary walk is still pending
//! quantum  = clamp(backlog / max(TARGET_FLIPS - flips, 1),
//!                  ASSIST_BUDGET, OVERDUE_CAP)
//! ```
//!
//! The work stacks hold only discovered work (a tree traced depth-first
//! keeps them short), so the previous mark's size stands in for the part
//! not yet discovered. The stall spends the quantum in lock holds of one
//! time budget each (step 3.6, `pace.rs`; at most `pace::STALL_CAP` units),
//! releasing the collector lock between them, so the workers and the other
//! mutators' locked paths interleave; units a hold did not spend go back
//! to the quantum. If the estimate was too small, after `MAX_FLIPS` the
//! allocator repeats these bounded stalls until a separate mark-finish
//! rendezvous validates the lane. No pause traces the residual graph.
use super::{RT_BUDGET, RT_MARKED, Runtime, copy::bump, d, lane};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Young flips an Old mark gets for background work alone.
const BACKGROUND_FLIPS: i32 = 2;
/// Young flips after which the stall quantum follows the Old backlog (K).
const OVERDUE_FLIPS: i32 = 4;
/// A mark may overlap this many Young flips. Aim to finish one flip sooner.
const MAX_FLIPS: i32 = 8;
const TARGET_FLIPS: i32 = MAX_FLIPS - 1;
/// Backlog units charged for a pending root snapshot or boundary walk,
/// whose remaining length is not on the work stacks.
const PENDING_SHARE: i32 = 1024;
/// The most Old trace units one stall spends.
const OVERDUE_CAP: u64 = 256 * 1024;

/// Collector-lock words: `RT_MARKED` at the active Old mark's start, and
/// the objects the latest validated Old mark marked.
const MARKED_BASE: usize = offset_of!(Runtime, old_mark_marked_base);
const PREVIOUS_WORK: usize = offset_of!(Runtime, old_mark_previous_work);
/// The open stall's remaining quantum plus one, or zero before it is
/// sized. Written only by the stalling allocator, which holds the
/// registry gate.
const LEFT: usize = offset_of!(Runtime, old_assist_left);
/// Stalls that gave the Old lane a backlog-proportional quantum (collector lock).
pub(super) const OVERDUE_ASSISTS: usize = offset_of!(Runtime, old_mark_overdue_assists);
/// Validated Old marks (collector lock).
pub(super) const COMPLETED: usize = offset_of!(Runtime, old_marks_completed);

/// At the Old mark start (lock held). Clobbers V0.
pub(super) fn record_start<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_MARKED));
    a.store_ptr(R::V3, d(MARKED_BASE), R::V0);
}

/// When the Old mark validates (lock held). Clobbers V0 and V1.
pub(super) fn record_validation<E: PortableAsm>(a: &mut E) {
    bump(a, COMPLETED, R::V0);
    marked_so_far(a, R::V0, R::V1);
    a.store_ptr(R::V3, d(PREVIOUS_WORK), R::V0);
}

fn marked_so_far<E: PortableAsm>(a: &mut E, dst: R, scratch: R) {
    a.load_ptr(dst, R::V3, d(RT_MARKED));
    a.load_ptr(scratch, R::V3, d(MARKED_BASE));
    a.sub_reg_reg(dst, scratch);
}

/// At the start of a stall, before its quantum is sized. Clobbers V0.
pub(super) fn reset<E: PortableAsm>(a: &mut E) {
    super::store_rt_imm(a, LEFT, 0);
}

/// Jump to `skip` until the active Old mark has crossed its background
/// flips. Clobbers V0 and V1.
pub(super) fn unless_due<E: PortableAsm>(a: &mut E, skip: E::TextLabel) {
    super::mark::young_flips_since_start(a);
    a.cmp_reg_imm32(R::V0, BACKGROUND_FLIPS);
    a.jcc_label(C::Below, skip);
}

/// Compare the active mark's overlap count to MAX_FLIPS. Clobbers V0, V1.
pub(super) fn compare_limit<E: PortableAsm>(a: &mut E) {
    super::mark::young_flips_since_start(a);
    a.cmp_reg_imm32(R::V0, MAX_FLIPS);
}

/// Between the allocation stall and the flip, with the registry gate held
/// and helper claims paused. Only this allocator can start a new epoch.
/// Publishing parked mutators' SATB buffers may rearm a drained lane; retry
/// outside the pause both for that work and for any resulting reclamation.
pub(super) fn enforce_limit<E: PortableAsm>(
    a: &mut E,
    l: &super::Labels<E::TextLabel>,
    retry: E::TextLabel,
) {
    let Some(w) = &l.worker else {
        return;
    };
    let ready = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, ready);
    compare_limit(a);
    a.jcc_label(C::Below, ready);
    a.load_ptr(R::V0, R::V3, d(lane::OLD.done));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, retry);
    a.call_label(w.mark_finish);
    a.jmp_label(retry);
    a.bind_text_label(ready);
}

/// Give the next `pace::run` the next chunk of this stall's Old quantum,
/// at most `step` units; jump to `spent` once the quantum is used up. The
/// first call of a stall sizes the quantum. V3 = runtime, collector lock
/// held, an active, unfinished Old mark. Clobbers V0, V1, V2 and V6.
pub(super) fn take_chunk<E: PortableAsm>(a: &mut E, step: u64, spent: E::TextLabel) {
    let sized = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(LEFT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, sized);
    bump(a, super::mark::FLIP_ASSISTS, R::V0);
    size_quantum(a);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(LEFT), R::V0);
    a.bind_text_label(sized);
    a.sub_reg_imm8(R::V0, 1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, spent);
    let chunk = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V0);
    a.cmp_reg_imm32(R::V1, super::imm(step));
    a.jcc_label(C::Below, chunk);
    a.mov_imm64(R::V1, step);
    a.bind_text_label(chunk);
    super::pace::set_left(a, R::V1);
    a.sub_reg_reg(R::V0, R::V1);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(LEFT), R::V0);
}

/// After a chunk's `pace::run` ended early: return the units it did not
/// spend to the quantum. Clobbers V0 and V1.
pub(super) fn refund<E: PortableAsm>(a: &mut E) {
    super::pace::unspent(a, RT_BUDGET, R::V0, R::V1);
    a.load_ptr(R::V1, R::V3, d(LEFT));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(LEFT), R::V0);
}

/// V0 = this stall's Old quantum. Clobbers V1, V2 and V6.
fn size_quantum<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    let estimated = a.create_text_label();
    let within = a.create_text_label();
    let paced = a.create_text_label();
    let floor = a.create_text_label();
    super::mark::young_flips_since_start(a);
    a.mov_reg_reg(R::V2, R::V0);
    a.mov_imm64(R::V0, super::mark::ASSIST_BUDGET);
    a.cmp_reg_imm32(R::V2, OVERDUE_FLIPS);
    a.jcc_label(C::Below, done);
    bump(a, OVERDUE_ASSISTS, R::V0);
    // V0 = the estimated remaining objects.
    a.load_ptr(R::V0, R::V3, d(PREVIOUS_WORK));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, estimated);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 5);
    a.bind_text_label(estimated);
    marked_so_far(a, R::V1, R::V6);
    let remaining = a.create_text_label();
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, within);
    // The mark has outgrown its estimate: expect up to half as much again.
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 1);
    a.jmp_label(remaining);
    a.bind_text_label(within);
    a.sub_reg_reg(R::V0, R::V1);
    a.bind_text_label(remaining);
    // Plus the discovered and the uncounted pending work.
    let old = &lane::OLD;
    for field in [old.young_stack_len, old.old_stack_len] {
        a.load_ptr(R::V1, R::V3, d(field));
        a.add_reg_reg(R::V0, R::V1);
    }
    for pending in [Some(old.roots_pending), old.boundary_pending]
        .into_iter()
        .flatten()
    {
        let idle = a.create_text_label();
        a.load_ptr(R::V1, R::V3, d(pending));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, idle);
        a.add_reg_imm32(R::V0, PENDING_SHARE);
        a.bind_text_label(idle);
    }
    // Pace it over the flips left before the target.
    a.mov_imm64(R::V1, 1);
    a.cmp_reg_imm32(R::V2, TARGET_FLIPS - 1);
    a.jcc_label(C::AboveOrEqual, paced);
    a.mov_imm64(R::V1, TARGET_FLIPS as u64);
    a.sub_reg_reg(R::V1, R::V2);
    a.bind_text_label(paced);
    a.div_unsigned(R::V1);
    a.cmp_reg_imm32(R::V0, super::imm(super::mark::ASSIST_BUDGET));
    a.jcc_label(C::AboveOrEqual, floor);
    a.mov_imm64(R::V0, super::mark::ASSIST_BUDGET);
    a.bind_text_label(floor);
    a.cmp_reg_imm32(R::V0, super::imm(OVERDUE_CAP));
    a.jcc_label(C::Below, done);
    a.mov_imm64(R::V0, OVERDUE_CAP);
    a.bind_text_label(done);
}
