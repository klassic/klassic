//! The Young mark lane (completion-plan steps 1.4 and 1.5).
//!
//! An independent snapshot-at-the-beginning trace of the Young generation
//! that lives between two Young flips:
//!
//! - **Start** (`emit_start`, from `mark::trigger` at the Young allocation
//!   watermark): a short stop with the collector lock held. It gives the
//!   Young semispaces fresh bitmap epochs, flips the Young mark parity of
//!   the field color, records every thread's top root cell (`TH_YSNAP`),
//!   marks the literal cells, and records the end of the
//!   current remembered set. Every mutator published its remembered-set
//!   buffer before parking, so the entries `[0, end)` are written. Nothing
//!   proportional to the heap or to the roots' referents runs in the stop.
//! - **Trace** (`mark_trace::emit_mark_loop` under `lane::YOUNG`): the
//!   snapshot cells, then the Old slots of the remembered-set entries
//!   `[0, end)`, then the work stack, in budgeted quanta under the lock.
//!   Old targets are ignored: Old->Young edges are the remembered roots.
//!   The primary worker alternates quanta with the Old lane; the second
//!   worker serves only the Old lane. An allocation stall before a flip
//!   runs the lane to completion in bounded steps (`stall_step`).
//! - **Black allocation and SATB**: a Young object allocated while the lane
//!   is active is born marked (`mark::alloc_black`). An overwritten Young
//!   referent -- in a heap field, a root cell not yet scanned, or a weak
//!   lookup -- is routed to this lane while it is active
//!   (`mark_satb.rs`). A remembered slot written after the start holds a
//!   value the mutator could reach at the start or allocated since, so the
//!   entries appended after the start are not roots.
//! - **Cut** (`at_flip`, in the flip's stop after every SATB buffer was
//!   published): a drained lane becomes valid, otherwise it is abandoned.
//!   No tracing runs in the stop. The relocation that follows consumes a
//!   valid cut: `remset::scan_entry` drops an entry whose Young referent is
//!   unmarked, `copy.rs` counts a copied unmarked Young object as
//!   `unmarked_copied`, and a weak lookup treats an unmarked Young referent
//!   as dead. The cut closes with the relocation phase (`collect::finish`).
//!
//! Young relocation still evacuates by the Cheney scan from the roots and
//! the remembered set rather than by the cut. The lane's roots include
//! every remembered slot, dead Old holders included, so every object the
//! Cheney scan copies is marked, while the marks also keep what died after
//! the snapshot: evacuating the marked objects would copy more, not less,
//! and add a second source of truth to the copying path. The cut is a
//! verifier and a filter.
//!
//! The lane never overlaps a relocation phase: it starts only when no phase
//! is open, an Old-only relocation abandons it (it flips the remembered set
//! and moves Old holders), and every flip ends it. So it never meets a
//! from-space reference.
use super::{
    Labels, RT_BUDGET, RT_COLLECTIONS, RT_LIT_MARK, RT_PHASE_OPEN, RT_REMSET_BASE, RT_REMSET_LEN,
    Runtime,
    copy::bump,
    d,
    lane::{self, YOUNG},
    store_rt_imm,
    worker::WorkerLabels,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const START_COLLECTION: usize = offset_of!(Runtime, young_start_collection);
pub(super) const STARTED: usize = offset_of!(Runtime, young_marks_started);
pub(super) const COMPLETED: usize = offset_of!(Runtime, young_marks_completed);
pub(super) const ABANDONED: usize = offset_of!(Runtime, young_marks_abandoned);
pub(super) const MARKED: usize = offset_of!(Runtime, young_marked);
/// Flip stops that found the lane's work unfinished and returned to
/// concurrent marking (`mark_end_check`), in all and for the coming flip.
pub(super) const RETURNS: usize = offset_of!(Runtime, young_mark_returns);
const RETURNS_NOW: usize = offset_of!(Runtime, young_mark_returns_now);
/// Footprint of the Young objects the lane marked or saw allocated black.
pub(super) const LIVE_BYTES: usize = offset_of!(Runtime, young_live_bytes);
/// Young flips that `bound_by_live` kept from becoming full collections.
pub(super) const FULL_AVERTED: usize = offset_of!(Runtime, young_live_full_averted);
/// Returns to concurrent marking one flip may make before it abandons.
const MAX_RETURNS: i32 = 2;
const TURN: usize = offset_of!(Runtime, mark_lane_turn);
/// `lit_mark` value that sends the literal cells to the Young lane.
pub(super) const LITERALS_TO_YOUNG: u64 = 2;

/// In `mark::trigger` (allocation slow path, worker alive): start the
/// Young lane at the Young watermark, once per Young allocation interval.
/// Clobbers the caller-saved registers when it starts.
pub(super) fn trigger<E: PortableAsm>(a: &mut E, w: &WorkerLabels<E::TextLabel>) {
    let skip = a.create_text_label();
    for flag in [YOUNG.active, RT_PHASE_OPEN] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, skip);
    }
    super::mark::compare_trigger(a);
    a.jcc_label(C::Below, skip);
    unless_startable(a, skip);
    a.call_label(w.young_mark_start);
    a.bind_text_label(skip);
}

/// Jump to `skip` if the lane already started in this Young interval.
/// Clobbers V0 and V1.
pub(super) fn unless_startable<E: PortableAsm>(a: &mut E, skip: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr_disp32(R::V1, R::V3, d(START_COLLECTION));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, skip);
}

/// `young_mark_start` (mutator, from `alloc`): the Young snapshot stop.
pub(super) fn emit_start<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &WorkerLabels<E::TextLabel>,
) {
    let g = &l.geo;
    let busy = a.create_text_label();
    let release = a.create_text_label();
    a.bind_text_label(w.young_mark_start);
    super::worker::wait_while_busy(a, l);
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    // Parked mutators published their remembered slots; publish ours too,
    // so the set's length covers every Old->Young slot stored so far.
    a.call_label(l.flush_remembered);
    // The worker may be between quanta: start at a later allocation then.
    super::worker::try_lock(a, l);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, busy);
    for flag in [RT_PHASE_OPEN, YOUNG.active] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, release);
    }
    super::mark_bits::advance_trace_epochs(a, g, &YOUNG);
    super::fields::flip_mark_color(a, &YOUNG);
    a.mov_imm64(R::V0, 0);
    let (cursor, end) = YOUNG
        .remset_roots
        .expect("the Young lane has remembered roots");
    for field in [
        YOUNG.young_stack_len,
        YOUNG.old_stack_len,
        YOUNG.count,
        YOUNG.done,
        YOUNG.valid,
        cursor,
        LIVE_BYTES,
    ] {
        a.store_ptr_disp32(R::V3, d(field), R::V0);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_LEN));
    a.store_ptr_disp32(R::V3, d(end), R::V0);
    store_rt_imm(a, YOUNG.active, 1);
    super::masks::publish(a);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(START_COLLECTION), R::V0);
    bump(a, STARTED, R::V0);
    // As for the Old lane, the cells live now are scanned by the trace,
    // and the root SATB barrier covers a cell it has not reached yet.
    lane::set_roots_pending(a, &YOUNG, 1);
    super::threads::snapshot(a, YOUNG.snap, YOUNG.root_rec, YOUNG.root_scan);
    store_rt_imm(a, RT_LIT_MARK, LITERALS_TO_YOUNG);
    a.call_label(l.literals);
    store_rt_imm(a, RT_LIT_MARK, 0);
    super::worker::request_work(a);
    a.bind_text_label(release);
    super::worker::unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_MARK_START);
    a.bind_text_label(busy);
    super::threads::start(a, l);
    a.ret();
}

/// The remembered-set roots of `mark_loop` (lock held): mark the Young
/// referent of each Old slot `[cursor, end)` of the current set. Falls
/// through when they are exhausted; jumps to `paused` when the budget runs
/// out. A mutator store races with the read: the old value is recorded by
/// the SATB barrier, and the new one was reachable at the start or was
/// allocated black. Clobbers V0, V1, V2, V6..V9.
pub(super) fn remset_roots<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    mark_ref: E::TextLabel,
    (cursor, end): (usize, usize),
    paused: E::TextLabel,
) {
    let g = &l.geo;
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(next);
    a.load_ptr_disp32(R::V0, R::V3, d(cursor));
    a.load_ptr_disp32(R::V1, R::V3, d(end));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    super::scan::spend(a, paused);
    a.load_ptr_disp32(R::V0, R::V3, d(cursor));
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(cursor), R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V0, R::V0, 0);
    super::remset::checked_entry(a, l, false, next);
    a.atomic_load_acquire(R::V0, R::V0);
    super::fields::young_field_offset(a, g, R::V0, R::V2, next);
    a.call_label(mark_ref);
    a.jmp_label(next);
    a.bind_text_label(done);
}

/// In the flip's stop (lock held, every SATB buffer published, before the
/// semispaces change): validate a drained lane, or abandon it. Abandoning
/// only makes the relocation's consumers conservative. Clobbers V0, V1.
pub(super) fn at_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    let abandon = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    if_work_left(a, abandon);
    store_rt_imm(a, YOUNG.active, 0);
    store_rt_imm(a, YOUNG.done, 0);
    store_rt_imm(a, YOUNG.valid, 1);
    bump(a, COMPLETED, R::V0);
    a.jmp_label(done);
    a.bind_text_label(abandon);
    abandon_active(a);
    a.bind_text_label(done);
}

/// After `at_flip`, in the flip's stop: lower `bytes`, the footprint of
/// from-space, to the marked bytes when the cut is valid. The relocation
/// copies marked Young objects only (`unmarked_copied` verifies it), so no
/// more than this is promoted. Without a valid cut `bytes` stays.
/// Clobbers `scratch`.
pub(super) fn bound_by_live<E: PortableAsm>(a: &mut E, bytes: R, scratch: R) {
    let done = a.create_text_label();
    a.load_ptr_disp32(scratch, R::V3, d(YOUNG.valid));
    a.test_reg_reg(scratch, scratch);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(scratch, R::V3, d(LIVE_BYTES));
    a.cmp_reg_reg(scratch, bytes);
    a.jcc_label(C::AboveOrEqual, done);
    a.mov_reg_reg(bytes, scratch);
    a.bind_text_label(done);
}

/// Before the flip's stop: `bytes` += the marked bytes if the lane has
/// drained, else `bytes` = `otherwise`. The caller passes the room of every
/// open allocation page, which is all the mutators can still allocate, and
/// the flip decides again on the final count. `done` is read with acquire
/// before the count. Clobbers `scratch`.
pub(super) fn drained_live<E: PortableAsm>(a: &mut E, bytes: R, scratch: R, otherwise: u64) {
    let unknown = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(scratch, R::V3, d(YOUNG.active));
    a.test_reg_reg(scratch, scratch);
    a.jcc_label(C::Equal, unknown);
    super::lea_rt(a, scratch, YOUNG.done);
    a.atomic_load_acquire(scratch, scratch);
    a.test_reg_reg(scratch, scratch);
    a.jcc_label(C::Equal, unknown);
    a.load_ptr_disp32(scratch, R::V3, d(LIVE_BYTES));
    a.add_reg_reg(bytes, scratch);
    a.jmp_label(done);
    a.bind_text_label(unknown);
    a.mov_imm64(bytes, otherwise);
    a.bind_text_label(done);
}

/// Jump to `target` while an active lane has work left: pending roots,
/// work-stack entries, a helper's count, or remembered roots not yet
/// scanned. Clobbers V0, V1.
fn if_work_left<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    for field in [
        YOUNG.roots_pending,
        YOUNG.count,
        YOUNG.young_stack_len,
        YOUNG.old_stack_len,
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, target);
    }
    let (cursor, end) = YOUNG
        .remset_roots
        .expect("the Young lane has remembered roots");
    a.load_ptr_disp32(R::V0, R::V3, d(cursor));
    a.load_ptr_disp32(R::V1, R::V3, d(end));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, target);
    a.bind_text_label(done);
}

/// In the flip's stop, before `at_flip` (lock held, mutators stopped,
/// every SATB buffer published): the mark-end check. When the buffers
/// the stop published gave the lane new work, return to concurrent
/// marking instead of abandoning the cut: jump to `resume`, whose code
/// releases the stop and runs the stall again, which drains the lane in
/// time-bounded steps while the mutators run. At most `MAX_RETURNS` times
/// per flip; after that `at_flip` abandons the lane as before. Falls
/// through to the flip. Clobbers V0, V1.
pub(super) fn mark_end_check<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    resume: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let flip = a.create_text_label();
    let work = a.create_text_label();
    if_work_left(a, work);
    a.jmp_label(flip);
    a.bind_text_label(work);
    a.load_ptr_disp32(R::V0, R::V3, d(RETURNS_NOW));
    a.cmp_reg_imm32(R::V0, MAX_RETURNS);
    a.jcc_label(C::AboveOrEqual, flip);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RETURNS_NOW), R::V0);
    bump(a, RETURNS, R::V0);
    a.jmp_label(resume);
    a.bind_text_label(flip);
    store_rt_imm(a, RETURNS_NOW, 0);
}

/// Give up an active lane (lock held, mutators stopped): its marks are
/// never consumed. Clobbers V0, V1.
pub(super) fn abandon<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    abandon_active(a);
    a.bind_text_label(done);
}

fn abandon_active<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, 0);
    for field in [
        YOUNG.active,
        YOUNG.done,
        YOUNG.valid,
        YOUNG.count,
        YOUNG.young_stack_len,
        YOUNG.old_stack_len,
    ] {
        a.store_ptr_disp32(R::V3, d(field), R::V0);
    }
    lane::set_roots_pending(a, &YOUNG, 0);
    bump(a, ABANDONED, R::V0);
}

/// Jump to `target` while the lane is active and not drained.
/// Clobbers V0.
pub(super) fn if_unfinished<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.done));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, target);
    a.bind_text_label(done);
}

/// Without the lock, while the lane is active: publish the calling
/// mutator's SATB buffer, so that its Young referents reach the lane
/// before the flip's stop. Preserves every register but V0.
pub(super) fn flush_own_satb<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.call_label(l.flush_satb);
    a.bind_text_label(done);
}

/// One budgeted quantum of the lane (lock held). Jumps to `out` after it;
/// a drained lane is marked done. Clobbers the caller-saved registers.
fn quantum<E: PortableAsm>(
    a: &mut E,
    w: &WorkerLabels<E::TextLabel>,
    budget: u64,
    out: E::TextLabel,
) {
    a.mov_imm64(R::V0, budget);
    a.store_ptr_disp32(R::V3, d(RT_BUDGET), R::V0);
    a.call_label(w.young_mark_loop);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, out);
    store_rt_imm(a, YOUNG.done, 1);
    a.jmp_label(out);
}

/// In the primary worker's loop (lock held, no phase open): run a Young
/// quantum unless it is the Old lane's turn and the Old lane has work.
/// Jumps to `out` after a quantum, falls through to the Old lane's turn.
pub(super) fn worker_turn<E: PortableAsm>(
    a: &mut E,
    w: &WorkerLabels<E::TextLabel>,
    budget: u64,
    out: E::TextLabel,
) {
    let old_turn = a.create_text_label();
    let young = a.create_text_label();
    let run = a.create_text_label();
    if_unfinished(a, young);
    a.jmp_label(old_turn);
    a.bind_text_label(young);
    a.load_ptr_disp32(R::V0, R::V3, d(TURN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, run);
    // The Old lane's turn, if it has work.
    store_rt_imm(a, TURN, 0);
    let old_idle = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, old_idle);
    a.load_ptr_disp32(R::V0, R::V3, d(lane::OLD.done));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, old_turn);
    a.bind_text_label(old_idle);
    a.bind_text_label(run);
    store_rt_imm(a, TURN, 1);
    quantum(a, w, budget, out);
    a.bind_text_label(old_turn);
}

/// In an allocation stall before a flip (lock held): publish this
/// mutator's SATB buffer and give the unfinished lane one time-bounded step,
/// then jump to `next` to re-check. Falls through once the lane is done.
pub(super) fn stall_step<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    budget: u64,
    next: E::TextLabel,
) {
    let Some(w) = &l.worker else {
        return;
    };
    let step = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(YOUNG.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    // A referent this mutator buffered would otherwise reach the lane
    // only in the flip's stop, which abandons a lane with work left.
    a.call_label(l.flush_satb_locked);
    if_unfinished(a, step);
    a.jmp_label(done);
    a.bind_text_label(step);
    // One time-bounded step (`pace.rs`), at most `budget` units.
    let drained = a.create_text_label();
    let entry = w.young_mark_loop;
    super::pace::run(
        a,
        RT_BUDGET,
        Some(budget),
        super::pace::CHUNK,
        |a| a.call_label(entry),
        drained,
    );
    a.jmp_label(next);
    a.bind_text_label(drained);
    store_rt_imm(a, YOUNG.done, 1);
    a.jmp_label(next);
    a.bind_text_label(done);
}
