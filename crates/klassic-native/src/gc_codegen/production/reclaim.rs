//! Background reclamation of an evacuated space.
//!
//! When a relocation phase finishes, from-space holds only garbage, but
//! before its pages can serve as to-space again their payload, object-start
//! bits, forward cells and mark records must be zeroed (and, after a full
//! collection, the abandoned Old half and its remembered-slot bits).
//! That is tens of megabytes, so it is not part
//! of any pause: `open_job` only records what to reclaim, and
//! `reclaim_step` zeroes a bounded number of qwords of it under the
//! collector lock -- from the GC worker while the mutator runs (64 KiB per
//! lock hold), or from allocation quanta when there is no worker (paced by
//! the size of each allocation, so a step costs about as much as the
//! allocation that pays for it). The next flip (`collect`) runs whatever
//! is left (`reclaim_all`); mark start waits for the job to end. A second
//! worker clears Young payload independently while the primary advances
//! from the other end of each page range.
//!
//! The primary does not zero a Young page's payload: it records the used
//! extent in `Runtime::young_dirty`, and whoever next binds the page (a
//! mutator TLAB refill, a worker or helper copy page) zeroes it first
//! (`emit_clean_young_page`). A stalled allocation therefore waits only
//! for the page metadata, not for a semispace of payload. Builds that
//! discard retired payload (`--gc-discard-retired`) keep the eager path,
//! which returns the memory to the OS.
//!
//! The job is eleven (cursor, limit) pairs in `Runtime::rc`: two page ranges
//! `[index, end)` (stages 1-2), zero ranges `(address, qwords)` and an
//! Old page scan (stage 5). The scan selects a relocation candidate and,
//! where supported, discards dead pages. Mark changes are epoch advances.
use super::HeapGeometry;
pub(super) use super::reclaim_old::*;
use super::{
    Labels, RT_FROM_BASE, RT_FROM_END, RT_FROM_MARKS, RT_HEAP_BASE, RT_RC, RT_RC_BUDGET,
    RT_RC_DONE, RT_RC_PACE, RT_RC_PART, RT_RC_STAGE, STARTS_WORDS, collect::arena, d, imm, lea_rt,
    load_runtime, scan::page_ptr, worker::WorkerLabels,
};
use crate::gc_abi::{AllocationPage, ForwardTable, HEAP_PAGE_BYTES, PAGE_READY};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Qwords the worker zeroes per lock hold (64 KiB).
pub(super) const WORKER_CHUNK: u64 = 8192;
/// Fewest qwords a mutator-side step zeroes (512 B).
pub(super) const MIN_PACE: u64 = 64;
pub(super) const STAGES: i32 = 12;
pub(super) const FIRST_ZERO_STAGE: i8 = 3;
pub(super) const YOUNG_RANGES: usize = 2;
pub(super) const PAYLOAD_CURSORS: usize = offset_of!(super::Runtime, rc_payload_cursors);
pub(super) const PAYLOAD_INFLIGHT: usize = offset_of!(super::Runtime, rc_payload_inflight);
pub(super) const WORKER_ALIVE: usize = offset_of!(super::Runtime, reclaim_worker_alive);
pub(super) const WORKER_PAGES: usize = offset_of!(super::Runtime, reclaim_worker_pages);
pub(super) const BIND_ZEROED: usize = offset_of!(super::Runtime, young_bind_zeroed_bytes);
pub(super) const OLD_SCAN_STAGE: i8 = 5;
pub(super) const OLD_CURSOR: usize = offset_of!(super::Runtime, rc_old_cursor);
pub(super) const OLD_END: usize = offset_of!(super::Runtime, rc_old_end);
pub(super) const OLD_LIVE_END: usize = offset_of!(super::Runtime, rc_old_live_end);
/// The first (sparsest) candidate (`reloc_set.rs`).
pub(super) const OLD_CANDIDATE_PAGE: usize = super::reloc_set::PAGES;
pub(super) const OLD_CANDIDATE_LIVE_BYTES: usize = super::reloc_set::LIVE;
pub(super) const OLD_PAGE_CANDIDATES: usize = offset_of!(super::Runtime, old_page_candidates);
pub(super) const OLD_PAGE_WALKS: usize = offset_of!(super::Runtime, old_page_walks);
pub(super) const OLD_DEAD_PAGES: usize = offset_of!(super::Runtime, old_dead_pages);
pub(super) const OLD_CANDIDATE_BLOCKED: usize = offset_of!(super::Runtime, old_candidate_blocked);
pub(super) const MAX_CANDIDATE_BYTES: i32 = (HEAP_PAGE_BYTES / 4) as i32;

pub(super) fn pair(index: usize) -> (i32, i32) {
    (d(RT_RC + index * 16), d(RT_RC + index * 16 + 8))
}

/// In `finish` (V3 = runtime, lock held): describe the space the phase
/// just evacuated. Clobbers V0, V1, V2.
pub(super) fn open_job<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    open_young_ranges(a, g);
    if l.worker.is_some() {
        for index in 0..YOUNG_RANGES {
            a.load_ptr_disp32(R::V0, R::V3, pair(index).1);
            a.store_ptr_disp32(R::V3, payload_cursor(index), R::V0);
        }
    }
    // After a full collection the old Old half is garbage: zero it so the
    // next flip bump-allocates over clean memory (padding compares equal).
    let (cursor, limit) = pair(3);
    let young_only = a.create_text_label();
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young_only);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_OLD_FROM));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.sub_reg_reg(R::V1, R::V2);
    a.shr_reg_imm8(R::V1, 3);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.bind_text_label(young_only);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    // ... and so are the remembered-slot bits of that half (one bit per
    // 8-byte word; both half boundaries are multiples of 512 bytes, so its
    // bitmap words are its own).
    let (cursor, limit) = pair(5);
    let no_slots = a.create_text_label();
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_slots);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_OLD_FROM));
    a.shr_reg_imm8(R::V2, 9);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.add_reg_imm32(R::V1, 511);
    a.shr_reg_imm8(R::V1, 9);
    a.sub_reg_reg(R::V1, R::V2);
    a.shl_reg_imm8(R::V2, 3);
    a.add_reg_reg(R::V2, R::V3);
    a.add_reg_imm32(R::V2, g.layout.rbits as i32);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.bind_text_label(no_slots);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    // Retire Old's published starts. Young's starts are reclaimed together
    // with the rest of each used page's metadata.
    let (cursor, limit) = pair(6);
    let young_only = a.create_text_label();
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young_only);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_OLD_FROM));
    a.shr_reg_imm8(R::V2, 10);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.add_reg_imm32(R::V1, 1023);
    a.shr_reg_imm8(R::V1, 10);
    a.sub_reg_reg(R::V1, R::V2);
    a.shl_reg_imm8(R::V2, 3);
    a.add_reg_reg(R::V2, R::V3);
    a.add_reg_imm32(R::V2, d(g.layout.object_starts as usize));
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.bind_text_label(young_only);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    open_sparse_ranges(a, g);
    open_inbound_range(a, g);
    open_old_page_job(a);
    super::old_reuse::open(a);
    super::uncommit::arm(a, l);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_RC_PART), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_RC_STAGE), R::V0);
}

/// Select Old pages and rebuild the extent pool while Young keeps running.
/// Preserve the bitmap for the next flip.
///
/// The finish rendezvous swept weak handles and every parked mutator
/// published its remembered slots. No relocation phase is open, and
/// the job ends before the next flip can promote into the Old space.
pub(super) fn open_mark_job<E: PortableAsm>(a: &mut E) {
    open_old_page_scan(a);
    open_mark_ranges(a);
    super::old_reuse::open_after_mark(a);
}

fn open_mark_ranges<E: PortableAsm>(a: &mut E) {
    super::old_reuse::stop_preparing(a);
    a.mov_imm64(R::V0, 0);
    for index in OLD_SCAN_STAGE as usize..STAGES as usize {
        a.store_ptr_disp32(R::V3, pair(index).1, R::V0);
    }
    super::store_rt_imm(a, RT_RC_STAGE, OLD_SCAN_STAGE as u64);
}

fn open_young_ranges<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let flip = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, flip);
    a.mov_imm64(R::V0, 0);
    for index in 0..=YOUNG_RANGES {
        let (cursor, limit) = pair(index);
        a.store_ptr_disp32(R::V3, cursor, R::V0);
        a.store_ptr_disp32(R::V3, limit, R::V0);
    }
    a.jmp_label(done);
    a.bind_text_label(flip);
    // The TLAB's pages [from_base, from_end).
    let (cursor, limit) = pair(0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_END));
    a.store_ptr_disp32(R::V3, limit, R::V0);
    // The worker's pages [from_copy_low, from_base + HALF).
    let (cursor, limit) = pair(1);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FROM_COPY_LOW));
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    a.add_reg_imm32(R::V0, imm(g.half));
    a.store_ptr_disp32(R::V3, limit, R::V0);
    // The used part of from-space's mark arena (168 B = 21 qwords each).
    let (cursor, limit) = pair(2);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    arena(a, g, R::V2, R::V0);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_FROM_MARKS));
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 4);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V2, 2);
    a.add_reg_reg(R::V1, R::V0);
    a.add_reg_reg(R::V1, R::V2);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    a.bind_text_label(done);
}

fn open_inbound_range<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let sparse = a.create_text_label();
    let format = a.create_text_label();
    let done = a.create_text_label();
    let (cursor, limit) = pair(10);
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, sparse);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_FROM));
    a.mov_imm64(
        R::V1,
        g.old_half / HEAP_PAGE_BYTES * super::old_inbound::ROW_BYTES / 8,
    );
    a.jmp_label(format);
    a.bind_text_label(sparse);
    super::sparse_old::retired_page(a, R::V0, R::V2, done);
    a.mov_imm64(R::V1, super::old_inbound::ROW_BYTES / 8);
    a.bind_text_label(format);
    super::old_inbound::row_address(a, g, R::V0);
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.bind_text_label(done);
    a.store_ptr_disp32(R::V3, limit, R::V1);
}

fn open_sparse_ranges<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.mov_imm64(R::V0, 0);
    for index in 7..10 {
        a.store_ptr_disp32(R::V3, pair(index).1, R::V0);
    }
    a.store_ptr_disp32(R::V3, pair(11).1, R::V0);
    super::sparse_old::retired_page(a, R::V2, R::V0, done);
    for (index, table, shift, words) in [
        (7, g.layout.object_starts, 7, STARTS_WORDS),
        (8, g.layout.rbits, 6, HEAP_PAGE_BYTES / (8 * 64)),
    ] {
        a.mov_reg_reg(R::V0, R::V2);
        a.shr_reg_imm8(R::V0, shift);
        a.add_reg_reg(R::V0, R::V3);
        a.add_reg_imm32(R::V0, table as i32);
        a.store_ptr_disp32(R::V3, pair(index).0, R::V0);
        a.mov_imm64(R::V0, words);
        a.store_ptr_disp32(R::V3, pair(index).1, R::V0);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, super::copy::HEADER);
    a.store_ptr_disp32(R::V3, pair(9).0, R::V0);
    a.mov_imm64(R::V0, super::MAX_PAYLOAD / 8);
    a.store_ptr_disp32(R::V3, pair(9).1, R::V0);
    super::mark_bits::word_address(a, g, R::V2, R::V0);
    a.store_ptr_disp32(R::V3, pair(11).0, R::V0);
    a.mov_imm64(R::V0, super::mark_bits::WORDS_PER_PAGE);
    a.store_ptr_disp32(R::V3, pair(11).1, R::V0);
    a.bind_text_label(done);
}

/// Set the qword budget of the next `reclaim_step`. Clobbers V0.
pub(super) fn set_budget<E: PortableAsm>(a: &mut E, qwords: u64) {
    a.mov_imm64(R::V0, qwords);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V0);
}

/// Mutator-side pacing: reclaim eight bytes per byte the allocation asked
/// for (`rc_pace`), and never less than `MIN_PACE` qwords. Every byte of
/// from-space is matched by at most a few bytes of metadata, so the job
/// ends well before the space it reclaims is needed again. Clobbers V0, V1.
pub(super) fn set_paced_budget<E: PortableAsm>(a: &mut E) {
    let enough = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_PACE));
    a.mov_imm64(R::V1, MIN_PACE);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, enough);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(enough);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V0);
}

/// One mutator reclamation quantum (lock held, or the only thread): the
/// paced qwords of `set_paced_budget`, cut short by the time budget
/// (`pace.rs`). Clobbers the caller-saved registers.
pub(super) fn paced_quantum<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let out = a.create_text_label();
    super::pace::arm(a);
    super::pace::assist_begin(a, l);
    set_paced_budget(a);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_BUDGET));
    super::pace::set_left(a, R::V0);
    let step = l.reclaim_step;
    super::pace::run(
        a,
        RT_RC_BUDGET,
        None,
        super::pace::RECLAIM_CHUNK,
        |a| a.call_label(step),
        out,
    );
    a.bind_text_label(out);
    super::pace::assist_end(a, l);
}

pub(super) fn emit_reclaim<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let (cursor, limit) = pair(0);
    let page = |f: usize| d(f);
    // reclaim_step: V3 = runtime, `rc_budget` = qwords it may zero -> V0 =
    // 1 when no job is left, 0 when the budget ran out or a payload is
    // still being cleared. Resumable at any qword. Clobbers V0, V1, V2,
    // V7, V8, V9.
    let top = a.create_text_label();
    let zero_stage = a.create_text_label();
    let next_stage = a.create_text_label();
    let set_stage = a.create_text_label();
    let idle = a.create_text_label();
    let spent = a.create_text_label();
    let payload = a.create_text_label();
    let starts = a.create_text_label();
    let cells = a.create_text_label();
    let published_starts = a.create_text_label();
    let marks = a.create_text_label();
    let have = a.create_text_label();
    let part_done = a.create_text_label();
    let work = a.create_text_label();
    let fits = a.create_text_label();
    let fits_range = a.create_text_label();
    a.bind_text_label(l.reclaim_step);
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_RC_BUDGET));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, spent);
    let clear_stage = a.create_text_label();
    a.cmp_reg_imm8(R::V0, OLD_SCAN_STAGE);
    a.jcc_label(C::NotEqual, clear_stage);
    // The page walk forms dead runs (`old_runs.rs`) before the extent
    // preparation reads the directory. With physical discard no run is
    // formed, and the preparation comes first: an extent it faults in is
    // discarded again by the walk and stage 8.
    if l.discard_payload.is_some() {
        super::old_reuse::step(a, l, top);
        walk_old_page(a, l, top);
    } else {
        walk_old_page(a, l, top);
        super::old_reuse::step(a, l, top);
    }
    super::mark_bits::retire_trace(a, g);
    a.jmp_label(next_stage);
    a.bind_text_label(clear_stage);
    // V9 = runtime + (stage - 1) * 16: the stage's pair is at `pair(0)`.
    a.mov_reg_reg(R::V9, R::V0);
    a.sub_reg_imm8(R::V9, 1);
    a.shl_reg_imm8(R::V9, 4);
    a.add_reg_reg(R::V9, R::V3);
    a.cmp_reg_imm8(R::V0, FIRST_ZERO_STAGE);
    a.jcc_label(C::AboveOrEqual, zero_stage);

    // A page range: clear the payload, start bits, forward cells,
    // published starts and marks before publishing the new incarnation.
    a.load_ptr_disp32(R::V0, R::V9, cursor);
    a.load_ptr_disp32(R::V1, R::V9, limit);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, next_stage);
    page_ptr(a, R::V8, R::V0, R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_PART));
    a.cmp_reg_imm8(R::V0, 0);
    a.jcc_label(C::Equal, payload);
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::Equal, starts);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, cells);
    a.cmp_reg_imm8(R::V0, 3);
    a.jcc_label(C::Equal, published_starts);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::Equal, marks);
    if l.worker.is_some() {
        // All metadata can be cleared during a payload lease. Retirement
        // must observe the release of that lease before publishing READY.
        lea_rt(a, R::V7, PAYLOAD_INFLIGHT);
        a.atomic_load_acquire(R::V0, R::V7);
        a.load_ptr_disp32(R::V1, R::V9, cursor);
        a.add_reg_imm32(R::V1, 1);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Equal, spent);
    }
    a.load_ptr_disp32(
        R::V7,
        R::V8,
        page(offset_of!(AllocationPage, forward_table)),
    );
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V7, d(offset_of!(ForwardTable, used)), R::V0);
    super::scan::physical_page_word(a, R::V8, R::V7);
    let no_epoch = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V7, g.layout.young_page_epochs as i32);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_epoch);
    super::root_window::edit_young_page(a, g, R::V8, R::V0, false);
    a.bind_text_label(no_epoch);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V7, g.layout.young_page_epochs as i32, R::V0);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, owner)), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_RC_PART), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    a.load_ptr_disp32(R::V0, R::V8, page(offset_of!(AllocationPage, start)));
    a.store_ptr_disp32(
        R::V8,
        page(offset_of!(AllocationPage, allocated_top)),
        R::V0,
    );
    a.mov_imm64(R::V0, PAGE_READY);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, state)), R::V0);
    a.load_ptr_disp32(R::V0, R::V8, page(offset_of!(AllocationPage, incarnation)));
    a.add_reg_imm32(R::V0, imm(g.pages + g.old_pages));
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, incarnation)), R::V0);
    a.load_ptr_disp32(R::V0, R::V9, cursor);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V9, cursor, R::V0);
    a.jmp_label(top);
    // V7 = the part's base, V1 = its qwords.
    a.bind_text_label(payload);
    if l.worker.is_some() {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
        a.sub_reg_imm8(R::V0, 1);
        a.shl_reg_imm8(R::V0, 3);
        a.add_reg_reg(R::V0, R::V3);
        a.load_ptr_disp32(R::V1, R::V0, payload_cursor(0));
        a.load_ptr_disp32(R::V0, R::V9, cursor);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::AboveOrEqual, part_done);
    }
    if l.discard_payload.is_some() {
        load_payload(a);
        a.jmp_label(have);
    } else {
        defer_payload(a, g);
        a.jmp_label(part_done);
    }
    a.bind_text_label(starts);
    a.load_ptr_disp32(R::V7, R::V8, page(offset_of!(AllocationPage, starts)));
    a.mov_imm64(R::V1, STARTS_WORDS);
    a.jmp_label(have);
    a.bind_text_label(cells);
    a.load_ptr_disp32(
        R::V0,
        R::V8,
        page(offset_of!(AllocationPage, forward_table)),
    );
    a.load_ptr_disp32(R::V7, R::V0, d(offset_of!(ForwardTable, cells)));
    a.load_ptr_disp32(R::V1, R::V0, d(offset_of!(ForwardTable, used)));
    a.shl_reg_imm8(R::V1, 2);
    a.jmp_label(have);
    a.bind_text_label(published_starts);
    a.load_ptr_disp32(R::V7, R::V8, page(offset_of!(AllocationPage, start)));
    a.shr_reg_imm8(R::V7, 10);
    a.load_ptr_disp32(
        R::V1,
        R::V8,
        page(offset_of!(AllocationPage, allocated_top)),
    );
    a.add_reg_imm32(R::V1, 1023);
    a.shr_reg_imm8(R::V1, 10);
    a.sub_reg_reg(R::V1, R::V7);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, d(g.layout.object_starts as usize));
    a.jmp_label(have);
    a.bind_text_label(marks);
    a.load_ptr_disp32(R::V7, R::V8, page(offset_of!(AllocationPage, start)));
    super::mark_bits::word_address(a, g, R::V7, R::V7);
    a.mov_imm64(R::V1, super::mark_bits::WORDS_PER_PAGE);
    a.bind_text_label(have);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_DONE));
    a.sub_reg_reg(R::V1, R::V0);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, work);
    // The part is clean: on to the next one.
    a.bind_text_label(part_done);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_PART));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_RC_PART), R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    a.jmp_label(top);
    // V0 = qwords done, V1 = qwords left, V2 = budget.
    a.bind_text_label(work);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V7, R::V0);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, fits);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(fits);
    a.sub_reg_reg(R::V2, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V2);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_DONE));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    discard_or_zero(a, l, RT_RC_PART, 0);
    a.jmp_label(top);

    // A zero range: (address, qwords left).
    a.bind_text_label(zero_stage);
    a.load_ptr_disp32(R::V1, R::V9, limit);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, next_stage);
    a.load_ptr_disp32(R::V7, R::V9, cursor);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, fits_range);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(fits_range);
    a.sub_reg_reg(R::V2, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V2);
    a.load_ptr_disp32(R::V0, R::V9, limit);
    a.sub_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V9, limit, R::V0);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V7);
    a.store_ptr_disp32(R::V9, cursor, R::V0);
    discard_or_zero(a, l, RT_RC_STAGE, 4);
    a.jmp_label(top);

    a.bind_text_label(next_stage);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.add_reg_imm32(R::V0, 1);
    a.cmp_reg_imm32(R::V0, STAGES);
    a.jcc_label(C::LessEqual, set_stage);
    // Each retired sparse page runs the per-page stages 8-12 (pairs 7-11)
    // in turn. The pages become free together, for `sparse_old::take`.
    let no_retired = a.create_text_label();
    let last_retired = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, no_retired);
    a.sub_reg_imm8(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::RETIRED), R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, last_retired);
    open_sparse_ranges(a, g);
    open_inbound_range(a, g);
    a.mov_imm64(R::V0, 8);
    a.jmp_label(set_stage);
    a.bind_text_label(last_retired);
    super::sparse_old::publish_free_extents(a);
    a.bind_text_label(no_retired);
    // The job is over: what the phase evacuated is ready for reuse.
    super::pace::retire_close(a, l);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(set_stage);
    a.store_ptr_disp32(R::V3, d(RT_RC_STAGE), R::V0);
    a.jmp_label(top);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(spent);
    a.mov_imm64(R::V0, 0);
    a.ret();

    // reclaim_all: run the job to completion. Same registers.
    let again = a.create_text_label();
    a.bind_text_label(l.reclaim_all);
    a.bind_text_label(again);
    set_budget(a, 1 << 60);
    a.call_label(l.reclaim_step);
    a.test_reg_reg(R::V0, R::V0);
    if let Some(w) = &l.worker {
        let complete = a.create_text_label();
        a.jcc_label(C::NotEqual, complete);
        // Unlimited budget leaves only a payload lease to wait for. Its
        // holder publishes completion without taking the lock.
        a.call_label(w.hooks.relax);
        a.jmp_label(again);
        a.bind_text_label(complete);
    } else {
        a.jcc_label(C::Equal, again);
    }
    a.ret();
}

/// V8 = page. Leave its used payload to the next bind of the same
/// physical page: retain the largest extent that still needs clearing.
/// A page keeps a larger extent from an earlier job only if it was never
/// bound since, which the maximum covers. Clobbers V0, V1, V2.
fn defer_payload<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let kept = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.load_ptr_disp32(R::V0, R::V8, d(offset_of!(AllocationPage, start)));
    a.sub_reg_reg(R::V1, R::V0);
    super::scan::physical_page_word(a, R::V8, R::V0);
    a.load_ptr_disp32(R::V2, R::V0, d(g.layout.young_dirty));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, kept);
    a.store_ptr_disp32(R::V0, d(g.layout.young_dirty), R::V1);
    a.bind_text_label(kept);
}

/// clean_young_page: V3 = runtime, V0 = slot, V6 = the physical descriptor,
/// which the caller has just claimed and is about to bind (so no other
/// thread touches its payload). Zero what the last reclamation left
/// (`defer_payload`). Clobbers V0, V1, V2, V7.
pub(super) fn emit_clean_young_page<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let clean = a.create_text_label();
    let account = a.create_text_label();
    a.bind_text_label(l.clean_young_page);
    super::scan::physical_page_word(a, R::V6, R::V2);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, g.half.trailing_zeros() as u8);
    a.shl_reg_imm8(R::V1, 1);
    a.store_ptr_disp32(R::V2, g.layout.page_generations as i32, R::V1);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, (STARTS_WORDS * 8).trailing_zeros() as u8);
    a.add_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, g.layout.starts as i32);
    a.store_ptr_disp32(R::V6, d(offset_of!(AllocationPage, starts)), R::V1);
    a.mov_imm64(R::V1, STARTS_WORDS);
    a.store_ptr_disp32(R::V6, d(offset_of!(AllocationPage, starts_words)), R::V1);
    // A forward table is three qwords. The slot keeps its backing cells.
    const _: () = assert!(size_of::<ForwardTable>() == 24);
    a.shl_reg_imm8(R::V0, 3);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 1);
    a.add_reg_reg(R::V1, R::V0);
    a.add_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, g.layout.tables as i32);
    a.store_ptr_disp32(R::V6, d(offset_of!(AllocationPage, forward_table)), R::V1);
    a.mov_reg_reg(R::V7, R::V2);
    a.add_reg_imm32(R::V7, g.layout.young_page_epochs as i32);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_YOUNG_ALLOCATION_EPOCH));
    a.atomic_store_release(R::V7, R::V0);
    super::root_window::edit_young_page(a, g, R::V6, R::V0, true);
    a.load_ptr_disp32(R::V1, R::V2, d(g.layout.young_dirty));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, clean);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V2, d(g.layout.young_dirty), R::V0);
    // Mutators and collector threads bind pages without a common lock.
    lea_rt(a, R::V2, BIND_ZEROED);
    a.atomic_load_acquire(R::V0, R::V2);
    a.bind_text_label(account);
    a.mov_reg_reg(R::V7, R::V0);
    a.add_reg_reg(R::V7, R::V1);
    a.atomic_compare_exchange(R::V2, R::V7);
    a.sub_reg_reg(R::V7, R::V1);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, account);
    a.load_ptr_disp32(R::V7, R::V6, d(offset_of!(AllocationPage, start)));
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.shr_reg_imm8(R::V1, 3);
    a.call_label(l.zero);
    a.bind_text_label(clean);
    a.ret();
}

fn payload_cursor(index: usize) -> i32 {
    d(PAYLOAD_CURSORS + index * 8)
}

/// V8 = page. Load its payload address and used qwords into V7 and V1.
fn load_payload<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V7, R::V8, d(offset_of!(AllocationPage, start)));
    a.load_ptr_disp32(R::V1, R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.sub_reg_reg(R::V1, R::V7);
    a.shr_reg_imm8(R::V1, 3);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
}

pub(super) fn emit_worker<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &WorkerLabels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let top = a.create_text_label();
    let mark = a.create_text_label();
    let unlock = a.create_text_label();
    let clear = a.create_text_label();
    let complete = a.create_text_label();
    a.bind_text_label(w.reclaim_entry);
    load_runtime(a, runtime);
    a.bind_text_label(top);
    lea_rt(a, R::V7, super::RT_WORK_SEQ);
    a.atomic_load_acquire(R::V6, R::V7);
    // Check again with the lock before reading any cursors. While idle,
    // polling the stage avoids contending with tracing and relocation.
    lea_rt(a, R::V1, RT_RC_STAGE);
    a.atomic_load_acquire(R::V0, R::V1);
    a.sub_reg_imm8(R::V0, 1);
    a.cmp_reg_imm8(R::V0, YOUNG_RANGES as i8);
    a.jcc_label(C::AboveOrEqual, mark);
    a.call_label(w.gc_lock);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_RC_STAGE));
    a.sub_reg_imm8(R::V2, 1);
    a.cmp_reg_imm8(R::V2, YOUNG_RANGES as i8);
    a.jcc_label(C::AboveOrEqual, unlock);
    for index in (0..YOUNG_RANGES).rev() {
        claim_payload(a, index, clear);
    }
    a.bind_text_label(unlock);
    a.call_label(w.unlock);
    a.bind_text_label(mark);
    a.push_reg(R::V6);
    a.call_label(w.old_help);
    a.test_reg_reg(R::V0, R::V0);
    let tried = a.create_text_label();
    a.jcc_label(C::NotEqual, tried);
    a.call_label(w.young_help);
    a.push_reg(R::V0);
    a.call_label(w.page_help);
    a.pop_reg(R::V1);
    a.or_reg_reg(R::V0, R::V1);
    // Give marking a batch even while remembered slots keep supplying
    // Young copies. Either operation counts as progress.
    a.push_reg(R::V0);
    a.call_label(w.mark_help);
    a.pop_reg(R::V1);
    a.or_reg_reg(R::V0, R::V1);
    a.bind_text_label(tried);
    a.pop_reg(R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
    // Close the Old buffer before parking: nothing fills it meanwhile.
    a.push_reg(R::V6);
    super::old_lab::close(a, &l.geo, super::old_lab::AUX, l.discard_payload.is_some());
    a.pop_reg(R::V6);
    super::uncommit::worker_turn(a, l, top);
    lea_rt(a, R::V7, super::RT_WORK_SEQ);
    a.call_label(w.hooks.park_reclaimer);
    load_runtime(a, runtime);
    a.jmp_label(top);

    a.bind_text_label(clear);
    // V0 is the claimed page index. The lock protects the cursor and
    // captures the immutable payload bounds before the primary sees it.
    a.mov_reg_reg(R::V9, R::V0);
    page_ptr(a, R::V8, R::V0, R::V1);
    load_payload(a);
    a.add_reg_imm32(R::V9, 1); // zero means no outstanding lease
    lea_rt(a, R::V0, PAYLOAD_INFLIGHT);
    a.atomic_store_release(R::V0, R::V9);
    a.call_label(w.unlock);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, complete);
    clear_payload(a, l);
    a.mov_imm64(R::V0, 1);
    a.add_shared_word(R::V3, d(WORKER_PAGES), R::V0, R::V2);
    a.bind_text_label(complete);
    lea_rt(a, R::V1, PAYLOAD_INFLIGHT);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.jmp_label(top);
}

/// Take the last unclaimed page from one Young range. V2 is the primary's
/// current range. Skip its current page, which may be partially cleared.
fn claim_payload<E: PortableAsm>(a: &mut E, index: usize, clear: E::TextLabel) {
    let compare = a.create_text_label();
    let unavailable = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, pair(index).0);
    a.cmp_reg_imm8(R::V2, index as i8);
    a.jcc_label(C::Above, unavailable);
    a.jcc_label(C::Below, compare);
    a.add_reg_imm32(R::V1, 1);
    a.bind_text_label(compare);
    a.load_ptr_disp32(R::V0, R::V3, payload_cursor(index));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, unavailable);
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, payload_cursor(index), R::V0);
    a.jmp_label(clear);
    a.bind_text_label(unavailable);
}

/// Drive the real primary step while a synthetic helper holds the last
/// TLAB page's payload lease. The harness inspects the outstanding payload
/// before it calls the release half of this probe.
#[cfg(all(test, target_os = "linux", target_arch = "x86_64"))]
pub(crate) fn emit_payload_lease_probe<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    release: bool,
) {
    if release {
        a.load_ptr_disp32(R::V0, R::V3, d(PAYLOAD_INFLIGHT));
        a.sub_reg_imm8(R::V0, 1);
        page_ptr(a, R::V8, R::V0, R::V1);
        load_payload(a);
        clear_payload(a, l);
        super::store_rt_imm(a, PAYLOAD_INFLIGHT, 0);
        a.call_label(l.reclaim_all);
    } else {
        let claimed = a.create_text_label();
        a.mov_imm64(R::V2, 0); // primary working the TLAB range
        claim_payload(a, 0, claimed);
        a.jmp_label(l.fail);
        a.bind_text_label(claimed);
        a.add_reg_imm32(R::V0, 1);
        a.store_ptr_disp32(R::V3, d(PAYLOAD_INFLIGHT), R::V0);
        set_budget(a, 1 << 60);
        a.call_label(l.reclaim_step);
        // The primary must reach the borrowed page without retiring it.
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, l.fail);
        a.load_ptr_disp32(R::V0, R::V3, pair(0).0);
        a.load_ptr_disp32(R::V1, R::V3, payload_cursor(0));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, l.fail);
        page_ptr(a, R::V8, R::V0, R::V1);
        a.load_ptr_disp32(R::V0, R::V8, d(offset_of!(AllocationPage, state)));
        a.cmp_reg_imm8(R::V0, PAGE_READY as i8);
        a.jcc_label(C::Equal, l.fail);
    }
}

pub(super) fn clear_payload<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if let Some(discard) = l.discard_payload {
        let zero = a.create_text_label();
        let done = a.create_text_label();
        let account = a.create_text_label();
        a.call_label(discard);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, zero);
        // The payload worker can update this counter outside the collector
        // lock even when the program only has one mutator.
        a.mov_reg_reg(R::V7, R::V0);
        lea_rt(
            a,
            R::V2,
            offset_of!(super::Runtime, discarded_payload_bytes),
        );
        a.atomic_load_acquire(R::V0, R::V2);
        a.bind_text_label(account);
        a.mov_reg_reg(R::V1, R::V0);
        a.add_reg_reg(R::V1, R::V7);
        a.atomic_compare_exchange(R::V2, R::V1);
        a.sub_reg_reg(R::V1, R::V7);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, account);
        a.jmp_label(done);
        a.bind_text_label(zero);
        a.call_label(l.zero);
        a.bind_text_label(done);
    } else {
        a.call_label(l.zero);
    }
}
