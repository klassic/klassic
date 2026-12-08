//! Background reclamation of an evacuated space.
//!
//! When a relocation phase finishes, from-space holds only garbage, but
//! before its pages can serve as to-space again their payload, object-start
//! bits, forward cells and mark records must be zeroed (and, after a full
//! collection, the abandoned Old half and its remembered-slot bits; in
//! worker builds also the mark bitmap for the next cycle). That is tens of megabytes, so it is not part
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
//! The job is eleven (cursor, limit) pairs in `Runtime::rc`: two page ranges
//! `[index, end)` (stages 1-2) and five zero ranges `(address, qwords)`
//! (stages 3-7), followed by optional sparse Old metadata and payload
//! ranges. Before erasing the mark bitmap in stage 5, the job walks
//! the marked portion of Old to select a relocation candidate and, where
//! supported, discard dead pages.
use super::{
    HALF, L, Labels, MBITS_WORDS, PAGES, RT_FROM_BASE, RT_FROM_END, RT_FROM_MARKS, RT_HEAP_BASE,
    RT_RC, RT_RC_BUDGET, RT_RC_DONE, RT_RC_PACE, RT_RC_PART, RT_RC_STAGE, STARTS_WORDS,
    collect::arena, d, imm, lea_rt, load_runtime, scan::page_ptr, worker::WorkerLabels,
};
use crate::gc_abi::{AllocationPage, ForwardTable, HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT, PAGE_READY};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Qwords the worker zeroes per lock hold (64 KiB).
pub(super) const WORKER_CHUNK: u64 = 8192;
/// Fewest qwords a mutator-side step zeroes (512 B).
const MIN_PACE: u64 = 64;
const STAGES: i32 = 11;
const FIRST_ZERO_STAGE: i8 = 3;
const YOUNG_RANGES: usize = 2;
const PAYLOAD_CURSORS: usize = offset_of!(super::Runtime, rc_payload_cursors);
const PAYLOAD_INFLIGHT: usize = offset_of!(super::Runtime, rc_payload_inflight);
pub(super) const WORKER_ALIVE: usize = offset_of!(super::Runtime, reclaim_worker_alive);
pub(super) const WORKER_PAGES: usize = offset_of!(super::Runtime, reclaim_worker_pages);
const MARK_BITMAP_STAGE: i8 = 5;
const MARK_WORDS_PER_PAGE: u64 = crate::gc_abi::HEAP_PAGE_BYTES / (16 * 64);
const OLD_CURSOR: usize = offset_of!(super::Runtime, rc_old_cursor);
const OLD_END: usize = offset_of!(super::Runtime, rc_old_end);
const OLD_LIVE_END: usize = offset_of!(super::Runtime, rc_old_live_end);
pub(super) const OLD_CANDIDATE_PAGE: usize = offset_of!(super::Runtime, old_candidate_page);
pub(super) const OLD_CANDIDATE_LIVE_BYTES: usize =
    offset_of!(super::Runtime, old_candidate_live_bytes);
pub(super) const OLD_PAGE_CANDIDATES: usize = offset_of!(super::Runtime, old_page_candidates);
const OLD_CANDIDATE_BLOCKED: usize = offset_of!(super::Runtime, old_candidate_blocked);
pub(super) const OLD_CANDIDATE_STARTS: usize = offset_of!(super::Runtime, old_candidate_starts);
const MAX_CANDIDATE_BYTES: i32 = (HEAP_PAGE_BYTES / 4) as i32;

fn pair(index: usize) -> (i32, i32) {
    (d(RT_RC + index * 16), d(RT_RC + index * 16 + 8))
}

/// In `finish` (V3 = runtime, lock held): describe the space the phase
/// just evacuated. Clobbers V0, V1, V2.
pub(super) fn open_job<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    open_young_ranges(a);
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
    a.add_reg_imm32(R::V2, L.rbits as i32);
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.bind_text_label(no_slots);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    open_mark_bitmap_range(a, l);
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
    a.add_reg_imm32(R::V2, d(L.object_starts as usize));
    a.store_ptr_disp32(R::V3, cursor, R::V2);
    a.bind_text_label(young_only);
    a.store_ptr_disp32(R::V3, limit, R::V1);
    open_sparse_ranges(a);
    open_inbound_range(a);
    open_old_page_job(a);
    super::old_reuse::open(a);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_RC_PART), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_RC_STAGE), R::V0);
}

/// Select an Old page while Young keeps running. Preserve the bitmap for
/// the next flip, which can also prepare reusable extents after dropping
/// dead Young edges. Only relocation may retire their object starts.
pub(super) fn open_mark_job<E: PortableAsm>(a: &mut E) {
    open_old_page_scan(a);
    open_mark_ranges(a);
}

/// Drop a swept snapshot so Old pressure can schedule another mark.
/// The bitmap is cleared a quantum at a time while the mutators run.
pub(super) fn open_mark_reset_job<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    open_mark_ranges(a);
    open_mark_bitmap_range(a, l);
}

fn open_mark_ranges<E: PortableAsm>(a: &mut E) {
    super::old_reuse::stop_preparing(a);
    a.mov_imm64(R::V0, 0);
    for index in MARK_BITMAP_STAGE as usize - 1..STAGES as usize {
        a.store_ptr_disp32(R::V3, pair(index).1, R::V0);
    }
    super::store_rt_imm(a, RT_RC_STAGE, MARK_BITMAP_STAGE as u64);
}

fn open_mark_bitmap_range<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    // The mark bitmap, when a mark cycle used it (worker builds only).
    let (cursor, limit) = pair(MARK_BITMAP_STAGE as usize - 1);
    a.mov_imm64(R::V1, 0);
    if l.worker.is_some() {
        let clean = a.create_text_label();
        let whole = a.create_text_label();
        let selected = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MBITS_DIRTY));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, clean);
        a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, whole);
        // Preserve Old and to-space marks for the overlapping cycle.
        a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
        a.add_reg_imm32(R::V0, 1);
        a.shl_reg_imm8(R::V0, (MARK_WORDS_PER_PAGE * 8).trailing_zeros() as u8);
        a.add_reg_reg(R::V0, R::V3);
        a.add_reg_imm32(R::V0, L.mbits as i32);
        a.mov_imm64(R::V1, HALF * MARK_WORDS_PER_PAGE);
        a.jmp_label(selected);
        a.bind_text_label(whole);
        a.store_ptr_disp32(R::V3, d(super::RT_MBITS_DIRTY), R::V1);
        a.mov_reg_reg(R::V0, R::V3);
        a.add_reg_imm32(R::V0, L.mbits as i32);
        a.mov_imm64(R::V1, MBITS_WORDS);
        a.bind_text_label(selected);
        a.store_ptr_disp32(R::V3, cursor, R::V0);
        a.bind_text_label(clean);
    }
    a.store_ptr_disp32(R::V3, limit, R::V1);
}

fn open_young_ranges<E: PortableAsm>(a: &mut E) {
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
    a.add_reg_imm32(R::V0, imm(HALF));
    a.store_ptr_disp32(R::V3, limit, R::V0);
    // The used part of from-space's mark arena (168 B = 21 qwords each).
    let (cursor, limit) = pair(2);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    arena(a, R::V2, R::V0);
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

fn open_inbound_range<E: PortableAsm>(a: &mut E) {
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
        super::OLD_HALF / HEAP_PAGE_BYTES * super::old_inbound::ROW_BYTES / 8,
    );
    a.jmp_label(format);
    a.bind_text_label(sparse);
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V1, super::old_inbound::ROW_BYTES / 8);
    a.bind_text_label(format);
    super::old_inbound::row_address(a, R::V0);
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.bind_text_label(done);
    a.store_ptr_disp32(R::V3, limit, R::V1);
}

fn open_sparse_ranges<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.mov_imm64(R::V0, 0);
    for index in 7..10 {
        a.store_ptr_disp32(R::V3, pair(index).1, R::V0);
    }
    a.load_ptr_disp32(R::V2, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    for (index, table, shift, words) in [
        (7, L.object_starts, 7, STARTS_WORDS),
        (8, L.rbits, 6, HEAP_PAGE_BYTES / (8 * 64)),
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
    a.bind_text_label(done);
}

fn open_old_page_job<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    super::store_rt_imm(a, OLD_END, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_VALID));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    open_old_page_scan(a);
    a.bind_text_label(done);
}

fn open_old_page_scan<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
    a.and_reg_imm32(R::V0, -(HEAP_PAGE_BYTES as i32));
    a.store_ptr_disp32(R::V3, d(OLD_END), R::V0);
}

/// Reset at mark validation. Reuse, trimming or a Full flip invalidates the
/// plan, including one whose page walk has not begun. Clobbers V0.
pub(super) fn reset_old_candidate<E: PortableAsm>(a: &mut E, blocked: bool) {
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_PAGE), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_LIVE_BYTES), R::V0);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::READY), R::V0);
    if blocked {
        a.mov_imm64(R::V0, 1);
    }
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_BLOCKED), R::V0);
}

/// With the worker lock held, freeze the completed walk's result for
/// the exit log. Clobbers V0 and V1.
pub(super) fn snapshot_old_candidate<E: PortableAsm>(a: &mut E) {
    let incomplete = a.create_text_label();
    let save = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, incomplete);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(OLD_CANDIDATE_LIVE_BYTES));
    a.jmp_label(save);
    a.bind_text_label(incomplete);
    a.mov_imm64(R::V0, 0);
    a.mov_imm64(R::V1, 0);
    a.bind_text_label(save);
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, old_candidate_report_page)),
        R::V0,
    );
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, old_candidate_report_live_bytes)),
        R::V1,
    );
}

/// The selected page has no marked object crossing into or out of it, so
/// the corresponding page in the mark bitmap names exactly its sources.
/// The page and bytes fields are committed when OLD_END is cleared.
fn save_old_candidate_starts<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_PAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.push_reg(R::V6);
    a.mov_reg_reg(R::V6, R::V0);
    a.shr_reg_imm8(R::V6, 7);
    a.add_reg_reg(R::V6, R::V3);
    a.add_reg_imm32(R::V6, L.mbits as i32);
    super::lea_rt(a, R::V7, OLD_CANDIDATE_STARTS);
    a.mov_imm64(R::V1, STARTS_WORDS * 8);
    a.rep_movsb();
    a.pop_reg(R::V6);
    super::copy::bump(a, OLD_PAGE_CANDIDATES, R::V0);
    a.bind_text_label(done);
}

/// Verify that each saved source still names a published object start.
/// The caller holds the worker lock and has built the heap inventory.
pub(super) fn verify_old_candidate<E: PortableAsm>(a: &mut E, fail: E::TextLabel) {
    let done = a.create_text_label();
    let check = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V7, R::V3, d(OLD_CANDIDATE_PAGE));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.shr_reg_imm8(R::V7, 7);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, L.verify_starts as i32);
    super::lea_rt(a, R::V8, OLD_CANDIDATE_STARTS);
    a.mov_imm64(R::V2, STARTS_WORDS);
    a.mov_imm64(R::V9, 0);
    a.bind_text_label(check);
    a.load_ptr_disp32(R::V0, R::V8, 0);
    a.or_reg_reg(R::V9, R::V0);
    a.load_ptr_disp32(R::V1, R::V7, 0);
    a.and_reg_reg(R::V1, R::V0);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::NotEqual, fail);
    a.add_reg_imm32(R::V7, 8);
    a.add_reg_imm32(R::V8, 8);
    a.sub_reg_imm8(R::V2, 1);
    a.jcc_label(C::NotEqual, check);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, fail);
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

pub(super) fn emit_reclaim<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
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
    a.cmp_reg_imm8(R::V0, MARK_BITMAP_STAGE);
    a.jcc_label(C::NotEqual, clear_stage);
    super::old_reuse::step(a, l, top);
    walk_old_page(a, l, top);
    a.mov_imm64(R::V0, MARK_BITMAP_STAGE as u64);
    a.bind_text_label(clear_stage);
    // V9 = runtime + (stage - 1) * 16: the stage's pair is at `pair(0)`.
    a.mov_reg_reg(R::V9, R::V0);
    a.sub_reg_imm8(R::V9, 1);
    a.shl_reg_imm8(R::V9, 4);
    a.add_reg_reg(R::V9, R::V3);
    a.cmp_reg_imm8(R::V0, FIRST_ZERO_STAGE);
    a.jcc_label(C::AboveOrEqual, zero_stage);

    // A page range: the page at the cursor is zeroed part by part (payload,
    // start bits, forward cells, published starts), then made READY under a
    // new incarnation.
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
    a.add_reg_imm32(R::V0, imm(PAGES));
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
    load_payload(a);
    a.jmp_label(have);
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
    a.add_reg_imm32(R::V7, d(L.object_starts as usize));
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
    let no_retired = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, no_retired);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::FREE), R::V1);
    super::store_rt_imm(a, super::sparse_old::RETIRED, 0);
    a.bind_text_label(no_retired);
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
    a.call_label(w.lock);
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

/// Walk whole pages from the validated snapshot. A header-page charge counts
/// the entire object. Keep the end of each live span to distinguish a low
/// charge from low occupancy when an object starts on an earlier page.
fn walk_old_page<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, top: E::TextLabel) {
    let budget = a.create_text_label();
    let empty = a.create_text_label();
    let contained = a.create_text_label();
    let next = a.create_text_label();
    let save = a.create_text_label();
    let idle = a.create_text_label();

    a.load_ptr_disp32(R::V0, R::V3, d(OLD_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.load_ptr_disp32(R::V8, R::V3, d(OLD_CURSOR));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, save);
    a.cmp_reg_imm32(R::V2, 32);
    a.jcc_label(C::AboveOrEqual, budget);
    a.mov_imm64(R::V2, 32);
    a.bind_text_label(budget);
    a.sub_reg_imm8(R::V2, 32);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V2);

    a.mov_reg_reg(R::V9, R::V8);
    a.sub_reg_imm32(R::V9, super::YOUNG_END as i32);
    a.shr_reg_imm8(R::V9, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_MARK_CYCLES));
    a.load_ptr_disp32(R::V1, R::V9, L.old_mark_pages as i32);
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, empty);
    a.load_ptr_disp32(R::V0, R::V9, L.old_mark_span_ends as i32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, contained);
    a.load_ptr_disp32(R::V0, R::V9, L.old_mark_span_ends as i32);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, super::YOUNG_END as i32);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.jmp_label(next);

    a.bind_text_label(contained);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_LIVE_END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::Below, next);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    consider_old_page(a, next);
    a.jmp_label(next);

    a.bind_text_label(empty);
    if let Some(discard) = l.discard_payload {
        a.load_ptr_disp32(R::V0, R::V3, d(OLD_LIVE_END));
        a.cmp_reg_reg(R::V8, R::V0);
        a.jcc_label(C::Below, next);
        discard_dead_old_payload(a, discard, next);
    }
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, HEAP_PAGE_BYTES as i32);
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V8);
    a.jmp_label(top);
    a.bind_text_label(save);
    save_old_candidate_starts(a);
    super::store_rt_imm(a, OLD_END, 0);
    // Reload the remaining budget before advancing to bitmap clearing.
    a.jmp_label(top);
    a.bind_text_label(idle);
}

/// Prefer a page whose storage can be retired, then minimize marked bytes.
/// Keep a sparse page for diagnostics even when neither cut can be used.
fn consider_old_page<E: PortableAsm>(a: &mut E, next: E::TextLabel) {
    a.cmp_reg_imm32(R::V1, MAX_CANDIDATE_BYTES);
    a.jcc_label(C::Above, next);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_BLOCKED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, next);
    let select = a.create_text_label();
    a.push_reg(R::V1);
    super::sparse_old::recyclable(a);
    a.pop_reg(R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(super::sparse_old::READY));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, next);
    a.jcc_label(C::Above, select);
    a.load_ptr_disp32(R::V2, R::V3, d(OLD_CANDIDATE_LIVE_BYTES));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, select);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, next);
    a.bind_text_label(select);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_PAGE), R::V8);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_LIVE_BYTES), R::V1);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::READY), R::V0);
}

/// Header pages, even those containing only dead objects, stay readable
/// so that the Old arena remains iterable.
fn discard_dead_old_payload<E: PortableAsm>(a: &mut E, discard: E::TextLabel, next: E::TextLabel) {
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V2, 1);
    a.load_ptr_disp32(R::V0, R::V9, L.old_discards as i32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V0, R::V9, L.old_headers as i32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V8);
    a.mov_imm64(R::V1, HEAP_PAGE_BYTES / 8);
    a.call_label(discard);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V2, 1);
    a.store_ptr_disp32(R::V9, L.old_discards as i32, R::V2);
    a.add_shared_word(
        R::V3,
        d(offset_of!(super::Runtime, discarded_dead_old_bytes)),
        R::V0,
        R::V2,
    );
    super::store_rt_imm(a, RT_RC_BUDGET, 0);
}

/// Only payload bytes may be discarded. Metadata may share OS pages with
/// live data. The native leaf leaves ranges with no whole OS page, or ranges
/// the OS refused, to the byte-zeroing path. V7 = address, V1 = qwords.
fn discard_or_zero<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    selector: usize,
    payload_value: i8,
) {
    if l.discard_payload.is_some() {
        let zero = a.create_text_label();
        let done = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(selector));
        a.cmp_reg_imm8(R::V0, payload_value);
        a.jcc_label(C::NotEqual, zero);
        clear_payload(a, l);
        a.jmp_label(done);
        a.bind_text_label(zero);
        a.call_label(l.zero);
        a.bind_text_label(done);
    } else {
        a.call_label(l.zero);
    }
}

fn clear_payload<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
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
