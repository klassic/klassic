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
//! is left (`reclaim_all`); mark start waits for the job to end.
//!
//! The job is seven (cursor, limit) pairs in `Runtime::rc`: two page ranges
//! `[index, end)` (stages 1-2) and five zero ranges `(address, qwords)`
//! (stages 3-7). Explicit physical discard adds a bounded walk of eligible
//! pages in the active Old half.
use super::{
    HALF, L, Labels, MBITS_WORDS, PAGES, RT_FROM_BASE, RT_FROM_END, RT_FROM_MARKS, RT_HEAP_BASE,
    RT_RC, RT_RC_BUDGET, RT_RC_DONE, RT_RC_PACE, RT_RC_PART, RT_RC_STAGE, STARTS_WORDS,
    collect::arena, d, imm, scan::page_ptr,
};
use crate::gc_abi::{AllocationPage, ForwardTable, HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT, PAGE_READY};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Qwords the worker zeroes per lock hold (64 KiB).
pub(super) const WORKER_CHUNK: u64 = 8192;
/// Fewest qwords a mutator-side step zeroes (512 B).
const MIN_PACE: u64 = 64;
const STAGES: i32 = 7;
const DEAD_OLD_STAGE: i32 = STAGES + 1;
const FIRST_ZERO_STAGE: i8 = 3;
const MARK_BITMAP_STAGE: i8 = 5;
const MARK_WORDS_PER_PAGE: u64 = crate::gc_abi::HEAP_PAGE_BYTES / (16 * 64);
const OLD_CURSOR: usize = offset_of!(super::Runtime, rc_old_cursor);
const OLD_END: usize = offset_of!(super::Runtime, rc_old_end);
const OLD_LIVE_END: usize = offset_of!(super::Runtime, rc_old_live_end);

fn pair(index: usize) -> (i32, i32) {
    (d(RT_RC + index * 16), d(RT_RC + index * 16 + 8))
}

/// In `finish` (V3 = runtime, lock held): describe the space the phase
/// just evacuated. Clobbers V0, V1, V2.
pub(super) fn open_job<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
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
    // The mark bitmap, when a mark cycle used it (worker builds only).
    let (cursor, limit) = pair(4);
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
        // Preserve Old and to-space marks for the suspended cycle.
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
    if l.discard_payload.is_some() {
        open_dead_old_job(a);
    }
    super::old_reuse::open(a);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_RC_PART), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_RC_DONE), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_RC_STAGE), R::V0);
}

fn open_dead_old_job<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    super::store_rt_imm(a, OLD_END, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_VALID));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
    a.and_reg_imm32(R::V0, -(HEAP_PAGE_BYTES as i32));
    a.store_ptr_disp32(R::V3, d(OLD_END), R::V0);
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
    // 1 when no job is left, 0 when the budget ran out first. Resumable at
    // any qword. Clobbers V0, V1, V2, V7, V8, V9.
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
    let work = a.create_text_label();
    let fits = a.create_text_label();
    let fits_range = a.create_text_label();
    let dead_old = l.discard_payload.map(|_| a.create_text_label());
    a.bind_text_label(l.reclaim_step);
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_RC_BUDGET));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, spent);
    if let Some(dead_old) = dead_old {
        a.cmp_reg_imm32(R::V0, DEAD_OLD_STAGE);
        a.jcc_label(C::Equal, dead_old);
    }
    let clear_stage = a.create_text_label();
    a.cmp_reg_imm8(R::V0, MARK_BITMAP_STAGE);
    a.jcc_label(C::NotEqual, clear_stage);
    super::old_reuse::step(a, l, top);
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
    a.mov_reg_reg(R::V7, R::V0);
    super::scan::top_slot(a, R::V7);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(R::V7, d(super::RT_CHAIN_A_TOP), R::V1);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V9, cursor, R::V0);
    a.jmp_label(top);
    // V7 = the part's base, V1 = its qwords.
    a.bind_text_label(payload);
    a.load_ptr_disp32(R::V7, R::V8, page(offset_of!(AllocationPage, start)));
    a.load_ptr_disp32(
        R::V1,
        R::V8,
        page(offset_of!(AllocationPage, allocated_top)),
    );
    a.sub_reg_reg(R::V1, R::V7);
    a.shr_reg_imm8(R::V1, 3);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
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

    if let (Some(dead_old), Some(discard)) = (dead_old, l.discard_payload) {
        a.bind_text_label(dead_old);
        discard_dead_old_page(a, discard, next_stage);
        a.jmp_label(top);
    }
    a.bind_text_label(next_stage);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.add_reg_imm32(R::V0, 1);
    a.cmp_reg_imm32(
        R::V0,
        if dead_old.is_some() {
            DEAD_OLD_STAGE
        } else {
            STAGES
        },
    );
    a.jcc_label(C::LessEqual, set_stage);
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
    a.jcc_label(C::Equal, again);
    a.ret();
}

/// Discard only whole pages of dead payload. A live span from an earlier
/// page protects its continuation, and the header tags protect every
/// object header, including headers of dead allocations. Keeping the
/// headers lets the Old arena remain iterable until its next relocation.
fn discard_dead_old_page<E: PortableAsm>(a: &mut E, discard: E::TextLabel, finished: E::TextLabel) {
    let covered = a.create_text_label();
    let check_header = a.create_text_label();
    let next = a.create_text_label();

    a.load_ptr_disp32(R::V8, R::V3, d(OLD_CURSOR));
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, finished);
    a.sub_reg_imm8(R::V2, 1);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), R::V2);

    a.mov_reg_reg(R::V9, R::V8);
    a.sub_reg_imm32(R::V9, super::YOUNG_END as i32);
    a.shr_reg_imm8(R::V9, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    // The same payload can survive several Young flips without reuse.
    a.load_ptr_disp32(R::V0, R::V9, L.old_discards as i32);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V2, 1);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_MARK_CYCLES));
    a.load_ptr_disp32(R::V0, R::V9, L.old_mark_pages as i32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, covered);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_LIVE_END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, check_header);
    a.jmp_label(next);
    a.bind_text_label(covered);
    a.load_ptr_disp32(R::V0, R::V9, L.old_mark_span_ends as i32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, next);
    a.load_ptr_disp32(R::V0, R::V9, L.old_mark_span_ends as i32);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, super::YOUNG_END as i32);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.jmp_label(next);

    a.bind_text_label(check_header);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V2, 1);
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
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, HEAP_PAGE_BYTES as i32);
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V8);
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
    if let Some(discard) = l.discard_payload {
        let zero = a.create_text_label();
        let done = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(selector));
        a.cmp_reg_imm8(R::V0, payload_value);
        a.jcc_label(C::NotEqual, zero);
        a.call_label(discard);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, zero);
        let discarded = d(offset_of!(super::Runtime, discarded_payload_bytes));
        a.add_shared_word(R::V3, discarded, R::V0, R::V2);
        a.jmp_label(done);
        a.bind_text_label(zero);
        a.call_label(l.zero);
        a.bind_text_label(done);
    } else {
        a.call_label(l.zero);
    }
}
