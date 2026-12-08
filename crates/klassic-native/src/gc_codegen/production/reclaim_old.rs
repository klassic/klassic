//! Old page selection for background reclamation: the stage-5 page scan
//! that picks a sparse relocation candidate, saves its object starts and
//! discards dead payload pages. Split from `reclaim.rs`.
use super::HeapGeometry;
use super::reclaim::*;
use super::{Labels, RT_HEAP_BASE, RT_RC_BUDGET, STARTS_WORDS, d};
use crate::gc_abi::{HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) fn open_old_page_job<E: PortableAsm>(a: &mut E) {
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

pub(super) fn open_old_page_scan<E: PortableAsm>(a: &mut E) {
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
pub(super) fn save_old_candidate_starts<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_PAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::mark_bits::snapshot_old_page(a, g, OLD_CANDIDATE_STARTS);
    super::copy::bump(a, OLD_PAGE_CANDIDATES, R::V0);
    a.bind_text_label(done);
}

/// Verify that each saved source still names a published object start.
/// The caller holds the worker lock and has built the heap inventory.
pub(super) fn verify_old_candidate<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    fail: E::TextLabel,
) {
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
    a.add_reg_imm32(R::V7, g.layout.verify_starts as i32);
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

/// Walk whole pages from the validated snapshot. A header-page charge counts
/// the entire object. Keep the end of each live span to distinguish a low
/// charge from low occupancy when an object starts on an earlier page.
pub(super) fn walk_old_page<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    top: E::TextLabel,
) {
    let g = &l.geo;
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
    a.sub_reg_imm32(R::V9, g.young_end as i32);
    a.shr_reg_imm8(R::V9, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    a.load_ptr_disp32(R::V2, R::V3, d(super::epoch_wrap::MARK_TAG));
    a.load_ptr_disp32(R::V1, R::V9, g.layout.old_mark_pages as i32);
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, empty);
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_mark_span_ends as i32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, contained);
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_mark_span_ends as i32);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, g.young_end as i32);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.jmp_label(next);

    a.bind_text_label(contained);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_LIVE_END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::Below, next);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    consider_old_page(a, g, next);
    a.jmp_label(next);

    a.bind_text_label(empty);
    if let Some(discard) = l.discard_payload {
        a.load_ptr_disp32(R::V0, R::V3, d(OLD_LIVE_END));
        a.cmp_reg_reg(R::V8, R::V0);
        a.jcc_label(C::Below, next);
        discard_dead_old_payload(a, g, discard, next);
    }
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, HEAP_PAGE_BYTES as i32);
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V8);
    a.jmp_label(top);
    a.bind_text_label(save);
    save_old_candidate_starts(a, g);
    super::store_rt_imm(a, OLD_END, 0);
    // Reload the remaining budget before advancing to the next stage.
    a.jmp_label(top);
    a.bind_text_label(idle);
}

/// Prefer a page whose storage can be retired, then minimize marked bytes.
/// Keep a sparse page for diagnostics even when neither cut can be used.
pub(super) fn consider_old_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry, next: E::TextLabel) {
    a.cmp_reg_imm32(R::V1, MAX_CANDIDATE_BYTES);
    a.jcc_label(C::Above, next);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_BLOCKED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, next);
    let select = a.create_text_label();
    a.push_reg(R::V1);
    super::sparse_old::recyclable(a, g);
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
pub(super) fn discard_dead_old_payload<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    discard: E::TextLabel,
    next: E::TextLabel,
) {
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V2, 1);
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_discards as i32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_headers as i32);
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
    a.store_ptr_disp32(R::V9, g.layout.old_discards as i32, R::V2);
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
pub(super) fn discard_or_zero<E: PortableAsm>(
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
