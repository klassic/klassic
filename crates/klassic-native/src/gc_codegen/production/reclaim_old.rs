//! Old page selection for background reclamation: the stage-5 page scan
//! that picks the sparse relocation candidates (`reloc_set.rs`), saves
//! their object starts and discards dead payload pages. Split from
//! `reclaim.rs`.
use super::HeapGeometry;
use super::reclaim::*;
use super::{Labels, RT_HEAP_BASE, RT_RC_BUDGET, d, reloc_set};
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

/// Start the page walk over the validated mark. A Young flip that adopts a
/// standalone mark repeats the walk that followed it, so forget what the
/// former walk selected: a page listed twice would be retired twice, and its
/// storage given to two objects.
pub(super) fn open_old_page_scan<E: PortableAsm>(a: &mut E) {
    clear_old_candidate(a);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_LIVE_END), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
    a.and_reg_imm32(R::V0, -(HEAP_PAGE_BYTES as i32));
    a.store_ptr_disp32(R::V3, d(OLD_END), R::V0);
    super::store_rt_imm(a, super::old_runs::FIRST, 0);
}

/// Reset at mark validation. Reuse, trimming or a Full flip invalidates the
/// plan, including one whose page walk has not begun. Clobbers V0.
pub(super) fn reset_old_candidate<E: PortableAsm>(a: &mut E, blocked: bool) {
    clear_old_candidate(a);
    if blocked {
        a.mov_imm64(R::V0, 1);
    }
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_BLOCKED), R::V0);
}

/// Empty the candidate table. Leaves 0 in V0.
fn clear_old_candidate<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(reloc_set::COUNT), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_PAGE), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD_CANDIDATE_LIVE_BYTES), R::V0);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::READY), R::V0);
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

/// No selected page has a marked object crossing into or out of it, so
/// the corresponding page of the mark bitmap names exactly its sources.
/// The table is committed when OLD_END is cleared.
pub(super) fn save_old_candidate_starts<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(reloc_set::COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    reloc_set::save(a, g);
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
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    reloc_set::verify(a, g, fail);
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
    // Dead pointer objects lose their fields before any run is reused.
    if l.discard_payload.is_none() {
        let pinned = a.create_text_label();
        let accounted = a.create_text_label();
        reloc_set::if_pinned(a, g, R::V8, R::V7, pinned);
        super::old_runs::neutralize_page(a, g);
        a.jmp_label(accounted);
        a.bind_text_label(pinned);
        // A dead object in the pending run can span this page. Abandon
        // the run instead of clipping it in the middle of a footprint.
        super::store_rt_imm(a, super::old_runs::FIRST, 0);
        a.bind_text_label(accounted);
    }

    a.mov_reg_reg(R::V9, R::V8);
    a.sub_reg_imm32(R::V9, HEAP_PAGE_BYTES as i32);
    a.shr_reg_imm8(R::V9, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    a.load_ptr_disp32(R::V2, R::V3, d(super::epoch_wrap::MARK_TAG));
    a.load_ptr_disp32(R::V1, R::V9, g.layout.old_mark_pages as i32);
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, empty);
    // A page with a marked header ends any run of empty pages.
    for reg in [R::V1, R::V2, R::V9] {
        a.push_reg(reg);
    }
    close_run_before(a, g, l.discard_payload.is_none());
    for reg in [R::V9, R::V2, R::V1] {
        a.pop_reg(reg);
    }
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_mark_span_ends as i32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, contained);
    a.load_ptr_disp32(R::V0, R::V9, g.layout.old_mark_span_ends as i32);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, HEAP_PAGE_BYTES as i32);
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
    reloc_set::if_pinned(a, g, R::V8, R::V7, next);
    super::copy::bump(a, OLD_DEAD_PAGES, R::V0);
    if l.discard_payload.is_none() {
        let window = a.create_text_label();
        let extended = a.create_text_label();
        let listed = a.create_text_label();
        super::old_window::covers_page(a, window);
        super::sparse_old::listed_page(a, g, listed);
        super::old_runs::extend(a);
        a.jmp_label(extended);
        a.bind_text_label(listed);
        a.store_ptr_disp32(R::V3, d(super::old_runs::CLIP), R::V8);
        a.bind_text_label(window);
        super::old_runs::close(a, g);
        super::store_rt_imm(a, super::old_runs::CLIP, 0);
        a.bind_text_label(extended);
    }
    if let Some(discard) = l.discard_payload {
        super::old_window::covers_page(a, next);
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
    // The last, partial page below the mark limit, then any open run.
    if l.discard_payload.is_none() {
        let close = a.create_text_label();
        let pinned_tail = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
        a.cmp_reg_reg(R::V8, R::V0);
        a.jcc_label(C::AboveOrEqual, close);
        reloc_set::if_pinned(a, g, R::V8, R::V7, pinned_tail);
        super::old_runs::neutralize_page(a, g);
        a.jmp_label(close);
        a.bind_text_label(pinned_tail);
        super::store_rt_imm(a, super::old_runs::FIRST, 0);
        a.bind_text_label(close);
        close_run_before(a, g, true);
    }
    super::copy::bump(a, OLD_PAGE_WALKS, R::V0);
    save_old_candidate_starts(a, g);
    super::store_rt_imm(a, OLD_END, 0);
    // Reload the remaining budget before advancing to the next stage.
    a.jmp_label(top);
    a.bind_text_label(idle);
}

/// Close the open run at the page V8, which can hold marked objects behind
/// the rest of a free extent (`sparse_old::take`). The header of such an
/// extent is not published, so the run must be clipped there: its filler
/// would publish a start on the page boundary that nothing clears when
/// extents merge, and a later move would cut the object lying across it.
/// Clobbers the caller-saved registers except V8.
fn close_run_before<E: PortableAsm>(a: &mut E, g: &HeapGeometry, runs: bool) {
    if !runs {
        // Builds that discard dead pages form no runs.
        super::old_runs::close(a, g);
        return;
    }
    let listed = a.create_text_label();
    let close = a.create_text_label();
    super::sparse_old::listed_page(a, g, listed);
    a.jmp_label(close);
    a.bind_text_label(listed);
    a.store_ptr_disp32(R::V3, d(super::old_runs::CLIP), R::V8);
    a.bind_text_label(close);
    super::old_runs::close(a, g);
    super::store_rt_imm(a, super::old_runs::CLIP, 0);
}

/// Offer a sparse page to the candidate table (`reloc_set.rs`), which
/// prefers pages whose storage can be retired and then the fewest marked
/// bytes. V0 says whether the page is recyclable.
pub(super) fn consider_old_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry, next: E::TextLabel) {
    a.cmp_reg_imm32(R::V1, MAX_CANDIDATE_BYTES);
    a.jcc_label(C::Above, next);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_CANDIDATE_BLOCKED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, next);
    a.push_reg(R::V1);
    super::sparse_old::recyclable(a, g);
    a.pop_reg(R::V1);
    reloc_set::consider(a, g, next);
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
