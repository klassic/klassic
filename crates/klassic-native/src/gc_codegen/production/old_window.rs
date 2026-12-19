//! A promotion window over one reused Old extent (`old_runs.rs`,
//! `old_reuse.rs`).
//!
//! The opening pause of a plain Young relocation takes the last extent of
//! the pool that a dead run (or an earlier window) left and makes its whole
//! footprint `[TOP, END)` a bump range. A Young flip whose promotions do
//! not fit above the frontier picks the largest eligible extent, including
//! runs evacuated by sparse relocation, and counts its room (`collect.rs`).
//! Every copier reserves in it by CAS
//! before its Old buffer or the frontier, so a phase's promotions fill dead
//! space below the frontier instead of growing Old; none does while a
//! reclamation job walks Old pages. The page walk
//! treats the open window as live (`reclaim_old.rs`, `old_runs.rs`). The window is zeroed (the pool holds
//! prepared extents only), so a reservation reads descriptor 0 until its
//! copier publishes it. The Cheney pass scans `[SCAN, TOP)` like the
//! promoted range above the frontier (`scan.rs`). A promotion below the Old
//! mark limit is kept live by `mark::preserve_copy_mark`.
//!
//! The finish closes the window with every copy of the phase placed: the
//! rest becomes a published RawBytes filler. When it is still wider than a
//! page its directory entry names it as a prepared extent, and it returns
//! to the pool at once unless a reclamation job is preparing the pool
//! (that job, or the next, lists it from the directory).
use super::{
    HeapGeometry, Labels, RT_FULL, RT_FULL_COLLECTIONS, RT_HEAP_BASE, RT_RC_STAGE, Runtime, copy,
    d, lea_rt, mark, old_reuse, sparse_old,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const BASE: usize = offset_of!(Runtime, old_window_base);
pub(super) const TOP: usize = offset_of!(Runtime, old_window_top);
pub(super) const END: usize = offset_of!(Runtime, old_window_end);
/// The Cheney cursor of the window (a header offset).
pub(super) const SCAN: usize = offset_of!(Runtime, old_window_scan);
pub(super) const OPENED: usize = offset_of!(Runtime, old_windows_opened);
pub(super) const PROMOTED: usize = offset_of!(Runtime, old_window_promoted_bytes);
pub(super) const RETURNED: usize = offset_of!(Runtime, old_windows_returned);
/// Young flips that the window's room kept from becoming full collections.
pub(super) const AVERTED: usize = offset_of!(Runtime, old_window_full_averted);
const MIN_FOOTPRINT: i32 = copy::HEADER + 16;
// Indices beyond the ordinary pool name runs left by sparse relocation.
const SPARSE_INDEX_BASE: i32 = old_reuse::CAPACITY as i32;

fn store_zero<E: PortableAsm>(a: &mut E, offsets: &[usize]) {
    a.mov_imm64(R::V0, 0);
    for &offset in offsets {
        a.store_ptr_disp32(R::V3, d(offset), R::V0);
    }
}

/// Branch to `none` unless a window could open now; otherwise fall through
/// with V6 = the header offset of the extent it would take and V9 = its
/// pool index. `full_checked`: the caller has decided on a Young flip, and
/// `RT_FULL` still describes the previous one. Clobbers V0-V2, V7 and V8.
fn find<E: PortableAsm>(a: &mut E, g: &HeapGeometry, full_checked: bool, done: E::TextLabel) {
    // A sparse relocation set keeps the layout its plan was made for.
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    if !full_checked {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V8, R::V3, d(old_reuse::LEN));
    // Only runs and returned windows are eligible. Keep ordinary Young
    // flips on the last eligible run; at the capacity bound, look for the
    // largest one so a short run cannot force a Full flip.
    let scan = a.create_text_label();
    let exhausted = if full_checked {
        a.create_text_label()
    } else {
        done
    };
    if full_checked {
        a.push_reg(R::V10);
        a.push_reg(R::V11);
        a.mov_imm64(R::V11, 0);
    }
    a.mov_reg_reg(R::V9, R::V8);
    a.bind_text_label(scan);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, exhausted);
    a.sub_reg_imm8(R::V9, 1);
    load_extent(a);
    old_reuse::directory_entry(a, g, R::V6, R::V7);
    a.load_ptr_disp32(R::V0, R::V7, 0);
    a.mov_reg_reg(R::V2, R::V0);
    a.and_reg_imm32(R::V2, old_reuse::RUN_BIT);
    a.jcc_label(C::Equal, scan);
    a.and_reg_imm32(R::V0, !(old_reuse::CLEAR_BIT | old_reuse::RUN_BIT));
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, scan);
    if full_checked {
        a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V6);
        a.load_ptr_disp32(
            R::V0,
            R::V7,
            d(offset_of!(crate::gc_abi::ObjectHeader, payload_bytes)),
        );
        a.cmp_reg_reg(R::V11, R::V0);
        a.jcc_label(C::AboveOrEqual, scan);
        a.mov_reg_reg(R::V10, R::V9);
        a.mov_reg_reg(R::V11, R::V0);
        a.jmp_label(scan);
        a.bind_text_label(exhausted);
        prefer_larger_sparse_run(a);
        a.mov_reg_reg(R::V9, R::V10);
        a.mov_reg_reg(R::V0, R::V11);
        a.pop_reg(R::V11);
        a.pop_reg(R::V10);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, done);
        let ordinary = a.create_text_label();
        let found = a.create_text_label();
        a.cmp_reg_imm32(R::V9, SPARSE_INDEX_BASE);
        a.jcc_label(C::Below, ordinary);
        a.mov_reg_reg(R::V1, R::V9);
        a.sub_reg_imm32(R::V1, SPARSE_INDEX_BASE);
        a.shl_reg_imm8(R::V1, 3);
        a.add_reg_reg(R::V1, R::V3);
        a.load_ptr_disp32(R::V6, R::V1, d(sparse_old::EXTENTS));
        a.jmp_label(found);
        a.bind_text_label(ordinary);
        load_extent(a);
        a.bind_text_label(found);
    }
}

/// V10/V11 hold the best pool index and payload size seen so far.
fn prefer_larger_sparse_run<E: PortableAsm>(a: &mut E) {
    let scan = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V9, R::V3, d(sparse_old::FREE));
    a.bind_text_label(scan);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, done);
    a.sub_reg_imm8(R::V9, 1);
    a.mov_reg_reg(R::V7, R::V9);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.load_ptr_disp32(R::V6, R::V7, d(sparse_old::EXTENTS));
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.load_ptr_disp32(
        R::V0,
        R::V7,
        d(offset_of!(crate::gc_abi::ObjectHeader, payload_bytes)),
    );
    a.cmp_reg_reg(R::V11, R::V0);
    a.jcc_label(C::AboveOrEqual, scan);
    a.mov_reg_reg(R::V11, R::V0);
    a.mov_reg_reg(R::V10, R::V9);
    a.add_reg_imm32(R::V10, SPARSE_INDEX_BASE);
    a.jmp_label(scan);
    a.bind_text_label(done);
}

/// V9 = pool index; load its header offset into V6 using V1.
fn load_extent<E: PortableAsm>(a: &mut E) {
    a.mov_reg_reg(R::V1, R::V9);
    a.shl_reg_imm8(R::V1, 3);
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr_disp32(R::V6, R::V1, old_reuse::EXTENTS);
}

/// V0 = available promotion room in the window, or 0. Keep a page of
/// headroom for a copy that does not fit the tail. Clobbers V1, V2, V6-V9.
pub(super) fn room<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        a.mov_imm64(R::V0, 0);
        return;
    }
    room_from_pool(a, &l.geo);
}

pub(super) fn room_from_pool<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let none = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, none);
    find(a, g, true, none);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.load_ptr_disp32(
        R::V1,
        R::V7,
        d(offset_of!(crate::gc_abi::ObjectHeader, payload_bytes)),
    );
    copy::footprint(a, R::V0, R::V1);
    a.sub_reg_imm32(R::V0, super::imm(crate::gc_abi::HEAP_PAGE_BYTES));
    a.jcc_label(C::LessEqual, none);
    a.jmp_label(done);
    a.bind_text_label(none);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

/// In the opening pause of a relocation phase, after `emit_cheney_init`,
/// or (`full_checked`) when the Young flip was decided on its room. A
/// window that is open already stays. Clobbers V0, V1, V2, V6, V7, V8 and
/// V9.
pub(super) fn open<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, full_checked: bool) {
    if l.worker.is_none() || (l.discard_payload.is_some() && !full_checked) {
        return;
    }
    let g = &l.geo;
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    store_zero(a, &[BASE, TOP, END, SCAN]);
    find(a, g, full_checked, done);
    a.push_reg(R::V6);
    if full_checked {
        let ordinary = a.create_text_label();
        let removed = a.create_text_label();
        a.cmp_reg_imm32(R::V9, SPARSE_INDEX_BASE);
        a.jcc_label(C::Below, ordinary);
        a.sub_reg_imm32(R::V9, SPARSE_INDEX_BASE);
        sparse_old::remove_extent(a);
        a.jmp_label(removed);
        a.bind_text_label(ordinary);
        old_reuse::remove_extent(a);
        a.bind_text_label(removed);
    } else {
        old_reuse::remove_extent(a);
    }
    a.pop_reg(R::V6);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.load_ptr_disp32(
        R::V1,
        R::V7,
        d(offset_of!(crate::gc_abi::ObjectHeader, payload_bytes)),
    );
    copy::footprint(a, R::V2, R::V1);
    a.add_reg_reg(R::V2, R::V6);
    a.store_ptr_disp32(R::V3, d(BASE), R::V6);
    a.store_ptr_disp32(R::V3, d(TOP), R::V6);
    a.store_ptr_disp32(R::V3, d(SCAN), R::V6);
    a.store_ptr_disp32(R::V3, d(END), R::V2);
    // Its directory entry, start and header go; the first copy republishes.
    old_reuse::directory_entry(a, g, R::V6, R::V9);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V9, 0, R::V0);
    a.store_ptr_disp32(R::V9, 8, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, copy::HEADER);
    a.shl_reg_imm8(R::V0, 16);
    super::starts::unpublish(a, g, true);
    a.load_ptr_disp32(R::V6, R::V3, d(TOP));
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.mov_imm64(R::V0, 0);
    for qword in 0..(copy::HEADER / 8) {
        a.store_ptr_disp32(R::V7, qword * 8, R::V0);
    }
    super::reclaim::reset_old_candidate(a, true);
    copy::bump(a, OPENED, R::V0);
    a.bind_text_label(done);
}

/// A concurrent promotion of footprint V2 (payload bytes in V1, both
/// preserved): reserve it in the window and continue at `reserved` with
/// the header offset in V6. A remainder is left only if a filler fits.
/// Clobbers V0, V7, V8 and V9.
pub(super) fn alloc<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, reserved: E::TextLabel) {
    let retry = a.create_text_label();
    let take = a.create_text_label();
    let miss = a.create_text_label();
    // Like the pool, the window takes no copy while a reclamation job
    // walks Old pages below the mark limit (`old_reuse::take_extent`).
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, miss);
    lea_rt(a, R::V8, TOP);
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V6, R::V8);
    a.load_ptr_disp32(R::V9, R::V3, d(END));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    a.cmp_reg_reg(R::V7, R::V9);
    a.jcc_label(C::Above, miss);
    a.jcc_label(C::Equal, take);
    a.mov_reg_reg(R::V0, R::V9);
    a.sub_reg_reg(R::V0, R::V7);
    a.cmp_reg_imm32(R::V0, MIN_FOOTPRINT);
    a.jcc_label(C::Below, miss);
    a.bind_text_label(take);
    a.mov_reg_reg(R::V0, R::V6);
    a.atomic_compare_exchange(R::V8, R::V7);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, retry);
    if l.discard_payload.is_some() {
        a.push_reg(R::V1);
        old_reuse::forget_discarded_pages(a, &l.geo, R::V6, R::V2);
        a.pop_reg(R::V1);
    }
    a.add_shared_word(R::V3, d(PROMOTED), R::V2, R::V0);
    a.jmp_label(reserved);
    a.bind_text_label(miss);
}

/// Jump to `target` if the Old page at V8 overlaps the open window: the
/// page walk must not take its unwritten rest into a run. Clobbers V0.
pub(super) fn covers_page<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    let outside = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(END));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::AboveOrEqual, outside);
    a.load_ptr_disp32(R::V0, R::V3, d(BASE));
    a.sub_reg_imm32(R::V0, crate::gc_abi::HEAP_PAGE_BYTES as i32);
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::Above, target);
    a.bind_text_label(outside);
}

/// At the finish, every copy of the phase placed and scanned. Clobbers
/// the caller-saved registers.
pub(super) fn close<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let g = &l.geo;
    let done = a.create_text_label();
    let clear = a.create_text_label();
    a.load_ptr_disp32(R::V7, R::V3, d(END));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, clear);
    a.load_ptr_disp32(R::V6, R::V3, d(TOP));
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Equal, clear);
    super::old_runs::filler(a, g);
    if l.discard_payload.is_some() {
        super::starts::protect_old_header(a, g);
    }
    // A rest wider than a page is a prepared extent again: its payload
    // was zeroed with the window and no copy wrote it.
    a.load_ptr_disp32(R::V6, R::V3, d(TOP));
    a.load_ptr_disp32(R::V7, R::V3, d(END));
    a.sub_reg_reg(R::V7, R::V6);
    a.cmp_reg_imm32(R::V7, old_reuse::MIN_EXTENT);
    a.jcc_label(C::Below, clear);
    // The directory names the rest as a prepared extent of this Old
    // incarnation, so a later reclamation job advertises it again.
    old_reuse::directory_entry(a, g, R::V6, R::V9);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, old_reuse::CLEAR_BIT | old_reuse::RUN_BIT);
    a.store_ptr_disp32(R::V9, 0, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V9, 8, R::V0);
    // A job that is preparing the pool reaches the entry itself (or has
    // passed it): adding it here as well would list the extent twice.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, clear);
    a.load_ptr_disp32(R::V8, R::V3, d(old_reuse::LEN));
    a.cmp_reg_imm32(R::V8, old_reuse::CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, clear);
    a.mov_reg_reg(R::V7, R::V8);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.store_ptr_disp32(R::V7, old_reuse::EXTENTS, R::V6);
    a.add_reg_imm32(R::V8, 1);
    a.store_ptr_disp32(R::V3, d(old_reuse::LEN), R::V8);
    copy::bump(a, RETURNED, R::V0);
    a.bind_text_label(clear);
    store_zero(a, &[BASE, TOP, END, SCAN]);
    a.bind_text_label(done);
}
