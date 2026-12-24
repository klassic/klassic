//! Same-half Old evacuation of pages bounded by published headers.
//!
//! The previous validated mark supplies admission. The Young relocation
//! also visits inbound Old slots, and uses the normal concurrent copier
//! for selected Old sources. The relocation set holds up to `RELOC_PAGES`
//! pages (`reloc_set.rs`). Its closing rendezvous replaces each evacuated
//! page with one filler. Background reclamation clears the pages and
//! joins adjacent fillers before allocation can reuse them.
//!
//! `RETIRED` counts the pages reclamation has yet to clear, from index
//! `LEN - RETIRED` in the most recent move's page list. `FREE` counts the
//! coalesced extents retained across moves. Both lists change
//! in the closing rendezvous, under the reclamation job's collector lock,
//! or under the exclusion `old_reuse::take_extent` already holds.
use super::{
    HeapGeometry, Labels, MAX_PAYLOAD, RT_FULL, RT_HEAP_BASE, RT_MARK_ACTIVE, RT_MARK_VALID,
    RT_OLD_BASE, RT_OLD_TOP, RT_YOUNG_FROM_BYTES, Runtime,
    copy::{self, HEADER},
    d, lea_rt, reclaim, reloc_set, starts, store_rt_imm,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, OBJECT_PUBLISHED, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const READY: usize = offset_of!(Runtime, old_candidate_ready);
/// Old bump frontier before opening the phase. Nonzero during sparse moves.
pub(super) const LIMIT: usize = offset_of!(Runtime, old_sparse_limit);
pub(super) const OLD_ONLY: usize = offset_of!(Runtime, old_only_phase);
pub(super) const OLD_ONLY_COLLECTIONS: usize = offset_of!(Runtime, old_only_collections);
pub(super) const OLD_ONLY_MUTATORS_MAX: usize = offset_of!(Runtime, old_only_mutators_max);
pub(super) const RETIRED: usize = offset_of!(Runtime, old_sparse_retired);
pub(super) const FREE: usize = offset_of!(Runtime, old_sparse_free);
pub(super) const LEN: usize = offset_of!(Runtime, old_sparse_len);
const PAGES: usize = offset_of!(Runtime, old_sparse_pages);
pub(super) const EXTENTS: usize = offset_of!(Runtime, old_sparse_extents);
pub(super) const EXTENT_CAPACITY: usize = 2 * super::RELOC_PAGES;
pub(super) const PAGES_MOVED: usize = offset_of!(Runtime, old_sparse_pages_moved);
pub(super) const PAGES_MOVED_MAX: usize = offset_of!(Runtime, old_sparse_pages_moved_max);
pub(super) const CYCLES: usize = offset_of!(Runtime, old_sparse_cycles);
pub(super) const MOVED: usize = offset_of!(Runtime, old_sparse_moved_objects);
pub(super) const REUSES: usize = offset_of!(Runtime, old_sparse_reuses);
pub(super) const PAGE: i32 = HEAP_PAGE_BYTES as i32;
const BYTES: i32 = offset_of!(ObjectHeader, payload_bytes) as i32;
const DESC: i32 = offset_of!(ObjectHeader, descriptor_id) as i32;

/// Jump to `target` if the Old page at V8 is moving in the open relocation
/// set, retired or part of a free extent: the move and its lists, not the
/// page walk, own it (`old_runs.rs`). A walk
/// under a newer mark can find such a page empty. Clobbers V0 and V1.
pub(super) fn listed_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry, target: E::TextLabel) {
    let scan = a.create_text_label();
    let done = a.create_text_label();
    let unmoved = a.create_text_label();
    reloc_set::member(a, g, R::V8, R::V0, unmoved);
    a.jmp_label(target);
    a.bind_text_label(unmoved);
    // Once every page is cleared, the extents alone name what the move
    // left. The list can then name pages that hold objects again, and an
    // object can cross into such a page: a run must not be cut there.
    a.load_ptr_disp32(R::V1, R::V3, d(RETIRED));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(LEN));
    a.bind_text_label(scan);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.sub_reg_imm8(R::V1, 1);
    a.push_reg(R::V1);
    a.shl_reg_imm8(R::V1, 3);
    a.add_reg_reg(R::V1, R::V3);
    a.load_ptr_disp32(R::V0, R::V1, d(PAGES));
    a.pop_reg(R::V1);
    a.and_reg_imm32(R::V0, -PAGE);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::Equal, target);
    a.jmp_label(scan);
    a.bind_text_label(done);
    if_free_page(a, target);
}

/// V8 is a page boundary. A retained extent starts on a page boundary
/// and may end within a page after a split. Clobbers V0 and V1.
fn if_free_page<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    let scan = a.create_text_label();
    let found = a.create_text_label();
    let done = a.create_text_label();
    a.push_reg(R::V2);
    a.load_ptr_disp32(R::V1, R::V3, d(FREE));
    a.bind_text_label(scan);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.sub_reg_imm8(R::V1, 1);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V2, 3);
    a.add_reg_reg(R::V2, R::V3);
    a.load_ptr_disp32(R::V0, R::V2, d(EXTENTS));
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::Above, scan);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V2, R::V2, BYTES);
    a.add_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, HEADER);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::Above, found);
    a.jmp_label(scan);
    a.bind_text_label(found);
    a.pop_reg(R::V2);
    a.jmp_label(target);
    a.bind_text_label(done);
    a.pop_reg(R::V2);
}

/// Both cuts must meet object boundaries, even through dead storage.
/// V8 is the page; returns 1 in V0 if the entire page can be reclaimed.
pub(super) fn recyclable<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let reject = a.create_text_label();
    let accepted = a.create_text_label();
    let done = a.create_text_label();
    if_free_page(a, reject);
    a.mov_reg_reg(R::V0, R::V8);
    a.add_reg_imm32(R::V0, HEADER);
    starts::require(a, g, R::V0, R::V7, R::V2, reject);
    a.add_reg_imm32(R::V0, PAGE - HEADER);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_TOP));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, accepted);
    a.add_reg_imm32(R::V0, HEADER);
    starts::require(a, g, R::V0, R::V7, R::V2, reject);
    a.bind_text_label(accepted);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(reject);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

/// Under the relocation rendezvous, reserve space for the selected bytes
/// and any concurrent Young promotion, and open the relocation set.
/// Copying stays lazy.
pub(super) fn open<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, young_flip: bool) {
    let g = &l.geo;
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    // A Young flip can adopt the same standalone mark that selected this
    // page. Keep the plan available for Old-only after that flip closes.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_VALID));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V1, R::V3, d(READY));
    store_rt_imm(a, READY, 0);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    // A window opened to take this flip's promotions keeps its room.
    for flag in [RT_FULL, RT_MARK_ACTIVE, super::old_window::END] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_TOP));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_BASE));
    a.mov_reg_reg(R::V2, R::V0);
    a.sub_reg_reg(R::V2, R::V1);
    if young_flip {
        a.load_ptr_disp32(R::V1, R::V3, d(RT_YOUNG_FROM_BYTES));
        a.add_reg_reg(R::V2, R::V1);
    }
    reloc_set::open(a, g, done);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_TOP));
    a.store_ptr_disp32(R::V3, d(LIMIT), R::V0);
    super::old_inbound::open(a, g);
    a.bind_text_label(done);
}

/// The allocation slow path owns the registry gate. Leave the candidate
/// for a combined flip when a Young refill is already imminent.
pub(super) fn trigger<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    for field in [READY, super::RT_WORKER_ALIVE] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, done);
    }
    for field in [super::RT_PHASE_OPEN, super::RT_RC_STAGE, RT_MARK_ACTIVE] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    copy::load_copy_low(a, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_NEXT_PAGE));
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, 2);
    a.jcc_label(C::Less, done);
    a.call_label(l.collect_old);
    a.bind_text_label(done);
}

/// Test the saved mark bit of the heap offset in V1.
/// Preserves V0 and V1, clobbers V2, V7 and the shift count temporarily.
pub(super) fn require_source<E: PortableAsm>(a: &mut E, g: &HeapGeometry, absent: E::TextLabel) {
    a.push_reg(R::V1);
    starts::location(a, g.layout.reloc_starts, R::V1, R::V7, R::V2);
    a.load_ptr_disp32(R::V7, R::V7, 0);
    a.test_reg_reg(R::V7, R::V2);
    a.pop_reg(R::V1);
    a.jcc_label(C::Equal, absent);
}

/// Count a won Old-to-Old copy. V0 holds the source address.
pub(super) fn record_copy<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(LIMIT));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    super::scan::page_generation(a, g, R::V0, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    // This counter is shared by copiers on different stripes even when
    // the program has only one mutator.
    let retry = a.create_text_label();
    lea_rt(a, R::V1, MOVED);
    a.atomic_load_acquire(R::V0, R::V1);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V6, R::V0);
    a.mov_reg_reg(R::V7, R::V0);
    a.add_reg_imm32(R::V7, 1);
    a.atomic_compare_exchange(R::V1, R::V7);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, retry);
    a.bind_text_label(done);
}

/// All inbound slots and weak handles have been resolved. Preserve the
/// linear allocation walk while background reclamation zeroes the pages.
pub(super) fn retire<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let larger = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    store_rt_imm(a, LEN, 0);
    reloc_set::each_set_page(a, |a| {
        a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V2, R::V8);
        a.mov_imm64(R::V0, MAX_PAYLOAD);
        a.store_ptr_disp32(R::V2, BYTES, R::V0);
        a.mov_imm64(R::V0, u64::from(super::old_reuse::RAW_BYTES as u8));
        a.store_ptr_disp32(R::V2, DESC, R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V2, offset_of!(ObjectHeader, mark_record) as i32, R::V0);
        a.mov_imm64(R::V0, OBJECT_PUBLISHED);
        a.store_ptr_disp32(R::V2, super::identity::STATE, R::V0);
        reloc_set::leave(a, g);
        a.load_ptr_disp32(R::V0, R::V3, d(LEN));
        a.mov_reg_reg(R::V7, R::V0);
        a.shl_reg_imm8(R::V7, 3);
        a.add_reg_reg(R::V7, R::V3);
        a.store_ptr_disp32(R::V7, d(PAGES), R::V8);
        a.add_reg_imm32(R::V0, 1);
        a.store_ptr_disp32(R::V3, d(LEN), R::V0);
        super::old_inbound::retire(a, g);
    });
    super::old_inbound::close(a);
    store_rt_imm(a, LIMIT, 0);
    store_rt_imm(a, reloc_set::SET_COUNT, 0);
    a.load_ptr_disp32(R::V1, R::V3, d(LEN));
    a.store_ptr_disp32(R::V3, d(RETIRED), R::V1);
    a.add_shared_word(R::V3, d(PAGES_MOVED), R::V1, R::V2);
    a.load_ptr_disp32(R::V0, R::V3, d(PAGES_MOVED_MAX));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, larger);
    a.store_ptr_disp32(R::V3, d(PAGES_MOVED_MAX), R::V1);
    a.bind_text_label(larger);
    reclaim::reset_old_candidate(a, true);
    copy::bump(a, CYCLES, R::V0);
    a.bind_text_label(done);
}

/// The page reclamation is clearing: `dst` = the list entry at
/// `LEN - RETIRED`, or branch to `none` when no page is retired.
/// Clobbers `scratch`.
pub(super) fn retired_page<E: PortableAsm>(a: &mut E, dst: R, scratch: R, none: E::TextLabel) {
    a.load_ptr_disp32(scratch, R::V3, d(RETIRED));
    a.test_reg_reg(scratch, scratch);
    a.jcc_label(C::Equal, none);
    a.load_ptr_disp32(dst, R::V3, d(LEN));
    a.sub_reg_reg(dst, scratch);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.load_ptr_disp32(dst, dst, d(PAGES));
}

/// Append the cleared source pages, then sort and join all adjacent
/// extents. The relocation pause reserved a slot for every source page.
pub(super) fn publish_free_extents<E: PortableAsm>(a: &mut E) {
    let append = a.create_text_label();
    let sort = a.create_text_label();
    let insert = a.create_text_label();
    let place = a.create_text_label();
    let merge = a.create_text_label();
    let scan = a.create_text_label();
    let separate = a.create_text_label();
    let done = a.create_text_label();

    // V6 is the table base; V11 is the exclusive end of the live entries.
    lea_rt(a, R::V6, EXTENTS);
    a.load_ptr_disp32(R::V11, R::V3, d(FREE));
    a.shl_reg_imm8(R::V11, 3);
    a.add_reg_reg(R::V11, R::V6);
    a.mov_reg_reg(R::V10, R::V11); // First new entry.
    lea_rt(a, R::V8, PAGES);
    a.load_ptr_disp32(R::V9, R::V3, d(LEN));
    a.bind_text_label(append);
    a.load_ptr_disp32(R::V0, R::V8, 0);
    a.store_ptr_disp32(R::V11, 0, R::V0);
    a.add_reg_imm32(R::V8, 8);
    a.add_reg_imm32(R::V11, 8);
    a.sub_reg_imm8(R::V9, 1);
    a.jcc_label(C::NotEqual, append);

    // The old prefix was already sorted. Insert only the new entries.
    a.bind_text_label(sort);
    a.cmp_reg_reg(R::V10, R::V11);
    a.jcc_label(C::Equal, merge);
    a.load_ptr_disp32(R::V7, R::V10, 0);
    a.mov_reg_reg(R::V8, R::V10);
    a.bind_text_label(insert);
    a.cmp_reg_reg(R::V8, R::V6);
    a.jcc_label(C::Equal, place);
    a.load_ptr_disp32(R::V0, R::V8, -8);
    a.cmp_reg_reg(R::V7, R::V0);
    a.jcc_label(C::AboveOrEqual, place);
    a.store_ptr_disp32(R::V8, 0, R::V0);
    a.sub_reg_imm8(R::V8, 8);
    a.jmp_label(insert);
    a.bind_text_label(place);
    a.store_ptr_disp32(R::V8, 0, R::V7);
    a.add_reg_imm32(R::V10, 8);
    a.jmp_label(sort);

    // V8 is the current output slot, V10 the next input.
    a.bind_text_label(merge);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_HEAP_BASE));
    a.mov_reg_reg(R::V8, R::V6);
    a.mov_reg_reg(R::V10, R::V6);
    a.load_ptr_disp32(R::V7, R::V8, 0);
    a.add_reg_reg(R::V7, R::V9);
    a.bind_text_label(scan);
    a.add_reg_imm32(R::V10, 8);
    a.cmp_reg_reg(R::V10, R::V11);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V2, R::V10, 0);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V0, R::V9);
    a.load_ptr_disp32(R::V1, R::V7, BYTES);
    a.add_reg_imm32(R::V1, HEADER);
    a.add_reg_reg(R::V1, R::V7);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::NotEqual, separate);
    a.load_ptr_disp32(R::V1, R::V0, BYTES);
    a.add_reg_imm32(R::V1, HEADER);
    a.load_ptr_disp32(R::V2, R::V7, BYTES);
    a.add_reg_reg(R::V1, R::V2);
    a.store_ptr_disp32(R::V7, BYTES, R::V1);
    // The absorbed header is now part of the cleared payload.
    a.mov_imm64(R::V1, 0);
    for offset in (0..size_of::<ObjectHeader>()).step_by(8) {
        a.store_ptr_disp32(R::V0, d(offset), R::V1);
    }
    a.jmp_label(scan);
    a.bind_text_label(separate);
    a.add_reg_imm32(R::V8, 8);
    a.store_ptr_disp32(R::V8, 0, R::V2);
    a.mov_reg_reg(R::V7, R::V0);
    a.jmp_label(scan);
    a.bind_text_label(done);
    a.sub_reg_reg(R::V8, R::V6);
    a.shr_reg_imm8(R::V8, 3);
    a.add_reg_imm32(R::V8, 1);
    a.store_ptr_disp32(R::V3, d(FREE), R::V8);
}

/// A prepared page is offered to any object kind. A pointer object copied
/// below the Cheney cursor is listed by its copier (`old_holes.rs`). Leave
/// an iterable filler at its front.
/// V2 = requested footprint, V6 = header on success.
pub(super) fn take<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, found: E::TextLabel) {
    let scan = a.create_text_label();
    let next = a.create_text_label();
    let miss = a.create_text_label();
    let exact = a.create_text_label();
    let reused = a.create_text_label();
    a.load_ptr_disp32(R::V9, R::V3, d(FREE));
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    a.mov_reg_reg(R::V8, R::V3);
    a.bind_text_label(scan);
    a.cmp_reg_reg(R::V8, R::V9);
    a.jcc_label(C::Equal, miss);
    a.load_ptr_disp32(R::V6, R::V8, d(EXTENTS));
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.load_ptr_disp32(R::V0, R::V7, BYTES);
    a.add_reg_imm32(R::V0, HEADER);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, next);
    a.jcc_label(C::Equal, exact);
    a.sub_reg_reg(R::V0, R::V2);
    a.cmp_reg_imm32(R::V0, HEADER + 16);
    a.jcc_label(C::Below, next);
    a.add_reg_reg(R::V6, R::V0);
    a.sub_reg_imm8(R::V0, HEADER as i8);
    a.store_ptr_disp32(R::V7, BYTES, R::V0);
    a.jmp_label(reused);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, 8);
    a.jmp_label(scan);

    a.bind_text_label(exact);
    remove_at(a);
    a.bind_text_label(reused);
    if l.discard_payload.is_some() {
        super::old_reuse::forget_discarded_pages(a, &l.geo, R::V6, R::V2);
    }
    reclaim::reset_old_candidate(a, true);
    copy::bump(a, REUSES, R::V0);
    a.jmp_label(found);
    a.bind_text_label(miss);
}

/// Remove the extent at index V9. Preserves its header offset in V6.
pub(super) fn remove_extent<E: PortableAsm>(a: &mut E) {
    a.mov_reg_reg(R::V8, R::V9);
    a.shl_reg_imm8(R::V8, 3);
    a.add_reg_reg(R::V8, R::V3);
    a.load_ptr_disp32(R::V9, R::V3, d(FREE));
    a.shl_reg_imm8(R::V9, 3);
    a.add_reg_reg(R::V9, R::V3);
    remove_at(a);
}

/// V8 points to the slot, V9 past the end, both relative to EXTENTS.
fn remove_at<E: PortableAsm>(a: &mut E) {
    let compact = a.create_text_label();
    let consumed = a.create_text_label();
    // Shift later entries left, preserving the search order.
    a.load_ptr_disp32(R::V0, R::V3, d(FREE));
    a.sub_reg_imm8(R::V9, 8);
    a.bind_text_label(compact);
    a.cmp_reg_reg(R::V8, R::V9);
    a.jcc_label(C::Equal, consumed);
    a.load_ptr_disp32(R::V7, R::V8, d(EXTENTS) + 8);
    a.store_ptr_disp32(R::V8, d(EXTENTS), R::V7);
    a.add_reg_imm32(R::V8, 8);
    a.jmp_label(compact);
    a.bind_text_label(consumed);
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(FREE), R::V0);
}
