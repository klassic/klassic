//! Multi-page Old relocation set (completion plan step 3.3).
//!
//! The Old page walk after a validated mark (`reclaim_old.rs`) keeps up to
//! `RELOC_PAGES` recyclable pages in a candidate table ordered by live
//! bytes, the lowest first; equal pages keep address order. A page joins
//! only if its own inbound row (`old_inbound.rs`) is not saturated; a
//! saturated page is treated like any other unrecyclable one. When
//! the walk ends the table keeps the lowest prefix that fits a byte budget
//! derived from the Old half, and each entry's mark bitmap page is saved
//! into its own slice of `old_candidate_starts`. A walk that finds no
//! recyclable page keeps its sparsest other page as the only, unopenable
//! entry for the exit log.
//!
//! The opening rendezvous (`sparse_old::open`) copies the table into the
//! relocation set (`old_reloc_pages`, by candidate index). It excludes a
//! page whose row saturated since the walk, then the highest-live pages
//! until every live byte of the set fits the Old half beside what Old
//! already holds (and the Young survivors of a combined flip), so each
//! evacuation copy fits. Then it records each page's entry
//! `(index << HEAP_PAGE_SHIFT) | 1` in the heap-wide table
//! `layout.reloc_index`. That table is the only membership test while
//! the set is open: an address is moving iff its page's entry is non-zero.
//! The entries are written only in the opening and closing rendezvous, with
//! every mutator parked and the worker holding no lease, and are zero
//! whenever no sparse move is open, so they need no further ordering.
//!
//! A set offset `index * PAGE + offset in page` addresses the saved starts
//! of all entries as one bitmap (`sparse_old::require_source`), and maps
//! back to the heap through `old_reloc_pages` (`remset_remap.rs`). Every
//! loop here is bounded by `RELOC_PAGES` entries; none walks the heap.
use super::{
    HeapGeometry, RELOC_PAGES, Runtime, STARTS_WORDS, d, mark_bits, old_inbound,
    reclaim::MAX_CANDIDATE_BYTES, store_rt_imm,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Candidate pages and their live bytes (entry 0 is the reported one).
pub(super) const PAGES: usize = offset_of!(Runtime, old_candidate_pages);
pub(super) const LIVE: usize = offset_of!(Runtime, old_candidate_live);
pub(super) const COUNT: usize = offset_of!(Runtime, old_candidate_count);
pub(super) const STARTS: usize = offset_of!(Runtime, old_candidate_starts);
/// The open set by candidate index; zero marks an excluded entry.
pub(super) const SET: usize = offset_of!(Runtime, old_reloc_pages);
pub(super) const SET_COUNT: usize = offset_of!(Runtime, old_reloc_count);
const STARTS_SHIFT: u8 = (STARTS_WORDS * 8).trailing_zeros() as u8;
const _: () = assert!(STARTS_WORDS * 8 == 1 << STARTS_SHIFT);

/// The live bytes one relocation set may hold: a thirty-second of an Old
/// half, and never less than one candidate page's limit.
pub(super) fn budget(g: &HeapGeometry) -> i32 {
    ((g.old_half / 32) as i32).max(MAX_CANDIDATE_BYTES)
}

/// `dst = V3 + index * 8 + table`'s entry, loaded. Clobbers only `dst`.
fn load_entry<E: PortableAsm>(a: &mut E, dst: R, index: R, table: usize) {
    a.mov_reg_reg(dst, index);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.load_ptr_disp32(dst, dst, d(table));
}

/// `[V3 + index * 8 + table] = value`. Clobbers `scratch`.
fn store_entry<E: PortableAsm>(a: &mut E, index: R, table: usize, value: R, scratch: R) {
    a.mov_reg_reg(scratch, index);
    a.shl_reg_imm8(scratch, 3);
    a.add_reg_reg(scratch, R::V3);
    a.store_ptr_disp32(scratch, d(table), value);
}

/// Heap offset in `reg` -> the address of its page's set entry.
fn index_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    a.sub_reg_imm32(reg, HEAP_PAGE_BYTES as i32);
    a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(reg, 3);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, g.layout.reloc_index as i32);
}

/// Fall through with `entry` = the set entry of the page holding heap
/// offset `off` (preserved), or branch to `outside` when that page is not
/// moving. Clobbers only `entry`.
pub(super) fn member<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    off: R,
    entry: R,
    outside: E::TextLabel,
) {
    a.mov_reg_reg(entry, off);
    a.sub_reg_imm32(entry, HEAP_PAGE_BYTES as i32);
    a.cmp_reg_imm32(entry, (g.heap_bytes - HEAP_PAGE_BYTES) as i32);
    a.jcc_label(C::AboveOrEqual, outside);
    a.shr_reg_imm8(entry, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(entry, 3);
    a.add_reg_reg(entry, R::V3);
    a.load_ptr_disp32(entry, entry, g.layout.reloc_index as i32);
    a.test_reg_reg(entry, entry);
    a.jcc_label(C::Equal, outside);
}

/// Heap offset in V1 -> its set offset in V6, or branch to `outside`.
/// Preserves every other register except V7.
pub(super) fn source_offset<E: PortableAsm>(a: &mut E, g: &HeapGeometry, outside: E::TextLabel) {
    member(a, g, R::V1, R::V7, outside);
    a.mov_reg_reg(R::V6, R::V1);
    a.and_reg_imm32(R::V6, (HEAP_PAGE_BYTES - 1) as i32);
    a.add_reg_reg(R::V6, R::V7);
    a.sub_reg_imm8(R::V6, 1);
}

/// Set offset in `rel` -> heap offset, in place. Clobbers `scratch`.
pub(super) fn heap_offset<E: PortableAsm>(a: &mut E, rel: R, scratch: R) {
    a.mov_reg_reg(scratch, rel);
    a.shr_reg_imm8(scratch, HEAP_PAGE_SHIFT);
    load_entry(a, scratch, scratch, SET);
    a.and_reg_imm32(rel, (HEAP_PAGE_BYTES - 1) as i32);
    a.add_reg_reg(rel, scratch);
}

/// Emit `body` for each page of the open set with V8 = the page's heap
/// offset and V9 = its candidate index. `body` must preserve V3 and V9.
pub(super) fn each_set_page<E: PortableAsm>(a: &mut E, mut body: impl FnMut(&mut E)) {
    let top = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V9, 0);
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, d(SET_COUNT));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    load_entry(a, R::V8, R::V9, SET);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, next);
    body(a);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(top);
    a.bind_text_label(done);
}

/// In the page walk, V8 = a sparse page with V1 marked bytes, V0 = 1 if
/// its storage can be retired. Recyclable pages with an unsaturated
/// inbound row fill the table
/// (`READY = 1`). Until one is found the table keeps the single sparsest
/// other page for the exit log (`READY = 0`, never opened). Clobbers V0,
/// V7, V9.
pub(super) fn consider<E: PortableAsm>(a: &mut E, g: &HeapGeometry, next: E::TextLabel) {
    let recyclable = a.create_text_label();
    let unopenable = a.create_text_label();
    let keep = a.create_text_label();
    let ready = super::sparse_old::READY;
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, unopenable);
    if_pinned(a, g, R::V8, R::V7, unopenable);
    // A saturated row cannot index the page's inbound slots; such a page
    // waits for a full collection instead of rewinding the Old scan, and
    // until then it can only be the exit log's entry.
    a.mov_reg_reg(R::V7, R::V8);
    old_inbound::row_address(a, g, R::V7);
    a.atomic_load_acquire(R::V0, R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, recyclable);
    a.bind_text_label(unopenable);
    a.load_ptr_disp32(R::V0, R::V3, d(ready));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, next);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, keep);
    a.load_ptr_disp32(R::V0, R::V3, d(LIVE));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, next);
    a.bind_text_label(keep);
    a.store_ptr_disp32(R::V3, d(PAGES), R::V8);
    a.store_ptr_disp32(R::V3, d(LIVE), R::V1);
    store_rt_imm(a, COUNT, 1);
    a.jmp_label(next);
    a.bind_text_label(recyclable);
    // The first recyclable page replaces the diagnostic entry.
    a.load_ptr_disp32(R::V0, R::V3, d(ready));
    a.test_reg_reg(R::V0, R::V0);
    let insert_page = a.create_text_label();
    a.jcc_label(C::NotEqual, insert_page);
    store_rt_imm(a, COUNT, 0);
    a.bind_text_label(insert_page);
    insert(a, next);
}

/// Offer the recyclable page V8 with V1 live bytes and an unsaturated row.
/// Insert it after every entry with no more live bytes, dropping the
/// last entry of a full table. Clobbers V0, V7, V9.
fn insert<E: PortableAsm>(a: &mut E, next: E::TextLabel) {
    let shift = a.create_text_label();
    let place = a.create_text_label();
    let full = a.create_text_label();
    a.load_ptr_disp32(R::V9, R::V3, d(COUNT));
    a.cmp_reg_imm32(R::V9, RELOC_PAGES as i32);
    a.jcc_label(C::Below, shift);
    a.mov_imm64(R::V9, RELOC_PAGES as u64 - 1);
    a.load_ptr_disp32(R::V0, R::V3, d(LIVE + 8 * (RELOC_PAGES - 1)));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, next);
    a.bind_text_label(shift);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, place);
    a.mov_reg_reg(R::V7, R::V9);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.load_ptr_disp32(R::V0, R::V7, d(LIVE) - 8);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, place);
    a.store_ptr_disp32(R::V7, d(LIVE), R::V0);
    a.load_ptr_disp32(R::V0, R::V7, d(PAGES) - 8);
    a.store_ptr_disp32(R::V7, d(PAGES), R::V0);
    a.sub_reg_imm8(R::V9, 1);
    a.jmp_label(shift);
    a.bind_text_label(place);
    store_entry(a, R::V9, LIVE, R::V1, R::V7);
    store_entry(a, R::V9, PAGES, R::V8, R::V7);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.cmp_reg_imm32(R::V0, RELOC_PAGES as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(COUNT), R::V0);
    a.bind_text_label(full);
    store_rt_imm(a, super::sparse_old::READY, 1);
}

/// The walk is complete: keep the lowest-live prefix within `budget` and
/// save each kept page's marks. Clobbers V0..V2, V6..V10.
pub(super) fn save<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let sum = a.create_text_label();
    let cut = a.create_text_label();
    let snap = a.create_text_label();
    let each = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V9, 0);
    a.mov_imm64(R::V10, 0);
    a.bind_text_label(sum);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, snap);
    load_entry(a, R::V0, R::V9, LIVE);
    a.add_reg_reg(R::V10, R::V0);
    a.cmp_reg_imm32(R::V10, budget(g));
    a.jcc_label(C::Above, cut);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(sum);
    a.bind_text_label(cut);
    a.store_ptr_disp32(R::V3, d(COUNT), R::V9);
    a.bind_text_label(snap);
    a.mov_imm64(R::V10, 0);
    a.bind_text_label(each);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V10, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    load_entry(a, R::V0, R::V10, PAGES);
    a.mov_reg_reg(R::V8, R::V10);
    a.shl_reg_imm8(R::V8, STARTS_SHIFT);
    a.add_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(STARTS));
    mark_bits::snapshot_old_page(a, g);
    a.add_reg_imm32(R::V10, 1);
    a.jmp_label(each);
    a.bind_text_label(done);
}

/// Each saved source must still name a published object start, and each
/// entry must name at least one. The caller holds the worker lock, has
/// built the heap inventory and checked that the walk is complete.
pub(super) fn verify<E: PortableAsm>(a: &mut E, g: &HeapGeometry, fail: E::TextLabel) {
    let each = a.create_text_label();
    let check = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V10, 0);
    a.bind_text_label(each);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V10, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    load_entry(a, R::V7, R::V10, PAGES);
    a.shr_reg_imm8(R::V7, 7);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, g.layout.verify_starts as i32);
    a.mov_reg_reg(R::V8, R::V10);
    a.shl_reg_imm8(R::V8, STARTS_SHIFT);
    a.add_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(STARTS));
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
    a.add_reg_imm32(R::V10, 1);
    a.jmp_label(each);
    a.bind_text_label(done);
}

/// In the opening rendezvous, V2 = the Old bytes already committed. Build
/// the set from the candidates, or branch to `empty` when no page can
/// move. Clobbers V0, V1, V6..V11.
pub(super) fn open<E: PortableAsm>(a: &mut E, g: &HeapGeometry, empty: E::TextLabel) {
    let include = a.create_text_label();
    let keep = a.create_text_label();
    let record = a.create_text_label();
    let exclude = a.create_text_label();
    let fit = a.create_text_label();
    let drop = a.create_text_label();
    let fits = a.create_text_label();
    let none = a.create_text_label();
    // V10 = live bytes of the included pages, V11 = how many.
    a.mov_imm64(R::V9, 0);
    a.mov_imm64(R::V10, 0);
    a.mov_imm64(R::V11, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(COUNT));
    a.store_ptr_disp32(R::V3, d(SET_COUNT), R::V0);
    a.bind_text_label(include);
    a.load_ptr_disp32(R::V0, R::V3, d(SET_COUNT));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, fit);
    load_entry(a, R::V8, R::V9, PAGES);
    // A pin or row saturation acquired since the walk excludes its page.
    if_pinned(a, g, R::V8, R::V6, exclude);
    a.mov_reg_reg(R::V6, R::V8);
    old_inbound::row_address(a, g, R::V6);
    a.atomic_load_acquire(R::V0, R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, keep);
    a.bind_text_label(exclude);
    a.mov_imm64(R::V8, 0);
    a.jmp_label(record);
    a.bind_text_label(keep);
    load_entry(a, R::V0, R::V9, LIVE);
    a.add_reg_reg(R::V10, R::V0);
    a.add_reg_imm32(R::V11, 1);
    a.bind_text_label(record);
    store_entry(a, R::V9, SET, R::V8, R::V7);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(include);
    // Every copy must fit the Old half: drop the highest-live pages until
    // the set's live bytes fit beside the committed ones. V9 = count.
    a.bind_text_label(fit);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V0, R::V10);
    a.cmp_reg_imm32(R::V0, g.old_half as i32);
    a.jcc_label(C::Above, drop);
    a.jmp_label(fits);
    a.bind_text_label(drop);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, fits);
    a.sub_reg_imm8(R::V9, 1);
    load_entry(a, R::V8, R::V9, SET);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, fit);
    load_entry(a, R::V0, R::V9, LIVE);
    a.sub_reg_reg(R::V10, R::V0);
    a.sub_reg_imm8(R::V11, 1);
    a.mov_imm64(R::V0, 0);
    store_entry(a, R::V9, SET, R::V0, R::V7);
    a.jmp_label(fit);
    a.bind_text_label(fits);
    a.test_reg_reg(R::V11, R::V11);
    a.jcc_label(C::Equal, none);
    each_set_page(a, |a| {
        a.mov_reg_reg(R::V0, R::V9);
        a.shl_reg_imm8(R::V0, HEAP_PAGE_SHIFT);
        a.add_reg_imm32(R::V0, 1);
        a.mov_reg_reg(R::V7, R::V8);
        index_address(a, g, R::V7);
        a.store_ptr_disp32(R::V7, 0, R::V0);
    });
    let opened = a.create_text_label();
    a.jmp_label(opened);
    a.bind_text_label(none);
    store_rt_imm(a, SET_COUNT, 0);
    a.jmp_label(empty);
    a.bind_text_label(opened);
}

/// Old heap offset in `reg` -> address of its page's pin count.
pub(super) fn pin_count_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, reg: R) {
    a.sub_reg_imm32(reg, g.young_end as i32);
    a.shr_reg_imm8(reg, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(reg, 3);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, g.layout.old_pin_counts as i32);
}

/// Jump when the page containing the Old offset is pinned. Clobbers
/// V0 and `scratch`.
pub(super) fn if_pinned<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    page: R,
    scratch: R,
    pinned: E::TextLabel,
) {
    a.mov_reg_reg(scratch, page);
    pin_count_address(a, g, scratch);
    a.atomic_load_acquire(R::V0, scratch);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, pinned);
}

/// In the closing rendezvous, after the filler for page V8 is written:
/// leave the set. Clobbers V7.
pub(super) fn leave<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    a.mov_reg_reg(R::V7, R::V8);
    index_address(a, g, R::V7);
    a.push_reg(R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V7, 0, R::V0);
    a.pop_reg(R::V0);
}
