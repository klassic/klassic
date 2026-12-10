//! Dead Old page runs (the G04/G10/G12 step of
//! `docs/gc/pause-latency-2026-12-06.md`).
//!
//! The Old page walk after a validated mark (`reclaim_old.rs`) finds pages
//! that own no marked header. A run of such pages, cut at object starts,
//! holds only dead objects: every header in it is on a page with no mark.
//! The walk turns such a run back into allocatable space without a full
//! collection:
//!
//! - Every dead pointer object on a walked page becomes RawBytes first
//!   (`neutralize_page`). A dead object outside a run may still name an
//!   address inside it; as RawBytes it has no fields for anyone to read.
//! - A dead object that crosses out of its header page, such as a large
//!   pointer object, is recorded; a run that opens inside it starts at its
//!   header, so the head filler below cuts it at the core. A large RawBytes
//!   allocation the extent pool offers by itself is left to the pool.
//! - A run whose remembered-slot bits (`rbits`) are all clear holds no slot
//!   of either remembered set, so no entry can later read the bytes of an
//!   object placed there. A slot of a dead holder can stay remembered while
//!   its Young referent lives; with the previous set consumed, such entries
//!   of the current set are replaced by tombstones and their bits cleared
//!   (`purge_entries`). A run with a bit still set waits for a later mark.
//! - The run `[S, E)` is rewritten as at most three published RawBytes
//!   objects: a head filler up to the first page boundary, a page-aligned
//!   core, and a tail filler from the last page boundary. Only the core,
//!   which is wider than a page, enters the extent pool: its directory
//!   entry is tagged like a large allocation, and `old_reuse::step`, which
//!   runs after the walk, zeroes it and offers it. The core's pages hold no
//!   other object, so advancing their inbound incarnations drops every
//!   inbound entry whose holder slot lies there; the fillers keep theirs.
use super::{
    HeapGeometry, MAX_PAYLOAD, RT_FULL_COLLECTIONS, RT_HEAP_BASE, RT_RC_BUDGET, RT_REMSET_BASE,
    RT_REMSET_EPOCH, RT_REMSET_LEN, RT_REMSET_PREV_LEN, Runtime,
    copy::{self, HEADER},
    d, mark, reclaim,
    remset::{ENTRY_OFFSET_BITS, forget},
};
use crate::gc_abi::{HEAP_PAGE_BYTES, OBJECT_PUBLISHED, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Low bound of the open run (a heap offset), or 0.
pub(super) const FIRST: usize = offset_of!(Runtime, old_run_first);
const RUN_S: usize = offset_of!(Runtime, old_run_s);
const RUN_E: usize = offset_of!(Runtime, old_run_e);
/// Set by the page walk before closing at a listed sparse page: its
/// filler is not published, so the run must stop at the page start.
pub(super) const CLIP: usize = offset_of!(Runtime, old_run_clip);
pub(super) const FORMED: usize = offset_of!(Runtime, old_runs_formed);
pub(super) const BYTES: usize = offset_of!(Runtime, old_run_bytes);
pub(super) const REJECTED: usize = offset_of!(Runtime, old_runs_rejected);
/// Current-set entries dropped because their slot lay in a run.
pub(super) const PURGED: usize = offset_of!(Runtime, old_run_entries_purged);
pub(super) const NEUTRALIZED: usize = offset_of!(Runtime, old_neutralized);
/// The header a paused `neutralize_page` resumes at, or 0.
pub(super) const NEUTRALIZE_AT: usize = offset_of!(Runtime, old_neutralize_at);
/// The last dead object found crossing out of its header page.
pub(super) const DEAD_HEAD: usize = offset_of!(Runtime, old_run_dead_head);
const DEAD_END: usize = offset_of!(Runtime, old_run_dead_end);
pub(super) const DEAD_HEADS: usize = offset_of!(Runtime, old_run_dead_heads);
const MARK_LIMIT: usize = offset_of!(Runtime, old_mark_limit);
const PAGE: i32 = HEAP_PAGE_BYTES as i32;
const DESC: i32 = offset_of!(ObjectHeader, descriptor_id) as i32;
const PAYLOAD: i32 = offset_of!(ObjectHeader, payload_bytes) as i32;
const MARK_RECORD: i32 = offset_of!(ObjectHeader, mark_record) as i32;
const STATE: i32 = offset_of!(ObjectHeader, state) as i32;
/// The smallest object footprint: a header and 16 payload bytes.
const MIN_FOOTPRINT: i32 = HEADER + 16;
/// Reclamation budget units charged per header `neutralize_page` visits
/// and per core page `close` retires, like the walk's 32 per page.
const OBJECT_COST: i32 = 4;
const PAGE_COST: i32 = 32;

/// Take `cost` units from the reclamation quantum's budget, stopping at 0.
/// Clobbers `scratch`.
fn charge<E: PortableAsm>(a: &mut E, cost: i32, scratch: R) {
    let enough = a.create_text_label();
    let store = a.create_text_label();
    a.load_ptr_disp32(scratch, R::V3, d(RT_RC_BUDGET));
    a.cmp_reg_imm32(scratch, cost);
    a.jcc_label(C::AboveOrEqual, enough);
    a.mov_imm64(scratch, 0);
    a.jmp_label(store);
    a.bind_text_label(enough);
    a.sub_reg_imm32(scratch, cost);
    a.bind_text_label(store);
    a.store_ptr_disp32(R::V3, d(RT_RC_BUDGET), scratch);
}

/// V0 = a 16-byte-aligned heap offset, V2 = a limit. Return in V0 the
/// first header offset `h >= V0` whose payload start is published, or V2
/// when there is none below the limit. Preserves V2 and V8; clobbers V1,
/// V6, V7 and V9.
fn next_start<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let word = a.create_text_label();
    let bit = a.create_text_label();
    let found = a.create_text_label();
    let none = a.create_text_label();
    let done = a.create_text_label();
    a.mov_reg_reg(R::V6, R::V0);
    a.add_reg_imm32(R::V6, HEADER);
    a.shr_reg_imm8(R::V6, 4);
    a.mov_reg_reg(R::V9, R::V2);
    a.add_reg_imm32(R::V9, HEADER);
    a.shr_reg_imm8(R::V9, 4);
    a.bind_text_label(word);
    a.cmp_reg_reg(R::V6, R::V9);
    a.jcc_label(C::AboveOrEqual, none);
    a.mov_reg_reg(R::V7, R::V6);
    a.shr_reg_imm8(R::V7, 6);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.load_ptr_disp32(R::V7, R::V7, d(g.layout.object_starts as usize));
    a.mov_reg_reg(R::V1, R::V6);
    a.and_reg_imm32(R::V1, 63);
    a.shr_reg_count(R::V7);
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::NotEqual, bit);
    a.and_reg_imm32(R::V6, -64);
    a.add_reg_imm32(R::V6, 64);
    a.jmp_label(word);
    a.bind_text_label(bit);
    a.bt_reg_imm8(R::V7, 0);
    a.jcc_label(C::Below, found);
    a.shr_reg_imm8(R::V7, 1);
    a.add_reg_imm32(R::V6, 1);
    a.jmp_label(bit);
    a.bind_text_label(found);
    a.cmp_reg_reg(R::V6, R::V9);
    a.jcc_label(C::AboveOrEqual, none);
    a.mov_reg_reg(R::V0, R::V6);
    a.shl_reg_imm8(R::V0, 4);
    a.sub_reg_imm32(R::V0, HEADER);
    a.jmp_label(done);
    a.bind_text_label(none);
    a.mov_reg_reg(R::V0, R::V2);
    a.bind_text_label(done);
}

/// Make every unmarked pointer object whose header lies on the page at V8
/// (below the mark limit) RawBytes. Only a job that rebuilds the extent
/// pool forms runs (`extend`), so only its walk pays for this. An unmarked
/// object that crosses out of the page is recorded (`DEAD_HEAD`,
/// `DEAD_END`): a run that opens inside it can start at its header
/// (`close`). A dense page of cold objects can take far longer than a
/// quantum, so the walk stops between headers once the budget is spent:
/// it saves the next header (`NEUTRALIZE_AT`) and jumps to `paused`
/// without advancing the page cursor, and the next call resumes there.
/// Every call visits at least one header. Preserves V8 (unless it jumps
/// to `paused`); clobbers V0-V2, V6, V7 and V9.
pub(super) fn neutralize_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry, paused: E::TextLabel) {
    let bounded = a.create_text_label();
    let fresh = a.create_text_label();
    let walk = a.create_text_label();
    let object = a.create_text_label();
    let pointer = a.create_text_label();
    let advance = a.create_text_label();
    let done = a.create_text_label();
    let inside_pop = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::old_reuse::PREPARE_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V2, R::V8);
    a.add_reg_imm32(R::V2, PAGE);
    a.load_ptr_disp32(R::V0, R::V3, d(MARK_LIMIT));
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::Below, bounded);
    a.mov_reg_reg(R::V2, R::V0);
    a.bind_text_label(bounded);
    // Resume a page whose walk paused. A pause saves only a header below
    // the page's limit, so an offset outside this page is not this walk's.
    a.load_ptr_disp32(R::V0, R::V3, d(NEUTRALIZE_AT));
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::Below, fresh);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, walk);
    a.bind_text_label(fresh);
    a.mov_reg_reg(R::V0, R::V8);
    next_start(a, g);
    a.bind_text_label(walk);
    let first = a.create_text_label();
    a.jmp_label(first);
    a.bind_text_label(object);
    // Out of budget between headers: pause here and resume at V0.
    let more = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_RC_BUDGET));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, more);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, more);
    a.store_ptr_disp32(R::V3, d(NEUTRALIZE_AT), R::V0);
    a.jmp_label(paused);
    a.bind_text_label(more);
    a.bind_text_label(first);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, done);
    a.push_reg(R::V2);
    a.push_reg(R::V0);
    charge(a, OBJECT_COST, R::V6);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.load_ptr_disp32(R::V6, R::V7, DESC);
    a.cmp_reg_imm8(R::V6, 2);
    a.jcc_label(C::Equal, pointer);
    a.cmp_reg_imm8(R::V6, 4);
    a.jcc_label(C::NotEqual, advance);
    a.bind_text_label(pointer);
    a.mov_reg_reg(R::V6, R::V0);
    a.add_reg_imm32(R::V6, HEADER);
    mark::test_mark(a, g, R::V6, R::V9, R::V7);
    a.jcc_label(C::NotEqual, advance);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.pop_reg(R::V0);
    a.push_reg(R::V0);
    a.add_reg_reg(R::V7, R::V0);
    a.mov_imm64(R::V6, u64::from(super::old_reuse::RAW_BYTES as u8));
    a.store_ptr_disp32(R::V7, DESC, R::V6);
    copy::bump(a, NEUTRALIZED, R::V6);
    a.bind_text_label(advance);
    a.pop_reg(R::V0);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.load_ptr_disp32(R::V1, R::V7, PAYLOAD);
    copy::footprint(a, R::V6, R::V1);
    a.add_reg_reg(R::V0, R::V6);
    a.pop_reg(R::V2);
    // An object crossing out of the page: remember it when it is dead.
    let inside = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V8);
    a.add_reg_imm32(R::V1, PAGE);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, inside);
    a.push_reg(R::V2);
    a.push_reg(R::V0);
    a.sub_reg_reg(R::V0, R::V6);
    a.mov_reg_reg(R::V6, R::V0);
    a.add_reg_imm32(R::V6, HEADER);
    mark::test_mark(a, g, R::V6, R::V9, R::V7);
    a.pop_reg(R::V0);
    a.jcc_label(C::NotEqual, inside_pop);
    // Not a large RawBytes allocation the extent pool offers by itself
    // (`old_reuse::step`): its directory entry names it for this mark.
    let unoffered = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V6);
    a.sub_reg_imm32(R::V1, HEADER);
    super::old_reuse::directory_entry(a, g, R::V1, R::V7);
    a.load_ptr_disp32(R::V9, R::V7, 8);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V1, 1);
    a.cmp_reg_reg(R::V9, R::V1);
    a.jcc_label(C::NotEqual, unoffered);
    a.load_ptr_disp32(R::V9, R::V7, 0);
    a.and_reg_imm32(
        R::V9,
        !(super::old_reuse::CLEAR_BIT | super::old_reuse::RUN_BIT),
    );
    a.mov_reg_reg(R::V1, R::V6);
    a.sub_reg_imm32(R::V1, HEADER);
    a.cmp_reg_reg(R::V9, R::V1);
    a.jcc_label(C::Equal, inside_pop);
    a.bind_text_label(unoffered);
    a.store_ptr_disp32(R::V3, d(DEAD_END), R::V0);
    a.mov_reg_reg(R::V1, R::V6);
    a.sub_reg_imm32(R::V1, HEADER);
    a.store_ptr_disp32(R::V3, d(DEAD_HEAD), R::V1);
    a.bind_text_label(inside_pop);
    a.pop_reg(R::V2);
    a.bind_text_label(inside);
    a.jmp_label(object);
    a.bind_text_label(done);
    super::store_rt_imm(a, NEUTRALIZE_AT, 0);
}

/// An empty page at V8: open a run unless one is open. Its low bound is
/// past any live object that spans into the page. Only a job that rebuilds
/// the extent pool forms runs: a job that keeps the pool would find its
/// extents' pages empty (`reclaim::open_mark_job`). Clobbers V0 and V1.
pub(super) fn extend<E: PortableAsm>(a: &mut E) {
    let open = a.create_text_label();
    let later = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::old_reuse::PREPARE_END));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, open);
    a.load_ptr_disp32(R::V0, R::V3, d(FIRST));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, open);
    a.mov_reg_reg(R::V0, R::V8);
    a.load_ptr_disp32(R::V1, R::V3, d(reclaim::OLD_LIVE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, later);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(later);
    a.store_ptr_disp32(R::V3, d(FIRST), R::V0);
    a.bind_text_label(open);
}

/// Clear the start bits `[V6, V9)` (bit indexes). A partial word is
/// cleared by CAS: a frontier reservation can publish a start in it.
/// Clobbers V0, V1, V2, V6 and V7.
fn clear_starts<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let top = a.create_text_label();
    let partial = a.create_text_label();
    let retry = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(top);
    a.cmp_reg_reg(R::V6, R::V9);
    a.jcc_label(C::AboveOrEqual, done);
    a.mov_reg_reg(R::V7, R::V6);
    a.shr_reg_imm8(R::V7, 6);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, d(g.layout.object_starts as usize));
    a.mov_reg_reg(R::V0, R::V6);
    a.and_reg_imm32(R::V0, 63);
    a.jcc_label(C::NotEqual, partial);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, 64);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Above, partial);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V7, 0, R::V0);
    a.add_reg_imm32(R::V6, 64);
    a.jmp_label(top);
    a.bind_text_label(partial);
    a.mov_reg_reg(R::V1, R::V6);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(R::V2, 1);
    a.shl_reg_count(R::V2);
    a.mov_imm64(R::V1, u64::MAX);
    a.xor_reg_reg(R::V2, R::V1);
    a.atomic_load_acquire(R::V0, R::V7);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V1, R::V0);
    a.and_reg_reg(R::V1, R::V2);
    a.push_reg(R::V0);
    a.atomic_compare_exchange(R::V7, R::V1);
    a.pop_reg(R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, retry);
    a.add_reg_imm32(R::V6, 1);
    a.jmp_label(top);
    a.bind_text_label(done);
}

/// Write a published RawBytes object `[V6, V7)` and publish its start.
/// Clobbers V0, V1, V2, V6 and V7.
pub(super) fn filler<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V6);
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V6);
    a.sub_reg_imm32(R::V0, HEADER);
    a.store_ptr_disp32(R::V2, PAYLOAD, R::V0);
    a.mov_imm64(R::V0, u64::from(super::old_reuse::RAW_BYTES as u8));
    a.store_ptr_disp32(R::V2, DESC, R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V2, MARK_RECORD, R::V0);
    a.mov_imm64(R::V0, OBJECT_PUBLISHED);
    a.store_ptr_disp32(R::V2, STATE, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, HEADER);
    a.shl_reg_imm8(R::V0, 16);
    super::starts::publish(a, g, true);
}

/// Jump to `found` when a slot bit of [RUN_S, RUN_E) is set. Bits of the
/// neighbours sharing the first and last bit word are masked off. Clobbers
/// V0, V1, V2, V6, V7.
fn find_remembered<E: PortableAsm>(a: &mut E, g: &HeapGeometry, found: E::TextLabel) {
    let word = a.create_text_label();
    let not_first = a.create_text_label();
    let not_last = a.create_text_label();
    let clean = a.create_text_label();
    a.load_ptr_disp32(R::V6, R::V3, d(RUN_S));
    a.shr_reg_imm8(R::V6, 9);
    a.load_ptr_disp32(R::V7, R::V3, d(RUN_E));
    a.sub_reg_imm8(R::V7, 1);
    a.shr_reg_imm8(R::V7, 9);
    a.bind_text_label(word);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Above, clean);
    a.mov_reg_reg(R::V0, R::V6);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.load_ptr_disp32(R::V0, R::V0, d(g.layout.rbits as usize));
    // First word: only the bits at or above S's slot.
    a.load_ptr_disp32(R::V1, R::V3, d(RUN_S));
    a.mov_reg_reg(R::V2, R::V1);
    a.shr_reg_imm8(R::V2, 9);
    a.cmp_reg_reg(R::V6, R::V2);
    a.jcc_label(C::NotEqual, not_first);
    a.shr_reg_imm8(R::V1, 3);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(R::V2, u64::MAX);
    a.shl_reg_count(R::V2);
    a.and_reg_reg(R::V0, R::V2);
    a.bind_text_label(not_first);
    // Last word: only the bits at or below the slot before E.
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::NotEqual, not_last);
    a.load_ptr_disp32(R::V1, R::V3, d(RUN_E));
    a.sub_reg_imm8(R::V1, 1);
    a.shr_reg_imm8(R::V1, 3);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(R::V2, 63);
    a.sub_reg_reg(R::V2, R::V1);
    a.mov_reg_reg(R::V1, R::V2);
    a.mov_imm64(R::V2, u64::MAX);
    a.shr_reg_count(R::V2);
    a.and_reg_reg(R::V0, R::V2);
    a.bind_text_label(not_last);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, found);
    a.add_reg_imm32(R::V6, 1);
    a.jmp_label(word);
    a.bind_text_label(clean);
}

/// The most current-set entries `purge_entries` reads in one close.
pub(super) const PURGE_LIMIT: i32 = 4096;

/// Drop every current-set entry whose slot lies in [RUN_S, RUN_E): the
/// holders there are dead, so nothing records those slots again. Each is
/// replaced by a tombstone (the epoch tag with slot offset 0, which is in
/// Young page 0 and never an Old slot; `remset::checked_entry` skips it)
/// by a CAS, then its slot bit is cleared. Mutators append concurrently,
/// but only slots of live holders. With an unconsumed previous set, or a
/// current set longer than `PURGE_LIMIT`, nothing is dropped and control
/// goes to `keep`. Clobbers V0, V1, V2, V6, V7, V8, V9, V10, V11.
fn purge_entries<E: PortableAsm>(a: &mut E, g: &HeapGeometry, keep: E::TextLabel) {
    let entry = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_PREV_LEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, keep);
    a.load_ptr_disp32(R::V11, R::V3, d(RT_REMSET_LEN));
    a.cmp_reg_imm32(R::V11, PURGE_LIMIT);
    a.jcc_label(C::Above, keep);
    a.load_ptr_disp32(R::V10, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(R::V10, R::V3);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_REMSET_EPOCH));
    a.shl_reg_imm8(R::V7, ENTRY_OFFSET_BITS);
    a.bind_text_label(entry);
    a.test_reg_reg(R::V11, R::V11);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V0, R::V10, 0);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, ENTRY_OFFSET_BITS);
    a.shl_reg_imm8(R::V2, ENTRY_OFFSET_BITS);
    a.cmp_reg_reg(R::V2, R::V7);
    a.jcc_label(C::NotEqual, next);
    a.mov_reg_reg(R::V6, R::V0);
    a.shl_reg_imm8(R::V6, ENTRY_OFFSET_BITS);
    a.shr_reg_imm8(R::V6, ENTRY_OFFSET_BITS);
    a.load_ptr_disp32(R::V1, R::V3, d(RUN_S));
    a.cmp_reg_reg(R::V6, R::V1);
    a.jcc_label(C::Below, next);
    a.load_ptr_disp32(R::V1, R::V3, d(RUN_E));
    a.cmp_reg_reg(R::V6, R::V1);
    a.jcc_label(C::AboveOrEqual, next);
    a.mov_reg_reg(R::V2, R::V0);
    a.mov_reg_reg(R::V1, R::V7);
    a.atomic_compare_exchange(R::V10, R::V1);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, next);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V6, R::V0);
    forget(a, g, R::V6);
    copy::bump(a, PURGED, R::V0);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V10, 8);
    a.sub_reg_imm8(R::V11, 1);
    a.jmp_label(entry);
    a.bind_text_label(done);
}

/// Close the open run at the page boundary in V8 (the first page that owns
/// a marked header, or the end of the walk). Preserves V8; clobbers the
/// other caller-saved registers.
pub(super) fn close<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let reject = a.create_text_label();
    let clean = a.create_text_label();
    let head_ok = a.create_text_label();
    let tail_ok = a.create_text_label();
    let no_head = a.create_text_label();
    let no_tail = a.create_text_label();
    let entries = a.create_text_label();
    let pages = a.create_text_label();
    let pages_done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(FIRST));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(R::V3, d(FIRST), R::V1);
    a.push_reg(R::V8);
    // S: the header of the dead object the low bound lies in
    // (`neutralize_page`), else the first header at or after the low
    // bound, below the boundary. Such an object's header page holds live
    // objects: the head filler below cuts it at the core.
    let normal = a.create_text_label();
    let have_s = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(DEAD_HEAD));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, normal);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, normal);
    a.load_ptr_disp32(R::V2, R::V3, d(DEAD_END));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, normal);
    a.mov_reg_reg(R::V0, R::V1);
    a.jmp_label(have_s);
    a.bind_text_label(normal);
    a.mov_reg_reg(R::V2, R::V8);
    next_start(a, g);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::AboveOrEqual, reject);
    a.bind_text_label(have_s);
    a.store_ptr_disp32(R::V3, d(RUN_S), R::V0);
    // E: the first header at or after the boundary, else the mark limit.
    // Every header in [S, E) is on a page without a marked header.
    a.mov_reg_reg(R::V0, R::V8);
    a.load_ptr_disp32(R::V2, R::V3, d(MARK_LIMIT));
    next_start(a, g);
    // A listed sparse page ends the run at its start (`sparse_old.rs`).
    let unclamped = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(CLIP));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, unclamped);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, unclamped);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(unclamped);
    // An open promotion window is live up to its end, even where no copy
    // has published a header yet (`old_window.rs`): the run stops at it.
    let unclipped = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(super::old_window::END));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, unclipped);
    a.load_ptr_disp32(R::V2, R::V3, d(RUN_S));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, unclipped);
    a.load_ptr_disp32(R::V1, R::V3, d(super::old_window::BASE));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, unclipped);
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, reject);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(unclipped);
    a.store_ptr_disp32(R::V3, d(RUN_E), R::V0);
    // Dead large RawBytes are extents of their own (`old_reuse::step`,
    // G10): a run is formed only around another object, a dead pointer
    // object or a small one.
    let headers = a.create_text_label();
    let mixed = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_S));
    a.bind_text_label(headers);
    // A dead pointer object made RawBytes is not offered on its own.
    a.load_ptr_disp32(R::V1, R::V3, d(DEAD_HEAD));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::Equal, mixed);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V2, R::V1, PAYLOAD);
    a.cmp_reg_imm32(R::V2, MAX_PAYLOAD as i32 + 1);
    a.jcc_label(C::Below, mixed);
    a.load_ptr_disp32(R::V1, R::V1, DESC);
    a.cmp_reg_imm8(R::V1, super::old_reuse::RAW_BYTES);
    a.jcc_label(C::NotEqual, mixed);
    copy::footprint(a, R::V1, R::V2);
    a.add_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(RUN_E));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, reject);
    next_start(a, g);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, reject);
    a.jmp_label(headers);
    a.bind_text_label(mixed);
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_E));

    // The core [B1, B2) must span at least two pages. B1 in V8, B2 in V9.
    a.load_ptr_disp32(R::V6, R::V3, d(RUN_S));
    a.mov_reg_reg(R::V8, R::V6);
    a.add_reg_imm32(R::V8, PAGE - 1);
    a.and_reg_imm32(R::V8, -PAGE);
    a.mov_reg_reg(R::V1, R::V8);
    a.sub_reg_reg(R::V1, R::V6);
    a.jcc_label(C::Equal, head_ok);
    a.cmp_reg_imm32(R::V1, MIN_FOOTPRINT);
    a.jcc_label(C::AboveOrEqual, head_ok);
    a.add_reg_imm32(R::V8, PAGE);
    a.bind_text_label(head_ok);
    a.mov_reg_reg(R::V9, R::V0);
    a.and_reg_imm32(R::V9, -PAGE);
    a.mov_reg_reg(R::V1, R::V0);
    a.sub_reg_reg(R::V1, R::V9);
    a.jcc_label(C::Equal, tail_ok);
    a.cmp_reg_imm32(R::V1, MIN_FOOTPRINT);
    a.jcc_label(C::AboveOrEqual, tail_ok);
    a.sub_reg_imm32(R::V9, PAGE);
    a.bind_text_label(tail_ok);
    a.mov_reg_reg(R::V1, R::V8);
    a.add_reg_imm32(R::V1, 2 * PAGE);
    a.cmp_reg_reg(R::V9, R::V1);
    a.jcc_label(C::Less, reject);
    a.push_reg(R::V8);
    a.push_reg(R::V9);

    // No slot of either remembered set may lie in [S, E). A slot left by a
    // dead holder is dropped from the current set first (`purge`).
    let purge = a.create_text_label();
    let remembered = a.create_text_label();
    find_remembered(a, g, purge);
    a.jmp_label(clean);
    a.bind_text_label(purge);
    purge_entries(a, g, remembered);
    find_remembered(a, g, remembered);
    a.jmp_label(clean);
    a.bind_text_label(remembered);
    // A remembered slot remains: leave the run to a later mark.
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    copy::bump(a, REJECTED, R::V0);
    a.jmp_label(reject);

    a.bind_text_label(clean);
    // Retire every start in [S, E) before writing the new headers.
    a.load_ptr_disp32(R::V6, R::V3, d(RUN_S));
    a.add_reg_imm32(R::V6, HEADER);
    a.shr_reg_imm8(R::V6, 4);
    a.load_ptr_disp32(R::V9, R::V3, d(RUN_E));
    a.add_reg_imm32(R::V9, HEADER);
    a.shr_reg_imm8(R::V9, 4);
    clear_starts(a, g);
    // Directory entries of the run's pages name only dead headers now.
    a.load_ptr_disp32(R::V6, R::V3, d(RUN_S));
    a.and_reg_imm32(R::V6, -PAGE);
    a.bind_text_label(entries);
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_E));
    a.cmp_reg_reg(R::V6, R::V0);
    a.jcc_label(C::AboveOrEqual, pages);
    // Only pages whose every header lay in the run: the page of E keeps
    // any entry of a header at or after E.
    a.mov_reg_reg(R::V1, R::V6);
    a.add_reg_imm32(R::V1, PAGE);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::Above, pages);
    a.mov_reg_reg(R::V7, R::V6);
    super::old_reuse::directory_entry(a, g, R::V6, R::V7);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V7, 8, R::V0);
    a.add_reg_imm32(R::V6, PAGE);
    a.jmp_label(entries);

    a.bind_text_label(pages);
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    // Head filler [S, B1), core [B1, B2), tail filler [B2, E).
    a.load_ptr_disp32(R::V6, R::V3, d(RUN_S));
    a.cmp_reg_reg(R::V6, R::V8);
    a.jcc_label(C::Equal, no_head);
    a.mov_reg_reg(R::V7, R::V8);
    a.push_reg(R::V8);
    a.push_reg(R::V9);
    filler(a, g);
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    a.bind_text_label(no_head);
    a.load_ptr_disp32(R::V7, R::V3, d(RUN_E));
    a.cmp_reg_reg(R::V9, R::V7);
    a.jcc_label(C::Equal, no_tail);
    a.mov_reg_reg(R::V6, R::V9);
    a.push_reg(R::V8);
    a.push_reg(R::V9);
    filler(a, g);
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    a.bind_text_label(no_tail);
    a.mov_reg_reg(R::V6, R::V8);
    a.mov_reg_reg(R::V7, R::V9);
    a.push_reg(R::V8);
    a.push_reg(R::V9);
    filler(a, g);
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    // Tag the core like a large allocation for `old_reuse::step`.
    a.mov_reg_reg(R::V7, R::V8);
    super::old_reuse::directory_entry(a, g, R::V8, R::V7);
    a.mov_reg_reg(R::V0, R::V8);
    a.add_reg_imm32(R::V0, super::old_reuse::RUN_BIT);
    a.store_ptr_disp32(R::V7, 0, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V7, 8, R::V0);
    a.mov_reg_reg(R::V0, R::V9);
    a.sub_reg_reg(R::V0, R::V8);
    a.add_shared_word(R::V3, d(BYTES), R::V0, R::V1);
    copy::bump(a, FORMED, R::V0);
    let plain = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_S));
    a.load_ptr_disp32(R::V1, R::V3, d(DEAD_HEAD));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, plain);
    copy::bump(a, DEAD_HEADS, R::V0);
    a.bind_text_label(plain);
    // Drop the inbound entries of slots in the core's pages.
    a.bind_text_label(pages_done);
    a.cmp_reg_reg(R::V8, R::V9);
    let advanced = a.create_text_label();
    a.jcc_label(C::AboveOrEqual, advanced);
    a.push_reg(R::V8);
    a.push_reg(R::V9);
    super::old_inbound::retire(a, g);
    charge(a, PAGE_COST, R::V0);
    a.pop_reg(R::V9);
    a.pop_reg(R::V8);
    a.add_reg_imm32(R::V8, PAGE);
    a.jmp_label(pages_done);
    a.bind_text_label(advanced);
    a.bind_text_label(reject);
    a.pop_reg(R::V8);
    a.bind_text_label(done);
}
