//! Same-half Old evacuation of a page bounded by published headers.
//!
//! The previous validated mark supplies admission. The Young relocation
//! also visits inbound Old slots, and uses the normal concurrent copier
//! for selected Old sources. Its closing rendezvous replaces the evacuated
//! page with one filler. Background reclamation prepares it for promotion.
use super::{
    HeapGeometry, Labels, MAX_PAYLOAD, RT_FULL, RT_HEAP_BASE, RT_MARK_ACTIVE, RT_MARK_VALID,
    RT_OLD_BASE, RT_OLD_TOP, RT_RO_HI, RT_RO_LO, RT_YOUNG_FROM_BYTES, Runtime,
    copy::{self, HEADER},
    d, lea_rt, reclaim, starts, store_rt_imm,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, OBJECT_PUBLISHED, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const READY: usize = offset_of!(Runtime, old_candidate_ready);
/// Old bump frontier before opening the phase. Nonzero during sparse moves.
pub(super) const LIMIT: usize = offset_of!(Runtime, old_sparse_limit);
pub(super) const OLD_ONLY: usize = offset_of!(Runtime, old_only_phase);
pub(super) const OLD_ONLY_COLLECTIONS: usize = offset_of!(Runtime, old_only_collections);
pub(super) const RETIRED: usize = offset_of!(Runtime, old_sparse_retired);
pub(super) const FREE: usize = offset_of!(Runtime, old_sparse_free);
pub(super) const CYCLES: usize = offset_of!(Runtime, old_sparse_cycles);
pub(super) const MOVED: usize = offset_of!(Runtime, old_sparse_moved_objects);
pub(super) const REUSES: usize = offset_of!(Runtime, old_sparse_reuses);
pub(super) const PAGE: i32 = HEAP_PAGE_BYTES as i32;
const BYTES: i32 = offset_of!(ObjectHeader, payload_bytes) as i32;
const DESC: i32 = offset_of!(ObjectHeader, descriptor_id) as i32;

/// Both cuts must meet object boundaries, even through dead storage.
/// V8 is the page; returns 1 in V0 if the entire page can be reclaimed.
pub(super) fn recyclable<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let reject = a.create_text_label();
    let accepted = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(FREE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, reject);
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
/// and any concurrent Young promotion. Copying stays lazy.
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
    for flag in [RT_FULL, RT_MARK_ACTIVE, FREE] {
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
    a.load_ptr_disp32(R::V1, R::V3, d(reclaim::OLD_CANDIDATE_LIVE_BYTES));
    a.add_reg_reg(R::V2, R::V1);
    a.cmp_reg_imm32(R::V2, g.old_half as i32);
    a.jcc_label(C::Above, done);
    a.store_ptr_disp32(R::V3, d(LIMIT), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(reclaim::OLD_CANDIDATE_PAGE));
    a.store_ptr_disp32(R::V3, d(RT_RO_LO), R::V0);
    a.add_reg_imm32(R::V0, PAGE);
    a.store_ptr_disp32(R::V3, d(RT_RO_HI), R::V0);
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

/// Convert a heap offset in V1 to the source page's local offset in V6.
/// Branch if the address lies outside the selected page.
pub(super) fn source_offset<E: PortableAsm>(a: &mut E, outside: E::TextLabel) {
    a.load_ptr_disp32(R::V6, R::V3, d(RT_RO_LO));
    a.mov_reg_reg(R::V7, R::V1);
    a.sub_reg_reg(R::V7, R::V6);
    a.cmp_reg_imm32(R::V7, PAGE);
    a.jcc_label(C::AboveOrEqual, outside);
    a.mov_reg_reg(R::V6, R::V7);
}

/// Test the saved mark bit of the page-relative payload offset in V6.
/// Preserves V0 and V1, clobbers V2, V7 and the shift count temporarily.
pub(super) fn require_source<E: PortableAsm>(a: &mut E, absent: E::TextLabel) {
    a.push_reg(R::V1);
    starts::location(a, reclaim::OLD_CANDIDATE_STARTS as u64, R::V6, R::V7, R::V2);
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
    a.cmp_reg_imm32(R::V0, g.young_end as i32);
    a.jcc_label(C::Below, done);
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
/// linear allocation walk while background reclamation zeroes the page.
pub(super) fn retire<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_RO_LO));
    a.store_ptr_disp32(R::V3, d(RETIRED), R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.mov_imm64(R::V0, MAX_PAYLOAD);
    a.store_ptr_disp32(R::V2, BYTES, R::V0);
    a.mov_imm64(R::V0, u64::from(super::old_reuse::RAW_BYTES as u8));
    a.store_ptr_disp32(R::V2, DESC, R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V2, offset_of!(ObjectHeader, mark_record) as i32, R::V0);
    a.store_ptr_disp32(R::V3, d(LIMIT), R::V0);
    a.mov_imm64(R::V0, OBJECT_PUBLISHED);
    a.store_ptr_disp32(R::V2, super::identity::STATE, R::V0);
    super::old_inbound::retire(a, g);
    reclaim::reset_old_candidate(a, true);
    copy::bump(a, CYCLES, R::V0);
    a.bind_text_label(done);
}

/// A prepared page is only offered to RawBytes, which introduces no Old
/// fields below the Cheney cursor. Leave an iterable filler at its front.
/// V2 = requested footprint, V6 = header on success.
pub(super) fn take<E: PortableAsm>(a: &mut E, found: E::TextLabel) {
    let miss = a.create_text_label();
    let exact = a.create_text_label();
    let reused = a.create_text_label();
    a.load_ptr_disp32(R::V6, R::V3, d(FREE));
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, miss);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.load_ptr_disp32(R::V0, R::V7, BYTES);
    a.add_reg_imm32(R::V0, HEADER);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, miss);
    a.jcc_label(C::Equal, exact);
    a.sub_reg_reg(R::V0, R::V2);
    a.cmp_reg_imm32(R::V0, HEADER + 16);
    a.jcc_label(C::Below, miss);
    a.add_reg_reg(R::V6, R::V0);
    a.sub_reg_imm8(R::V0, HEADER as i8);
    a.store_ptr_disp32(R::V7, BYTES, R::V0);
    a.jmp_label(reused);
    a.bind_text_label(exact);
    store_rt_imm(a, FREE, 0);
    a.bind_text_label(reused);
    reclaim::reset_old_candidate(a, true);
    copy::bump(a, REUSES, R::V0);
    a.jmp_label(found);
    a.bind_text_label(miss);
}
