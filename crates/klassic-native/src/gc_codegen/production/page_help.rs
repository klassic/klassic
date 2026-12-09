//! The second worker scans whole to-space pages beside the Cheney scan.
//!
//! The relocation scan (`scan.rs`) runs under the collector lock, so the
//! primary worker and a stalled or assisting mutator take turns on one
//! scan. While a Young flip's phase is open, the second worker (the
//! reclaimer, between its other jobs) claims a page of either to-space
//! chain that the primary scan has not reached: under the lock it reads
//! the page's scanned and published frontiers, moves the page's scanned
//! frontier to the published one, and marks itself in flight. Then it
//! scans the objects of that range without the lock, forwarding Young
//! referents through its own copier (`young_help_forward`) and healing
//! each slot by CAS against the word it read, as the primary does.
//!
//! The ranges cannot overlap: the primary reads a page's frontier under
//! the lock and the claim moves it under the lock, and the claim skips the
//! page each chain's cursor stands on, where the primary may resume inside
//! an object. Copies the helper makes land in its own Young page (chain B)
//! or above the Old scan frontier, both of which the primary scans. The
//! primary's pass cannot complete while a claim is in flight, and a pass
//! that saw a claim since its last complete pass rescans (`join`), so the
//! phase only finishes after the helper's copies were scanned. The finish
//! also refuses to close a phase with a claim in flight.
//!
//! Only plain Young flips are helped: a full collection, a sparse Old
//! move or an Old-only phase moves Old referents too, which the helper's
//! Young copier does not handle.
use super::{
    Labels, RT_CB_PAGE, RT_CS_PAGE, RT_HEAP_BASE, RT_NEXT_PAGE, RT_PHASE_OPEN, RT_RO_HI, RT_RY_HI,
    RT_SPACE_BASE, RT_SPACE_END, RT_YOUNG_SCAN_EPOCH, Runtime, d, lea_rt, store_rt_imm,
};
use crate::gc_abi::ObjectHeader;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const INFLIGHT: usize = offset_of!(Runtime, page_help_inflight);
const DIRTY: usize = offset_of!(Runtime, page_help_dirty);
const CURSOR: usize = offset_of!(Runtime, page_help_cursor);
const END: usize = offset_of!(Runtime, page_help_end);
const FIELD: usize = offset_of!(Runtime, page_help_field);
const COUNT: usize = offset_of!(Runtime, page_help_count);
const OLD: usize = offset_of!(Runtime, page_help_old);
pub(super) const PAGES: usize = offset_of!(Runtime, page_help_pages);

/// Jump to `idle` unless a plain Young flip's phase is open.
fn check_phase<E: PortableAsm>(a: &mut E, idle: E::TextLabel) {
    for flag in [RT_PHASE_OPEN, RT_RY_HI] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
    }
    for flag in [
        RT_RO_HI,
        super::sparse_old::LIMIT,
        super::sparse_old::OLD_ONLY,
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, idle);
    }
}

/// `page_help` (V3 = runtime, on the second worker): V0 = 1 when a page
/// range was scanned, 0 when there was nothing to claim.
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let g = &l.geo;
    let idle = a.create_text_label();
    let unlock_idle = a.create_text_label();
    let chain_b = a.create_text_label();
    let a_page = a.create_text_label();
    let b_page = a.create_text_label();
    let found = a.create_text_label();
    a.bind_text_label(w.page_help);
    check_phase(a, idle);
    a.call_label(w.gc_lock);
    check_phase(a, unlock_idle);
    // Chain A top-down, above the primary's page.
    a.load_ptr_disp32(R::V9, R::V3, d(RT_NEXT_PAGE));
    a.bind_text_label(a_page);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, chain_b);
    a.sub_reg_imm8(R::V9, 1);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CS_PAGE));
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::AboveOrEqual, chain_b);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, chain_b);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, found);
    a.jmp_label(a_page);
    // Chain B bottom-up, below the primary's page.
    a.bind_text_label(chain_b);
    super::copy::load_copy_low(a, R::V9);
    a.bind_text_label(b_page);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CB_PAGE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, unlock_idle);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, unlock_idle);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, found);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(b_page);

    // V9 = page, V1 = scanned frontier, V2 = published frontier.
    a.bind_text_label(found);
    a.store_ptr_disp32(R::V3, d(CURSOR), R::V1);
    a.store_ptr_disp32(R::V3, d(END), R::V2);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::top_slot(a, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.or_reg_reg(R::V1, R::V2);
    a.store_ptr_disp32(R::V0, d(g.layout.young_scan_top), R::V1);
    store_rt_imm(a, DIRTY, 1);
    lea_rt(a, R::V1, INFLIGHT);
    a.mov_imm64(R::V0, 1);
    a.atomic_store_release(R::V1, R::V0);
    a.call_label(w.unlock);
    scan_range(a, l, w.young_help_forward);
    lea_rt(a, R::V1, INFLIGHT);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    super::copy::bump(a, PAGES, R::V0);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(unlock_idle);
    a.call_label(w.unlock);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// Scan the Young objects at [CURSOR, END).
fn scan_range<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, fwd: E::TextLabel) {
    let g = &l.geo;
    let object = a.create_text_label();
    let done = a.create_text_label();
    let fields = a.create_text_label();
    let field_loop = a.create_text_label();
    let next_field = a.create_text_label();
    let next_object = a.create_text_label();
    a.bind_text_label(object);
    a.load_ptr_disp32(R::V1, R::V3, d(CURSOR));
    a.load_ptr_disp32(R::V0, R::V3, d(END));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    // Reference-bearing descriptors: 2 and 4 (skip the list's length word).
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr_disp32(R::V3, d(COUNT), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, next_object);
    super::scan::field_address(a, R::V2, R::V7, CURSOR);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.store_ptr_disp32(R::V3, d(OLD), R::V0);
    super::fields::field_offset(a, g, R::V0, R::V1, next_field);
    // Old referents do not move in a plain Young flip.
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, next_field);
    super::fields::forward_field(a, fwd);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    super::scan::field_address(a, R::V2, R::V7, CURSOR);
    super::worker::heal_saved(a, l, OLD, next_field);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(FIELD), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(next_object);
    super::scan::advance(a, CURSOR);
    a.jmp_label(object);
    a.bind_text_label(done);
}

/// In the primary's pass, after the other helpers joined: a pass cannot
/// complete while a claim is in flight (`paused`), and one that saw a
/// claim since its last complete pass rescans (`rescan`).
pub(super) fn join<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    paused: E::TextLabel,
    rescan: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    lea_rt(a, R::V1, INFLIGHT);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, paused);
    a.load_ptr_disp32(R::V0, R::V3, d(DIRTY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    store_rt_imm(a, DIRTY, 0);
    a.jmp_label(rescan);
    a.bind_text_label(done);
}

/// In the finish (V3 = runtime, holding the lock): keep the phase open
/// while a claim is in flight.
pub(super) fn if_inflight<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(INFLIGHT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, target);
}
