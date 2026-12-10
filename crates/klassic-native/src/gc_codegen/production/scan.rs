//! The resumable Cheney scan of an open relocation phase.
//!
//! Besides the frame cells live at the pause (`roots.rs`) and the previous
//! remembered set (Old fields, `remset.rs`), three
//! regions hold objects that may still contain from-space words:
//! chain A, the to-space pages the mutator TLABs bind bottom-up (pause
//! copies, load-barrier copies and fresh objects); chain B, the workers'
//! private copy pages taken top-down; and the Old objects promoted during
//! this collection, above the Old frontier or, for pointer objects copied
//! into reused runs, on the phase's list (`old_holes.rs`). A pass scans
//! all three; the scan is complete after a pass that scanned nothing.
//! With a worker the mutator keeps adding to chain A and the promoted
//! range while the worker scans: every header is written before the
//! page's `allocated_top`. In Old, the scan waits for
//! a reserved slot's descriptor and the result of any forwarding claim.
use super::{
    HeapGeometry, Labels, RT_BUDGET, RT_CB_OFF, RT_CB_PAGE, RT_CS_COUNT, RT_CS_FIELD, RT_CS_OFF,
    RT_CS_PAGE, RT_CS_RESUME, RT_CS_SKIPS, RT_HEAP_BASE, RT_NEXT_PAGE, RT_OLD_SCAN, RT_OLD_TOP,
    RT_PAGES, RT_PROGRESS, RT_SPACE_BASE, RT_SPACE_END, RT_YOUNG_SCAN_EPOCH,
    copy::{DESCRIPTOR, HEADER, load_copy_low},
    d,
    fields::{field_offset, forward_field, young_field_offset},
};
use crate::gc_abi::{AllocationPage, OBJECT_INITIALIZING, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const FIELDS_PER_BUDGET_UNIT: i32 = 32;
/// The primary's cursor in the promoted Old range when claimers share
/// `RT_OLD_SCAN`.
const OLD_CURSOR: usize = std::mem::offset_of!(super::Runtime, old_scan_cursor);
pub(super) const RESUME_A: u8 = 1;
pub(super) const RESUME_B: u8 = 2;
pub(super) const RESUME_OLD: u8 = 3;
const RESUME_HOLE: u8 = 4;
const RESUME_WINDOW: u8 = 5;

/// `dst = pages + index * 112`.
pub(super) fn page_ptr<E: PortableAsm>(a: &mut E, dst: R, index: R, scratch: R) {
    a.mov_reg_reg(dst, index);
    a.shl_reg_imm8(dst, 7);
    a.mov_reg_reg(scratch, index);
    a.shl_reg_imm8(scratch, 4);
    a.sub_reg_reg(dst, scratch);
    a.load_ptr_disp32(scratch, R::V3, d(RT_PAGES));
    a.add_reg_reg(dst, scratch);
}

/// Convert a page index into the address base for the scan table.
pub(super) fn top_slot<E: PortableAsm>(a: &mut E, index: R) {
    a.shl_reg_imm8(index, 3);
    a.add_reg_reg(index, R::V3);
}

/// Revisit the earlier bound pages too. A TLAB may have appended to any of
/// them since the scan last checked it.
pub(super) fn rewind_chain_a<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.store_ptr_disp32(R::V3, d(RT_CS_PAGE), R::V0);
}

fn rewind_chain_b<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_END));
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_CB_PAGE), R::V0);
}

/// V0 = Young page index. V1 returns its scanned frontier and V2 the
/// published allocation frontier.
pub(super) fn load_frontiers<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let new_page = a.create_text_label();
    let known = a.create_text_label();
    page_ptr(a, R::V8, R::V0, R::V1);
    top_slot(a, R::V0);
    a.load_ptr_disp32(R::V1, R::V0, d(g.layout.young_scan_top));
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 32);
    a.shl_reg_imm8(R::V0, 32);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, new_page);
    a.sub_reg_reg(R::V1, R::V0);
    a.jmp_label(known);
    a.bind_text_label(new_page);
    a.load_ptr_disp32(R::V1, R::V8, d(offset_of!(AllocationPage, start)));
    a.bind_text_label(known);
    a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_load_acquire(R::V2, R::V8);
}

fn store_frontier<E: PortableAsm>(a: &mut E, g: &HeapGeometry, page: usize, cursor: usize) {
    a.load_ptr_disp32(R::V0, R::V3, d(page));
    top_slot(a, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(cursor));
    a.load_ptr_disp32(R::V2, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.or_reg_reg(R::V1, R::V2);
    a.store_ptr_disp32(R::V0, d(g.layout.young_scan_top), R::V1);
}

/// Move Young page `page`'s scanned frontier from `from` to `to` by CAS,
/// or jump to `lost` when another scanner moved it first. A frontier of
/// an earlier epoch reads as the page start (`load_frontiers`), so it is
/// replaced whatever it holds. `page`, `from` and `to` are V1, V2 or V9
/// and survive; clobbers V0 and V6-V8.
pub(super) fn claim_frontier<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    page: R,
    from: R,
    to: R,
    lost: E::TextLabel,
) {
    let swap = a.create_text_label();
    a.mov_reg_reg(R::V7, page);
    top_slot(a, R::V7);
    a.add_reg_imm32(R::V7, d(g.layout.young_scan_top));
    a.atomic_load_acquire(R::V8, R::V7);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.mov_reg_reg(R::V0, R::V8);
    a.shr_reg_imm8(R::V0, 32);
    a.shl_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, swap);
    a.mov_reg_reg(R::V0, R::V6);
    a.or_reg_reg(R::V0, from);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::NotEqual, lost);
    a.bind_text_label(swap);
    a.or_reg_reg(R::V6, to);
    a.mov_reg_reg(R::V0, R::V8);
    a.atomic_compare_exchange(R::V7, R::V6);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::NotEqual, lost);
}

/// With claimers (`page_help.rs`): V1 = the object's offset, which the
/// chain's cursor `page` stands on. Claim the object by moving the page's
/// frontier past it before scanning it, or go back to `lost`. Clobbers
/// V0, V2 and V6-V9.
fn claim_object<E: PortableAsm>(a: &mut E, g: &HeapGeometry, page: usize, lost: E::TextLabel) {
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V1);
    a.load_ptr_disp32(R::V8, R::V8, d(offset_of!(ObjectHeader, payload_bytes)));
    super::copy::footprint(a, R::V2, R::V8);
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V9, R::V3, d(page));
    claim_frontier(a, g, R::V9, R::V1, R::V2, lost);
}

/// Jump to `paused` when the scan budget is spent. Clobbers V9.
fn has_budget<E: PortableAsm>(a: &mut E, paused: E::TextLabel) {
    a.load_ptr_disp32(R::V9, R::V3, d(RT_BUDGET));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, paused);
}

/// Take one unit from the scan budget, or jump to `paused`. Records that
/// this pass made progress. Clobbers V9.
pub(super) fn spend<E: PortableAsm>(a: &mut E, paused: E::TextLabel) {
    a.load_ptr_disp32(R::V9, R::V3, d(RT_BUDGET));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, paused);
    a.sub_reg_imm8(R::V9, 1);
    a.store_ptr_disp32(R::V3, d(RT_BUDGET), R::V9);
    a.mov_imm64(R::V9, 1);
    a.store_ptr_disp32(R::V3, d(RT_PROGRESS), R::V9);
}

/// Fully scanned pages one budget unit covers when a pass steps over them.
const PAGES_PER_BUDGET_UNIT: i32 = 32;

/// Step over a fully scanned page: charge one budget unit for every
/// `PAGES_PER_BUDGET_UNIT` pages, without recording progress. A pass that
/// copies something rewinds both chains, so without this charge a budgeted
/// closing pass could walk every to-space page once per object it copies:
/// O(budget x pages). With it, page steps are at most
/// `PAGES_PER_BUDGET_UNIT` times the budget. A pass that finds nothing
/// costs at most 2 x 1024 / 32 = 64 units (a Young semispace has at most
/// 1024 pages), well inside the closing budget, so the closing pass still
/// completes. Clobbers V9.
fn charge_skip<E: PortableAsm>(a: &mut E, paused: E::TextLabel) {
    let free = a.create_text_label();
    a.load_ptr_disp32(R::V9, R::V3, d(RT_CS_SKIPS));
    a.add_reg_imm32(R::V9, 1);
    a.store_ptr_disp32(R::V3, d(RT_CS_SKIPS), R::V9);
    a.and_reg_imm32(R::V9, PAGES_PER_BUDGET_UNIT - 1);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::NotEqual, free);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_BUDGET));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, paused);
    a.sub_reg_imm8(R::V9, 1);
    a.store_ptr_disp32(R::V3, d(RT_BUDGET), R::V9);
    a.bind_text_label(free);
}

/// Charge one unit for each block after the first. The object's initial
/// charge covers its first block. V7 is the current field index.
pub(super) fn spend_field_block<E: PortableAsm>(a: &mut E, paused: E::TextLabel) {
    let trace = a.create_text_label();
    a.cmp_reg_imm32(R::V7, FIELDS_PER_BUDGET_UNIT);
    a.jcc_label(C::Below, trace);
    a.mov_reg_reg(R::V8, R::V7);
    a.and_reg_imm32(R::V8, FIELDS_PER_BUDGET_UNIT - 1);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::NotEqual, trace);
    spend(a, paused);
    a.bind_text_label(trace);
}

/// Point the chain-A cursor at the first to-space page and the chain-B
/// cursor at the last one.
pub(super) fn emit_cheney_init<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    super::store_rt_imm(a, RT_CS_RESUME, 0);
    super::old_holes::reset(a);
    // Old-only work revisits still-bound Young pages. Invalidate old
    // frontiers by advancing one epoch rather than clearing them stopped.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.mov_imm64(R::V1, 1 << 32);
    a.add_reg_reg(R::V0, R::V1);
    // At the wrap every frontier is cleared instead (`epoch_wrap.rs`).
    super::epoch_wrap::scan_epoch(a, g);
    a.store_ptr_disp32(R::V3, d(RT_YOUNG_SCAN_EPOCH), R::V0);
    rewind_chain_a(a);
    rewind_chain_b(a);
}

pub(super) fn emit_cheneys<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let concurrent = l.worker.is_some();
    emit_cheney(a, l, l.cheney, l.forward, concurrent);
    if let Some(w) = &l.worker {
        emit_cheney(a, l, w.wcheney, w.wforward, concurrent);
    }
}

/// `cheney` (V3 = runtime): V0 = 1 when the scan is complete, 0 when the
/// budget ran out or a concurrent promotion has not published its
/// descriptor. A later quantum can resume inside the same object. The
/// scan runs under the collector lock and never yields the CPU there: at
/// an unpublished promotion, or at a field whose referent's promotion
/// stripe another copier holds (`copy::if_promotion_busy`), it ends the
/// quantum, so the lock is released for the copier, and a caller that
/// made no progress relaxes after its unlock (`worker.rs`).
fn emit_cheney<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    entry: E::TextLabel,
    fwd: E::TextLabel,
    concurrent: bool,
) {
    let g = &l.geo;
    let pass = a.create_text_label();
    let paused = a.create_text_label();
    let revisit = a.create_text_label();
    let a_fields = a.create_text_label();
    let b_fields = a.create_text_label();
    let old_field = a.create_text_label();
    let hole_field = a.create_text_label();
    let window_field = a.create_text_label();
    let roots = a.create_text_label();
    a.bind_text_label(entry);
    a.bind_text_label(pass);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_PROGRESS), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CS_RESUME));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, roots);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(R::V3, d(RT_CS_RESUME), R::V1);
    // A resumed pass does not rewind chain A, so it must not complete the
    // scan on its own: count it as progress and let a full pass follow.
    a.mov_imm64(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_PROGRESS), R::V1);
    for (kind, fields) in [
        (RESUME_A, a_fields),
        (RESUME_B, b_fields),
        (RESUME_OLD, old_field),
        (RESUME_HOLE, hole_field),
        (RESUME_WINDOW, window_field),
    ] {
        a.cmp_reg_imm8(R::V0, kind as i8);
        a.jcc_label(C::Equal, fields);
    }
    a.bind_text_label(roots);

    // Frame cells live at the pause.
    super::roots::scan_cells(a, l, fwd, paused);
    super::mark::remap_pending(a, l, &super::lane::OLD, fwd, paused);

    // Old fields remembered as pointing into Young.
    super::remset::scan_entries(a, l, fwd, paused);
    super::old_inbound::scan(a, l, fwd, paused);

    // Chain A: pages [cs_page, next_page) bottom-up.
    let a_page = a.create_text_label();
    let a_in = a.create_text_label();
    let a_scanned = a.create_text_label();
    let a_done = a.create_text_label();
    a.bind_text_label(a_page);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CS_PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_NEXT_PAGE));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, a_done);
    load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, a_in);
    // Keep this page's frontier even when an earlier TLAB can still grow.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CS_PAGE));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_CS_PAGE), R::V0);
    charge_skip(a, paused);
    a.jmp_label(a_page);
    a.bind_text_label(a_in);
    a.store_ptr_disp32(R::V3, d(RT_CS_OFF), R::V1);
    if concurrent {
        // Claim before charging: a claim another scanner won costs no
        // budget and records no progress, so it adds no pass.
        has_budget(a, paused);
        claim_object(a, g, RT_CS_PAGE, a_page);
    }
    spend(a, paused);
    scan_young_object(
        a,
        l,
        fwd,
        RT_CS_OFF,
        a_scanned,
        (RESUME_A, a_fields),
        paused,
    );
    a.bind_text_label(a_scanned);
    if !concurrent {
        store_frontier(a, g, RT_CS_PAGE, RT_CS_OFF);
    }
    a.jmp_label(a_page);
    a.bind_text_label(a_done);
    rewind_chain_a(a);

    // Chain B: the workers' pages [copy_low, space_end) top-down. A
    // page can still grow when another owner reserves a lower one.
    let b_page = a.create_text_label();
    let b_in = a.create_text_label();
    let b_scanned = a.create_text_label();
    let b_done = a.create_text_label();
    a.bind_text_label(b_page);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CB_PAGE));
    load_copy_low(a, R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, b_done);
    load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, b_in);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CB_PAGE));
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_CB_PAGE), R::V0);
    charge_skip(a, paused);
    a.jmp_label(b_page);
    a.bind_text_label(b_in);
    a.store_ptr_disp32(R::V3, d(RT_CB_OFF), R::V1);
    if concurrent {
        // Claim before charging: a claim another scanner won costs no
        // budget and records no progress, so it adds no pass.
        has_budget(a, paused);
        claim_object(a, g, RT_CB_PAGE, b_page);
    }
    spend(a, paused);
    scan_young_object(
        a,
        l,
        fwd,
        RT_CB_OFF,
        b_scanned,
        (RESUME_B, b_fields),
        paused,
    );
    a.bind_text_label(b_scanned);
    if !concurrent {
        store_frontier(a, g, RT_CB_PAGE, RT_CB_OFF);
    }
    a.jmp_label(b_page);
    a.bind_text_label(b_done);

    // Objects promoted during this collection.
    let old_object = a.create_text_label();
    let old_done = a.create_text_label();
    let old_next_object = a.create_text_label();
    a.bind_text_label(old_object);
    super::lea_rt(a, R::V0, RT_OLD_SCAN);
    a.atomic_load_acquire(R::V0, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_TOP));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, old_done);
    // The scan starts at the Old frontier of the opening rendezvous, above
    // every page of a sparse relocation set (`reloc_set.rs`). With
    // claimers the frontier is shared: the primary claims the object at
    // it by CAS and scans it through its own cursor (`OLD_CURSOR`).
    if concurrent {
        a.store_ptr_disp32(R::V3, d(OLD_CURSOR), R::V0);
    }
    let old = OldScan {
        cursor: if concurrent { OLD_CURSOR } else { RT_OLD_SCAN },
        claim: concurrent.then_some((RT_OLD_SCAN, old_object)),
        resume: (RESUME_OLD, old_field),
        next_object: old_next_object,
    };
    scan_old_object(a, l, fwd, concurrent, &old, paused);
    a.bind_text_label(old_next_object);
    if !concurrent {
        advance(a, RT_OLD_SCAN);
    }
    a.jmp_label(old_object);
    a.bind_text_label(old_done);

    // Objects promoted into the phase's window below the frontier.
    let window_object = a.create_text_label();
    let window_done = a.create_text_label();
    let window_next_object = a.create_text_label();
    a.bind_text_label(window_object);
    a.load_ptr_disp32(R::V0, R::V3, d(super::old_window::SCAN));
    super::lea_rt(a, R::V1, super::old_window::TOP);
    a.atomic_load_acquire(R::V1, R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, window_done);
    let window = OldScan {
        cursor: super::old_window::SCAN,
        claim: None,
        resume: (RESUME_WINDOW, window_field),
        next_object: window_next_object,
    };
    scan_old_object(a, l, fwd, concurrent, &window, paused);
    a.bind_text_label(window_next_object);
    advance(a, super::old_window::SCAN);
    a.jmp_label(window_object);
    a.bind_text_label(window_done);

    // Pointer objects copied into reused runs below the frontier.
    let hole_object = a.create_text_label();
    let hole_done = a.create_text_label();
    let hole_next_object = a.create_text_label();
    a.bind_text_label(hole_object);
    super::old_holes::next(a, hole_done);
    let hole = OldScan {
        cursor: super::old_holes::CURSOR,
        claim: None,
        resume: (RESUME_HOLE, hole_field),
        next_object: hole_next_object,
    };
    scan_old_object(a, l, fwd, concurrent, &hole, paused);
    a.bind_text_label(hole_next_object);
    super::old_holes::advance(a);
    a.jmp_label(hole_object);
    a.bind_text_label(hole_done);
    super::old_inbound::join_helper(a, l, paused, old_object);
    super::remset::join_helper(a, l, paused, revisit);
    super::page_help::join(a, l, paused, revisit);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PROGRESS));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, revisit);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(revisit);
    rewind_chain_b(a);
    a.jmp_label(pass);
    a.bind_text_label(paused);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// An Old object the Cheney pass scans: its header offset is in `[cursor]`.
struct OldScan<T> {
    cursor: usize,
    /// The shared frontier to move past the object by CAS before scanning
    /// it, and where to go when another scanner moved it first.
    claim: Option<(usize, T)>,
    /// Resume kind and the label of the field loop it resumes.
    resume: (u8, T),
    next_object: T,
}

/// Scan the fields of the Old object at `[cursor]`, then jump to
/// `next_object`. Young referents are forwarded and the healed slots
/// remembered; Old referents are recorded for the inbound rows.
fn scan_old_object<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    concurrent: bool,
    s: &OldScan<E::TextLabel>,
    paused: E::TextLabel,
) {
    let g = &l.geo;
    let (kind, field_loop) = s.resume;
    let fields = a.create_text_label();
    let next_field = a.create_text_label();
    let field_paused = a.create_text_label();
    if concurrent {
        let ready = a.create_text_label();
        let pending = a.create_text_label();
        let check = a.create_text_label();
        a.bind_text_label(check);
        // A reservation is not traversable until its descriptor exists
        // and an attempted promotion has resolved its forwarding race.
        a.load_ptr_disp32(R::V0, R::V3, d(s.cursor));
        a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V2, R::V0);
        a.add_reg_imm32(R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
        a.atomic_load_acquire(R::V1, R::V2);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, pending);
        a.add_reg_imm32(
            R::V2,
            d(offset_of!(ObjectHeader, state)) - d(offset_of!(ObjectHeader, descriptor_id)),
        );
        a.atomic_load_acquire(R::V1, R::V2);
        a.and_reg_imm32(R::V1, OBJECT_INITIALIZING as i32);
        a.jcc_label(C::Equal, ready);
        a.bind_text_label(pending);
        // A closed buffer tail can go back to the shared frontier
        // (`old_lab::close`): nothing will be written at a cursor that
        // reached it, so read the frontier again instead of waiting.
        if let Some((_, frontier_moved)) = s.claim {
            a.load_ptr_disp32(R::V0, R::V3, d(s.cursor));
            a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_TOP));
            a.cmp_reg_reg(R::V0, R::V1);
            a.jcc_label(C::AboveOrEqual, frontier_moved);
        }
        // A worker's Old buffer tail: close it and look again (`old_lab.rs`).
        super::old_lab::waiting_at(a, l, s.cursor, check);
        a.jmp_label(paused);
        a.bind_text_label(ready);
    }
    if let Some((frontier, lost)) = s.claim {
        has_budget(a, paused);
        a.load_ptr_disp32(R::V1, R::V3, d(s.cursor));
        a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V2, R::V1);
        a.load_ptr_disp32(R::V2, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
        super::copy::footprint(a, R::V6, R::V2);
        a.add_reg_reg(R::V6, R::V1);
        a.mov_reg_reg(R::V0, R::V1);
        super::lea_rt(a, R::V1, frontier);
        a.mov_reg_reg(R::V2, R::V0);
        a.atomic_compare_exchange(R::V1, R::V6);
        a.cmp_reg_reg(R::V0, R::V2);
        a.jcc_label(C::NotEqual, lost);
    }
    spend(a, paused);
    a.load_ptr_disp32(R::V0, R::V3, d(s.cursor));
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr_disp32(R::V3, d(RT_CS_COUNT), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, s.next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(RT_CS_FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(RT_CS_COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, s.next_object);
    spend_field_block(a, field_paused);
    field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    super::worker::remember_read(a, l);
    field_offset(a, g, R::V0, R::V1, next_field);
    let lost = a.create_text_label();
    super::copy::if_promotion_busy(a, l, field_paused);
    forward_field(a, fwd);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    field_address(a, R::V2, R::V7, s.cursor);
    super::worker::heal(a, l, lost);
    a.shr_reg_imm8(R::V1, 16);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    let old_target = a.create_text_label();
    a.jcc_label(C::AboveOrEqual, old_target);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.jmp_label(next_field);
    a.bind_text_label(old_target);
    a.call_label(l.record_old_edge);
    a.jmp_label(next_field);
    // The mutator changed the field since the read. A store registers the
    // field itself, but the load barrier's heal does not: remember the
    // field here if it holds a Young address now.
    a.bind_text_label(lost);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    young_field_offset(a, g, R::V0, R::V1, next_field);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(RT_CS_FIELD), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(field_paused);
    super::store_rt_imm(a, RT_CS_RESUME, u64::from(kind));
    a.jmp_label(paused);
}

/// Scan the Young object at heap offset `[cursor]`. Old-only relocation
/// also sees dead Young holders, so use the same checks as inbound Old
/// scanning for those edges. Advance the cursor and jump to `back`.
fn scan_young_object<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    cursor: usize,
    back: E::TextLabel,
    resume: (u8, E::TextLabel),
    paused: E::TextLabel,
) {
    let g = &l.geo;
    let fields = a.create_text_label();
    let (kind, field_loop) = resume;
    let forward = a.create_text_label();
    let next_field = a.create_text_label();
    let next_object = a.create_text_label();
    let field_paused = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(cursor));
    // Reference-bearing descriptors: 2 and 4 (skip the list's length word).
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr_disp32(R::V3, d(RT_CS_COUNT), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(RT_CS_FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(RT_CS_COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, next_object);
    spend_field_block(a, field_paused);
    field_address(a, R::V2, R::V7, cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    super::worker::remember_read(a, l);
    field_offset(a, g, R::V0, R::V1, next_field);
    let young_flip = a.create_text_label();
    a.load_ptr_disp32(R::V6, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, young_flip);
    super::old_inbound::repair(a, l, fwd, next_field);
    a.bind_text_label(young_flip);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::Below, forward);
    // Old referents move in a full collection or a sparse move.
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_RO_HI));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, forward);
    a.load_ptr_disp32(R::V1, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, next_field);
    a.bind_text_label(forward);
    super::copy::if_promotion_busy(a, l, field_paused);
    forward_field(a, fwd);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    field_address(a, R::V2, R::V7, cursor);
    super::worker::heal(a, l, next_field);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_CS_FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(RT_CS_FIELD), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(next_object);
    advance(a, cursor);
    a.jmp_label(back);
    a.bind_text_label(field_paused);
    super::store_rt_imm(a, RT_CS_RESUME, u64::from(kind));
    a.jmp_label(paused);
}

/// `[cursor] += header + max(16, round_up(payload, 16))`.
pub(super) fn advance<E: PortableAsm>(a: &mut E, cursor: usize) {
    let sized = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(cursor));
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.add_reg_imm32(R::V0, 15);
    a.and_reg_imm32(R::V0, -16);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V0, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V0, HEADER);
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(cursor), R::V1);
}

/// `dst = heap_base + [cursor] + header + index * 8` (clobbers `index`).
pub(super) fn field_address<E: PortableAsm>(a: &mut E, dst: R, index: R, cursor: usize) {
    a.load_ptr_disp32(dst, R::V3, d(RT_HEAP_BASE));
    a.shl_reg_imm8(index, 3);
    a.add_reg_reg(dst, index);
    a.load_ptr_disp32(index, R::V3, d(cursor));
    a.add_reg_reg(dst, index);
    a.add_reg_imm32(dst, HEADER);
}

const _: () = assert!(DESCRIPTOR < 0);
