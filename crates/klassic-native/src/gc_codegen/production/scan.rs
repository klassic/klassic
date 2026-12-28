//! The resumable Cheney scan of an open relocation phase.
//!
//! Besides the frame cells live at the pause (`roots.rs`) and the previous
//! remembered set (Old fields, `remset.rs`), three
//! regions hold objects that may still contain from-space words:
//! chain A, the to-space pages the mutator TLABs bind bottom-up
//! (load-barrier copies and fresh objects); chain B, the workers'
//! private copy pages taken top-down; and the Old objects promoted during
//! this collection, above the Old frontier or, for pointer objects copied
//! into reused runs, on the phase's list (`old_holes.rs`). A pass scans
//! all three; the scan is complete after a pass that scanned nothing.
//! A fresh object needs no scan: what a mutator stores there went through a
//! load barrier. So a page of chain A counts only once a mutator has copied an
//! object into it (`note_mutator_copy`), and what a program allocates while a
//! collection runs is no work for the collection.
//! With a worker the mutator keeps adding to chain A and the promoted
//! range while the worker scans: every header is written before the
//! page's `allocated_top`. In Old, the scan waits for
//! a reserved slot's descriptor and the result of any forwarding claim.
use super::header::ObjectHeader;
use super::{
    HeapGeometry, Labels, RT_BUDGET, RT_CB_OFF, RT_CB_PAGE, RT_CS_COUNT, RT_CS_FIELD, RT_CS_OFF,
    RT_CS_PAGE, RT_CS_RESUME, RT_HEAP_BASE, RT_NEXT_PAGE, RT_OLD_SCAN, RT_OLD_TOP, RT_PROGRESS,
    RT_SPACE_BASE, RT_SPACE_END, RT_YOUNG_SCAN_EPOCH, RT_YOUNG_SLOTS,
    copy::{DESCRIPTOR, HEADER, load_copy_low},
    d,
    fields::{field_offset, forward_field, young_field_offset},
};
use crate::gc_abi::{AllocationPage, OBJECT_INITIALIZING};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const COPY_PAGES: usize = offset_of!(super::Runtime, copy_pages);
const SEEN_A: usize = offset_of!(super::Runtime, seen_a);
const SEEN_B: usize = offset_of!(super::Runtime, seen_b);
const FIELDS_PER_BUDGET_UNIT: i32 = 32;
pub(super) const RESUME_A: u8 = 1;
pub(super) const RESUME_B: u8 = 2;
pub(super) const RESUME_OLD: u8 = 3;
const RESUME_HOLE: u8 = 4;
const RESUME_WINDOW: u8 = 5;
const RESUME_OLD_INBOUND: u8 = 6;

/// Resolve a Young allocation slot to its physical page descriptor.
pub(super) fn page_ptr<E: PortableAsm>(a: &mut E, dst: R, index: R, scratch: R) {
    a.mov_reg_reg(dst, index);
    a.shl_reg_imm8(dst, 3);
    a.load_ptr(scratch, R::V3, d(RT_YOUNG_SLOTS));
    a.add_reg_reg(dst, scratch);
    a.load_ptr(dst, dst, 0);
}

/// The first table entry describes the page after the heap's guard page.
fn page_metadata<E: PortableAsm>(a: &mut E, g: &HeapGeometry, offset: R, dst: R) {
    a.mov_reg_reg(dst, offset);
    a.shr_reg_imm8(dst, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.sub_reg_imm8(dst, 1);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.load_ptr(dst, dst, d(g.layout.page_generations as usize));
}

/// Load the generation of a validated heap offset.
pub(super) fn page_generation<E: PortableAsm>(a: &mut E, g: &HeapGeometry, offset: R, dst: R) {
    page_metadata(a, g, offset, dst);
    a.and_reg_imm32(dst, 1);
}

/// Load the mark bitmap epoch domain of a validated heap offset.
pub(super) fn page_mark_domain<E: PortableAsm>(a: &mut E, g: &HeapGeometry, offset: R, dst: R) {
    page_metadata(a, g, offset, dst);
    a.shr_reg_imm8(dst, 1);
}

/// Branch when the validated heap offset is outside the active Young
/// source set. The page bind publishes its epoch before its first object.
pub(super) fn young_from_member<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    off: R,
    page: R,
    epoch: R,
    outside: E::TextLabel,
) {
    a.load_ptr(epoch, R::V3, d(super::RT_YOUNG_FROM_EPOCH));
    a.test_reg_reg(epoch, epoch);
    a.jcc_label(C::Equal, outside);
    a.mov_reg_reg(page, off);
    a.shr_reg_imm8(page, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.sub_reg_imm8(page, 1);
    a.shl_reg_imm8(page, 3);
    a.add_reg_reg(page, R::V3);
    a.add_reg_imm32(page, g.layout.young_page_epochs as i32);
    a.atomic_load_acquire(page, page);
    a.cmp_reg_reg(page, epoch);
    a.jcc_label(C::NotEqual, outside);
}

/// Branch when the offset belongs to the Old half evacuated by Full.
pub(super) fn branch_if_full_old_source<E: PortableAsm>(
    a: &mut E,
    off: R,
    scratch: R,
    moving: E::TextLabel,
) {
    let outside = a.create_text_label();
    a.load_ptr(scratch, R::V3, d(super::RT_RO_LO));
    a.cmp_reg_reg(off, scratch);
    a.jcc_label(C::Below, outside);
    a.load_ptr(scratch, R::V3, d(super::RT_RO_HI));
    a.cmp_reg_reg(off, scratch);
    a.jcc_label(C::Below, moving);
    a.bind_text_label(outside);
}

/// Runtime-relative base for per-physical-page words. May overwrite page.
pub(super) fn physical_page_word<E: PortableAsm>(a: &mut E, page: R, dst: R) {
    a.load_ptr(dst, page, d(offset_of!(AllocationPage, start)));
    a.shr_reg_imm8(dst, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.sub_reg_imm8(dst, 1);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
}

/// Revisit the earlier bound pages too. A TLAB may have appended to any of
/// them since the scan last checked it.
pub(super) fn rewind_chain_a<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_BASE));
    a.store_ptr(R::V3, d(RT_CS_PAGE), R::V0);
}

fn rewind_chain_b<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_END));
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr(R::V3, d(RT_CB_PAGE), R::V0);
}

/// In a mutator, between the reservation of a copy in its TLAB page and the
/// store that publishes the page's top past it: the page has something to scan
/// in this phase. Clobbers V1, V2 and V6.
pub(super) fn note_mutator_copy<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let known = a.create_text_label();
    super::threads::TLAB_PAGE.load(a, R::V1);
    physical_page_word(a, R::V1, R::V1);
    a.load_ptr(R::V2, R::V1, d(g.layout.young_copies));
    a.load_ptr(R::V6, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.cmp_reg_reg(R::V2, R::V6);
    a.jcc_label(C::Equal, known);
    a.store_ptr(R::V1, d(g.layout.young_copies), R::V6);
    a.mov_imm64(R::V6, 1);
    a.add_shared_word(R::V3, d(COPY_PAGES), R::V6, R::V2);
    a.bind_text_label(known);
}

/// V0 = pages of both copy chains that may still have something to scan.
/// Clobbers V1 and V2.
pub(super) fn backlog_pages<E: PortableAsm>(a: &mut E) {
    let copies = a.create_text_label();
    let chain_b = a.create_text_label();
    let seen = a.create_text_label();
    // Chain A above what the last pass saw, but no more than have copies.
    // A full collection counts fresh pages too: they take the room of its
    // survivors, so allocation has to help.
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(SEEN_A));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr(R::V1, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, copies);
    a.load_ptr(R::V1, R::V3, d(COPY_PAGES));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Less, copies);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(copies);
    // Chain B grows downwards; its cursor returns to the top for each pass.
    a.load_ptr(R::V1, R::V3, d(RT_CB_PAGE));
    a.add_reg_imm32(R::V1, 1);
    a.load_ptr(R::V2, R::V3, d(SEEN_B));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, seen);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(seen);
    load_copy_low(a, R::V2);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, chain_b);
    a.add_reg_reg(R::V0, R::V1);
    a.sub_reg_reg(R::V0, R::V2);
    a.bind_text_label(chain_b);
}

/// The two chains: the mutators' pages and the workers'.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Chain {
    A,
    B,
}

/// V0 = Young page index. V1 returns its scanned frontier and V2 the
/// published allocation frontier; they are the same for a page of chain A
/// without copies.
pub(super) fn load_frontiers<E: PortableAsm>(a: &mut E, g: &HeapGeometry, chain: Chain) {
    let new_page = a.create_text_label();
    let known = a.create_text_label();
    page_ptr(a, R::V8, R::V0, R::V1);
    physical_page_word(a, R::V8, R::V0);
    a.load_ptr(R::V1, R::V0, d(g.layout.young_scan_top));
    a.mov_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 32);
    a.shl_reg_imm8(R::V0, 32);
    a.load_ptr(R::V2, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, new_page);
    a.sub_reg_reg(R::V1, R::V0);
    a.jmp_label(known);
    a.bind_text_label(new_page);
    a.load_ptr(R::V1, R::V8, d(offset_of!(AllocationPage, start)));
    a.bind_text_label(known);
    if chain == Chain::B {
        a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
        a.atomic_load_acquire(R::V2, R::V8);
        return;
    }
    let scan = a.create_text_label();
    a.mov_reg_reg(R::V0, R::V8);
    a.add_reg_imm32(R::V0, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_load_acquire(R::V2, R::V0);
    // Read after the top: a copy below it has marked the page before.
    physical_page_word(a, R::V8, R::V0);
    a.load_ptr(R::V8, R::V0, d(g.layout.young_copies));
    a.load_ptr(R::V0, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.cmp_reg_reg(R::V8, R::V0);
    a.jcc_label(C::Equal, scan);
    // An Old-only phase leaves Young in place: its pages hold objects from
    // before the phase.
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, scan);
    a.mov_reg_reg(R::V1, R::V2);
    a.bind_text_label(scan);
}

fn store_frontier<E: PortableAsm>(a: &mut E, g: &HeapGeometry, page: usize, cursor: usize) {
    a.load_ptr(R::V0, R::V3, d(page));
    page_ptr(a, R::V0, R::V0, R::V1);
    physical_page_word(a, R::V0, R::V0);
    a.load_ptr(R::V1, R::V3, d(cursor));
    a.load_ptr(R::V2, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.or_reg_reg(R::V1, R::V2);
    a.store_ptr(R::V0, d(g.layout.young_scan_top), R::V1);
}

/// Take one unit from the scan budget, or jump to `paused`. Records that
/// this pass made progress. Clobbers V9.
pub(super) fn spend<E: PortableAsm>(a: &mut E, paused: E::TextLabel) {
    a.load_ptr(R::V9, R::V3, d(RT_BUDGET));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, paused);
    a.sub_reg_imm8(R::V9, 1);
    a.store_ptr(R::V3, d(RT_BUDGET), R::V9);
    a.mov_imm64(R::V9, 1);
    a.store_ptr(R::V3, d(RT_PROGRESS), R::V9);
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
pub(super) fn emit_cheney_init<E: PortableAsm>(a: &mut E) {
    super::store_rt_imm(a, RT_CS_RESUME, 0);
    super::old_holes::reset(a);
    // Old-only work revisits still-bound Young pages. Invalidate old
    // frontiers by advancing one epoch rather than clearing them stopped.
    a.load_ptr(R::V0, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.mov_imm64(R::V1, 1 << 32);
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(RT_YOUNG_SCAN_EPOCH), R::V0);
    super::store_rt_imm(a, COPY_PAGES, 0);
    rewind_chain_a(a);
    a.store_ptr(R::V3, d(SEEN_A), R::V0);
    rewind_chain_b(a);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(SEEN_B), R::V0);
}

pub(super) fn emit_cheneys<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let relax = l.worker.as_ref().map(|worker| worker.hooks.relax);
    emit_cheney(a, l, l.cheney, l.forward, relax);
    if let Some(w) = &l.worker {
        emit_cheney(a, l, w.wcheney, w.wforward, relax);
    }
}

/// `cheney` (V3 = runtime): V0 = 1 when the scan is complete, 0 when the
/// budget ran out or a concurrent promotion has not published its
/// descriptor. A later quantum can resume inside the same object.
fn emit_cheney<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    entry: E::TextLabel,
    fwd: E::TextLabel,
    relax: Option<E::TextLabel>,
) {
    let g = &l.geo;
    let pass = a.create_text_label();
    let paused = a.create_text_label();
    let revisit = a.create_text_label();
    let a_fields = a.create_text_label();
    let b_fields = a.create_text_label();
    let old_field = a.create_text_label();
    let inbound_field = a.create_text_label();
    let hole_field = a.create_text_label();
    let window_field = a.create_text_label();
    let roots = a.create_text_label();
    a.bind_text_label(entry);
    a.bind_text_label(pass);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(RT_PROGRESS), R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_CS_RESUME));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, roots);
    a.mov_imm64(R::V1, 0);
    a.store_ptr(R::V3, d(RT_CS_RESUME), R::V1);
    for (kind, fields) in [
        (RESUME_A, a_fields),
        (RESUME_B, b_fields),
        (RESUME_OLD, old_field),
        (RESUME_HOLE, hole_field),
        (RESUME_WINDOW, window_field),
        (RESUME_OLD_INBOUND, inbound_field),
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

    if l.worker.is_some() {
        let inbound_page = a.create_text_label();
        let inbound_done = a.create_text_label();
        let stable = a.create_text_label();
        let cursor = super::old_inbound::WALK;
        a.load_ptr(R::V1, R::V3, d(cursor));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, inbound_done);
        a.bind_text_label(inbound_page);
        a.load_ptr(R::V1, R::V3, d(cursor));
        a.load_ptr(R::V0, R::V3, d(super::sparse_old::LIMIT));
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, inbound_done);
        spend(a, paused);
        // Source pages have independent destinations. Their headers may
        // already contain forwarding words and their fields are stale.
        super::reloc_set::member(a, g, R::V1, R::V7, stable);
        a.add_reg_imm32(R::V1, super::sparse_old::PAGE);
        a.store_ptr(R::V3, d(cursor), R::V1);
        a.jmp_label(inbound_page);
        a.bind_text_label(stable);
        scan_existing_object(
            a,
            l,
            fwd,
            cursor,
            inbound_page,
            (RESUME_OLD_INBOUND, inbound_field),
            paused,
        );
        a.bind_text_label(inbound_done);
    } else {
        a.bind_text_label(inbound_field);
    }

    // Chain A: pages [cs_page, next_page) bottom-up.
    let a_page = a.create_text_label();
    let a_in = a.create_text_label();
    let a_scanned = a.create_text_label();
    let a_done = a.create_text_label();
    a.bind_text_label(a_page);
    a.load_ptr(R::V0, R::V3, d(RT_CS_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_NEXT_PAGE));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, a_done);
    load_frontiers(a, g, Chain::A);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, a_in);
    // Keep this page's frontier even when an earlier TLAB can still grow.
    a.load_ptr(R::V0, R::V3, d(RT_CS_PAGE));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(RT_CS_PAGE), R::V0);
    a.jmp_label(a_page);
    a.bind_text_label(a_in);
    a.store_ptr(R::V3, d(RT_CS_OFF), R::V1);
    spend(a, paused);
    scan_existing_object(
        a,
        l,
        fwd,
        RT_CS_OFF,
        a_scanned,
        (RESUME_A, a_fields),
        paused,
    );
    a.bind_text_label(a_scanned);
    store_frontier(a, g, RT_CS_PAGE, RT_CS_OFF);
    a.jmp_label(a_page);
    a.bind_text_label(a_done);
    a.load_ptr(R::V0, R::V3, d(RT_CS_PAGE));
    a.store_ptr(R::V3, d(SEEN_A), R::V0);
    rewind_chain_a(a);

    // Chain B: the workers' pages [copy_low, space_end) top-down. A
    // page can still grow when another owner reserves a lower one.
    let b_page = a.create_text_label();
    let b_in = a.create_text_label();
    let b_scanned = a.create_text_label();
    let b_done = a.create_text_label();
    a.bind_text_label(b_page);
    a.load_ptr(R::V0, R::V3, d(RT_CB_PAGE));
    load_copy_low(a, R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, b_done);
    load_frontiers(a, g, Chain::B);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, b_in);
    a.load_ptr(R::V0, R::V3, d(RT_CB_PAGE));
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr(R::V3, d(RT_CB_PAGE), R::V0);
    a.jmp_label(b_page);
    a.bind_text_label(b_in);
    a.store_ptr(R::V3, d(RT_CB_OFF), R::V1);
    spend(a, paused);
    scan_existing_object(
        a,
        l,
        fwd,
        RT_CB_OFF,
        b_scanned,
        (RESUME_B, b_fields),
        paused,
    );
    a.bind_text_label(b_scanned);
    store_frontier(a, g, RT_CB_PAGE, RT_CB_OFF);
    a.jmp_label(b_page);
    a.bind_text_label(b_done);
    a.load_ptr(R::V0, R::V3, d(RT_CB_PAGE));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(SEEN_B), R::V0);

    // Objects promoted during this collection.
    let old_object = a.create_text_label();
    let old_done = a.create_text_label();
    let old_next_object = a.create_text_label();
    a.bind_text_label(old_object);
    a.load_ptr(R::V0, R::V3, d(RT_OLD_SCAN));
    a.load_ptr(R::V1, R::V3, d(RT_OLD_TOP));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, old_done);
    // The scan starts at the Old frontier of the opening rendezvous, above
    // every page of a sparse relocation set (`reloc_set.rs`).
    let old = OldScan {
        cursor: RT_OLD_SCAN,
        resume: (RESUME_OLD, old_field),
        next_object: old_next_object,
    };
    scan_old_object(a, l, fwd, relax, &old, paused);
    a.bind_text_label(old_next_object);
    advance(a, RT_OLD_SCAN);
    a.jmp_label(old_object);
    a.bind_text_label(old_done);

    // Objects promoted into the phase's window below the frontier.
    let window_object = a.create_text_label();
    let window_done = a.create_text_label();
    let window_next_object = a.create_text_label();
    a.bind_text_label(window_object);
    a.load_ptr(R::V0, R::V3, d(super::old_window::SCAN));
    super::lea_rt(a, R::V1, super::old_window::TOP);
    a.atomic_load_acquire(R::V1, R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, window_done);
    let window = OldScan {
        cursor: super::old_window::SCAN,
        resume: (RESUME_WINDOW, window_field),
        next_object: window_next_object,
    };
    scan_old_object(a, l, fwd, relax, &window, paused);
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
        resume: (RESUME_HOLE, hole_field),
        next_object: hole_next_object,
    };
    scan_old_object(a, l, fwd, relax, &hole, paused);
    a.bind_text_label(hole_next_object);
    super::old_holes::advance(a);
    a.jmp_label(hole_object);
    a.bind_text_label(hole_done);
    super::old_inbound::join_helper(a, l, paused, old_object);
    super::remset::join_helper(a, l, paused, revisit);
    super::page_help::join(a, l, paused, revisit);
    a.load_ptr(R::V0, R::V3, d(RT_PROGRESS));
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
    relax: Option<E::TextLabel>,
    s: &OldScan<E::TextLabel>,
    paused: E::TextLabel,
) {
    let g = &l.geo;
    let (kind, field_loop) = s.resume;
    let fields = a.create_text_label();
    let next_field = a.create_text_label();
    let field_paused = a.create_text_label();
    if let Some(relax) = relax {
        let ready = a.create_text_label();
        let pending = a.create_text_label();
        let check = a.create_text_label();
        a.bind_text_label(check);
        // A reservation is not traversable until its descriptor exists
        // and an attempted promotion has resolved its forwarding race.
        a.load_ptr(R::V0, R::V3, d(s.cursor));
        a.load_ptr(R::V2, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V2, R::V0);
        a.add_reg_imm32(R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
        a.atomic_load_acquire(R::V1, R::V2);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, pending);
        a.add_reg_imm32(
            R::V2,
            d(offset_of!(ObjectHeader, about)) - d(offset_of!(ObjectHeader, descriptor_id)),
        );
        a.atomic_load_acquire(R::V1, R::V2);
        a.and_reg_imm32(R::V1, OBJECT_INITIALIZING as i32);
        a.jcc_label(C::Equal, ready);
        a.bind_text_label(pending);
        // A worker's Old buffer tail: close it and look again (`old_lab.rs`).
        super::old_lab::waiting_at(a, l, s.cursor, check);
        a.call_label(relax);
        a.jmp_label(paused);
        a.bind_text_label(ready);
    }
    spend(a, paused);
    a.load_ptr(R::V0, R::V3, d(s.cursor));
    a.load_ptr(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    a.load_ptr(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    super::header::load_size(a, R::V6, R::V2, super::header::AT_HEADER);
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr(R::V3, d(RT_CS_COUNT), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, s.next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr(R::V3, d(RT_CS_FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    a.load_ptr(R::V6, R::V3, d(RT_CS_COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, s.next_object);
    spend_field_block(a, field_paused);
    field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr(R::V0, R::V2, 0);
    super::worker::remember_read(a, l);
    field_offset(a, g, R::V0, R::V1, next_field);
    let lost = a.create_text_label();
    forward_field(a, fwd);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    field_address(a, R::V2, R::V7, s.cursor);
    super::worker::heal(a, l, lost);
    a.shr_reg_imm8(R::V1, 16);
    let old_target = a.create_text_label();
    page_generation(a, g, R::V1, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::NotEqual, old_target);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.jmp_label(next_field);
    a.bind_text_label(old_target);
    a.call_label(l.record_old_edge);
    a.jmp_label(next_field);
    // The mutator changed the field since the read. A store registers the
    // field itself, but the load barrier's heal does not: remember the
    // field here if it holds a Young address now.
    a.bind_text_label(lost);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr(R::V0, R::V2, 0);
    young_field_offset(a, g, R::V0, R::V1, R::V6, next_field);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.bind_text_label(next_field);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr(R::V3, d(RT_CS_FIELD), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(field_paused);
    super::store_rt_imm(a, RT_CS_RESUME, u64::from(kind));
    a.jmp_label(paused);
}

/// Scan a pre-existing object at heap offset `[cursor]`. Old-only
/// relocation and the fallback Old walk can encounter dead holders, so
/// repair selected Old edges using the saved liveness bits. Advance the
/// cursor and jump to `back`.
fn scan_existing_object<E: PortableAsm>(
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
    let next_field = a.create_text_label();
    let next_object = a.create_text_label();
    let field_paused = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(cursor));
    // Reference-bearing descriptors: 2 and 4 (skip the list's length word).
    a.load_ptr(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    super::header::load_size(a, R::V6, R::V2, super::header::AT_HEADER);
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr(R::V3, d(RT_CS_COUNT), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr(R::V3, d(RT_CS_FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    a.load_ptr(R::V6, R::V3, d(RT_CS_COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, next_object);
    spend_field_block(a, field_paused);
    field_address(a, R::V2, R::V7, cursor);
    a.load_ptr(R::V0, R::V2, 0);
    super::worker::remember_read(a, l);
    field_offset(a, g, R::V0, R::V1, next_field);
    if kind == RESUME_OLD_INBOUND {
        super::old_inbound::repair(a, l, fwd, next_field);
    } else {
        let forward = a.create_text_label();
        let young_flip = a.create_text_label();
        a.load_ptr(R::V6, R::V3, d(super::sparse_old::OLD_ONLY));
        a.test_reg_reg(R::V6, R::V6);
        a.jcc_label(C::Equal, young_flip);
        super::old_inbound::repair(a, l, fwd, next_field);
        a.bind_text_label(young_flip);
        page_generation(a, g, R::V1, R::V6);
        a.test_reg_reg(R::V6, R::V6);
        a.jcc_label(C::Equal, forward);
        // Old referents move in a full collection or a sparse move.
        a.load_ptr(R::V1, R::V3, d(super::RT_RO_HI));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::NotEqual, forward);
        a.load_ptr(R::V1, R::V3, d(super::sparse_old::LIMIT));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, next_field);
        a.bind_text_label(forward);
        forward_field(a, fwd);
        a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
        field_address(a, R::V2, R::V7, cursor);
        super::worker::heal(a, l, next_field);
    }
    a.bind_text_label(next_field);
    a.load_ptr(R::V7, R::V3, d(RT_CS_FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr(R::V3, d(RT_CS_FIELD), R::V7);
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
    a.load_ptr(R::V1, R::V3, d(cursor));
    a.load_ptr(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    super::header::load_size(a, R::V0, R::V2, super::header::AT_HEADER);
    a.add_reg_imm32(R::V0, 15);
    a.and_reg_imm32(R::V0, -16);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V0, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V0, HEADER);
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr(R::V3, d(cursor), R::V1);
}

/// `dst = heap_base + [cursor] + header + index * 8` (clobbers `index`).
pub(super) fn field_address<E: PortableAsm>(a: &mut E, dst: R, index: R, cursor: usize) {
    a.load_ptr(dst, R::V3, d(RT_HEAP_BASE));
    a.shl_reg_imm8(index, 3);
    a.add_reg_reg(dst, index);
    a.load_ptr(index, R::V3, d(cursor));
    a.add_reg_reg(dst, index);
    a.add_reg_imm32(dst, HEADER);
}

const _: () = assert!(DESCRIPTOR < 0);
