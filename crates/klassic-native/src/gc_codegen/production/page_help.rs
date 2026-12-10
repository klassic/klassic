//! The second worker and the primary worker scan claimed ranges beside
//! the Cheney scan.
//!
//! The relocation scan (`scan.rs`) runs under the collector lock, so the
//! primary worker and a stalled or assisting mutator take turns on one
//! scan. While a Young flip's phase is open, two claimers take work off
//! that scan: the second worker (the reclaimer, between its other jobs)
//! and the primary worker itself, before it takes the lock for a scan
//! step. Each has its own slot. A claimer takes no lock: it finds a page
//! of either to-space chain that the Cheney scan has not reached, or a
//! run of up to 256 KiB of initialized objects at the front of the
//! promoted Old range, marks its slot in flight, and moves the page's
//! scanned frontier to the published one, or the shared Old scan frontier
//! past the run, by CAS. It scans the range, forwarding Young referents
//! through its own copier and healing each slot by CAS against the word
//! it read, as the primary does. Old-range fields that end up pointing at
//! Young objects are remembered, and Old referents are recorded as Old
//! edges. A stalled mutator claims too, before each locked stall step,
//! but at most 8 KiB of one page and never the Old range: a claim runs
//! without safepoint polls, and whole-page claims lengthened pauses.
//!
//! The ranges cannot overlap: with claimers the primary also claims each
//! object by moving the page's frontier, or the Old scan frontier, past
//! it by CAS before it scans it (it scans an Old object through its own
//! cursor), so every frontier move is a CAS from the word the mover read.
//! Copies a claimer makes land in its own Young page (chain B) or above
//! the Old scan frontier, both of which the primary scans. The primary's
//! pass cannot complete while a claim is in flight, and a pass that saw a
//! claim since its last complete pass rescans (`join`): a claim marks that
//! after its scan and before its slot clears. The finish raises a flag and
//! then refuses to close a phase with a claim in flight; a claim checks
//! the flag after marking its slot, so one of the two sees the other.
//!
//! Plain and full Young flips are helped. In a full collection the Old
//! from-half moves too: a claimer forwards Old referents through the same
//! copier, which promotes an Old source into the Old to-half through its
//! Old buffer (`old_lab.rs`), as the primary's scan does. Without the
//! buffers the extra claimers lengthened the stall: every copy contended
//! on the shared frontier and on neighbouring metadata words. A sparse Old move and an
//! Old-only phase is not helped: it selects sources by page and repairs
//! inbound edges (`old_inbound.rs`), which only the primary does. A
//! Young flip that also moves sparse Old pages is helped: the claimers
//! forward Old referents through their copiers, which copy only the saved
//! sources of the selected pages (`copy::require_moving`) under the
//! promotion stripes, as the primary's scan and the load barrier do; the
//! inbound repair of those pages stays with the primary.
use super::{
    Labels, RT_CB_PAGE, RT_CS_PAGE, RT_HEAP_BASE, RT_NEXT_PAGE, RT_OLD_SCAN, RT_OLD_TOP,
    RT_PHASE_OPEN, RT_RO_HI, RT_RY_HI, RT_SPACE_BASE, RT_SPACE_END, Runtime, d, lea_rt,
    store_rt_imm,
};
use crate::gc_abi::{OBJECT_INITIALIZING, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// One claimer's private state: the second worker and the primary
/// worker each have one.
#[derive(Clone, Copy)]
struct Slot {
    inflight: usize,
    cursor: usize,
    end: usize,
    field: usize,
    count: usize,
    old: usize,
}

macro_rules! slot {
    ($prefix:ident) => {
        Slot {
            inflight: offset_of!(Runtime, $prefix.inflight),
            cursor: offset_of!(Runtime, $prefix.cursor),
            end: offset_of!(Runtime, $prefix.end),
            field: offset_of!(Runtime, $prefix.field),
            count: offset_of!(Runtime, $prefix.count),
            old: offset_of!(Runtime, $prefix.old),
        }
    };
}

const HELPER: Slot = slot!(page_help_helper);
const PRIMARY: Slot = slot!(page_help_primary);
const MUTATOR: Slot = slot!(page_help_mutator);
/// Scanner `i`'s slot (`scanner.rs`).
const fn scanner(i: usize) -> Slot {
    use super::runtime::ScannerState;
    use super::scanner::at;
    Slot {
        inflight: at(i, offset_of!(ScannerState, slot.inflight)),
        cursor: at(i, offset_of!(ScannerState, slot.cursor)),
        end: at(i, offset_of!(ScannerState, slot.end)),
        field: at(i, offset_of!(ScannerState, slot.field)),
        count: at(i, offset_of!(ScannerState, slot.count)),
        old: at(i, offset_of!(ScannerState, slot.old)),
    }
}
const SLOTS: [Slot; 3 + super::scanner::MAX] = [HELPER, PRIMARY, MUTATOR, scanner(0), scanner(1)];
/// Bytes of to-space a stalled mutator claims at once: about one pacing
/// quantum of scanning, since a claim runs without safepoint polls.
const MUTATOR_CLAIM_BYTES: i32 = 8 * 1024;
const DIRTY: usize = offset_of!(Runtime, page_help_dirty);
const FINISHING: usize = offset_of!(Runtime, page_help_finishing);
pub(super) const PAGES: usize = offset_of!(Runtime, page_help_pages);
pub(super) const SPARSE_PAGES: usize = offset_of!(Runtime, page_help_sparse_pages);

/// Jump to `idle` unless a Young flip's phase is open: plain, full, or
/// with a sparse Old move.
fn check_phase<E: PortableAsm>(a: &mut E, idle: E::TextLabel) {
    for flag in [RT_PHASE_OPEN, RT_RY_HI] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, idle);
}

/// `page_help` (V3 = runtime, on the second worker) and
/// `page_help_primary` (on the primary worker): V0 = 1 when a range was
/// scanned, 0 when there was nothing to claim. `page_help_mutator`, on a
/// stalled mutator, claims at most `MUTATOR_CLAIM_BYTES` of one page and
/// never the Old range, because a claim runs without safepoint polls.
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let mut claimers = vec![
        Claimer {
            entry: w.page_help,
            slot: HELPER,
            forward: w.young_help_forward,
            limit: None,
        },
        Claimer {
            entry: w.page_help_primary,
            slot: PRIMARY,
            forward: w.wforward,
            limit: None,
        },
        Claimer {
            entry: w.page_help_mutator,
            slot: MUTATOR,
            forward: l.forward,
            limit: Some(MUTATOR_CLAIM_BYTES),
        },
    ];
    for i in 0..super::scanner::MAX {
        claimers.push(Claimer {
            entry: w.page_help_scanner[i],
            slot: scanner(i),
            forward: w.scanner_forward[i],
            limit: None,
        });
    }
    for c in &claimers {
        emit_claimer(a, l, c);
    }
}

struct Claimer<T> {
    entry: T,
    slot: Slot,
    forward: T,
    /// Claim at most this many bytes of a page (a mutator's claim).
    limit: Option<i32>,
}

fn emit_claimer<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, c: &Claimer<E::TextLabel>) {
    let g = &l.geo;
    let s = c.slot;
    let idle = a.create_text_label();
    let clear_idle = a.create_text_label();
    let search = a.create_text_label();
    let chain_b = a.create_text_label();
    let a_page = a.create_text_label();
    let b_page = a.create_text_label();
    let found = a.create_text_label();
    let old_range = a.create_text_label();
    let release = a.create_text_label();
    let lost = a.create_text_label();
    a.bind_text_label(c.entry);
    check_phase(a, idle);
    // Chain A top-down, down to the primary's page.
    a.bind_text_label(search);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_NEXT_PAGE));
    a.bind_text_label(a_page);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, chain_b);
    a.sub_reg_imm8(R::V9, 1);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CS_PAGE));
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Above, chain_b);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, chain_b);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, found);
    a.jmp_label(a_page);
    // Chain B bottom-up, up to the primary's page.
    a.bind_text_label(chain_b);
    super::copy::load_copy_low(a, R::V9);
    a.bind_text_label(b_page);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CB_PAGE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Above, old_range);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, old_range);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, found);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(b_page);

    // The promoted Old range: a run of ready objects from the front.
    // The slot is in flight before the walk, which starts at the shared
    // frontier read after the phase checks; the claim moves the frontier
    // past the run by CAS.
    a.bind_text_label(old_range);
    if c.limit.is_some() {
        a.jmp_label(idle);
    } else {
        let old_lost = a.create_text_label();
        lea_rt(a, R::V1, RT_OLD_SCAN);
        a.atomic_load_acquire(R::V0, R::V1);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_TOP));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::AboveOrEqual, idle);
        announce(a, &s, clear_idle);
        claim_old(a, &s, clear_idle, old_lost);
        scan_old_range(a, l, &s, c.forward);
        mark_dirty(a);
        a.jmp_label(release);
        a.bind_text_label(old_lost);
        set_inflight(a, &s, 0);
        a.jmp_label(old_range);
    }

    // V9 = page with unscanned objects. Announce the claim, then look at
    // the phase again: the finish sets FINISHING before it reads the
    // slots, so either it sees this slot in flight or this claim sees
    // FINISHING (`if_inflight`). The slot is in flight only from here on,
    // so a search that finds nothing never holds up the primary's pass.
    a.bind_text_label(found);
    announce(a, &s, clear_idle);
    // The search may predate this phase: the page must lie in its
    // to-space, and its frontiers are read again (V1 = scanned frontier,
    // V2 = published frontier).
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, lost);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, lost);
    // And it must be bound in this phase: a TLAB page below `next_page`
    // or a worker copy page at or above `copy_low`. A search preempted
    // across flips may name a page of the same half that is not bound.
    let bound = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_NEXT_PAGE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, bound);
    super::copy::load_copy_low(a, R::V0);
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, lost);
    a.bind_text_label(bound);
    a.mov_reg_reg(R::V0, R::V9);
    super::scan::load_frontiers(a, g);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, lost);
    if let Some(limit) = c.limit {
        bound_claim(a, limit);
    }
    a.store_ptr_disp32(R::V3, d(s.cursor), R::V1);
    a.store_ptr_disp32(R::V3, d(s.end), R::V2);
    super::scan::claim_frontier(a, g, R::V9, R::V1, R::V2, lost);
    scan_range(a, l, &s, c.forward);
    // After the scan and before the slot clears: a pass that sees the
    // slot idle also sees that it must rescan for this claim's copies.
    mark_dirty(a);
    a.bind_text_label(release);
    set_inflight(a, &s, 0);
    super::copy::bump(a, PAGES, R::V0);
    let counted = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, counted);
    super::copy::bump(a, SPARSE_PAGES, R::V0);
    a.bind_text_label(counted);
    a.mov_imm64(R::V0, 1);
    a.ret();
    // Another scanner moved the frontier first: search again.
    a.bind_text_label(lost);
    set_inflight(a, &s, 0);
    a.jmp_label(search);
    a.bind_text_label(clear_idle);
    set_inflight(a, &s, 0);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// Mark the slot in flight, then look at the phase again: the finish
/// sets FINISHING before it reads the slots, so either it sees this slot
/// in flight or this claim sees FINISHING and goes to `out`, which clears
/// the slot (`if_inflight`). Clobbers V0 and V1.
fn announce<E: PortableAsm>(a: &mut E, s: &Slot, out: E::TextLabel) {
    set_inflight(a, s, 1);
    a.atomic_fence();
    // FINISHING first: the finish closes the phase before it lowers
    // FINISHING with release, so a claimer that sees it lowered also sees
    // the phase closed when it reads PHASE_OPEN and the flags after it.
    lea_rt(a, R::V1, FINISHING);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, out);
    lea_rt(a, R::V1, RT_PHASE_OPEN);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, out);
    check_phase(a, out);
}

/// Publishes a claim's copies to the pass that consumes `DIRTY` in `join`.
fn mark_dirty<E: PortableAsm>(a: &mut E) {
    lea_rt(a, R::V1, DIRTY);
    a.mov_imm64(R::V0, 1);
    a.atomic_store_release(R::V1, R::V0);
}

/// Store `value` into the slot's in-flight word with release order.
fn set_inflight<E: PortableAsm>(a: &mut E, s: &Slot, value: u64) {
    lea_rt(a, R::V1, s.inflight);
    a.mov_imm64(R::V0, value);
    a.atomic_store_release(R::V1, R::V0);
}

/// V1 = claim start, V2 = published top: lower V2 to the first object
/// boundary at least `limit` bytes past V1. Clobbers V0, V6 and V8.
fn bound_claim<E: PortableAsm>(a: &mut E, limit: i32) {
    let walk = a.create_text_label();
    let done = a.create_text_label();
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(walk);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, done);
    a.mov_reg_reg(R::V6, R::V0);
    a.sub_reg_reg(R::V6, R::V1);
    a.cmp_reg_imm32(R::V6, limit);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V0);
    a.load_ptr_disp32(R::V8, R::V8, d(offset_of!(ObjectHeader, payload_bytes)));
    super::copy::footprint(a, R::V6, R::V8);
    a.add_reg_reg(R::V0, R::V6);
    a.jmp_label(walk);
    a.bind_text_label(done);
    a.mov_reg_reg(R::V2, R::V0);
}

/// Scan the Young objects at [cursor, end) of the slot.
fn scan_range<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, s: &Slot, fwd: E::TextLabel) {
    let g = &l.geo;
    let object = a.create_text_label();
    let done = a.create_text_label();
    let fields = a.create_text_label();
    let field_loop = a.create_text_label();
    let next_field = a.create_text_label();
    let next_object = a.create_text_label();
    a.bind_text_label(object);
    a.load_ptr_disp32(R::V1, R::V3, d(s.cursor));
    a.load_ptr_disp32(R::V0, R::V3, d(s.end));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    // Reference-bearing descriptors: 2 and 4 (skip the list's length word).
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr_disp32(R::V3, d(s.count), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(s.field), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    a.load_ptr_disp32(R::V6, R::V3, d(s.count));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, next_object);
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.store_ptr_disp32(R::V3, d(s.old), R::V0);
    super::fields::field_offset(a, g, R::V0, R::V1, next_field);
    // Old referents move only in a full collection or a sparse move.
    let forward = a.create_text_label();
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::Below, forward);
    if_old_stays(a, next_field);
    a.bind_text_label(forward);
    super::fields::forward_field(a, fwd);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    super::worker::heal_saved(a, l, s.old, next_field);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(s.field), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(next_object);
    super::scan::advance(a, s.cursor);
    a.jmp_label(object);
    a.bind_text_label(done);
}

/// Bytes of promoted objects one Old claim covers at most. A full
/// collection's Old range is the live tree, tens of MiB: 256 KiB claims
/// took about 10% off `latency-stall-burst`'s stall against 64 KiB, and
/// 16 KiB or 1 MiB were no better.
const OLD_CHUNK: i32 = 256 * 1024;

/// With the slot in flight: claim the ready objects at the front of the
/// promoted range, [RT_OLD_SCAN, ...), up to `OLD_CHUNK` bytes, by moving
/// the shared frontier past them with a CAS. Jump to `none` when nothing
/// at the front is ready and to `lost` when another scanner moved the
/// frontier first.
fn claim_old<E: PortableAsm>(a: &mut E, s: &Slot, none: E::TextLabel, lost: E::TextLabel) {
    let walk = a.create_text_label();
    let end = a.create_text_label();
    lea_rt(a, R::V9, RT_OLD_SCAN);
    a.atomic_load_acquire(R::V9, R::V9);
    a.store_ptr_disp32(R::V3, d(s.cursor), R::V9);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V9);
    a.add_reg_imm32(R::V7, OLD_CHUNK);
    a.bind_text_label(walk);
    a.cmp_reg_reg(R::V9, R::V8);
    a.jcc_label(C::AboveOrEqual, end);
    a.cmp_reg_reg(R::V9, R::V7);
    a.jcc_label(C::AboveOrEqual, end);
    // As the primary: a reservation is not traversable until its
    // descriptor exists and its forwarding race has resolved.
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V9);
    a.mov_reg_reg(R::V6, R::V2);
    a.add_reg_imm32(R::V6, d(offset_of!(ObjectHeader, descriptor_id)));
    a.atomic_load_acquire(R::V1, R::V6);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, end);
    a.mov_reg_reg(R::V6, R::V2);
    a.add_reg_imm32(R::V6, d(offset_of!(ObjectHeader, state)));
    a.atomic_load_acquire(R::V1, R::V6);
    a.and_reg_imm32(R::V1, OBJECT_INITIALIZING as i32);
    a.jcc_label(C::NotEqual, end);
    a.load_ptr_disp32(R::V1, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    super::copy::footprint(a, R::V0, R::V1);
    a.add_reg_reg(R::V9, R::V0);
    a.jmp_label(walk);
    a.bind_text_label(end);
    a.load_ptr_disp32(R::V0, R::V3, d(s.cursor));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Equal, none);
    a.store_ptr_disp32(R::V3, d(s.end), R::V9);
    a.mov_reg_reg(R::V2, R::V0);
    lea_rt(a, R::V1, RT_OLD_SCAN);
    a.atomic_compare_exchange(R::V1, R::V9);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, lost);
}

/// Scan the promoted Old objects at [cursor, end) of the slot, as the primary does:
/// forward Young referents and remember the slots that still hold a
/// Young address, record Old-to-Old edges for the inbound rows.
fn scan_old_range<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    s: &Slot,
    fwd: E::TextLabel,
) {
    let g = &l.geo;
    let object = a.create_text_label();
    let done = a.create_text_label();
    let fields = a.create_text_label();
    let field_loop = a.create_text_label();
    let young = a.create_text_label();
    let old_target = a.create_text_label();
    let lost = a.create_text_label();
    let next_field = a.create_text_label();
    let next_object = a.create_text_label();
    a.bind_text_label(object);
    a.load_ptr_disp32(R::V1, R::V3, d(s.cursor));
    a.load_ptr_disp32(R::V0, R::V3, d(s.end));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V1);
    a.load_ptr_disp32(R::V0, R::V2, d(offset_of!(ObjectHeader, descriptor_id)));
    a.load_ptr_disp32(R::V6, R::V2, d(offset_of!(ObjectHeader, payload_bytes)));
    a.shr_reg_imm8(R::V6, 3);
    a.store_ptr_disp32(R::V3, d(s.count), R::V6);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, next_object);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
    a.store_ptr_disp32(R::V3, d(s.field), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    a.load_ptr_disp32(R::V6, R::V3, d(s.count));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, next_object);
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.store_ptr_disp32(R::V3, d(s.old), R::V0);
    super::fields::field_offset(a, g, R::V0, R::V1, next_field);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::Below, young);
    // An Old referent moves in a full collection or a sparse move and
    // stays otherwise; the copier leaves one outside the Old from-half,
    // or outside the saved sources of the selected pages, alone.
    let stays = a.create_text_label();
    if_old_stays(a, stays);
    a.jmp_label(young);
    a.bind_text_label(stays);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    a.call_label(l.record_old_edge);
    a.jmp_label(next_field);
    a.bind_text_label(young);
    super::fields::forward_field(a, fwd);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    super::worker::heal_saved(a, l, s.old, lost);
    a.shr_reg_imm8(R::V1, 16);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, old_target);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.jmp_label(next_field);
    a.bind_text_label(old_target);
    a.call_label(l.record_old_edge);
    a.jmp_label(next_field);
    // The mutator changed the field since the read: remember it if it
    // holds a Young address now, as the primary does.
    a.bind_text_label(lost);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    super::scan::field_address(a, R::V2, R::V7, s.cursor);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    super::fields::young_field_offset(a, g, R::V0, R::V1, next_field);
    super::remset::remember(a, l, R::V2, R::V1, R::V6);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(s.field));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(s.field), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(next_object);
    super::scan::advance(a, s.cursor);
    a.jmp_label(object);
    a.bind_text_label(done);
}

/// Jump to `target` when no Old object moves in this phase: neither an
/// Old from-half (a full collection) nor a sparse move. Clobbers V7.
fn if_old_stays<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    let moves = a.create_text_label();
    a.load_ptr_disp32(R::V7, R::V3, d(RT_RO_HI));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::NotEqual, moves);
    a.load_ptr_disp32(R::V7, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, target);
    a.bind_text_label(moves);
}

/// In the primary's pass, after the other helpers joined: a pass cannot
/// complete while a claim is in flight (`paused`), and one that saw a
/// claim since its last complete pass rescans (`rescan`). A claim can
/// start and end between the slot reads and the DIRTY read, so a
/// complete pass is only a hint: the finish raises FINISHING, checks the
/// slots (`if_inflight`) and runs the closing pass with no claim able to
/// start, and only that pass is trusted.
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
    for slot in SLOTS {
        lea_rt(a, R::V1, slot.inflight);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, paused);
    }
    // Acquire-consume DIRTY so the rescan sees the claim's copies; the CAS
    // keeps a mark that lands between the load and the clear.
    lea_rt(a, R::V1, DIRTY);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V2, 0);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.jmp_label(rescan);
    a.bind_text_label(done);
}

/// In the finish (V3 = runtime, holding the lock): keep the phase open
/// while a claim is in flight. Young claims take no lock, so the finish
/// first raises FINISHING: a claim that announced itself before is seen
/// here, and a later one backs out (`emit_claimer`). The finish lowers
/// the flag on every exit (`finished`).
pub(super) fn if_inflight<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    store_rt_imm(a, FINISHING, 1);
    a.atomic_fence();
    for slot in SLOTS {
        lea_rt(a, R::V1, slot.inflight);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, target);
    }
}

/// The finish is over, the phase closed or kept open: claims may start.
pub(super) fn finished<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_some() {
        lea_rt(a, R::V1, FINISHING);
        a.mov_imm64(R::V0, 0);
        a.atomic_store_release(R::V1, R::V0);
    }
}
