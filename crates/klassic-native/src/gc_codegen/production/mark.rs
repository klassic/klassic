//! M-G6 step 4: concurrent marking (worker builds only).
//!
//! A short mark-start pause (the worker stopped) records which RootCells
//! are live and visits any roots still held in raw shadow-stack slots.
//! The worker then scans RootCells and traces the heap in budgeted quanta
//! while the mutator runs. The previous reclamation job clears the bitmap.
//! Objects allocated during marking are born marked. The SATB barrier
//! records overwritten references, and mutators publish their batches
//! before the mark-finish rendezvous validates a drained trace. The
//! relocation rendezvous can also validate it. A validated mark lets the collector
//! drop dead remembered-set entries and count copies of unmarked objects.
//! Young relocation repairs pending Young references. The second worker
//! can keep tracing the Old queue while those objects move. A full flip
//! ends the mark.
use super::{
    HALF, L, Labels, MSTACK_ENTRIES, RT_COLLECTIONS, RT_HEAP_BASE, RT_LIT_MARK, RT_M_COUNT,
    RT_M_FIELD, RT_M_OBJ, RT_MARK_ACTIVE, RT_MARK_CYCLES, RT_MARK_DONE, RT_MARK_DRAINS,
    RT_MARK_FINISHED_PAGES, RT_MARK_TRIGGER_PAGES, RT_MARK_VALID, RT_MARKED, RT_MSTACK_LEN,
    RT_NEXT_PAGE, RT_PHASE_OPEN, RT_SPACE_BASE, RT_WORKER_ALIVE, YOUNG_END,
    copy::{DESCRIPTOR, HEADER, PAYLOAD, bump, footprint},
    d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

use super::threads::{SATB_CAPACITY, TH_SATB_SLOTS, TH_SATB_TOP, TH_SELF};

const TRIGGER_STEP: i32 = 8;
const EARLIEST_TRIGGER: i32 = HALF as i32 / 16;
const LATEST_TRIGGER: i32 = HALF as i32 / 2;
const START_COLLECTION: usize = offset_of!(super::Runtime, mark_start_collection);
pub(super) const FLIP_ASSISTS: usize = offset_of!(super::Runtime, mark_flip_assists);
pub(super) const MAX_YOUNG_OVERLAPS: usize = offset_of!(super::Runtime, mark_max_young_overlaps);
const BACKGROUND_FLIPS: i32 = 2;
pub(super) const ASSIST_BUDGET: u64 = 256;
const OLD_TRIGGER_BYTES: usize = offset_of!(super::Runtime, old_mark_trigger_bytes);
pub(super) const OLD_START_PENDING: usize = offset_of!(super::Runtime, old_mark_start_pending);
const STARTED_FOR_OLD: usize = offset_of!(super::Runtime, mark_started_for_old_pressure);
pub(super) const OLD_STACK_LEN: usize = offset_of!(super::Runtime, old_mark_stack_len);
const FIRST_OLD_TRIGGER: u64 = super::OLD_HALF / 4;
const OLD_GROWTH: u64 = super::OLD_HALF / 8;
pub(super) const OLD_PRESSURE_STARTS: usize = offset_of!(super::Runtime, old_pressure_mark_starts);
pub(super) const CUT: usize = offset_of!(super::Runtime, mark_cut);
pub(super) const CUT_SWEEP_PENDING: i8 = 1;
const CUT_SWEPT: u64 = 2;
pub(super) const INDEPENDENT_FINISHES: usize =
    offset_of!(super::Runtime, old_marks_finished_independently);
pub(super) const MAX_FINISH_NS: usize = offset_of!(super::Runtime, pause_max_mark_finish);

/// Copy the mark of a relocated object. The destination can be in either
/// generation. V2 is a source address and V0 is the destination reference.
pub(super) fn preserve_copy_mark<E: PortableAsm>(a: &mut E) {
    let tracing = a.create_text_label();
    let mark = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, tracing);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_VALID));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    // A promotion can replace storage below the validated Old frontier.
    // Keep the published replacement live for Old reclamation.
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    a.cmp_reg_imm32(R::V2, YOUNG_END as i32);
    a.jcc_label(C::Below, done);
    a.load_ptr_disp32(R::V1, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.jmp_label(mark);

    a.bind_text_label(tracing);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    test_mark(a, R::V2, R::V6, R::V7);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    a.bind_text_label(mark);
    a.push_reg(R::V0);
    set_mark(a, R::V2, R::V6, R::V7);
    a.pop_reg(R::V0);
    a.bind_text_label(done);
}

/// Pending Young objects are relocation roots. The separate Old stack
/// holds stable objects and can be consumed during Young relocation.
/// Cursors zero and one point to the primary and helper's partial objects.
/// Subsequent cursor values index the Young stack.
pub(super) fn remap_pending<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    paused: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let top = a.create_text_label();
    let helper = a.create_text_label();
    let stack = a.create_text_label();
    let forward = a.create_text_label();
    let advance = a.create_text_label();
    let done = a.create_text_label();
    let cursor = d(super::RT_MARK_RELOC_CURSOR);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, helper);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_M_COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, advance);
    super::lea_rt(a, R::V2, RT_M_OBJ);
    a.jmp_label(forward);
    a.bind_text_label(helper);
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::NotEqual, stack);
    a.load_ptr_disp32(R::V0, R::V3, d(super::mark_help::COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, advance);
    super::lea_rt(a, R::V2, super::mark_help::OBJECT);
    a.jmp_label(forward);
    a.bind_text_label(stack);
    a.sub_reg_imm8(R::V0, 2);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MSTACK_LEN));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.shl_reg_imm8(R::V0, 3);
    super::lea_rt(a, R::V2, L.mstack as usize);
    a.add_reg_reg(R::V2, R::V0);
    a.bind_text_label(forward);
    super::scan::spend(a, paused);
    a.push_reg(R::V2);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, super::color());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(fwd);
    a.shr_reg_imm8(R::V0, 16);
    a.pop_reg(R::V1);
    a.store_ptr_disp32(R::V1, 0, R::V0);
    // The old slot can have been marked after the object was forwarded.
    a.mov_reg_reg(R::V2, R::V0);
    set_mark(a, R::V2, R::V6, R::V7);
    let counted = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::NotEqual, counted);
    bump(a, super::mark_help::REMAPS, R::V0);
    a.bind_text_label(counted);
    a.bind_text_label(advance);
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.jmp_label(top);
    a.bind_text_label(done);
}

/// `word` = the bitmap word of payload offset `off`, `bit` = its mask;
/// then `test word, bit` (NotEqual: marked). Clobbers V1.
pub(super) fn test_mark<E: PortableAsm>(a: &mut E, off: R, bit: R, word: R) {
    a.mov_reg_reg(R::V1, off);
    a.shr_reg_imm8(R::V1, 4);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(bit, 1);
    a.shl_reg_count(bit);
    a.mov_reg_reg(word, off);
    a.shr_reg_imm8(word, 10);
    a.shl_reg_imm8(word, 3);
    a.add_reg_reg(word, R::V3);
    a.load_ptr_disp32(word, word, L.mbits as i32);
    a.test_reg_reg(word, bit);
}

/// Atomically set the mark bit of payload offset `off` (preserved); V0 =
/// the previous bitmap word, `bit` = the mask. Clobbers V1, V8, V9, `addr`.
fn set_mark<E: PortableAsm>(a: &mut E, off: R, addr: R, bit: R) {
    a.mov_reg_reg(R::V1, off);
    a.shr_reg_imm8(R::V1, 4);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(bit, 1);
    a.shl_reg_count(bit);
    a.mov_reg_reg(addr, off);
    a.shr_reg_imm8(addr, 10);
    a.shl_reg_imm8(addr, 3);
    a.add_reg_reg(addr, R::V3);
    a.add_reg_imm32(addr, L.mbits as i32);
    a.atomic_fetch_or(addr, bit);
    account_old_mark(a, off, addr, bit);
}

/// The first mark of an Old object charges its footprint to the page that
/// owns its header. Large objects can span pages, so a start-page charge is
/// an ownership count and must not be used as a physical occupancy bitmap.
/// Each CAS publishes the epoch and the count together. A new mark can reuse
/// the table without clearing it in the snapshot pause.
fn account_old_mark<E: PortableAsm>(a: &mut E, off: R, addr: R, bit: R) {
    let done = a.create_text_label();
    a.cmp_reg_imm32(off, YOUNG_END as i32 + HEADER);
    a.jcc_label(C::Below, done);
    a.test_reg_reg(R::V0, bit);
    a.jcc_label(C::NotEqual, done);
    a.push_reg(R::V0);
    a.push_reg(bit);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, off);
    a.load_ptr_disp32(R::V8, R::V8, PAYLOAD);
    footprint(a, R::V8, R::V8);
    old_mark_page_address(a, addr, off);
    a.load_ptr_disp32(bit, R::V3, d(RT_MARK_CYCLES));
    let retry = a.create_text_label();
    let current = a.create_text_label();
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, addr);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 32);
    a.mov_reg_reg(R::V9, R::V0);
    a.cmp_reg_reg(R::V1, bit);
    a.jcc_label(C::Equal, current);
    a.mov_reg_reg(R::V9, bit);
    a.shl_reg_imm8(R::V9, 32);
    a.bind_text_label(current);
    a.add_reg_reg(R::V9, R::V8);
    a.mov_reg_reg(R::V1, R::V0);
    a.atomic_compare_exchange(addr, R::V9);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, retry);
    let no_span = a.create_text_label();
    a.mov_reg_reg(R::V1, off);
    a.sub_reg_imm32(R::V1, YOUNG_END as i32 + HEADER);
    a.mov_reg_reg(R::V9, R::V1);
    a.and_reg_imm32(R::V9, super::HEAP_PAGE_BYTES as i32 - 1);
    a.add_reg_reg(R::V9, R::V8);
    a.cmp_reg_imm32(R::V9, super::HEAP_PAGE_BYTES as i32 + 1);
    a.jcc_label(C::Below, no_span);
    // An Old bump-allocation page can own only one object that extends
    // past its boundary. Its first mark owns this span word.
    a.add_reg_reg(R::V1, R::V8);
    a.mov_reg_reg(R::V9, bit);
    a.shl_reg_imm8(R::V9, 32);
    a.or_reg_reg(R::V9, R::V1);
    a.add_reg_imm32(addr, old_mark_span_disp());
    a.atomic_store_release(addr, R::V9);
    a.bind_text_label(no_span);
    a.pop_reg(bit);
    a.pop_reg(R::V0);
    a.bind_text_label(done);
}

/// Map an Old payload offset to its header page's mark accounting word.
pub(super) fn old_mark_page_address<E: PortableAsm>(a: &mut E, addr: R, off: R) {
    a.mov_reg_reg(addr, off);
    a.sub_reg_imm32(addr, YOUNG_END as i32 + HEADER);
    a.shr_reg_imm8(addr, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(addr, 3);
    a.add_reg_reg(addr, R::V3);
    a.add_reg_imm32(addr, L.old_mark_pages as i32);
}

pub(super) const fn old_mark_span_disp() -> i32 {
    (L.old_mark_span_ends - L.old_mark_pages) as i32
}

/// Snapshot the latest mark's start-page charges for the exit report.
/// Mutators have already joined and the worker lock excludes tracing.
pub(super) fn emit_summary<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    a.bind_text_label(l.summarize_old_mark);
    if !l.timing {
        a.ret();
        return;
    }
    a.push_reg(R::V3);
    super::load_runtime(a, runtime);
    super::worker::lock(a, l);
    super::lea_rt(a, R::V6, L.old_mark_pages as usize);
    a.mov_imm64(R::V1, super::OLD_MARK_PAGE_COUNT);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_MARK_CYCLES));
    a.mov_imm64(R::V8, 0);
    a.mov_imm64(R::V9, 0);
    a.mov_imm64(R::V10, 0); // number of physically covered pages
    a.mov_imm64(R::V11, 0); // end of the latest covered page range
    let scan = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(scan);
    a.load_ptr_disp32(R::V0, R::V6, 0);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 32);
    a.cmp_reg_reg(R::V2, R::V7);
    a.jcc_label(C::NotEqual, next);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_reg(R::V8, R::V0);
    a.add_reg_imm32(R::V9, 1);
    a.mov_imm64(R::V2, super::OLD_MARK_PAGE_COUNT);
    a.sub_reg_reg(R::V2, R::V1);
    let one_page = a.create_text_label();
    let end_ready = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V6, old_mark_span_disp());
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, one_page);
    a.load_ptr_disp32(R::V0, R::V6, old_mark_span_disp());
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.add_reg_imm32(R::V0, super::HEAP_PAGE_BYTES as i32 - 1);
    a.shr_reg_imm8(R::V0, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.jmp_label(end_ready);
    a.bind_text_label(one_page);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, 1);
    a.bind_text_label(end_ready);
    // Start pages are visited in order. Count only the part of the range
    // that was not already covered by an earlier object.
    let add_range = a.create_text_label();
    a.cmp_reg_reg(R::V2, R::V11);
    a.jcc_label(C::AboveOrEqual, add_range);
    a.mov_reg_reg(R::V2, R::V11);
    a.bind_text_label(add_range);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::AboveOrEqual, next);
    a.mov_reg_reg(R::V11, R::V0);
    a.sub_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V10, R::V0);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V6, 8);
    a.sub_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, scan);
    a.bind_text_label(done);
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_footprint_bytes)),
        R::V8,
    );
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_start_pages)),
        R::V9,
    );
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, old_mark_covered_pages)),
        R::V10,
    );
    super::reclaim::snapshot_old_candidate(a);
    super::worker::unlock(a, l);
    a.pop_reg(R::V3);
    a.ret();
}

/// In `alloc_raw`, V0 = the new object's bits (preserved). A new object
/// is born marked during tracing and while an independent snapshot waits
/// for Young. Clobbers V1, V2, V6..V9.
pub(super) fn alloc_black<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let mark = a.create_text_label();
    let skip = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, mark);
    a.load_ptr_disp32(R::V2, R::V3, d(CUT));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, skip);
    a.bind_text_label(mark);
    a.push_reg(R::V0);
    a.push_reg(R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    set_mark(a, R::V2, R::V6, R::V7);
    a.pop_reg(R::V0);
    a.pop_reg(R::V0);
    a.bind_text_label(skip);
}

/// In `alloc` (V3 = runtime): start a mark cycle when either generation
/// reaches its allocation watermark and no phase or trace is open.
pub(super) fn trigger<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let skip = a.create_text_label();
    let young = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, skip);
    // Keep an Old request pending even while a short-lived blocker owns
    // the bitmap. The next allocation can then start the trace.
    latch_old_pressure(a, l);
    // The reclamation job clears the mark bitmap: wait for it to end.
    // A certified page consumes the previous mark before another cycle.
    for flag in [
        RT_PHASE_OPEN,
        RT_MARK_VALID,
        super::RT_RC_STAGE,
        super::sparse_old::READY,
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, skip);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, skip);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_START_PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young);
    a.call_label(w.mark_start);
    a.jmp_label(skip);

    a.bind_text_label(young);
    // A Young trigger can reuse the previous snapshot at the next flip.
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, skip);
    compare_trigger(a);
    a.jcc_label(C::Below, skip);
    skip_if_already_started(a, skip);
    a.call_label(w.mark_start);
    a.bind_text_label(skip);
}

pub(super) fn reset_old_trigger<E: PortableAsm>(a: &mut E) {
    super::store_rt_imm(a, OLD_TRIGGER_BYTES, FIRST_OLD_TRIGGER);
    super::store_rt_imm(a, OLD_START_PENDING, 0);
}

/// Latch pressure on the committed bump frontier. A direct Old allocation
/// does this after publication so the next TLAB allocation can start the
/// trace. The registry gate serializes requests. Preserves V0.
pub(super) fn latch_old_pressure<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, done);
    old_usage(a, R::V1, R::V2);
    a.load_ptr_disp32(R::V2, R::V3, d(OLD_TRIGGER_BYTES));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, done);
    a.mov_imm64(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(OLD_START_PENDING), R::V1);
    a.bind_text_label(done);
}

fn old_usage<E: PortableAsm>(a: &mut E, used: R, base: R) {
    a.load_ptr_disp32(used, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr_disp32(base, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(used, base);
}

fn record_start_pressure<E: PortableAsm>(a: &mut E) {
    let watermark = a.create_text_label();
    let store = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_START_PENDING));
    a.store_ptr_disp32(R::V3, d(STARTED_FOR_OLD), R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, watermark);
    super::store_rt_imm(a, OLD_START_PENDING, 0);
    bump(a, OLD_PRESSURE_STARTS, R::V0);
    a.bind_text_label(watermark);
    old_usage(a, R::V0, R::V1);
    a.add_reg_imm32(R::V0, super::imm(OLD_GROWTH));
    a.cmp_reg_imm32(R::V0, super::imm(FIRST_OLD_TRIGGER));
    a.jcc_label(C::AboveOrEqual, store);
    a.mov_imm64(R::V0, FIRST_OLD_TRIGGER);
    a.bind_text_label(store);
    a.store_ptr_disp32(R::V3, d(OLD_TRIGGER_BYTES), R::V0);
}

fn allocated_pages<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V0, R::V1);
}

/// Compare allocated pages with the mark trigger. Clobbers V0 and V1.
pub(super) fn compare_trigger<E: PortableAsm>(a: &mut E) {
    allocated_pages(a);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_TRIGGER_PAGES));
    a.cmp_reg_reg(R::V0, R::V1);
}

/// Limit mark starts to one per Young allocation interval. An early
/// validation can leave the allocation trigger exceeded for a long time.
pub(super) fn skip_if_already_started<E: PortableAsm>(a: &mut E, skip: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr_disp32(R::V1, R::V3, d(START_COLLECTION));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, skip);
}

/// The cycle gets two Young flips for background work. Once it has
/// crossed those flips, give it a quantum before each subsequent flip.
pub(super) fn unless_flip_assist_due<E: PortableAsm>(a: &mut E, skip: E::TextLabel) {
    young_flips_since_start(a);
    a.cmp_reg_imm32(R::V0, BACKGROUND_FLIPS);
    a.jcc_label(C::Below, skip);
}

/// V0 = completed Young flips since starting the active trace.
fn young_flips_since_start<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr_disp32(R::V1, R::V3, d(START_COLLECTION));
    a.sub_reg_reg(R::V0, R::V1);
}

/// The slow allocator owns the registry gate. Take a separate rendezvous
/// for a drained trace or the next bounded slice of its weak sweep.
pub(super) fn try_finish<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let skip = a.create_text_label();
    let finish = a.create_text_label();
    for field in [RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, skip);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, finish);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    a.bind_text_label(finish);
    a.call_label(w.mark_finish);
    a.bind_text_label(skip);
}

/// At a Young or Full flip, use the standalone snapshot until relocation
/// closes. Objects allocated since its cutoff were born marked.
pub(super) fn adopt_cut<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::store_rt_imm(a, CUT, 0);
    super::store_rt_imm(a, RT_MARK_VALID, 1);
    a.bind_text_label(done);
}

/// Publish completion with a sample of the Young allocation headroom.
/// Called under the mark lock after a quantum has drained all work.
pub(super) fn complete<E: PortableAsm>(a: &mut E) {
    let same_cycle = a.create_text_label();
    let sampled = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_RELOC_CURSOR));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, same_cycle);
    a.mov_imm64(R::V0, HALF);
    a.jmp_label(sampled);
    a.bind_text_label(same_cycle);
    allocated_pages(a);
    a.bind_text_label(sampled);
    a.store_ptr_disp32(R::V3, d(RT_MARK_FINISHED_PAGES), R::V0);
    super::store_rt_imm(a, RT_MARK_DONE, 1);
}

/// V0 = the number of mutator pages used when marking completed, or a
/// full semispace when it was abandoned. Use a wide deadband to avoid
/// changing the trigger on ordinary cycle-to-cycle variation.
fn tune_trigger<E: PortableAsm>(a: &mut E) {
    let later = a.create_text_label();
    let update = a.create_text_label();
    let done = a.create_text_label();
    // An Old-triggered trace did not start at the Young watermark.
    a.load_ptr_disp32(R::V1, R::V3, d(STARTED_FOR_OLD));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, done);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_TRIGGER_PAGES));
    a.cmp_reg_imm32(R::V0, HALF as i32 / 2);
    a.jcc_label(C::Below, later);
    a.cmp_reg_imm32(R::V0, HALF as i32 * 7 / 8);
    a.jcc_label(C::Below, done);
    a.cmp_reg_imm32(R::V1, EARLIEST_TRIGGER + 1);
    a.jcc_label(C::Below, done);
    a.sub_reg_imm32(R::V1, TRIGGER_STEP);
    a.jmp_label(update);
    a.bind_text_label(later);
    a.cmp_reg_imm32(R::V1, LATEST_TRIGGER);
    a.jcc_label(C::AboveOrEqual, done);
    a.add_reg_imm32(R::V1, TRIGGER_STEP);
    a.bind_text_label(update);
    a.store_ptr_disp32(R::V3, d(RT_MARK_TRIGGER_PAGES), R::V1);
    a.bind_text_label(done);
}

pub(super) fn after_young_flip<E: PortableAsm>(a: &mut E) {
    drain(a, false);
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::store_rt_imm(a, super::RT_MARK_RELOC_CURSOR, 0);
    bump(a, super::RT_MARK_YOUNG_OVERLAPS, R::V0);
    // The allocation path increments the collection count after the flip.
    young_flips_since_start(a);
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr_disp32(R::V1, R::V3, d(MAX_YOUNG_OVERLAPS));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.store_ptr_disp32(R::V3, d(MAX_YOUNG_OVERLAPS), R::V0);
    a.bind_text_label(done);
}

/// Validate a complete mark. An unfinished mark survives Young relocation
/// and can be abandoned at a full flip, which also recycles Old addresses.
pub(super) fn drain<E: PortableAsm>(a: &mut E, full: bool) {
    let none = a.create_text_label();
    let drained = a.create_text_label();
    let tune = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, none);
    let work = if full { a.create_text_label() } else { none };
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MROOTS_PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_M_COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    a.load_ptr_disp32(R::V0, R::V3, d(super::mark_help::COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MSTACK_LEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    a.load_ptr_disp32(R::V0, R::V3, d(OLD_STACK_LEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, work);
    if full {
        a.jmp_label(drained);
        a.bind_text_label(work);
        bump(a, RT_MARK_DRAINS, R::V0);
        a.mov_imm64(R::V0, 0);
        for field in [
            RT_MARK_ACTIVE,
            RT_MARK_DONE,
            RT_MARK_VALID,
            RT_MSTACK_LEN,
            OLD_STACK_LEN,
            RT_M_COUNT,
            super::mark_help::COUNT,
            super::RT_MROOTS_PENDING,
        ] {
            a.store_ptr_disp32(R::V3, d(field), R::V0);
        }
        a.mov_imm64(R::V0, HALF);
        a.jmp_label(tune);
    }
    a.bind_text_label(drained);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_MARK_ACTIVE), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_MARK_DONE), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_MARK_VALID), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr_disp32(R::V3, d(offset_of!(super::Runtime, old_mark_limit)), R::V0);
    super::reclaim::reset_old_candidate(a, false);
    // Weak lookups must honor the completed mark before they can acquire
    // a strong reference. The relocation sweep retires its dead entries.
    super::weak::publish_mark(a);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_FINISHED_PAGES));
    a.bind_text_label(tune);
    tune_trigger(a);
    a.bind_text_label(none);
}

pub(super) fn emit_mark<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    // mark_ref: V2 = payload offset (preserved). Return nonzero in V0 if
    // it was queued. Caller holds the lock. Clobbers V1, V6..V9.
    let known = a.create_text_label();
    a.bind_text_label(w.mark_ref);
    super::starts::require(a, R::V2, R::V6, R::V7, l.fail);
    set_mark(a, R::V2, R::V6, R::V7);
    a.test_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, known);
    bump(a, RT_MARKED, R::V0);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_MSTACK_LEN));
    a.load_ptr_disp32(R::V7, R::V3, d(OLD_STACK_LEN));
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_reg(R::V0, R::V7);
    a.cmp_reg_imm32(R::V0, MSTACK_ENTRIES as i32);
    a.jcc_label(C::AboveOrEqual, l.fail);
    let young = a.create_text_label();
    a.cmp_reg_imm32(R::V2, YOUNG_END as i32);
    a.jcc_label(C::Below, young);
    push_object(a, R::V7, OLD_STACK_LEN);
    a.ret();
    a.bind_text_label(young);
    push_object(a, R::V6, RT_MSTACK_LEN);
    a.ret();
    a.bind_text_label(known);
    a.mov_imm64(R::V0, 0);
    a.ret();

    emit_mark_loop(a, w);
    super::mark_help::emit(a, w);
    emit_mark_start(a, l, w.mark_start);
    emit_mark_finish(a, l, w.mark_finish);
}

fn emit_mark_finish<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, entry: E::TextLabel) {
    let release = a.create_text_label();
    let sweep = a.create_text_label();
    a.bind_text_label(entry);
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    super::worker::lock(a, l);
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, sweep);
    // Parked mutators published their SATB buffers before they acknowledged
    // the rendezvous. Publishing this mutator's buffer can rearm tracing.
    a.call_label(l.flush_satb_locked);
    drain(a, false);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_VALID));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    super::store_rt_imm(a, RT_MARK_VALID, 0);
    super::store_rt_imm(a, CUT, CUT_SWEEP_PENDING as u64);
    bump(a, INDEPENDENT_FINISHES, R::V0);

    a.bind_text_label(sweep);
    super::weak::sweep_mark(a, release);
    super::reclaim::open_mark_job(a);
    super::store_rt_imm(a, CUT, CUT_SWEPT);
    super::worker::request_work(a);
    a.bind_text_label(release);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, MAX_FINISH_NS);
    a.ret();
}

/// Mark an overwritten or weakly loaded reference. Rearm a drained
/// marker only if it has work. The caller holds the collector lock.
pub(super) fn enqueue_barrier<E: PortableAsm>(a: &mut E, mark_ref: E::TextLabel) {
    let known = a.create_text_label();
    a.call_label(mark_ref);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, known);
    super::store_rt_imm(a, RT_MARK_DONE, 0);
    super::worker::request_work(a);
    a.bind_text_label(known);
}

/// Keep a previous referent (V2) before the overwrite. On Linux the
/// mutator owns a private buffer, which it publishes before a rendezvous.
/// The caller holds the collector lock.
pub(super) fn record_previous<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    mark_ref: E::TextLabel,
) {
    if !a.mutator_uses_tls() {
        enqueue_barrier(a, mark_ref);
        return;
    }
    let append = a.create_text_label();
    let done = a.create_text_label();
    test_mark(a, R::V2, R::V6, R::V7);
    a.jcc_label(C::NotEqual, done);
    a.load_mutator_word(R::V1, R::V3, 0, TH_SATB_TOP);
    a.cmp_reg_imm32(R::V1, SATB_CAPACITY);
    a.jcc_label(C::Below, append);
    a.call_label(l.flush_satb_locked);
    a.mov_imm64(R::V1, 0);
    a.bind_text_label(append);
    a.load_mutator_word(R::V9, R::V3, 0, TH_SELF);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V9, R::V0);
    a.store_ptr_disp32(R::V9, TH_SATB_SLOTS, R::V2);
    a.add_reg_imm32(R::V1, 1);
    a.store_mutator_word(R::V3, 0, TH_SATB_TOP, R::V1);
    a.bind_text_label(done);
}

/// The mutator either flushes before becoming blocked or, on overflow,
/// inside the barrier that already owns the worker lock. Both entry
/// points preserve all registers.
pub(super) fn emit_satb_flush<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    a.bind_text_label(l.flush_satb);
    let Some(worker) = l.worker.as_ref().filter(|_| a.mutator_uses_tls()) else {
        a.bind_text_label(l.flush_satb_locked);
        a.ret();
        return;
    };
    a.push_reg(R::V0);
    a.push_reg(R::V3);
    super::load_runtime(a, runtime);
    let empty = a.create_text_label();
    a.load_mutator_word(R::V0, R::V3, 0, TH_SATB_TOP);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    a.call_label(worker.lock);
    a.call_label(l.flush_satb_locked);
    a.call_label(worker.unlock);
    a.bind_text_label(empty);
    a.pop_reg(R::V3);
    a.pop_reg(R::V0);
    a.ret();

    a.bind_text_label(l.flush_satb_locked);
    let regs = [
        R::V0,
        R::V1,
        R::V2,
        R::V6,
        R::V7,
        R::V8,
        R::V9,
        R::V10,
        R::V11,
    ];
    for reg in regs {
        a.push_reg(reg);
    }
    a.load_mutator_word(R::V11, R::V3, 0, TH_SATB_TOP);
    a.load_mutator_word(R::V10, R::V3, 0, TH_SELF);
    a.add_reg_imm32(R::V10, TH_SATB_SLOTS);
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(next);
    a.test_reg_reg(R::V11, R::V11);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V2, R::V10, 0);
    enqueue_barrier(a, worker.mark_ref);
    a.add_reg_imm32(R::V10, 8);
    a.sub_reg_imm8(R::V11, 1);
    a.jmp_label(next);
    a.bind_text_label(done);
    a.store_mutator_word(R::V3, 0, TH_SATB_TOP, R::V11);
    for reg in regs.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// mark_loop: pop and trace objects until the stack is empty (V0 = 1) or
/// the budget runs out (V0 = 0). The overdue assist entry prefers Old
/// after finishing the same root snapshot and partial cursor. Caller holds
/// the lock. V10 preserves the queue preference across calls to mark_ref.
fn emit_mark_loop<E: PortableAsm>(a: &mut E, w: &super::worker::WorkerLabels<E::TextLabel>) {
    let resume = a.create_text_label();
    let top = a.create_text_label();
    let field_loop = a.create_text_label();
    let object_done = a.create_text_label();
    let next_field = a.create_text_label();
    let empty = a.create_text_label();
    let paused = a.create_text_label();
    let stack = a.create_text_label();
    let young_first = a.create_text_label();
    let take_young = a.create_text_label();
    let take_old = a.create_text_label();
    let take_object = a.create_text_label();
    let snapshot_done = a.create_text_label();
    a.bind_text_label(w.mark_assist_loop);
    a.push_reg(R::V10);
    a.mov_imm64(R::V10, 1);
    a.jmp_label(resume);
    a.bind_text_label(w.mark_loop);
    a.push_reg(R::V10);
    a.mov_imm64(R::V10, 0);
    a.bind_text_label(resume);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_M_COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, field_loop);
    a.bind_text_label(top);
    // The root snapshot first: one live-at-start cell per budget unit.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MROOTS_PENDING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, stack);
    super::threads::peek(
        a,
        super::threads::TH_MSNAP,
        super::RT_MROOT_REC,
        super::RT_MROOT_SCAN,
        snapshot_done,
    );
    super::scan::spend(a, paused);
    super::threads::advance(a, super::RT_MROOT_SCAN);
    a.atomic_load_acquire(R::V0, R::V2);
    // A cell holds a raw word: a reference iff it addresses the heap.
    super::enums::heap_offset(a, R::V0, R::V2, top);
    a.call_label(w.mark_ref);
    a.jmp_label(top);
    a.bind_text_label(snapshot_done);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_MROOTS_PENDING), R::V0);
    a.bind_text_label(stack);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MSTACK_LEN));
    a.load_ptr_disp32(R::V1, R::V3, d(OLD_STACK_LEN));
    a.or_reg_reg(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    super::scan::spend(a, paused);
    // Leave Old work for the helper during relocation. The overdue
    // allocation-side quantum reserves progress for Old.
    a.test_reg_reg(R::V10, R::V10);
    a.jcc_label(C::Equal, young_first);
    pop_old(a, take_young);
    a.jmp_label(take_object);
    a.bind_text_label(take_young);
    pop_young(a, empty);
    a.jmp_label(take_object);
    a.bind_text_label(young_first);
    pop_young(a, take_old);
    a.jmp_label(take_object);
    a.bind_text_label(take_old);
    pop_old(a, empty);
    a.bind_text_label(take_object);
    a.store_ptr_disp32(R::V3, d(RT_M_OBJ), R::V2);
    object_fields(a, top);
    a.store_ptr_disp32(R::V3, d(RT_M_COUNT), R::V6);
    a.store_ptr_disp32(R::V3, d(RT_M_FIELD), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_M_FIELD));
    a.load_ptr_disp32(R::V6, R::V3, d(RT_M_COUNT));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, object_done);
    super::scan::spend_field_block(a, paused);
    a.shl_reg_imm8(R::V7, 3);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_M_OBJ));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V0, R::V7, 0);
    super::fields::field_offset(a, R::V0, R::V2, next_field);
    a.call_label(w.mark_ref);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(RT_M_FIELD));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(RT_M_FIELD), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(object_done);
    super::store_rt_imm(a, RT_M_COUNT, 0);
    a.jmp_label(top);
    a.bind_text_label(empty);
    // When the helper is between batches, the primary can adopt its
    // partial object. A Full stall uses this after pausing helper claims.
    a.load_ptr_disp32(R::V0, R::V3, d(super::mark_help::INFLIGHT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, paused);
    let finished = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::mark_help::COUNT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, finished);
    for (src, dst) in [
        (super::mark_help::OBJECT, RT_M_OBJ),
        (super::mark_help::FIELD, RT_M_FIELD),
        (super::mark_help::COUNT, RT_M_COUNT),
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(src));
        a.store_ptr_disp32(R::V3, d(dst), R::V0);
    }
    super::store_rt_imm(a, super::mark_help::COUNT, 0);
    a.jmp_label(field_loop);
    a.bind_text_label(finished);
    a.mov_imm64(R::V0, 1);
    a.pop_reg(R::V10);
    a.ret();
    a.bind_text_label(paused);
    a.mov_imm64(R::V0, 0);
    a.pop_reg(R::V10);
    a.ret();
}

/// Index in V0, slot address in V1.
fn stack_slot<E: PortableAsm>(a: &mut E, len: usize) {
    a.shl_reg_imm8(R::V0, 3);
    if len == OLD_STACK_LEN {
        super::lea_rt(a, R::V1, (L.mstack + (MSTACK_ENTRIES - 1) * 8) as usize);
        a.sub_reg_reg(R::V1, R::V0);
    } else {
        super::lea_rt(a, R::V1, L.mstack as usize);
        a.add_reg_reg(R::V1, R::V0);
    }
}

fn push_object<E: PortableAsm>(a: &mut E, index: R, len: usize) {
    a.mov_reg_reg(R::V0, index);
    stack_slot(a, len);
    a.store_ptr_disp32(R::V1, 0, R::V2);
    a.mov_reg_reg(R::V0, index);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(len), R::V0);
}

/// Pop Young work into V2, or jump when the stack is empty.
pub(super) fn pop_young<E: PortableAsm>(a: &mut E, empty: E::TextLabel) {
    pop_object(a, RT_MSTACK_LEN, empty);
}

/// Pop stable Old work into V2, or jump when the stack is empty.
pub(super) fn pop_old<E: PortableAsm>(a: &mut E, empty: E::TextLabel) {
    pop_object(a, OLD_STACK_LEN, empty);
}

fn pop_object<E: PortableAsm>(a: &mut E, len: usize, empty: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(len));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(len), R::V0);
    stack_slot(a, len);
    a.load_ptr_disp32(R::V2, R::V1, 0);
}

/// Payload offset in V2. Return first and end field indices in V7 and V6,
/// or jump to `leaf` for a descriptor without reference fields.
pub(super) fn object_fields<E: PortableAsm>(a: &mut E, leaf: E::TextLabel) {
    let fields = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V1, R::V2);
    a.load_ptr_disp32(R::V0, R::V1, DESCRIPTOR);
    a.load_ptr_disp32(R::V6, R::V1, PAYLOAD);
    a.shr_reg_imm8(R::V6, 3);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, leaf);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
}

/// mark_start (mutator, from `alloc`): the snapshot pause.
fn emit_mark_start<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, entry: E::TextLabel) {
    let busy = a.create_text_label();
    let clean = a.create_text_label();
    let release = a.create_text_label();
    a.bind_text_label(entry);
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    // Nothing is open, so the worker is idle and the lock free; if it is
    // not (the worker is on its way to park), start at a later allocation.
    super::worker::try_lock(a, l);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, busy);
    a.load_ptr_disp32(R::V0, R::V3, d(CUT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, clean);
    a.cmp_reg_imm8(R::V0, CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, release);
    // All weak slices have closed. Stop black allocation before clearing
    // the previous bitmap. Keep the Old start pending until that job ends.
    super::store_rt_imm(a, CUT, 0);
    super::reclaim::open_mark_reset_job(a, l);
    super::worker::request_work(a);
    a.jmp_label(release);
    a.bind_text_label(clean);
    // The bitmap is already clear: fresh from the mapping, or zeroed by
    // the reclamation job of the phase that used it.
    a.mov_imm64(R::V0, 0);
    for field in [
        RT_MSTACK_LEN,
        OLD_STACK_LEN,
        RT_M_COUNT,
        super::mark_help::COUNT,
        RT_MARK_DONE,
        RT_MARK_FINISHED_PAGES,
        super::RT_MARK_RELOC_CURSOR,
        RT_MARK_VALID,
    ] {
        a.store_ptr_disp32(R::V3, d(field), R::V0);
    }
    a.mov_imm64(R::V0, 1);
    // The per-page liveness tag must not wrap and match old table entries.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARK_CYCLES));
    a.mov_imm64(R::V2, u32::MAX as u64);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, l.fail);
    a.store_ptr_disp32(R::V3, d(RT_MARK_ACTIVE), R::V0);
    a.store_ptr_disp32(R::V3, d(super::RT_MBITS_DIRTY), R::V0);
    bump(a, RT_MARK_CYCLES, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(START_COLLECTION), R::V0);
    record_start_pressure(a);
    // The root snapshot is not taken here: the cells live now, [1,
    // cell_sp], are marked by `mark_loop` while the mutator runs, and until
    // it has visited them all a cell that loses a reference marks it first
    // (`roots::satb_root`). Cells pushed later hold objects that are
    // reachable from the snapshot or born marked.
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(super::RT_MROOTS_PENDING), R::V0);
    super::threads::snapshot(
        a,
        super::threads::TH_MSNAP,
        super::RT_MROOT_REC,
        super::RT_MROOT_SCAN,
    );
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_LIT_MARK), R::V0);
    a.call_label(l.literals);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_LIT_MARK), R::V0);
    super::worker::request_work(a);
    a.bind_text_label(release);
    super::worker::unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_MARK_START);
    a.bind_text_label(busy);
    super::threads::start(a, l);
    a.ret();
}
