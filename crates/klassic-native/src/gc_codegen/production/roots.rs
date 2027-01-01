//! Frame roots (LIFO FrameRoots, processed lazily by the relocation scan
//! and guarded by a root load barrier) and the `--gc-log` heap walk.
//!
//! A cell holds the raw payload address (or null, or any non-heap word),
//! so the backend reads and writes it inline: the routines here are the
//! slow paths (`root_load` while a relocation phase is open, `root_store`
//! while a mark cycle is taking its root snapshot) and the scope entry and
//! exit. The collector recognises a reference by the heap range.
use super::header::ObjectHeader;
use super::{
    FrameRoot, HeapGeometry, Labels, RT_CELL_LIMIT, RT_CELL_TOP, RT_CELLS, RT_HEALED, RT_HEAP_BASE,
    RT_NEXT_PAGE, RT_OBJECTS, RT_PAGES_USED, RT_PHASE_OPEN, RT_ROOT_CELL, RT_ROOT_SCAN,
    RT_SPACE_BASE, RT_SPACE_END, RT_VERIFIED, d,
    enums::heap_offset,
    load_runtime,
    threads::{TH_CELLS, TH_LIMIT, TH_ROOT_WMARK, TH_SELF, TH_TOP},
};
use crate::gc_abi::{AllocationPage, OBJECT_PUBLISHED};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const ROOT_SATB: usize = offset_of!(super::Runtime, root_satb);

/// The caller-saved registers a slow path may clobber beyond the ones its
/// routine saved on entry.
const SCRATCH: [R; 9] = [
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

fn push_all<E: PortableAsm>(a: &mut E, regs: &[R]) {
    for reg in regs {
        a.push_reg(*reg);
    }
}

fn pop_all<E: PortableAsm>(a: &mut E, regs: &[R]) {
    for reg in regs.iter().rev() {
        a.pop_reg(*reg);
    }
}

/// `SCRATCH` without `saved`.
fn rest(saved: &[R]) -> Vec<R> {
    SCRATCH
        .into_iter()
        .filter(|reg| !saved.contains(reg))
        .collect()
}

/// Snapshot-at-the-beginning for frame roots (worker builds): while either
/// mark lane is still taking its root snapshot, the reference a cell is
/// about to lose is recorded before the overwrite, as in `field_store`.
/// The common case is one load and a branch (`scratch` is clobbered); the
/// slow path keeps `cell` and the registers in `live`.
fn satb_root<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    cell: R,
    scratch: R,
    live: &[R],
    pop: bool,
) {
    if l.worker.is_none() {
        return;
    }
    let skip = a.create_text_label();
    a.load_ptr(scratch, R::V3, d(super::lane::ROOTS_ANY_PENDING));
    a.test_reg_reg(scratch, scratch);
    a.jcc_label(C::Equal, skip);
    if a.mutator_uses_tls() {
        // Cells at or above the watermark hold no unrecorded snapshot
        // value: they were pushed after the snapshot or popped (and so
        // recorded) since. Only this mutator reads or writes it.
        a.load_mutator_word(scratch, R::V3, 0, TH_ROOT_WMARK);
        a.cmp_reg_reg(cell, scratch);
        a.jcc_label(C::AboveOrEqual, skip);
        if pop {
            // Cells are LIFO: every cell above this one was popped since
            // the snapshot, so this is the lowest cell touched by a pop.
            a.store_mutator_word(R::V3, 0, TH_ROOT_WMARK, cell);
        }
    }
    push_all(a, live);
    record_root(a, l, cell);
    pop_all(a, live);
    a.bind_text_label(skip);
}

/// Save a pending snapshot word before clearing its cell. Keeps the cursor.
fn record_root<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, cell: R) {
    let w = l.worker.as_ref().expect("pending snapshot");
    let g = &l.geo;
    let done = a.create_text_label();
    a.push_reg(cell);
    a.atomic_load_acquire(R::V0, cell);
    heap_offset(a, g, R::V0, R::V2, done);
    if l.timing || l.verify_heap {
        a.increment_shared_word(R::V3, d(ROOT_SATB), R::V0);
    }
    if super::mark::records_without_lock(a, l) {
        // Only this mutator stores to its cells, so the old word read above
        // is the one the store replaces: buffer it without the lock.
        super::mark::record_previous_unlocked(a, l);
    } else {
        a.call_label(w.lock);
        super::mark::record_previous(a, l);
        a.call_label(w.unlock);
    }
    a.bind_text_label(done);
    a.pop_reg(cell);
}

/// Frame-root entry points. A cell is one word of reference bits that only
/// the mutator stores to; the collector reads it and heals it by CAS. These
/// run at every managed variable access and scope exit, so each saves only
/// the registers its common path uses and its slow path saves the rest.
pub(super) fn emit_roots<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    // root_adopt: V0 = slot address (clobbered); the slot holds a payload
    // address or null. The next cell above the top takes the value and the
    // slot takes the cell. Popped cells are reused in LIFO order.
    let saved = [R::V1, R::V2, R::V3];
    let reserve = a.create_text_label();
    let have = a.create_text_label();
    a.bind_text_label(l.root_adopt);
    push_all(a, &saved);
    load_runtime(a, runtime);
    a.load_mutator_word(R::V1, R::V3, d(RT_CELL_TOP), TH_TOP);
    a.add_reg_imm32(R::V1, d(size_of::<FrameRoot>()));
    a.load_mutator_word(R::V2, R::V3, d(RT_CELL_LIMIT), TH_LIMIT);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, reserve);
    a.bind_text_label(have);
    // A popped (or fresh) cell is null, so nothing is overwritten.
    a.load_ptr(R::V2, R::V0, 0);
    a.atomic_store_release(R::V1, R::V2);
    a.store_mutator_word(R::V3, d(RT_CELL_TOP), TH_TOP, R::V1);
    a.store_ptr(R::V0, 0, R::V1);
    pop_all(a, &saved);
    a.ret();
    a.bind_text_label(reserve);
    // Only a non-main Windows thread can grow its committed prefix.
    if let Some(commit) = l.mutators.as_ref().and_then(|hooks| hooks.commit_cells) {
        let main = a.create_text_label();
        super::lea_rt(a, R::V1, super::RT_THREADS);
        a.load_mutator_word(R::V2, R::V3, 0, TH_SELF);
        a.cmp_reg_reg(R::V1, R::V2);
        a.jcc_label(C::Equal, main);
        push_all(a, &[R::V0, R::V7]);
        a.load_mutator_word(R::V7, R::V3, d(RT_CELL_LIMIT), TH_LIMIT);
        a.mov_imm64(R::V1, super::threads::CELLS_STEP as u64);
        a.call_label(commit);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, l.metadata_oom);
        a.add_reg_imm32(R::V7, super::threads::CELLS_STEP);
        a.store_mutator_word(R::V3, d(RT_CELL_LIMIT), TH_LIMIT, R::V7);
        pop_all(a, &[R::V0, R::V7]);
        a.load_mutator_word(R::V1, R::V3, d(RT_CELL_TOP), TH_TOP);
        a.add_reg_imm32(R::V1, d(size_of::<FrameRoot>()));
        a.jmp_label(have);
        a.bind_text_label(main);
    }
    if let Some(overflow) = l.stack_overflow {
        // Reproduce the frame record expected by the overflow handler.
        pop_all(a, &saved);
        a.push_reg(R::V5);
        a.jmp_label(overflow);
    } else {
        a.jmp_label(l.fail);
    }

    // root_pop: clear the top frame cell and pop it.
    let saved = [R::V0, R::V1, R::V3];
    a.bind_text_label(l.root_pop);
    push_all(a, &saved);
    load_runtime(a, runtime);
    a.load_mutator_word(R::V1, R::V3, d(RT_CELL_TOP), TH_TOP);
    a.load_mutator_word(R::V0, R::V3, d(RT_CELLS), TH_CELLS);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, l.fail);
    satb_root(a, l, R::V1, R::V0, &rest(&saved), true);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.sub_reg_imm8(R::V1, size_of::<FrameRoot>() as i8);
    a.store_mutator_word(R::V3, d(RT_CELL_TOP), TH_TOP, R::V1);
    pop_all(a, &saved);
    a.ret();

    emit_pop_n(a, l, runtime);

    // root_store: V0 = payload address or null, V1 = slot address.
    let saved = [R::V0, R::V1, R::V2, R::V6, R::V3];
    a.bind_text_label(l.root_store);
    push_all(a, &saved);
    load_runtime(a, runtime);
    a.load_ptr(R::V1, R::V1, 0);
    // The slow path must also keep the value about to be stored (V0).
    let mut live = rest(&saved);
    live.push(R::V0);
    satb_root(a, l, R::V1, R::V2, &live, false);
    a.atomic_store_release(R::V1, R::V0);
    pop_all(a, &saved);
    a.ret();

    // root_load: V0 = cell pointer -> V0 = payload address or null. While
    // a relocation phase is open the cell may still name a from-space
    // object the scan has not reached: relocate it (or take the winner's
    // copy) and heal the cell, so the mutator never sees from-space.
    let saved = [R::V1, R::V2, R::V6, R::V3];
    let others = [R::V7, R::V8, R::V9, R::V10, R::V11];
    let decoded = a.create_text_label();
    let settled = a.create_text_label();
    let hit = a.create_text_label();
    a.bind_text_label(l.root_load);
    push_all(a, &saved);
    load_runtime(a, runtime);
    a.mov_reg_reg(R::V1, R::V0);
    a.atomic_load_acquire(R::V0, R::V1);
    a.load_ptr(R::V2, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, decoded);
    push_all(a, &others);
    a.mov_reg_reg(R::V10, R::V1);
    // V1 = heap offset of the referent (anything else is not a reference).
    a.mov_reg_reg(R::V7, R::V0);
    heap_offset(a, g, R::V7, R::V1, settled);
    let old = a.create_text_label();
    super::scan::young_from_member(a, g, R::V1, R::V2, R::V7, old);
    a.jmp_label(hit);
    a.bind_text_label(old);
    super::scan::branch_if_full_old_source(a, R::V1, R::V2, hit);
    // ... or a page of an open sparse relocation set.
    super::reloc_set::member(a, g, R::V1, R::V2, settled);
    a.bind_text_label(hit);
    a.push_reg(R::V0);
    a.push_reg(R::V10);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, super::ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(l.forward);
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V1);
    a.increment_shared_word(R::V3, d(RT_HEALED), R::V1);
    a.pop_reg(R::V10);
    a.mov_reg_reg(R::V1, R::V0);
    a.pop_reg(R::V0);
    if l.worker.is_some() {
        // Only the scan's heal of the same cell can intervene; it stores
        // the same copy, so a failed CAS changes nothing.
        a.atomic_compare_exchange(R::V10, R::V1);
    } else {
        a.store_ptr(R::V10, 0, R::V1);
    }
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(settled);
    pop_all(a, &others);
    a.bind_text_label(decoded);
    pop_all(a, &saved);
    a.ret();
}

/// Pop V0 roots. Interrupting this routine with a new snapshot is impossible:
/// there is no safepoint. Record the unvisited part before any word is lost,
/// then clear all the cells and publish the top once.
fn emit_pop_n<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, runtime: E::DataLabel) {
    const STRIDE: i8 = size_of::<FrameRoot>() as i8;
    let saved = [R::V0, R::V1, R::V2, R::V3];
    let done = a.create_text_label();
    let clear = a.create_text_label();
    let each = a.create_text_label();
    a.bind_text_label(l.root_pop_n);
    push_all(a, &saved);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    load_runtime(a, runtime);
    a.load_mutator_word(R::V1, R::V3, d(RT_CELL_TOP), TH_TOP);
    a.load_mutator_word(R::V2, R::V3, d(RT_CELLS), TH_CELLS);
    a.sub_reg_reg(R::V1, R::V2);
    a.shr_reg_imm8(R::V1, STRIDE.trailing_zeros() as u8);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, l.fail);
    a.shl_reg_imm8(R::V1, STRIDE.trailing_zeros() as u8);
    a.add_reg_reg(R::V1, R::V2);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V0, STRIDE.trailing_zeros() as u8);
    a.sub_reg_reg(R::V2, R::V0);
    if l.worker.is_some() {
        a.load_ptr(R::V0, R::V3, d(super::lane::ROOTS_ANY_PENDING));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, clear);
        let live = rest(&saved);
        push_all(a, &live);
        a.push_reg(R::V1);
        // V1 descends over the intersection with the pending snapshot.
        // The watermark is exclusive and can sit below the current top.
        if a.mutator_uses_tls() {
            let below_watermark = a.create_text_label();
            a.load_mutator_word(R::V0, R::V3, 0, TH_ROOT_WMARK);
            a.cmp_reg_reg(R::V1, R::V0);
            a.jcc_label(C::Below, below_watermark);
            a.mov_reg_reg(R::V1, R::V0);
            // A newly attached thread has a zero watermark.
            a.cmp_reg_reg(R::V2, R::V1);
            let empty = a.create_text_label();
            a.jcc_label(C::AboveOrEqual, empty);
            a.sub_reg_imm8(R::V1, STRIDE);
            a.bind_text_label(below_watermark);
            a.mov_reg_reg(R::V0, R::V2);
            a.add_reg_imm32(R::V0, STRIDE.into());
            a.store_mutator_word(R::V3, 0, TH_ROOT_WMARK, R::V0);
            a.bind_text_label(empty);
        }
        let record = a.create_text_label();
        let recorded = a.create_text_label();
        a.bind_text_label(record);
        a.cmp_reg_reg(R::V2, R::V1);
        a.jcc_label(C::AboveOrEqual, recorded);
        a.push_reg(R::V2);
        record_root(a, l, R::V1);
        a.pop_reg(R::V2);
        a.sub_reg_imm8(R::V1, STRIDE);
        a.jmp_label(record);
        a.bind_text_label(recorded);
        a.pop_reg(R::V1);
        pop_all(a, &live);
    }
    a.bind_text_label(clear);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(each);
    a.atomic_store_release(R::V1, R::V0);
    a.sub_reg_imm8(R::V1, STRIDE);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Above, each);
    a.store_mutator_word(R::V3, d(RT_CELL_TOP), TH_TOP, R::V1);
    a.bind_text_label(done);
    pop_all(a, &saved);
    a.ret();
}

/// The frame-root part of a relocation scan pass (V3 = runtime, the scanner
/// holds the collector lock or is the only thread): the cells that were
/// live at the pause, from `root_scan` on. A cell that still names a
/// from-space object is relocated and healed by a CAS, so a store or pop
/// by the mutator in between simply wins (it only ever stores to-space
/// references). Cells pushed after the pause need no visit. Jumps to
/// `paused` when the budget runs out.
pub(super) fn scan_cells<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    paused: E::TextLabel,
) {
    let g = &l.geo;
    let entry = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(entry);
    super::threads::peek(
        a,
        super::threads::TH_SNAP,
        super::RT_ROOT_REC,
        RT_ROOT_SCAN,
        done,
    );
    super::scan::spend(a, paused);
    super::threads::advance(a, super::RT_ROOT_REC, RT_ROOT_SCAN);
    a.store_ptr(R::V3, d(RT_ROOT_CELL), R::V2);
    a.atomic_load_acquire(R::V0, R::V2);
    super::worker::remember_read(a, l);
    heap_offset(a, g, R::V0, R::V1, next);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, super::ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(fwd);
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V1);
    a.load_ptr(R::V2, R::V3, d(RT_ROOT_CELL));
    super::worker::heal(a, l, next);
    a.bind_text_label(next);
    a.jmp_label(entry);
    a.bind_text_label(done);
}

/// Walk pages [0, next_page) object by object: count objects and headers
/// that carry the raw-bytes descriptor in the PUBLISHED state.
pub(super) fn emit_verify<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    a.bind_text_label(l.verify);
    a.push_reg(R::V3);
    load_runtime(a, runtime);
    a.call_label(l.flush_remembered);
    a.call_label(l.flush_satb);
    let finish = a.create_text_label();
    let retry = a.create_text_label();
    let settled = a.create_text_label();
    a.bind_text_label(finish);
    super::worker::lock(a, l);
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, settled);
    if l.worker.is_some() {
        // Exit-time logging also settles an open relocation. Its closing
        // stop cannot finish while a helper or the Old boundary walk
        // still uses from-space.
        super::mark_help::if_inflight(a, retry);
        super::page_help::if_inflight(a, retry);
        super::old_boundary::step(a, l, super::QUANTUM_OBJECTS, retry);
    }
    super::worker::finish_with_rendezvous(a, l);
    a.bind_text_label(retry);
    super::worker::unlock(a, l);
    a.jmp_label(finish);
    a.bind_text_label(settled);
    a.call_label(l.publish_pending);
    let walk_heap = a.create_text_label();
    if l.verify_heap {
        // A dead Old run can lose its starts before the walk neutralizes
        // dead holders on later pages. Verify the settled heap while the
        // worker lock still excludes new reclamation work.
        a.call_label(l.reclaim_all);
        super::store_rt_imm(a, offset_of!(super::Runtime, verify_fields), 0);
        super::lea_rt(a, R::V7, g.layout.verify_starts as usize);
        a.mov_imm64(R::V1, g.object_start_words);
        a.call_label(l.zero);
    }
    a.call_label(walk_heap);
    if l.verify_heap {
        super::store_rt_imm(a, offset_of!(super::Runtime, verify_fields), 1);
        a.call_label(walk_heap);
        verify_remembered(a, l);
        super::reclaim::verify_old_candidate(a, g, l.fail);
        a.load_ptr(R::V0, R::V3, d(super::RT_UNMARKED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, l.fail);
    }
    super::worker::unlock(a, l);
    a.pop_reg(R::V3);
    a.ret();

    let pages = a.create_text_label();
    let verify_range = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(walk_heap);
    // Walk the current semispace: the TLAB's pages [space_base, next_page)
    // and the worker's pages [copy_low, space_end).
    a.load_ptr(R::V9, R::V3, d(RT_SPACE_BASE)); // page index
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.sub_reg_reg(R::V0, R::V9);
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_END));
    a.add_reg_reg(R::V0, R::V1);
    super::copy::load_copy_low(a, R::V1);
    a.sub_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(RT_PAGES_USED), R::V0);
    a.mov_imm64(R::V10, 0); // objects
    a.mov_imm64(R::V11, 0); // published
    let walk = a.create_text_label();
    a.bind_text_label(pages);
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::Below, walk);
    super::copy::load_copy_low(a, R::V0);
    a.cmp_reg_reg(R::V9, R::V0);
    a.jcc_label(C::AboveOrEqual, walk);
    a.mov_reg_reg(R::V9, R::V0);
    a.jmp_label(pages);
    a.bind_text_label(walk);
    super::scan::page_ptr(a, R::V8, R::V9, R::V0);
    a.load_ptr(R::V6, R::V8, d(offset_of!(AllocationPage, start)));
    a.load_ptr(R::V7, R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.call_label(verify_range);
    a.add_reg_imm32(R::V9, 1);
    a.jmp_label(pages);
    a.bind_text_label(done);
    a.store_ptr(R::V3, d(RT_OBJECTS), R::V10);
    a.store_ptr(R::V3, d(RT_VERIFIED), R::V11);
    // Old has a contiguous allocation range. The joined mutators and the
    // closed relocation phase leave no unfinished reservations in it.
    a.load_ptr(R::V6, R::V3, d(super::RT_OLD_BASE));
    a.load_ptr(R::V7, R::V3, d(super::RT_OLD_TOP));
    a.mov_imm64(R::V10, 0);
    a.mov_imm64(R::V11, 0);
    a.call_label(verify_range);
    a.store_ptr(R::V3, d(offset_of!(super::Runtime, old_objects)), R::V10);
    a.store_ptr(R::V3, d(offset_of!(super::Runtime, old_verified)), R::V11);
    a.ret();

    // V6..V7 = occupied extent in heap offsets, V10/V11 = running counts.
    let unpublished = a.create_text_label();
    let descriptor_ok = a.create_text_label();
    let complete = a.create_text_label();
    let invalid_header = if l.verify_heap { l.fail } else { unpublished };
    a.bind_text_label(verify_range);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Equal, complete);
    a.jcc_label(C::Above, l.fail);
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V6);
    a.cmp_reg_imm32(R::V0, d(size_of::<ObjectHeader>() + 16));
    a.jcc_label(C::Below, l.fail);
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V1, R::V6);
    a.add_reg_imm32(R::V10, 1);
    a.load_ptr(R::V2, R::V1, d(offset_of!(ObjectHeader, descriptor_id)));
    for tag in [1, 2, 4] {
        a.cmp_reg_imm8(R::V2, tag);
        a.jcc_label(C::Equal, descriptor_ok);
    }
    a.jmp_label(invalid_header);
    a.bind_text_label(descriptor_ok);
    a.load_ptr(R::V2, R::V1, d(offset_of!(ObjectHeader, about)));
    a.and_reg_imm32(R::V2, super::header::STATE_MASK);
    a.cmp_reg_imm8(R::V2, OBJECT_PUBLISHED as i8);
    a.jcc_label(C::NotEqual, invalid_header);
    a.add_reg_imm32(R::V11, 1);
    a.bind_text_label(unpublished);
    // Next object: header + max(16, round_up(payload, 16)).
    let sized = a.create_text_label();
    super::header::load_size(a, R::V2, R::V1, super::header::AT_HEADER);
    a.sub_reg_imm8(R::V0, size_of::<ObjectHeader>() as i8);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::Above, l.fail);
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V2, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    if l.verify_heap {
        verify_object(a, l);
    }
    a.add_reg_reg(R::V6, R::V2);
    a.jmp_label(verify_range);
    a.bind_text_label(complete);
    a.ret();
}

/// Object-start bitmap address and bit for a heap payload offset.
/// Clobbers the shift-count register V1.
fn verify_start_bit<E: PortableAsm>(a: &mut E, g: &HeapGeometry, offset: R, address: R, mask: R) {
    super::starts::location(a, g.layout.verify_starts, offset, address, mask);
}

/// At exit, first index every active object by its payload address, then
/// validate pointer fields against that complete inventory. V1 = header
/// address, V2 = footprint, V6 = header offset. Preserves the walk state.
fn verify_object<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    use super::copy::HEADER;

    let scan = a.create_text_label();
    let field = a.create_text_label();
    let next = a.create_text_label();
    let restore = a.create_text_label();
    let done = a.create_text_label();
    a.push_reg(R::V1);
    a.push_reg(R::V2);
    a.load_ptr(R::V0, R::V3, d(offset_of!(super::Runtime, verify_fields)));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, scan);
    // A lost relocation attempt leaves a published filler.
    a.load_ptr(R::V0, R::V1, d(offset_of!(ObjectHeader, about)));
    super::header::unless_object(a, R::V0, done);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, HEADER);
    super::starts::require(a, g, R::V0, R::V0, R::V2, l.fail);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, HEADER);
    verify_start_bit(a, g, R::V0, R::V0, R::V2);
    a.load_ptr(R::V1, R::V0, 0);
    a.or_reg_reg(R::V1, R::V2);
    a.store_ptr(R::V0, 0, R::V1);
    a.jmp_label(done);

    a.bind_text_label(scan);
    a.load_ptr(R::V0, R::V1, d(offset_of!(ObjectHeader, descriptor_id)));
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::Equal, done);
    for reg in [R::V8, R::V9, R::V10] {
        a.push_reg(reg);
    }
    a.mov_reg_reg(R::V8, R::V1);
    a.add_reg_imm32(R::V8, HEADER);
    super::header::load_size(a, R::V9, R::V8, super::header::AT_PAYLOAD);
    a.and_reg_imm32(R::V9, -8);
    a.add_reg_reg(R::V9, R::V8);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, field);
    a.add_reg_imm32(R::V8, 8); // the list length is a scalar
    a.bind_text_label(field);
    a.cmp_reg_reg(R::V8, R::V9);
    a.jcc_label(C::AboveOrEqual, restore);
    a.load_ptr(R::V0, R::V8, 0);
    verify_reference(a, l, next, false);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, 8);
    a.jmp_label(field);
    a.bind_text_label(restore);
    for reg in [R::V10, R::V9, R::V8] {
        a.pop_reg(reg);
    }
    a.bind_text_label(done);
    a.pop_reg(R::V2);
    a.pop_reg(R::V1);
}

/// Verify every slot still tracked by the current remembered set. Dead
/// Old holders can stay resident with untracked stale Young references.
fn verify_remembered<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let entry = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V8, R::V3, d(super::RT_REMSET_BASE));
    a.add_reg_reg(R::V8, R::V3);
    a.load_ptr(R::V9, R::V3, d(super::RT_REMSET_LEN));
    a.cmp_reg_u64(R::V9, l.geo.remset_entries);
    a.jcc_label(C::Above, l.fail);
    a.bind_text_label(entry);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V0, R::V8, 0);
    super::remset::checked_entry(a, l, false);
    a.mov_reg_reg(R::V2, R::V0);
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.add_reg_imm32(R::V1, super::copy::HEADER);
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::Below, l.fail);
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_TOP));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, l.fail);
    a.load_ptr(R::V0, R::V0, 0);
    verify_reference(a, l, next, true);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, 8);
    a.sub_reg_imm8(R::V9, 1);
    a.jmp_label(entry);
    a.bind_text_label(done);
}

/// V0 = field bits. Clobbers V0, V1, V2, V10. An ordinary field check
/// takes V6 = holder offset. Only the remembered set can prove which
/// Old-to-Young slots are still tracked after dropping dead holders.
fn verify_reference<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    done: E::TextLabel,
    remembered: bool,
) {
    let g = &l.geo;
    let external = a.create_text_label();
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.bt_reg_imm8(R::V0, 0);
    a.jcc_label(C::Below, external);
    super::fields::field_offset(a, g, R::V0, R::V2, l.fail);
    if !remembered {
        let check = a.create_text_label();
        super::scan::page_generation(a, g, R::V6, R::V1);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, check);
        super::scan::page_generation(a, g, R::V2, R::V1);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, done);
        a.bind_text_label(check);
    }
    verify_start_bit(a, g, R::V2, R::V0, R::V10);
    a.load_ptr(R::V1, R::V0, 0);
    a.test_reg_reg(R::V1, R::V10);
    a.jcc_label(C::Equal, l.missing_heap_target);
    if !remembered {
        a.mov_reg_reg(R::V1, R::V2);
        a.mov_reg_reg(R::V2, R::V8);
        a.call_label(l.check_old_edge);
    }
    a.jmp_label(done);
    a.bind_text_label(external);
    a.shr_reg_imm8(R::V0, 1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, l.fail);
    super::fields::heap_offset(a, g, R::V0, R::V2, done);
    a.jmp_label(l.fail);
}
