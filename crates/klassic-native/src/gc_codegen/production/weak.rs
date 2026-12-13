//! Runtime weak handles of `--gc=generational` (G14).
//!
//! The weak table allocates chunks on demand. Each entry holds the payload
//! address of a heap object (0: vacant) and a generation. A handle is the
//! entry's index with the generation it had when the handle was made in
//! the upper half. Clearing an entry bumps the generation and links the
//! vacant entry into a free list. Allocation pops that list before extending
//! the table. An entry whose generation is exhausted stays vacant forever.
//!
//! A validated mark publishes the epoch that weak lookups must honor
//! before they can acquire strong references. This does not scan the table.
//! The relocation sweep clears entries rejected by the mark and entries
//! whose referents in the evacuated space did not move. Parallel mutators
//! resume between bounded slices while the mark bits and forwarding state
//! are still available.
//!
//! `weak_load_into` publishes the referent in a registered empty RootCell, so it is a
//! load barrier and a marking barrier at once: through `root_load` an
//! object of the space being evacuated is relocated first (the entry is
//! healed like a RootCell), and while a mark cycle is open the referent is
//! marked, since nothing else would make the mark reach an object that was
//! only weakly reachable when the snapshot was taken. `weak_alive` does
//! neither, so asking does not keep the referent alive.
//!
//! Handle operations are called by running, registered mutators and
//! serialize lookup, publication and explicit release. GC sweeps run
//! with every mutator stopped.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE, RT_RO_HI, RT_RO_LO, RT_RY_HI, RT_RY_LO, RT_WEAK,
    RT_WEAK_CLEARED, RT_WEAK_FREE, RT_WEAK_LEN,
    copy::{DESCRIPTOR, bump, forward_target, unless_forwarded},
    d,
    fields::heap_offset,
    load_runtime,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const WEAK_CHUNKS: usize = 1024;
const CHUNK_SHIFT: u8 = 12;
pub(super) const CHUNK_ENTRIES: usize = 1 << CHUNK_SHIFT;
const MAX_ENTRIES: usize = WEAK_CHUNKS * CHUNK_ENTRIES;
const CHUNK_BYTES: usize = CHUNK_ENTRIES * 16;
/// The high 32 bits of the generation word hold a live entry's validated mark
/// epoch or a free entry's one-based next index.
const GENERATION: i32 = 8;
const SWEEP_CURSOR: usize = offset_of!(super::Runtime, weak_sweep_cursor);
const MARK_EPOCH: i32 = offset_of!(super::Runtime, weak_mark_epoch) as i32;
const SWEEP_QUANTUM: i32 = 128;
pub(super) const MARK_SWEEP_YIELDS: usize = offset_of!(super::Runtime, weak_mark_yields);
pub(super) const RELOCATION_YIELDS: usize = offset_of!(super::Runtime, weak_relocation_yields);

pub(super) fn begin_relocation<E: PortableAsm>(a: &mut E) {
    super::store_rt_imm(a, SWEEP_CURSOR, 0);
}

/// Publish the weak liveness cutoff at mark validation, with the mutators
/// stopped. The bitmap stays available through the weak sweep.
pub(super) fn publish_mark<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(super::epoch_wrap::MARK_TAG));
    a.store_ptr_disp32(R::V3, MARK_EPOCH, R::V0);
    super::store_rt_imm(a, SWEEP_CURSOR, 0);
}

/// `entry = address of entry `index`` (`index` is clobbered).
fn entry_at<E: PortableAsm>(a: &mut E, entry: R, index: R) {
    chunk_slot(a, entry, index);
    a.load_ptr_disp32(entry, entry, 0);
    a.and_reg_imm32(index, (CHUNK_ENTRIES - 1) as i32);
    a.shl_reg_imm8(index, 4);
    a.add_reg_reg(entry, index);
}

fn chunk_slot<E: PortableAsm>(a: &mut E, dst: R, index: R) {
    a.mov_reg_reg(dst, index);
    a.shr_reg_imm8(dst, CHUNK_SHIFT);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.add_reg_imm32(dst, d(RT_WEAK));
}

/// The entry at `entry` (index V10) loses its referent and its handles.
fn clear<E: PortableAsm>(a: &mut E, entry: R) {
    let retired = a.create_text_label();
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(entry, 0, R::V0);
    a.load_ptr_disp32(R::V0, entry, GENERATION);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.mov_imm64(R::V1, u32::MAX.into());
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, retired);
    a.add_reg_imm32(R::V0, 1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_WEAK_FREE));
    a.shl_reg_imm8(R::V1, 32);
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(entry, GENERATION, R::V0);
    a.mov_reg_reg(R::V1, R::V10);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_WEAK_FREE), R::V1);
    a.bind_text_label(retired);
}

/// Walk the live entries: `body` runs with V11 = the entry and V0 = its
/// non-null referent, and may clobber everything but V10, V11 and V3.
fn each<E: PortableAsm>(
    a: &mut E,
    resume: Option<(E::TextLabel, usize)>,
    body: impl FnOnce(&mut E, E::TextLabel),
) {
    let entries = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    if resume.is_some() {
        a.load_ptr_disp32(R::V10, R::V3, d(SWEEP_CURSOR));
    } else {
        a.mov_imm64(R::V10, 0);
    }
    a.bind_text_label(entries);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_WEAK_LEN));
    a.cmp_reg_reg(R::V10, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    if let Some((resume, yields)) = resume {
        let visit = a.create_text_label();
        a.load_ptr_disp32(R::V1, R::V3, d(SWEEP_CURSOR));
        a.add_reg_imm32(R::V1, SWEEP_QUANTUM);
        a.cmp_reg_reg(R::V10, R::V1);
        a.jcc_label(C::Below, visit);
        a.store_ptr_disp32(R::V3, d(SWEEP_CURSOR), R::V10);
        bump(a, yields, R::V0);
        a.jmp_label(resume);
        a.bind_text_label(visit);
    }
    a.mov_reg_reg(R::V0, R::V10);
    entry_at(a, R::V11, R::V0);
    a.load_ptr_disp32(R::V0, R::V11, 0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, next);
    body(a, next);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V10, 1);
    a.jmp_label(entries);
    a.bind_text_label(done);
}

/// While relocation consumes a valid Young cut (`young_lane.rs`), a Young
/// referent (V0, preserved) the cut left unmarked is dead. Otherwise the
/// relocation sweep clears an entry whose Young referent it did not copy.
fn admit_young<E: PortableAsm>(a: &mut E, g: &HeapGeometry, dead: E::TextLabel) {
    let keep = a.create_text_label();
    let unmarked = a.create_text_label();
    let scratch = [R::V0, R::V1, R::V2, R::V6, R::V7, R::V8];
    a.load_ptr_disp32(R::V2, R::V3, d(super::lane::YOUNG.valid));
    a.test_reg_reg(R::V2, R::V2);
    let done = a.create_text_label();
    a.jcc_label(C::Equal, done);
    push_all(a, &scratch);
    a.mov_reg_reg(R::V1, R::V0);
    heap_offset(a, g, R::V1, R::V8, keep);
    super::scan::page_generation(a, g, R::V8, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::NotEqual, keep);
    super::mark::test_mark(a, g, R::V8, R::V6, R::V7);
    a.jcc_label(C::Equal, unmarked);
    a.bind_text_label(keep);
    pop_all(a, &scratch);
    a.jmp_label(done);
    a.bind_text_label(unmarked);
    pop_all(a, &scratch);
    a.jmp_label(dead);
    a.bind_text_label(done);
}

/// A pre-cut entry must pass the frozen mark before being used or healed.
/// Publish the admission before healing can replace the pre-cut address.
/// The reader loads the referent with acquire ordering before checking the
/// stamp, so seeing a healed address also sees its admission.
fn admit<E: PortableAsm>(a: &mut E, g: &HeapGeometry, entry: R, dead: E::TextLabel) {
    admit_young(a, g, dead);
    let done = a.create_text_label();
    let live = a.create_text_label();
    let unmarked = a.create_text_label();
    let restore = a.create_text_label();
    let scratch = [R::V0, R::V1, R::V6, R::V7, R::V8, R::V9];
    a.load_ptr_disp32(R::V2, R::V3, MARK_EPOCH);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    push_all(a, &scratch);
    a.mov_reg_reg(R::V9, entry);
    a.load_ptr_disp32(R::V6, R::V9, GENERATION);
    a.shr_reg_imm8(R::V6, 32);
    a.cmp_reg_reg(R::V6, R::V2);
    a.jcc_label(C::Equal, live);
    heap_offset(a, g, R::V0, R::V8, unmarked);
    // The Old cut says nothing about a Young referent (`admit_young`).
    super::scan::page_generation(a, g, R::V8, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, live);
    super::mark::test_mark(a, g, R::V8, R::V6, R::V7);
    a.jcc_label(C::Equal, unmarked);
    a.load_ptr_disp32(R::V8, R::V9, GENERATION);
    a.shl_reg_imm8(R::V8, 32);
    a.shr_reg_imm8(R::V8, 32);
    a.shl_reg_imm8(R::V2, 32);
    a.or_reg_reg(R::V8, R::V2);
    a.add_reg_imm32(R::V9, GENERATION);
    a.atomic_store_release(R::V9, R::V8);
    a.bind_text_label(live);
    a.mov_imm64(R::V2, 1);
    a.jmp_label(restore);
    a.bind_text_label(unmarked);
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(restore);
    pop_all(a, &scratch);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, dead);
    a.bind_text_label(done);
}

/// In `finish`, with the relocation scan complete and the evacuated ranges
/// still set (V3 = runtime): follow the objects that moved, drop the ones
/// that did not. Clobbers the caller-saved registers.
pub(super) fn relocated<E: PortableAsm>(a: &mut E, g: &HeapGeometry, resume: Option<E::TextLabel>) {
    let resume = resume.map(|label| (label, RELOCATION_YIELDS));
    each(a, resume, |a, next| {
        let moving = a.create_text_label();
        let dead = a.create_text_label();
        admit(a, g, R::V11, dead);
        a.mov_reg_reg(R::V6, R::V0);
        heap_offset(a, g, R::V0, R::V2, next);
        for (lo, hi) in [(RT_RY_LO, RT_RY_HI), (RT_RO_LO, RT_RO_HI)] {
            a.mov_reg_reg(R::V7, R::V2);
            a.load_ptr_disp32(R::V8, R::V3, d(lo));
            a.sub_reg_reg(R::V7, R::V8);
            a.load_ptr_disp32(R::V9, R::V3, d(hi));
            a.sub_reg_reg(R::V9, R::V8);
            a.cmp_reg_reg(R::V7, R::V9);
            a.jcc_label(C::Below, moving);
        }
        // A page of the sparse relocation set (the set is still open).
        super::reloc_set::member(a, g, R::V2, R::V7, next);
        a.jmp_label(moving);
        a.bind_text_label(moving);
        a.load_ptr_disp32(R::V0, R::V6, DESCRIPTOR);
        unless_forwarded(a, R::V0, R::V1, dead);
        forward_target(a, R::V0, R::V1);
        a.shr_reg_imm8(R::V0, 16);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V0, R::V1);
        a.store_ptr_disp32(R::V11, 0, R::V0);
        a.jmp_label(next);
        a.bind_text_label(dead);
        clear(a, R::V11);
        bump(a, RT_WEAK_CLEARED, R::V0);
    });
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, MARK_EPOCH, R::V0);
}

/// Retire weak handles rejected by a standalone mark. Every slice runs
/// with mutators stopped. A relocation can restart the sweep and heal
/// surviving handles if it opens before these slices finish.
pub(super) fn sweep_mark<E: PortableAsm>(a: &mut E, g: &HeapGeometry, resume: E::TextLabel) {
    each(a, Some((resume, MARK_SWEEP_YIELDS)), |a, next| {
        let dead = a.create_text_label();
        admit(a, g, R::V11, dead);
        a.jmp_label(next);
        a.bind_text_label(dead);
        clear(a, R::V11);
        bump(a, RT_WEAK_CLEARED, R::V0);
    });
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, MARK_EPOCH, R::V0);
}

/// V0 = handle -> V1 = its entry, V0 = the referent; jumps to `dead` for a
/// handle that is out of range, stale or cleared. Clobbers V2.
fn lookup<E: PortableAsm>(a: &mut E, dead: E::TextLabel) {
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 32);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_WEAK_LEN));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, dead);
    a.mov_reg_reg(R::V0, R::V1);
    entry_at(a, R::V1, R::V0);
    a.load_ptr_disp32(R::V0, R::V1, GENERATION);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, dead);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, dead);
}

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

// Handle lookup must hold the same lock as release through its last access
// to the entry. Neither lock operation polls. Clobbers V1 and V2.
pub(super) fn lock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_some() {
        let retry = a.create_text_label();
        a.push_reg(R::V0);
        super::lea_rt(a, R::V1, super::RT_WEAK_WRITE_LOCK);
        a.mov_imm64(R::V2, 1);
        a.bind_text_label(retry);
        a.mov_imm64(R::V0, 0);
        a.atomic_compare_exchange(R::V1, R::V2);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, retry);
        a.pop_reg(R::V0);
    }
}

pub(super) fn unlock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_some() {
        super::lea_rt(a, R::V1, super::RT_WEAK_WRITE_LOCK);
        a.mov_imm64(R::V2, 0);
        a.atomic_store_release(R::V1, R::V2);
    }
}

/// The entry points; each preserves every register but V0.
pub(super) fn emit_weak<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    // weak_new: V0 = registered source RootCell -> V0 = handle, or all
    // ones when the source is empty or the table is full.
    let saved = [R::V1, R::V2, R::V6, R::V7, R::V3];
    let append = a.create_text_label();
    let capacity = a.create_text_label();
    let take = a.create_text_label();
    let full = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.weak_new);
    push_all(a, &saved);
    load_runtime(a, runtime);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.enter_gate);
    }
    lock(a, l);
    a.call_label(l.root_load);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, full);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_WEAK_FREE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, append);
    a.sub_reg_imm32(R::V1, 1);
    a.mov_reg_reg(R::V2, R::V1);
    entry_at(a, R::V6, R::V2);
    a.load_ptr_disp32(R::V2, R::V6, GENERATION);
    a.shr_reg_imm8(R::V2, 32);
    a.store_ptr_disp32(R::V3, d(RT_WEAK_FREE), R::V2);
    a.jmp_label(take);
    a.bind_text_label(append);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_WEAK_LEN));
    a.cmp_reg_imm32(R::V1, MAX_ENTRIES as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.mov_reg_reg(R::V2, R::V1);
    a.and_reg_imm32(R::V2, (CHUNK_ENTRIES - 1) as i32);
    a.jcc_label(C::NotEqual, capacity);
    // Keep the referent and index across the native mapping call. A
    // failure leaves the length unchanged, so the next append can retry.
    let mapping_saved = [R::V0, R::V1, R::V8, R::V9, R::V10, R::V11];
    push_all(a, &mapping_saved);
    a.mov_imm64(R::V7, CHUNK_BYTES as u64);
    a.call_label(l.map);
    a.mov_reg_reg(R::V6, R::V0);
    pop_all(a, &mapping_saved);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, full);
    chunk_slot(a, R::V2, R::V1);
    a.store_ptr_disp32(R::V2, 0, R::V6);
    a.bind_text_label(capacity);
    a.mov_reg_reg(R::V2, R::V1);
    a.add_reg_imm32(R::V2, 1);
    a.store_ptr_disp32(R::V3, d(RT_WEAK_LEN), R::V2);
    a.mov_reg_reg(R::V2, R::V1);
    entry_at(a, R::V6, R::V2);
    a.bind_text_label(take);
    a.load_ptr_disp32(R::V2, R::V6, GENERATION);
    a.shl_reg_imm8(R::V2, 32);
    a.shr_reg_imm8(R::V2, 32);
    a.load_ptr_disp32(R::V7, R::V3, MARK_EPOCH);
    a.shl_reg_imm8(R::V7, 32);
    a.or_reg_reg(R::V7, R::V2);
    a.store_ptr_disp32(R::V6, GENERATION, R::V7);
    a.store_ptr_disp32(R::V6, 0, R::V0);
    a.mov_reg_reg(R::V0, R::V2);
    a.shl_reg_imm8(R::V0, 32);
    a.or_reg_reg(R::V0, R::V1);
    a.jmp_label(done);
    a.bind_text_label(full);
    a.mov_imm64(R::V0, u64::MAX);
    a.bind_text_label(done);
    unlock(a, l);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.leave_gate);
    }
    pop_all(a, &saved);
    a.ret();

    // weak_alive: V0 = handle -> V0 = 1 while the entry has its referent.
    let saved = [R::V1, R::V2, R::V3];
    let dead = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.weak_alive);
    push_all(a, &saved);
    load_runtime(a, runtime);
    lock(a, l);
    lookup(a, dead);
    admit(a, g, R::V1, dead);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(dead);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    unlock(a, l);
    pop_all(a, &saved);
    a.ret();

    // weak_load_into: V0 = handle, V1 = registered empty RootCell.
    // V0 reports success after the cell owns the strong reference.
    let saved = [R::V1, R::V2, R::V3, R::V7];
    let dead = a.create_text_label();
    let success = a.create_text_label();
    a.bind_text_label(l.weak_load_into);
    push_all(a, &saved);
    a.mov_reg_reg(R::V7, R::V1);
    load_runtime(a, runtime);
    lock(a, l);
    lookup(a, dead);
    admit(a, g, R::V1, dead);
    // The entry is a cell of one raw address: relocate and heal it.
    a.mov_reg_reg(R::V0, R::V1);
    a.call_label(l.root_load);
    a.atomic_store_release(R::V7, R::V0);
    unlock(a, l);
    if let Some(w) = &l.worker {
        let marked = a.create_text_label();
        let others = [R::V0, R::V6, R::V7, R::V8, R::V9];
        a.load_ptr_disp32(R::V2, R::V3, d(super::lane::OLD.active));
        a.load_ptr_disp32(R::V1, R::V3, d(super::lane::YOUNG.active));
        a.or_reg_reg(R::V2, R::V1);
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, success);
        push_all(a, &others);
        heap_offset(a, g, R::V0, R::V2, marked);
        a.call_label(w.lock);
        super::mark::enqueue_barrier(a, g, w);
        a.call_label(w.unlock);
        a.bind_text_label(marked);
        pop_all(a, &others);
    }
    a.bind_text_label(success);
    a.mov_imm64(R::V0, 1);
    pop_all(a, &saved);
    a.ret();
    a.bind_text_label(dead);
    a.mov_imm64(R::V0, 0);
    unlock(a, l);
    pop_all(a, &saved);
    a.ret();

    // weak_release: V0 = handle -> V0 = whether the entry was retired.
    // A strong reference already published by weak_load_into survives.
    let saved = [R::V1, R::V2, R::V3, R::V6, R::V10];
    let stale = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.weak_release);
    push_all(a, &saved);
    load_runtime(a, runtime);
    lock(a, l);
    a.mov_reg_reg(R::V10, R::V0);
    a.shl_reg_imm8(R::V10, 32);
    a.shr_reg_imm8(R::V10, 32);
    lookup(a, stale);
    a.mov_reg_reg(R::V6, R::V1);
    clear(a, R::V6);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(stale);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    unlock(a, l);
    pop_all(a, &saved);
    a.ret();
}
