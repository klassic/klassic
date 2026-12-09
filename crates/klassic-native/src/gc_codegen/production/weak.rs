//! Runtime weak handles of `--gc=generational` (G14).
//!
//! The weak table is a list of chunks of `WEAK_ENTRIES` entries, each the
//! payload address of a heap object (0: vacant) and a generation. Chunk 0
//! is `Runtime::weak`; when every entry is in use, `weak_new` maps the
//! next chunk under the table's write lock (G14 step 6.1), up to
//! `WEAK_CHUNKS` chunks, and only then reports the table full. Chunks are
//! never unmapped, so an entry's address stays valid once a handle names
//! it. A handle is the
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
//! `weak_get` hands the referent out as a strong reference, so it is a
//! load barrier and a marking barrier at once: through `root_load` an
//! object of the space being evacuated is relocated first (the entry is
//! healed like a RootCell), and while a mark cycle is open the referent is
//! marked, since nothing else would make the mark reach an object that was
//! only weakly reachable when the snapshot was taken. `weak_alive` does
//! neither, so asking does not keep the referent alive.
//!
//! Entry allocation is serialized between mutators. A rendezvous stops
//! every mutator when an entry is retired, and the worker never reads it.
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

/// Entries of one chunk of the weak table.
pub(super) const WEAK_ENTRIES: usize = 4096;
const CHUNK_SHIFT: u8 = 12;
const _: () = assert!(WEAK_ENTRIES == 1 << CHUNK_SHIFT);
/// Chunks at most: 262144 entries.
pub(super) const WEAK_CHUNKS: usize = 64;
const CHUNK_BYTES: u64 = (WEAK_ENTRIES * WEAK_WORDS * 8) as u64;
const CAPACITY: usize = offset_of!(super::Runtime, weak_capacity);
const CHUNKS: usize = offset_of!(super::Runtime, weak_chunks);
pub(super) const CAPACITY_COUNTER: usize = CAPACITY;
/// Words per entry: the referent's payload address and the generation. The
/// high 32 bits of the generation word hold a live entry's validated mark
/// epoch or a free entry's one-based next index.
pub(super) const WEAK_WORDS: usize = 2;
const GENERATION: i32 = 8;
const SWEEP_CURSOR: usize = offset_of!(super::Runtime, weak_sweep_cursor);
const MARK_EPOCH: i32 = offset_of!(super::Runtime, weak_mark_epoch) as i32;
const SWEEP_QUANTUM: i32 = 128;
pub(super) const MARK_SWEEP_YIELDS: usize = offset_of!(super::Runtime, weak_mark_yields);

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

/// At startup (V3 = runtime): chunk 0 is the runtime's own table.
/// Clobbers V0.
pub(super) fn startup<E: PortableAsm>(a: &mut E) {
    super::lea_rt(a, R::V0, RT_WEAK);
    a.store_ptr_disp32(R::V3, d(CHUNKS), R::V0);
    super::store_rt_imm(a, CAPACITY, WEAK_ENTRIES as u64);
}

/// `entry = address of entry `index`` (`index` is clobbered).
fn entry_at<E: PortableAsm>(a: &mut E, entry: R, index: R) {
    a.mov_reg_reg(entry, index);
    a.shr_reg_imm8(entry, CHUNK_SHIFT);
    a.shl_reg_imm8(entry, 3);
    a.add_reg_reg(entry, R::V3);
    a.load_ptr_disp32(entry, entry, d(CHUNKS));
    a.and_reg_imm32(index, WEAK_ENTRIES as i32 - 1);
    a.shl_reg_imm8(index, 4);
    a.add_reg_reg(entry, index);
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
    bump(a, RT_WEAK_CLEARED, R::V0);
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
    a.cmp_reg_imm32(R::V8, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, keep);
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
    a.cmp_reg_imm32(R::V8, g.young_end as i32);
    a.jcc_label(C::Below, live);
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
    let resume = resume.map(|label| (label, offset_of!(super::Runtime, weak_relocation_yields)));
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

/// The entry points; each preserves every register but V0.
pub(super) fn emit_weak<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    // weak_new: V0 = payload address -> V0 = handle, or all ones when the
    // table is full.
    let saved = [R::V1, R::V2, R::V6, R::V7, R::V3];
    let append = a.create_text_label();
    let take = a.create_text_label();
    let full = a.create_text_label();
    let room = a.create_text_label();
    let unmapped = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.weak_new);
    push_all(a, &saved);
    load_runtime(a, runtime);
    if l.mutators.is_some() {
        let retry = a.create_text_label();
        a.push_reg(R::V0);
        super::lea_rt(a, R::V1, super::RT_WEAK_WRITE_LOCK);
        a.mov_imm64(R::V6, 1);
        a.bind_text_label(retry);
        a.mov_imm64(R::V0, 0);
        a.atomic_compare_exchange(R::V1, R::V6);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, retry);
        a.pop_reg(R::V0);
    }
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
    a.load_ptr_disp32(R::V2, R::V3, d(CAPACITY));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, room);
    // Every entry is in use: map the next chunk, if there is one.
    a.cmp_reg_imm32(R::V2, (WEAK_ENTRIES * WEAK_CHUNKS) as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.push_reg(R::V0);
    let kept = [R::V1, R::V2, R::V6, R::V7, R::V8, R::V9, R::V10, R::V11];
    push_all(a, &kept);
    a.mov_imm64(R::V7, CHUNK_BYTES);
    a.call_label(l.map);
    pop_all(a, &kept);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, unmapped);
    a.mov_reg_reg(R::V6, R::V2);
    a.shr_reg_imm8(R::V6, CHUNK_SHIFT);
    a.shl_reg_imm8(R::V6, 3);
    a.add_reg_reg(R::V6, R::V3);
    a.store_ptr_disp32(R::V6, d(CHUNKS), R::V0);
    a.add_reg_imm32(R::V2, WEAK_ENTRIES as i32);
    a.store_ptr_disp32(R::V3, d(CAPACITY), R::V2);
    a.pop_reg(R::V0);
    a.jmp_label(room);
    a.bind_text_label(unmapped);
    a.pop_reg(R::V0);
    a.jmp_label(full);
    a.bind_text_label(room);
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
    if l.mutators.is_some() {
        super::lea_rt(a, R::V1, super::RT_WEAK_WRITE_LOCK);
        a.mov_imm64(R::V2, 0);
        a.atomic_store_release(R::V1, R::V2);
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
    lookup(a, dead);
    admit(a, g, R::V1, dead);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(done);
    a.bind_text_label(dead);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    pop_all(a, &saved);
    a.ret();

    // weak_get: V0 = handle -> V0 = the referent's payload address, or
    // null. The caller now holds a strong reference.
    let saved = [R::V1, R::V2, R::V3];
    let dead = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.weak_get);
    push_all(a, &saved);
    load_runtime(a, runtime);
    lookup(a, dead);
    admit(a, g, R::V1, dead);
    // The entry is a cell of one raw address: relocate and heal it.
    a.mov_reg_reg(R::V0, R::V1);
    a.call_label(l.root_load);
    if let Some(w) = &l.worker {
        let marked = a.create_text_label();
        let others = [R::V0, R::V6, R::V7, R::V8, R::V9];
        a.load_ptr_disp32(R::V2, R::V3, d(super::lane::OLD.active));
        a.load_ptr_disp32(R::V1, R::V3, d(super::lane::YOUNG.active));
        a.or_reg_reg(R::V2, R::V1);
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, done);
        push_all(a, &others);
        heap_offset(a, g, R::V0, R::V2, marked);
        a.call_label(w.lock);
        super::mark::enqueue_barrier(a, g, w);
        a.call_label(w.unlock);
        a.bind_text_label(marked);
        pop_all(a, &others);
    }
    a.jmp_label(done);
    a.bind_text_label(dead);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    pop_all(a, &saved);
    a.ret();
}
