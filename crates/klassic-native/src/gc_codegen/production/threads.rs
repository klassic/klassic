//! Mutator threads of `--gc=generational`.
//!
//! Every mutator thread has a record in `Runtime::threads`: its own array
//! of FrameRoots, stack floor, TLAB, and a status for the pause rendezvous.
//! On Linux x86-64, FS points at the calling mutator's record. Mutators
//! run managed code independently. The registry gate serializes changes
//! to the thread table and collector phase requests. A waiting mutator
//! is already at a safepoint.
//!
//! The collector sees every thread: a pause records each live thread's top
//! (`snapshot`), and the relocation scan and the marker walk the records
//! (`peek`). A thread spawned after the pause received its captured values
//! through the root load barrier, so its cells need no visit.
//!
//! A thread starts on a copy of the spawning frame. Mutable qword bindings
//! are GC-managed boxes, shared through the child's own FrameRoot even if
//! the spawning frame exits. Immutable qwords are copied directly.
//!
//! Per-site static storage (interpolated strings, records, lists) lives in
//! each thread's own data region, copied from the spawner at spawn.
//! Collection-literal slots point at FrameRoots copied into the child's
//! root array before the new mutator is published.
//!
//! The backend emits spawn, exit, the blocking bracket and join against
//! `thread_offsets` (`lib.rs`, Linux x86-64).
use super::FrameRoot;
use super::{
    RT_ALLOC_SIZE, RT_ALLOC_TAG, RT_BIND_PAGE, RT_CELL_LIMIT, RT_CELL_TOP, RT_CELLS, RT_COPY_TOP,
    RT_CTX, RT_GATE_NEXT, RT_GATE_SERVING, RT_LARGE_RETRY, RT_LAST_REF, RT_LIVE_THREADS,
    RT_PAUSE_REQUESTED, RT_REQUEST, RT_SCAN_NEW, RT_SCAN_OLD, RT_THREAD_HIGH, RT_THREADS, d,
};
use crate::gc_abi::{ABI_VERSION, AllocationPage, AllocationRequest, BufferCursor, MutatorContext};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Thread records (the main thread is record 0).
pub(crate) const MAX_THREADS: u64 = 64;
/// Registry gate wake slots: more than the threads that can hold tickets
/// at once (every mutator and both GC workers), and a power of two.
pub(crate) const GATE_SLOTS: u64 = 128;
const _: () = assert!(GATE_SLOTS > MAX_THREADS + 2 && GATE_SLOTS.is_power_of_two());
/// Words per record.
pub(super) const RECORD_SHIFT: u8 = 10;
pub(super) const RECORD_WORDS: usize = (1 << RECORD_SHIFT) / size_of::<u64>();
const _: () = assert!(RECORD_WORDS * 8 == 1 << RECORD_SHIFT);

/// 1 while the thread exists.
pub(super) const TH_STATE: i32 = 0;
/// Its FrameRoot array (cell 0 is never a frame root).
pub(super) const TH_CELLS: i32 = 8;
/// See `ThreadOffsets::cells_step`.
pub(super) const CELLS_STEP: i32 = (1 << 16) * size_of::<FrameRoot>() as i32;
/// Its top live cell and the end of its cells.
pub(super) const TH_TOP: i32 = 16;
pub(super) const TH_LIMIT: i32 = 24;
/// The top live cell at the last relocation pause / mark start (0: none).
pub(super) const TH_SNAP: i32 = 32;
pub(super) const TH_MSNAP: i32 = 40;
/// Its machine stack mapping.
const TH_STACK: i32 = 48;
/// Linux foreign attachment saves the native FS base for detachment.
const TH_NATIVE_FS: i32 = 56;
/// The lowest stack address its function prologues accept.
const TH_FLOOR: i32 = 64;
/// Cached relocation state, published with the field masks.
pub(super) const TH_PHASE_OPEN: i32 = 72;
/// Self pointer, so the Linux mutator can obtain the address of its record.
pub(super) const TH_SELF: i32 = 80;
/// Zero when blocked or awaiting entry, one when executing managed code.
const TH_RUNNING: i32 = 88;
const TH_RANDOM: i32 = 96;

/// Scratch used by one mutator's allocation and load barriers. The worker
/// has separate scratch in Runtime.
#[repr(C)]
struct Scratch {
    alloc_size: u64,
    alloc_tag: u64,
    last_ref: u64,
    large_retry: u64,
    bind_page: u64,
    copy_source: u64,
    copy_target: u64,
    copy_top: u64,
    tlab_page: u64,
    black_page: u64,
}

const SCRATCH_BASE: usize = TH_RANDOM as usize + size_of::<u64>();
pub(super) const TH_REMEMBERED_EPOCH: i32 = 208;
/// Where a failure comes back to (`generator_recover.rs`), or zero.
const TH_RECOVER: i32 = 216;
const TH_ARM_ENTRY: i32 = 224;
const TH_ARM_ARGC: i32 = 232;
const TH_ARM_ARGV: i32 = 240;
const TH_ARM_ENVP: i32 = 248;
const TH_CONTEXT: usize = 256;
pub(super) const REMEMBERED_CAPACITY: i32 = 16;
pub(super) const TH_REMEMBERED_TOP: i32 =
    (TH_CONTEXT + offset_of!(MutatorContext, remembered) + offset_of!(BufferCursor, top)) as i32;
pub(super) const TH_REMEMBERED_SLOTS: i32 = (TH_CONTEXT + size_of::<MutatorContext>()) as i32;
pub(super) const SATB_CAPACITY: i32 = 32;
pub(super) const TH_SATB_TOP: i32 =
    (TH_CONTEXT + offset_of!(MutatorContext, satb) + offset_of!(BufferCursor, top)) as i32;
pub(super) const TH_SATB_SLOTS: i32 = TH_REMEMBERED_SLOTS + REMEMBERED_CAPACITY * 8;
pub(super) const ALLOCATED_TOTAL: usize = offset_of!(super::Runtime, allocated_total);
/// The top live cell at the last Young lane start (0: none).
pub(super) const TH_YSNAP: i32 = TH_SATB_SLOTS + SATB_CAPACITY * 8;
/// The thread's load and store bad masks (`masks.rs`). Written by the
/// stopping mutator while this one is parked, or by the spawner before
/// this one starts; read by this mutator.
pub(super) const TH_LOAD_BAD: i32 = TH_YSNAP + 8;
pub(super) const TH_STORE_BAD: i32 = TH_LOAD_BAD + 8;
/// A copy of `Runtime::heap_base` (constant after startup), so the inline
/// load fast path decodes a field word from the record alone
/// (`fields::emit_field_load`). Written by `init_main` for record 0 and by
/// the spawner before a new mutator starts.
pub(super) const TH_HEAP_BASE: i32 = TH_STORE_BAD + 8;
/// Root SATB watermark (`roots::satb_root`): no cell at or above it holds
/// a value from a pending root snapshot that the barrier has not yet
/// recorded. `snapshot` sets it just above the snapshotted top; a pop of a
/// cell below it records that cell's value and lowers it to the cell.
pub(super) const TH_ROOT_WMARK: i32 = TH_HEAP_BASE + 8;
/// A copy of `Runtime::field_color`, written with the bad masks
/// (`masks::publish`), so the inline store fast path can encode a word
/// for a null slot of a Young holder from the record alone.
pub(super) const TH_FIELD_COLOR: i32 = TH_ROOT_WMARK + 8;
const TH_PAGE_METADATA: i32 = TH_FIELD_COLOR + 8;
const TH_PAGE: i32 = (SCRATCH_BASE + offset_of!(Scratch, tlab_page)) as i32;
const _: () = assert!(SCRATCH_BASE + size_of::<Scratch>() <= TH_REMEMBERED_EPOCH as usize);
const _: () = assert!(TH_REMEMBERED_EPOCH as usize + size_of::<u64>() <= TH_RECOVER as usize);
const _: () = assert!(TH_RECOVER as usize + size_of::<u64>() <= TH_CONTEXT);
const _: () = assert!(TH_CONTEXT + size_of::<MutatorContext>() <= 1 << RECORD_SHIFT);
/// The bytes that the thread, and those that had the record before it, took
/// for objects and copies in their TLABs. A single counter for all threads
/// made each allocation wait for the cache line.
const TH_ALLOCATED: i32 = TH_PAGE_METADATA + 8;
const TH_WINDOW: i32 = TH_ALLOCATED + 8;
const TH_PAID: i32 = TH_WINDOW + 8;
const _: () = assert!(TH_PAID + 8 <= 1 << RECORD_SHIFT);

#[derive(Clone, Copy)]
pub(super) struct Word {
    runtime: usize,
    tls: Option<usize>,
}

impl Word {
    const fn local(runtime: usize, scratch: usize) -> Self {
        Self {
            runtime,
            tls: Some(SCRATCH_BASE + scratch),
        }
    }

    pub(super) const fn shared(runtime: usize) -> Self {
        Self { runtime, tls: None }
    }

    pub(super) fn load<E: PortableAsm>(self, a: &mut E, dst: R) {
        if let Some(tls) = self.tls {
            a.load_mutator_word(dst, R::V3, d(self.runtime), d(tls));
        } else {
            a.load_ptr(dst, R::V3, d(self.runtime));
        }
    }

    pub(super) fn store<E: PortableAsm>(self, a: &mut E, src: R) {
        if let Some(tls) = self.tls {
            a.store_mutator_word(R::V3, d(self.runtime), d(tls), src);
        } else {
            a.store_ptr(R::V3, d(self.runtime), src);
        }
    }
}

pub(super) const ALLOC_SIZE: Word = Word::local(RT_ALLOC_SIZE, offset_of!(Scratch, alloc_size));
pub(super) const ALLOC_TAG: Word = Word::local(RT_ALLOC_TAG, offset_of!(Scratch, alloc_tag));
pub(super) const LAST_REF: Word = Word::local(RT_LAST_REF, offset_of!(Scratch, last_ref));
pub(super) const LARGE_RETRY: Word = Word::local(RT_LARGE_RETRY, offset_of!(Scratch, large_retry));
pub(super) const BIND_PAGE: Word = Word::local(RT_BIND_PAGE, offset_of!(Scratch, bind_page));
pub(super) const COPY_SOURCE: Word = Word::local(RT_SCAN_OLD, offset_of!(Scratch, copy_source));
pub(super) const COPY_TARGET: Word = Word::local(RT_SCAN_NEW, offset_of!(Scratch, copy_target));
pub(super) const COPY_TOP: Word = Word::local(RT_COPY_TOP, offset_of!(Scratch, copy_top));
pub(super) const TLAB_PAGE: Word = Word::local(
    RT_REQUEST + offset_of!(AllocationRequest, page),
    offset_of!(Scratch, tlab_page),
);
pub(super) const TLAB_TOP: Word = context_word(offset_of!(MutatorContext, tlab_top));
pub(super) const TLAB_END: Word = context_word(offset_of!(MutatorContext, tlab_end));
/// The Young trace (`young_marks_started`) for which the whole TLAB page is
/// marked (`mark::blacken_page`).
pub(super) const BLACK_PAGE: Word =
    Word::local(super::RT_BLACK_PAGE, offset_of!(Scratch, black_page));
/// The end of the TLAB page while objects can go there without asking how far
/// the collector is, else 0 (`alloc::emit_in_window`).
pub(super) const WINDOW: Word = Word {
    runtime: super::RT_WINDOW,
    tls: Some(TH_WINDOW as usize),
};
/// What `ALLOCATED` may grow to before this mutator helps a relocation that
/// falls behind once more (`worker::pay_assist`).
pub(super) const PAID: Word = Word {
    runtime: super::RT_PAID,
    tls: Some(TH_PAID as usize),
};
/// Bytes allocated by this mutator, see [`sum_allocated`].
pub(super) const ALLOCATED: Word = Word {
    runtime: SHARED_ALLOCATED,
    tls: Some(TH_ALLOCATED as usize),
};
/// Bytes of large objects, and all others without mutator records.
const SHARED_ALLOCATED: usize = RT_CTX + offset_of!(MutatorContext, allocated_bytes);
/// The bad masks: a single-mutator build reads thread record 0's.
pub(super) const LOAD_BAD: Word = record_word(TH_LOAD_BAD);
pub(super) const STORE_BAD: Word = record_word(TH_STORE_BAD);

const fn record_word(field: i32) -> Word {
    Word {
        runtime: RT_THREADS + field as usize,
        tls: Some(field as usize),
    }
}

const fn context_word(field: usize) -> Word {
    Word {
        runtime: RT_CTX + field,
        tls: Some(TH_CONTEXT + field),
    }
}

/// V7 = the context for the current mutator's page bind or close.
pub(super) fn tlab_context<E: PortableAsm>(a: &mut E) {
    if a.mutator_uses_tls() {
        a.load_mutator_word(R::V7, R::V3, 0, TH_SELF);
        a.add_reg_imm32(R::V7, d(TH_CONTEXT));
    } else {
        super::lea_rt(a, R::V7, RT_CTX);
    }
}

/// V0 = closed plus open mutator pages' published footprint. All
/// mutators are stopped and no relocation is open.
pub(super) fn young_mutator_footprint<E: PortableAsm>(a: &mut E) {
    let add_page = |a: &mut E| {
        a.load_ptr(R::V7, R::V6, d(offset_of!(AllocationPage, allocated_top)));
        a.load_ptr(R::V8, R::V6, d(offset_of!(AllocationPage, start)));
        a.sub_reg_reg(R::V7, R::V8);
        a.add_reg_reg(R::V0, R::V7);
    };
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_YOUNG_MUTATOR_CLOSED_BYTES));
    if a.mutator_uses_tls() {
        let each = a.create_text_label();
        let next = a.create_text_label();
        super::lea_rt(a, R::V1, RT_THREADS);
        a.load_ptr(R::V2, R::V3, d(RT_THREAD_HIGH));
        a.bind_text_label(each);
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, done);
        a.load_ptr(R::V6, R::V1, TH_PAGE);
        a.test_reg_reg(R::V6, R::V6);
        a.jcc_label(C::Equal, next);
        add_page(a);
        a.bind_text_label(next);
        a.add_reg_imm32(R::V1, 1 << RECORD_SHIFT);
        a.sub_reg_imm32(R::V2, 1);
        a.jmp_label(each);
    } else {
        TLAB_PAGE.load(a, R::V6);
        a.test_reg_reg(R::V6, R::V6);
        a.jcc_label(C::Equal, done);
        add_page(a);
    }
    a.bind_text_label(done);
}

/// V0 = the bytes allocated so far, as `Runtime::allocated_total` keeps them
/// for the statistics. Exact while the mutators are stopped. Clobbers V1, V2
/// and V7.
pub(super) fn sum_allocated<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(SHARED_ALLOCATED));
    if a.mutator_uses_tls() {
        let each = a.create_text_label();
        let done = a.create_text_label();
        super::lea_rt(a, R::V1, RT_THREADS);
        a.load_ptr(R::V2, R::V3, d(RT_THREAD_HIGH));
        a.bind_text_label(each);
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, done);
        a.load_ptr(R::V7, R::V1, TH_ALLOCATED);
        a.add_reg_reg(R::V0, R::V7);
        a.add_reg_imm32(R::V1, 1 << RECORD_SHIFT);
        a.sub_reg_imm32(R::V2, 1);
        a.jmp_label(each);
        a.bind_text_label(done);
    }
    a.store_ptr(R::V3, d(ALLOCATED_TOTAL), R::V0);
}

/// Close every mutator's TLAB while all mutators are stopped.
pub(super) fn close_all_tlabs<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    if !a.mutator_uses_tls() {
        a.call_label(l.close_tlab);
        return;
    }
    let each = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    super::lea_rt(a, R::V0, RT_THREADS);
    a.load_ptr(R::V1, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(each);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V6, R::V0, TH_PAGE);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, next);
    a.push_reg(R::V0);
    a.push_reg(R::V1);
    a.mov_reg_reg(R::V9, R::V0);
    super::alloc::account_closed_young_page(a, R::V6, super::RT_YOUNG_MUTATOR_CLOSED_BYTES);
    a.mov_reg_reg(R::V7, R::V9);
    a.add_reg_imm32(R::V7, d(TH_CONTEXT));
    a.mov_imm64(R::V2, 1);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    a.pop_reg(R::V1);
    a.pop_reg(R::V0);
    a.mov_imm64(R::V2, 0);
    a.store_ptr(R::V0, TH_PAGE, R::V2);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V0, 1 << RECORD_SHIFT);
    a.sub_reg_imm8(R::V1, 1);
    a.jmp_label(each);
    a.bind_text_label(done);
}

/// What the backend's thread leaves need, as offsets.
pub(crate) struct ThreadOffsets {
    pub threads: i32,
    pub record_bytes: i32,
    pub remembered_top: i32,
    pub satb_top: i32,
    pub state: i32,
    pub cells: i32,
    pub top: i32,
    pub limit: i32,
    pub snap: i32,
    pub mark_snap: i32,
    pub young_mark_snap: i32,
    /// The record's bad masks, and the runtime block's current values a
    /// spawner copies into a new record under the registry gate.
    pub phase_open: i32,
    pub runtime_phase_open: i32,
    pub load_bad: i32,
    pub store_bad: i32,
    pub runtime_load_bad: i32,
    pub runtime_store_bad: i32,
    /// The record's field color copy, and the runtime block's value.
    pub field_color: i32,
    pub runtime_field_color: i32,
    /// The record's heap base copy, and the runtime block's value.
    pub heap_base: i32,
    pub runtime_heap_base: i32,
    pub page_metadata: i32,
    pub runtime_page_metadata: i32,
    pub stack: i32,
    pub native_fs: i32,
    pub arm_entry: i32,
    pub arm_argc: i32,
    pub arm_argv: i32,
    pub arm_envp: i32,
    pub floor: i32,
    pub self_ptr: i32,
    pub running: i32,
    pub random: i32,
    pub recover: i32,
    /// Where a Windows program without threads keeps `top`.
    pub runtime_top: i32,
    pub pause_requested: i32,
    pub context_abi: i32,
    pub context_id: i32,
    pub gate_next: i32,
    pub gate_serving: i32,
    pub gate_slots: i32,
    pub live: i32,
    pub foreign_closed: i32,
    /// Records `[0, high)` are the only ones ever used.
    pub high: i32,
    pub cell_bytes: i32,
    /// What a thread's cells take up at first where more of them have to be
    /// asked for, and how much they grow by.
    pub cells_step: i32,
}

pub(crate) fn thread_offsets() -> ThreadOffsets {
    ThreadOffsets {
        threads: d(RT_THREADS),
        record_bytes: 1 << RECORD_SHIFT,
        remembered_top: TH_REMEMBERED_TOP,
        satb_top: TH_SATB_TOP,
        state: TH_STATE,
        cells: TH_CELLS,
        top: TH_TOP,
        limit: TH_LIMIT,
        snap: TH_SNAP,
        mark_snap: TH_MSNAP,
        young_mark_snap: TH_YSNAP,
        phase_open: TH_PHASE_OPEN,
        runtime_phase_open: d(super::RT_PHASE_OPEN),
        load_bad: TH_LOAD_BAD,
        store_bad: TH_STORE_BAD,
        runtime_load_bad: d(super::masks::RT_LOAD_BAD),
        runtime_store_bad: d(super::masks::RT_STORE_BAD),
        field_color: TH_FIELD_COLOR,
        runtime_field_color: d(super::RT_FIELD_COLOR),
        heap_base: TH_HEAP_BASE,
        runtime_heap_base: d(super::RT_HEAP_BASE),
        page_metadata: TH_PAGE_METADATA,
        runtime_page_metadata: d(offset_of!(super::Runtime, page_metadata)),
        stack: TH_STACK,
        native_fs: TH_NATIVE_FS,
        arm_entry: TH_ARM_ENTRY,
        arm_argc: TH_ARM_ARGC,
        arm_argv: TH_ARM_ARGV,
        arm_envp: TH_ARM_ENVP,
        floor: TH_FLOOR,
        self_ptr: TH_SELF,
        running: TH_RUNNING,
        random: TH_RANDOM,
        recover: TH_RECOVER,
        runtime_top: d(super::RT_CELL_TOP),
        pause_requested: d(RT_PAUSE_REQUESTED),
        context_abi: d(TH_CONTEXT + offset_of!(MutatorContext, abi_version)),
        context_id: d(TH_CONTEXT + offset_of!(MutatorContext, thread_id)),
        gate_next: d(RT_GATE_NEXT),
        gate_serving: d(RT_GATE_SERVING),
        gate_slots: d(std::mem::offset_of!(super::Runtime, gate_slots)),
        live: d(RT_LIVE_THREADS),
        foreign_closed: d(offset_of!(super::Runtime, foreign_closed)),
        high: d(RT_THREAD_HIGH),
        cell_bytes: size_of::<FrameRoot>() as i32,
        cells_step: CELLS_STEP,
    }
}

/// At startup (V3 = runtime, `cells`/`cell_top`/`cell_limit` set): the main
/// thread is record 0, running, holding ticket 0. Clobbers V0, V1.
pub(super) fn init_main<E: PortableAsm>(a: &mut E) {
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(RT_THREADS));
    a.store_ptr(R::V1, TH_SELF, R::V1);
    if a.mutator_uses_tls() {
        a.mov_imm64(R::V0, u64::from(ABI_VERSION));
        a.store_ptr(
            R::V1,
            d(TH_CONTEXT + offset_of!(MutatorContext, abi_version)),
            R::V0,
        );
        a.store_ptr(
            R::V1,
            d(TH_CONTEXT + offset_of!(MutatorContext, thread_id)),
            R::V1,
        );
    }
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V1, TH_STATE, R::V0);
    a.store_ptr(R::V1, TH_RUNNING, R::V0);
    a.store_ptr(R::V3, d(RT_THREAD_HIGH), R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_CELLS));
    a.store_ptr(R::V1, TH_CELLS, R::V0);
    a.store_ptr(R::V1, TH_TOP, R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_CELL_LIMIT));
    a.store_ptr(R::V1, TH_LIMIT, R::V0);
    a.load_ptr(R::V0, R::V3, d(super::RT_HEAP_BASE));
    a.store_ptr(R::V1, TH_HEAP_BASE, R::V0);
    a.load_ptr(R::V0, R::V3, d(offset_of!(super::Runtime, page_metadata)));
    a.store_ptr(R::V1, TH_PAGE_METADATA, R::V0);
}

pub(super) fn stop<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    if l.timing {
        a.call_label(l.timed_stop);
    } else if let Some(hooks) = l.mutators {
        a.call_label(hooks.stop);
    }
}

pub(super) fn start<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    if l.verify_heap {
        a.call_label(l.verify_masks);
    }
    if l.timing {
        a.call_label(l.timed_start);
    } else if let Some(hooks) = l.mutators {
        a.call_label(hooks.start);
    }
}

/// In a pause (V3 = runtime, every other mutator is off the lock): record
/// the top live cell of every live thread in its `snap_field` and point the
/// cursor (`rec_field`, `cell_field`) at the first record. Only the records
/// ever used are visited (one, in a program without threads); a record first
/// used later starts with empty snapshots. Clobbers V0, V1, V2.
pub(super) fn snapshot<E: PortableAsm>(
    a: &mut E,
    snap_field: i32,
    rec_field: usize,
    cell_field: usize,
) {
    let records = a.create_text_label();
    let dead = a.create_text_label();
    let done = a.create_text_label();
    // The single-mutator backends keep the main thread's top in Runtime.
    if !a.mutator_uses_tls() {
        super::lea_rt(a, R::V0, RT_THREADS);
        a.load_ptr(R::V1, R::V3, d(RT_CELL_TOP));
        a.store_ptr(R::V0, TH_TOP, R::V1);
    }
    a.mov_reg_reg(R::V0, R::V3);
    a.add_reg_imm32(R::V0, d(RT_THREADS));
    a.load_ptr(R::V2, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(records);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V1, 0);
    a.push_reg(R::V2);
    a.load_ptr(R::V2, R::V0, TH_STATE);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, dead);
    a.load_ptr(R::V1, R::V0, TH_TOP);
    a.bind_text_label(dead);
    a.pop_reg(R::V2);
    a.store_ptr(R::V0, snap_field, R::V1);
    // Every snapshotted cell is unrecorded again (a dead record's top is
    // 0, so its watermark is below every cell).
    a.add_reg_imm32(R::V1, size_of::<FrameRoot>() as i32);
    a.store_ptr(R::V0, TH_ROOT_WMARK, R::V1);
    a.add_reg_imm32(R::V0, 1 << RECORD_SHIFT);
    a.sub_reg_imm8(R::V2, 1);
    a.jmp_label(records);
    a.bind_text_label(done);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(rec_field), R::V0);
    a.store_ptr(R::V3, d(cell_field), R::V0);
    super::handles::snapshot(a, snap_field, rec_field, cell_field);
}

/// V2 = the next snapshotted cell of the cursor, without consuming it, or
/// jump to `done` when every record is exhausted. Clobbers V0, V1.
pub(super) fn peek<E: PortableAsm>(
    a: &mut E,
    snap_field: i32,
    rec_field: usize,
    cell_field: usize,
    done: E::TextLabel,
) {
    let entry = a.create_text_label();
    let have = a.create_text_label();
    let next_record = a.create_text_label();
    let found = a.create_text_label();
    super::handles::peek(a, snap_field, rec_field, cell_field, found);
    a.bind_text_label(entry);
    a.load_ptr(R::V0, R::V3, d(rec_field));
    a.load_ptr(R::V1, R::V3, d(RT_THREAD_HIGH));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, RECORD_SHIFT);
    a.add_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(RT_THREADS));
    a.load_ptr(R::V2, R::V3, d(cell_field));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, have);
    a.load_ptr(R::V2, R::V1, TH_CELLS);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, next_record);
    a.add_reg_imm32(R::V2, size_of::<FrameRoot>() as i32);
    a.bind_text_label(have);
    a.load_ptr(R::V0, R::V1, snap_field);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, found);
    a.bind_text_label(next_record);
    a.load_ptr(R::V0, R::V3, d(rec_field));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(rec_field), R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(cell_field), R::V0);
    a.jmp_label(entry);
    a.bind_text_label(found);
}

/// Consume the cell `peek` left in V2 (preserved). Clobbers V0.
pub(super) fn advance<E: PortableAsm>(a: &mut E, rec_field: usize, cell_field: usize) {
    // The shared handle table precedes the frame arrays in this cursor.
    // Skip the generation and free-list words, which are never roots.
    let frame = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(rec_field));
    a.cmp_reg_imm8(R::V0, -1);
    a.jcc_label(C::NotEqual, frame);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, size_of::<crate::gc_abi::RootCell>() as i32);
    a.jmp_label(done);
    a.bind_text_label(frame);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, size_of::<FrameRoot>() as i32);
    a.bind_text_label(done);
    a.store_ptr(R::V3, d(cell_field), R::V0);
}
