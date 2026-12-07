//! Mutator threads of `--gc=generational`.
//!
//! Every mutator thread has a record in `Runtime::threads`: its own array
//! of RootCells (a LIFO stack, like the main thread's) and the top of that
//! stack. One mutator runs managed code at a time: it holds the mutator
//! lock, a ticket lock whose tickets are handed out in spawn order, and
//! gives it up only where it blocks (`sleep`) or ends. `Runtime::cells`,
//! `cell_top` and `cell_limit` always describe the running thread, so the
//! root entry points and the inline barriers do not know about threads; a
//! thread that gives the lock up saves them in its record and one that
//! takes it loads its own.
//!
//! The collector sees every thread: a pause records each live thread's top
//! (`snapshot`), and the relocation scan and the marker walk the records
//! (`peek`). A thread spawned after the pause received its captured values
//! through the root load barrier, so its cells need no visit.
//!
//! A thread starts on a copy of the spawning frame, but the variables it
//! captured are shared with that frame, as in the evaluator: whenever the
//! mutator lock changes hands the thread giving it up writes its copies
//! back to the frame they came from (its *home*), and the thread taking it
//! reads them from there. Only one thread runs between two such points, so
//! this is indistinguishable from sharing the memory. The home of a thread
//! spawned by another thread is that thread's frame, so the two steps run
//! along the chain of spawners; a thread that ends hands its children on to
//! its own home, and a function frame that dies leaves the threads spawned
//! from it with private copies.
//!
//! Values the backend keeps in static storage (interpolated strings,
//! records, lists: one buffer per site) are private to a thread: each thread
//! has an image of the static data, taken from the spawner's when it is
//! spawned, saved when it gives the lock up and restored when it takes it.
//! The collection-literal cells inside an image hold references, so the
//! backend's `literals` routine visits them in every image as well.
//!
//! The backend emits spawn, exit, the blocking bracket, the join and that
//! synchronisation (`lib.rs`, Linux x86-64) against `thread_offsets`.
use super::{
    RT_CELL_LIMIT, RT_CELL_TOP, RT_CELLS, RT_CURRENT, RT_GIL_NEXT, RT_GIL_SERVING, RT_LIVE_THREADS,
    RT_THREAD_HIGH, RT_THREADS, d,
};
use crate::gc_abi::RootCell;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::size_of;

/// Thread records (the main thread is record 0).
pub(crate) const MAX_THREADS: u64 = 64;
/// Words per record.
pub(super) const RECORD_WORDS: usize = 16;
const RECORD_SHIFT: u8 = 7;
const _: () = assert!(RECORD_WORDS * 8 == 1 << RECORD_SHIFT);

/// 1 while the thread exists.
pub(super) const TH_STATE: i32 = 0;
/// Its RootCell array (cell 0 is never a frame root).
pub(super) const TH_CELLS: i32 = 8;
/// Its top live cell and the end of its cells, valid while it does not run.
pub(super) const TH_TOP: i32 = 16;
pub(super) const TH_LIMIT: i32 = 24;
/// The top live cell at the last relocation pause / mark start (0: none).
pub(super) const TH_SNAP: i32 = 32;
pub(super) const TH_MSNAP: i32 = 40;
/// Its machine stack mapping and the mutator-lock ticket it waits for.
const TH_STACK: i32 = 48;
const TH_TICKET: i32 = 56;
/// Variables shared with the spawning frame (see `ThreadOffsets`): the
/// spawn site's capture table, the frame the variables live in and how many
/// bytes of it are meaningful, and this thread's own copy of that frame.
const TH_TABLE: i32 = 64;
const TH_HOME: i32 = 72;
const TH_HOME_BYTES: i32 = 80;
const TH_FRAME: i32 = 88;
/// The record of the thread that spawned this one, when that thread shares
/// variables with a spawner of its own (0: the home needs no further hop).
const TH_PARENT: i32 = 96;
/// The lowest stack address its function prologues accept, valid while it
/// does not run (the running thread's is in the backend's `stack_floor`).
const TH_FLOOR: i32 = 104;
/// Its image of the backend's static data, valid while it does not run (0:
/// none yet). The backend keeps many values in per-site static storage, so
/// each thread owns a copy that is swapped with the live data at the lock.
const TH_DATA: i32 = 112;

/// What the backend's thread leaves need, as offsets.
pub(crate) struct ThreadOffsets {
    pub threads: i32,
    pub record_bytes: i32,
    pub state: i32,
    pub cells: i32,
    pub top: i32,
    pub limit: i32,
    pub snap: i32,
    pub mark_snap: i32,
    pub stack: i32,
    pub ticket: i32,
    pub table: i32,
    pub home: i32,
    pub home_bytes: i32,
    pub frame: i32,
    pub parent: i32,
    pub floor: i32,
    pub data: i32,
    pub current: i32,
    pub gil_next: i32,
    pub gil_serving: i32,
    pub live: i32,
    /// Records `[0, high)` are the only ones ever used.
    pub high: i32,
    pub rt_cells: i32,
    pub rt_cell_top: i32,
    pub rt_cell_limit: i32,
    pub cell_bytes: i32,
}

pub(crate) fn thread_offsets() -> ThreadOffsets {
    ThreadOffsets {
        threads: d(RT_THREADS),
        record_bytes: 1 << RECORD_SHIFT,
        state: TH_STATE,
        cells: TH_CELLS,
        top: TH_TOP,
        limit: TH_LIMIT,
        snap: TH_SNAP,
        mark_snap: TH_MSNAP,
        stack: TH_STACK,
        ticket: TH_TICKET,
        table: TH_TABLE,
        home: TH_HOME,
        home_bytes: TH_HOME_BYTES,
        frame: TH_FRAME,
        parent: TH_PARENT,
        floor: TH_FLOOR,
        data: TH_DATA,
        current: d(RT_CURRENT),
        gil_next: d(RT_GIL_NEXT),
        gil_serving: d(RT_GIL_SERVING),
        live: d(RT_LIVE_THREADS),
        high: d(RT_THREAD_HIGH),
        rt_cells: d(RT_CELLS),
        rt_cell_top: d(RT_CELL_TOP),
        rt_cell_limit: d(RT_CELL_LIMIT),
        cell_bytes: size_of::<RootCell>() as i32,
    }
}

/// At startup (V3 = runtime, `cells`/`cell_top`/`cell_limit` set): the main
/// thread is record 0, running, holding ticket 0. Clobbers V0, V1.
pub(super) fn init_main<E: PortableAsm>(a: &mut E) {
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(RT_THREADS));
    a.store_ptr_disp32(R::V3, d(RT_CURRENT), R::V1);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V1, TH_STATE, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_GIL_NEXT), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_THREAD_HIGH), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CELLS));
    a.store_ptr_disp32(R::V1, TH_CELLS, R::V0);
    a.store_ptr_disp32(R::V1, TH_TOP, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CELL_LIMIT));
    a.store_ptr_disp32(R::V1, TH_LIMIT, R::V0);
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
    // The running thread's top lives in the runtime block.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_CURRENT));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_CELL_TOP));
    a.store_ptr_disp32(R::V0, TH_TOP, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_CELL_LIMIT));
    a.store_ptr_disp32(R::V0, TH_LIMIT, R::V1);
    a.mov_reg_reg(R::V0, R::V3);
    a.add_reg_imm32(R::V0, d(RT_THREADS));
    a.load_ptr_disp32(R::V2, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(records);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V1, 0);
    a.push_reg(R::V2);
    a.load_ptr_disp32(R::V2, R::V0, TH_STATE);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, dead);
    a.load_ptr_disp32(R::V1, R::V0, TH_TOP);
    a.bind_text_label(dead);
    a.pop_reg(R::V2);
    a.store_ptr_disp32(R::V0, snap_field, R::V1);
    a.add_reg_imm32(R::V0, 1 << RECORD_SHIFT);
    a.sub_reg_imm8(R::V2, 1);
    a.jmp_label(records);
    a.bind_text_label(done);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(rec_field), R::V0);
    a.store_ptr_disp32(R::V3, d(cell_field), R::V0);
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
    a.bind_text_label(entry);
    a.load_ptr_disp32(R::V0, R::V3, d(rec_field));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_THREAD_HIGH));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, RECORD_SHIFT);
    a.add_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(RT_THREADS));
    a.load_ptr_disp32(R::V2, R::V3, d(cell_field));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, have);
    a.load_ptr_disp32(R::V2, R::V1, TH_CELLS);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, next_record);
    a.add_reg_imm32(R::V2, size_of::<RootCell>() as i32);
    a.bind_text_label(have);
    a.load_ptr_disp32(R::V0, R::V1, snap_field);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, found);
    a.bind_text_label(next_record);
    a.load_ptr_disp32(R::V0, R::V3, d(rec_field));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(rec_field), R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(cell_field), R::V0);
    a.jmp_label(entry);
    a.bind_text_label(found);
}

/// Consume the cell `peek` left in V2 (preserved). Clobbers V0.
pub(super) fn advance<E: PortableAsm>(a: &mut E, cell_field: usize) {
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, size_of::<RootCell>() as i32);
    a.store_ptr_disp32(R::V3, d(cell_field), R::V0);
}
