//! Strong handles (completion plan step 4.3, G13): a runtime-internal
//! API that keeps an object alive and reachable from outside managed
//! frames, for example for native code that holds a reference across
//! collections. The language has no surface for it.
//!
//! The table is one more set of RootCells, owned by a pseudo thread
//! record placed right after the mutator records (`Runtime::handle_record`,
//! index `MAX_THREADS`). `threads::snapshot` and `threads::peek` include
//! it, so every mark lane visits its cells concurrently from its root
//! snapshot and every relocation scan heals them, exactly like a
//! mutator's frame cells, and no stop walks the table. The record is
//! never running, so no rendezvous waits for it.
//!
//! - `handle_new`: V0 = payload address -> V0 = handle (a cell index, at
//!   least 1), or all ones when the table is full. A free cell is reused
//!   first, else the top grows. Writing a reference into a vacant cell
//!   overwrites no reference, so it needs no SATB record; the referent is
//!   held by the caller, so a mark already reaches it or it was born
//!   marked, and during relocation the caller only holds to-space
//!   references.
//! - `handle_get`: V0 = handle -> V0 = payload address, or null for an
//!   invalid or freed handle. The cell is read through `root_load`, which
//!   relocates and heals it while a relocation phase is open.
//! - `handle_free`: V0 = handle. While a mark lane is still visiting root
//!   snapshots, the reference the cell loses is recorded first, as a
//!   frame cell's is; then the cell takes a free-list link.
//!
//! A free cell holds `FREE_TAG | next free index`, never a heap address,
//! so the collector ignores it. Writers are serialized by the handle lock;
//! the collector only heals cells by compare-and-swap. Each entry point
//! preserves every register but V0.
use super::{
    Labels, Runtime, d,
    fields::heap_offset,
    lane, lea_rt, load_runtime,
    threads::{TH_CELLS, TH_LIMIT, TH_STATE, TH_TOP},
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Cells in the table (handles 1..=HANDLE_CELLS).
pub(super) const HANDLE_CELLS: usize = 1024;
/// log2 of a cell's size: the cells are `RootCell`s, value first.
const CELL_SHIFT: u8 = 5;
const _: () = assert!(size_of::<crate::gc_abi::RootCell>() == 1 << CELL_SHIFT);
/// Words of `Runtime::handle_cells` (cell 0 is unused).
pub(super) const HANDLE_WORDS: usize = (HANDLE_CELLS + 1) << (CELL_SHIFT - 3);
/// Marks a free cell; the low bits are the next free index (0: none).
const FREE_TAG: u64 = 1 << 63;
const RECORD: usize = offset_of!(Runtime, handle_record);
const CELLS: usize = offset_of!(Runtime, handle_cells);
const FREE: usize = offset_of!(Runtime, handle_free);
const LOCK: usize = offset_of!(Runtime, handle_lock);
pub(super) const LIVE: usize = offset_of!(Runtime, handles_live);

/// At startup (V3 = runtime): an empty table. Clobbers V0 and V1.
pub(super) fn startup<E: PortableAsm>(a: &mut E) {
    lea_rt(a, R::V1, RECORD);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V1, TH_STATE, R::V0);
    lea_rt(a, R::V0, CELLS);
    a.store_ptr_disp32(R::V1, TH_CELLS, R::V0);
    a.store_ptr_disp32(R::V1, TH_TOP, R::V0);
    a.add_reg_imm32(R::V0, (HANDLE_CELLS << CELL_SHIFT) as i32);
    a.store_ptr_disp32(R::V1, TH_LIMIT, R::V0);
}

fn lock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_none() {
        return;
    }
    let retry = a.create_text_label();
    a.push_reg(R::V0);
    lea_rt(a, R::V1, LOCK);
    a.mov_imm64(R::V2, 1);
    a.bind_text_label(retry);
    a.mov_imm64(R::V0, 0);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, retry);
    a.pop_reg(R::V0);
}

fn unlock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_none() {
        return;
    }
    lea_rt(a, R::V1, LOCK);
    a.mov_imm64(R::V2, 0);
    a.atomic_store_release(R::V1, R::V2);
}

/// V0 = handle -> V1 = its cell, or jump to `invalid` unless 1 <= handle
/// and the cell is at most the table's top. Clobbers V2.
fn cell<E: PortableAsm>(a: &mut E, invalid: E::TextLabel) {
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, invalid);
    a.cmp_reg_imm32(R::V0, HANDLE_CELLS as i32);
    a.jcc_label(C::Above, invalid);
    lea_rt(a, R::V1, CELLS);
    a.mov_reg_reg(R::V2, R::V0);
    a.shl_reg_imm8(R::V2, CELL_SHIFT);
    a.add_reg_reg(R::V1, R::V2);
    a.load_ptr_disp32(R::V2, R::V3, d(RECORD + TH_TOP as usize));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Above, invalid);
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

pub(super) fn emit_handles<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;

    // handle_new
    let saved = [R::V1, R::V2, R::V6, R::V3];
    let append = a.create_text_label();
    let take = a.create_text_label();
    let full = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.handle_new);
    push_all(a, &saved);
    load_runtime(a, runtime);
    lock(a, l);
    a.load_ptr_disp32(R::V1, R::V3, d(FREE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, append);
    lea_rt(a, R::V6, CELLS);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V2, CELL_SHIFT);
    a.add_reg_reg(R::V6, R::V2);
    a.load_ptr_disp32(R::V2, R::V6, 0);
    a.shl_reg_imm8(R::V2, 1);
    a.shr_reg_imm8(R::V2, 1);
    a.store_ptr_disp32(R::V3, d(FREE), R::V2);
    a.jmp_label(take);
    a.bind_text_label(append);
    a.load_ptr_disp32(R::V6, R::V3, d(RECORD + TH_TOP as usize));
    a.add_reg_imm32(R::V6, 1 << CELL_SHIFT);
    a.load_ptr_disp32(R::V2, R::V3, d(RECORD + TH_LIMIT as usize));
    a.cmp_reg_reg(R::V6, R::V2);
    a.jcc_label(C::Above, full);
    a.store_ptr_disp32(R::V3, d(RECORD + TH_TOP as usize), R::V6);
    lea_rt(a, R::V2, CELLS);
    a.mov_reg_reg(R::V1, R::V6);
    a.sub_reg_reg(R::V1, R::V2);
    a.shr_reg_imm8(R::V1, CELL_SHIFT);
    a.bind_text_label(take);
    a.atomic_store_release(R::V6, R::V0);
    super::copy::bump(a, LIVE, R::V2);
    a.mov_reg_reg(R::V0, R::V1);
    a.jmp_label(done);
    a.bind_text_label(full);
    a.mov_imm64(R::V0, u64::MAX);
    a.bind_text_label(done);
    a.push_reg(R::V0);
    unlock(a, l);
    a.pop_reg(R::V0);
    pop_all(a, &saved);
    a.ret();

    // handle_get
    let saved = [R::V1, R::V2, R::V3];
    let invalid = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.handle_get);
    push_all(a, &saved);
    load_runtime(a, runtime);
    cell(a, invalid);
    a.mov_reg_reg(R::V0, R::V1);
    a.call_label(l.root_load);
    // Bit 63 clear: a reference (or null), not a free-list link.
    a.bt_reg_imm8(R::V0, 63);
    a.jcc_label(C::AboveOrEqual, done);
    a.bind_text_label(invalid);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
    pop_all(a, &saved);
    a.ret();

    // handle_free
    let saved = [
        R::V0,
        R::V1,
        R::V2,
        R::V6,
        R::V7,
        R::V8,
        R::V9,
        R::V10,
        R::V11,
        R::V3,
    ];
    let invalid = a.create_text_label();
    let recorded = a.create_text_label();
    a.bind_text_label(l.handle_free);
    push_all(a, &saved);
    load_runtime(a, runtime);
    lock(a, l);
    cell(a, invalid);
    a.mov_reg_reg(R::V10, R::V0);
    a.mov_reg_reg(R::V11, R::V1);
    a.atomic_load_acquire(R::V0, R::V11);
    // Already free: nothing to do.
    a.bt_reg_imm8(R::V0, 63);
    a.jcc_label(C::Below, invalid);
    if let Some(w) = &l.worker {
        // As `roots::satb_root`, without the watermark: these cells are
        // not LIFO, so every loss is recorded while roots are pending.
        a.load_ptr_disp32(R::V1, R::V3, d(lane::ROOTS_ANY_PENDING));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, recorded);
        a.push_reg(R::V10);
        a.push_reg(R::V11);
        let restore = a.create_text_label();
        heap_offset(a, g, R::V0, R::V2, restore);
        if super::mark::records_without_lock(a, l) {
            // The handle lock makes this the only writer of the cell.
            super::mark::record_previous_unlocked(a, l);
        } else {
            a.call_label(w.lock);
            super::mark::record_previous(a, l);
            a.call_label(w.unlock);
        }
        a.bind_text_label(restore);
        a.pop_reg(R::V11);
        a.pop_reg(R::V10);
    }
    a.bind_text_label(recorded);
    a.load_ptr_disp32(R::V0, R::V3, d(FREE));
    a.mov_imm64(R::V1, FREE_TAG);
    a.or_reg_reg(R::V0, R::V1);
    a.atomic_store_release(R::V11, R::V0);
    a.store_ptr_disp32(R::V3, d(FREE), R::V10);
    a.load_ptr_disp32(R::V0, R::V3, d(LIVE));
    a.sub_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(LIVE), R::V0);
    a.bind_text_label(invalid);
    unlock(a, l);
    pop_all(a, &saved);
    a.ret();
}
