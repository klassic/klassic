//! Process-wide strong RootCells. A handle encodes a slot and its reuse
//! generation. The table grows within its reserved storage; freed slots
//! are recycled until their generation is exhausted.
use super::{Labels, Runtime, d, load_runtime, threads};
use crate::gc_abi::RootCell;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const CAPACITY: usize = 4096;
const TABLE: usize = offset_of!(Runtime, strong);
const LEN: usize = offset_of!(Runtime, strong_len);
const FREE: usize = offset_of!(Runtime, strong_free);
const GENERATION: i32 = offset_of!(RootCell, reuse_generation) as i32;
const NEXT_FREE: i32 = offset_of!(RootCell, reserved) as i32;
const SHIFT: u8 = size_of::<RootCell>().trailing_zeros() as u8;
const SHARED_RECORD: u64 = u64::MAX;
const _: () = assert!(size_of::<RootCell>().is_power_of_two());

fn snapshot_end(snap_field: i32) -> usize {
    let index = match snap_field {
        threads::TH_SNAP => 0,
        threads::TH_MSNAP => 1,
        threads::TH_YSNAP => 2,
        _ => unreachable!("unknown root snapshot"),
    };
    offset_of!(Runtime, strong_snapshot_end) + index * size_of::<u64>()
}

/// Put the shared table before the ordinary mutator records in the
/// snapshot cursor. Publication only adds roots from existing roots.
pub(super) fn snapshot<E: PortableAsm>(
    a: &mut E,
    snap_field: i32,
    rec_field: usize,
    cell_field: usize,
) {
    let empty = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(LEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    a.shl_reg_imm8(R::V0, SHIFT);
    super::lea_rt(a, R::V1, TABLE);
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(snapshot_end(snap_field)), R::V0);
    a.store_ptr_disp32(R::V3, d(cell_field), R::V1);
    super::store_rt_imm(a, rec_field, SHARED_RECORD);
    a.bind_text_label(empty);
}

/// Feed the same budgeted scanner as frame RootCells.
pub(super) fn peek<E: PortableAsm>(
    a: &mut E,
    snap_field: i32,
    rec_field: usize,
    cell_field: usize,
    found: E::TextLabel,
) {
    let frames = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(rec_field));
    a.cmp_reg_imm8(R::V0, -1);
    a.jcc_label(C::NotEqual, frames);
    a.load_ptr_disp32(R::V2, R::V3, d(cell_field));
    a.load_ptr_disp32(R::V1, R::V3, d(snapshot_end(snap_field)));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::Below, found);
    super::store_rt_imm(a, rec_field, 0);
    super::store_rt_imm(a, cell_field, 0);
    a.bind_text_label(frames);
}

/// V6 = cell for the slot in V7. Preserves V7.
fn cell_at<E: PortableAsm>(a: &mut E) {
    a.mov_reg_reg(R::V6, R::V7);
    a.shl_reg_imm8(R::V6, SHIFT);
    a.add_reg_reg(R::V6, R::V3);
    a.add_reg_imm32(R::V6, d(TABLE));
}

/// Resolve a handle in V0. V6 = occupied cell, V7 = slot.
fn lookup<E: PortableAsm>(a: &mut E, stale: E::TextLabel) {
    a.mov_reg_reg(R::V7, R::V0);
    a.shl_reg_imm8(R::V7, 32);
    a.shr_reg_imm8(R::V7, 32);
    a.load_ptr_disp32(R::V1, R::V3, d(LEN));
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::AboveOrEqual, stale);
    cell_at(a);
    a.shr_reg_imm8(R::V0, 32);
    a.load_ptr_disp32(R::V1, R::V6, GENERATION);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, stale);
    a.atomic_load_acquire(R::V0, R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, stale);
}

/// Registered-mutator API. Preserve every register except V0. The
/// existing handle lock serializes publishers; scanners only heal cells.
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, runtime: E::DataLabel) {
    let saved = [
        R::V1,
        R::V2,
        R::V3,
        R::V6,
        R::V7,
        R::V8,
        R::V9,
        R::V10,
        R::V11,
    ];
    let exit = a.create_text_label();
    let stale = a.create_text_label();
    let full = a.create_text_label();
    let append = a.create_text_label();
    let publish = a.create_text_label();
    let retired = a.create_text_label();
    let enter = |a: &mut E, entry| {
        a.bind_text_label(entry);
        for reg in saved {
            a.push_reg(reg);
        }
        load_runtime(a, runtime);
    };

    // V0 = registered source RootCell; return a handle or all ones.
    enter(a, l.strong_new);
    super::weak::lock(a, l);
    a.call_label(l.root_load);
    a.mov_reg_reg(R::V1, R::V0);
    super::fields::heap_offset(a, &l.geo, R::V1, R::V2, full);
    a.load_ptr_disp32(R::V7, R::V3, d(FREE));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, append);
    a.sub_reg_imm8(R::V7, 1);
    cell_at(a);
    a.load_ptr_disp32(R::V1, R::V6, NEXT_FREE);
    a.store_ptr_disp32(R::V3, d(FREE), R::V1);
    a.jmp_label(publish);
    a.bind_text_label(append);
    a.load_ptr_disp32(R::V7, R::V3, d(LEN));
    a.cmp_reg_imm32(R::V7, CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
    cell_at(a);
    a.mov_reg_reg(R::V1, R::V7);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(LEN), R::V1);
    a.bind_text_label(publish);
    a.atomic_store_release(R::V6, R::V0);
    a.load_ptr_disp32(R::V0, R::V6, GENERATION);
    a.shl_reg_imm8(R::V0, 32);
    a.or_reg_reg(R::V0, R::V7);
    a.jmp_label(exit);
    a.bind_text_label(full);
    a.mov_imm64(R::V0, u64::MAX);
    a.jmp_label(exit);

    // V0 = handle, V1 = registered empty RootCell. Return success.
    enter(a, l.strong_load_into);
    a.mov_reg_reg(R::V8, R::V1);
    super::weak::lock(a, l);
    lookup(a, stale);
    a.mov_reg_reg(R::V0, R::V6);
    a.call_label(l.root_load);
    a.atomic_store_release(R::V8, R::V0);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(exit);

    // V0 = handle. Keep the outgoing root for any active SATB cut.
    enter(a, l.strong_release);
    super::weak::lock(a, l);
    lookup(a, stale);
    if let Some(w) = &l.worker {
        let cleared = a.create_text_label();
        a.push_reg(R::V6);
        a.push_reg(R::V7);
        super::fields::heap_offset(a, &l.geo, R::V0, R::V2, cleared);
        super::worker::lock(a, l);
        super::mark::enqueue_barrier(a, &l.geo, w);
        super::worker::unlock(a, l);
        a.bind_text_label(cleared);
        a.pop_reg(R::V7);
        a.pop_reg(R::V6);
    }
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V6, R::V0);
    a.load_ptr_disp32(R::V0, R::V6, GENERATION);
    a.mov_imm64(R::V1, u32::MAX.into());
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, retired);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V6, GENERATION, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(FREE));
    a.store_ptr_disp32(R::V6, NEXT_FREE, R::V1);
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(FREE), R::V7);
    a.bind_text_label(retired);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(exit);
    a.bind_text_label(stale);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(exit);
    super::weak::unlock(a, l);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}
