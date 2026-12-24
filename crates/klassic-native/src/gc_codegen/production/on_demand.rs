//! The arrays that can grow with the heap: the two remembered sets and the
//! Old mark stack.
//!
//! Each has room for the worst case, an entry per word of an Old half or per
//! smallest object of one, so none of them can fill up. Together they are
//! larger than the heap, but a program uses little of them. They lie at the
//! end of the metadata mapping (`Layout::near`), out of reach of a disp32.
//! Linux and macOS back a page once it is touched. Windows charges a program
//! for all it commits: there this part is only reserved at the start, and
//! `STEP_BYTES` more are committed whenever an index passes the usable part.
use super::{Labels, Runtime, d};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const STEP_BYTES: u64 = 1 << 20;
const STEP_ENTRIES: u64 = STEP_BYTES / 8;

/// Leaves and routines of a system that commits memory separately.
#[derive(Clone, Copy)]
pub(crate) struct CommitLabels<T> {
    /// Backend leaf: `(V1 = bytes) -> V0` = the address of reserved space, or
    /// 0. Preserves every other register.
    pub(crate) reserve: T,
    /// Backend leaf: `(V7 = address, V1 = bytes) -> V0 = 1` when the zeroed
    /// memory there is usable, else 0. Preserves every other register.
    pub(crate) commit: T,
    grow: [T; 2],
}

impl<T> CommitLabels<T> {
    pub(crate) fn new(mut create: impl FnMut() -> T) -> Self {
        Self {
            reserve: create(),
            commit: create(),
            grow: [create(), create()],
        }
    }
}

#[derive(Clone, Copy)]
pub(super) enum Array {
    /// Both remembered sets, which keep one usable length.
    Remembered,
    /// The Old mark stack, which grows down from its end.
    OldMarks,
}

impl Array {
    /// The runtime word that holds the number of usable entries.
    fn usable(self) -> usize {
        match self {
            Self::Remembered => offset_of!(Runtime, remset_usable),
            Self::OldMarks => offset_of!(Runtime, mstack_usable),
        }
    }
}

/// Make the entry `index` usable (V3 = runtime). Preserves every register.
pub(super) fn ensure<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, array: Array, index: R) {
    let Some(commit) = l.commit else {
        return;
    };
    let again = a.create_text_label();
    let usable = a.create_text_label();
    let scratch = if index == R::V0 { R::V1 } else { R::V0 };
    a.push_reg(scratch);
    a.bind_text_label(again);
    a.load_ptr_disp32(scratch, R::V3, d(array.usable()));
    a.cmp_reg_reg(index, scratch);
    a.jcc_label(C::Below, usable);
    a.call_label(commit.grow[array as usize]);
    a.jmp_label(again);
    a.bind_text_label(usable);
    a.pop_reg(scratch);
}

/// `grow[array]` (V3 = runtime): commit a step more. Threads can do so at the
/// same time: committing twice is harmless, and the length only passes a step
/// that is committed. Preserves every register.
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(commit) = l.commit else {
        return;
    };
    let layout = &l.geo.layout;
    for array in [Array::Remembered, Array::OldMarks] {
        a.bind_text_label(commit.grow[array as usize]);
        let saved = [R::V0, R::V1, R::V2, R::V6, R::V7];
        for reg in saved {
            a.push_reg(reg);
        }
        a.load_ptr_disp32(R::V6, R::V3, d(array.usable()));
        let starts = match array {
            Array::Remembered => [Some(layout.remset), Some(layout.remset2)],
            Array::OldMarks => [Some(layout.mstack + l.geo.mstack_entries * 8), None],
        };
        for start in starts.into_iter().flatten() {
            a.mov_imm64(R::V7, start);
            a.add_reg_reg(R::V7, R::V3);
            a.mov_reg_reg(R::V1, R::V6);
            a.shl_reg_imm8(R::V1, 3);
            match array {
                Array::Remembered => a.add_reg_reg(R::V7, R::V1),
                Array::OldMarks => {
                    a.sub_reg_reg(R::V7, R::V1);
                    a.sub_reg_imm32(R::V7, STEP_BYTES as i32);
                }
            }
            a.mov_imm64(R::V1, STEP_BYTES);
            a.call_label(commit.commit);
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, l.oom);
        }
        a.mov_reg_reg(R::V0, R::V6);
        a.mov_reg_reg(R::V2, R::V6);
        a.add_reg_imm32(R::V2, STEP_ENTRIES as i32);
        a.mov_reg_reg(R::V1, R::V3);
        a.add_reg_imm32(R::V1, d(array.usable()));
        a.atomic_compare_exchange(R::V1, R::V2);
        for reg in saved.into_iter().rev() {
            a.pop_reg(reg);
        }
        a.ret();
    }
}

/// Map the metadata (V0 = its address, or 0). Clobbers the caller-saved
/// registers.
pub(super) fn map_metadata<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let layout = &l.geo.layout;
    let Some(commit) = l.commit else {
        a.mov_imm64(R::V7, layout.total);
        a.call_label(l.map);
        return;
    };
    let failed = a.create_text_label();
    a.mov_imm64(R::V1, layout.total);
    a.call_label(commit.reserve);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, failed);
    a.push_reg(R::V0);
    a.mov_reg_reg(R::V7, R::V0);
    a.mov_imm64(R::V1, layout.near);
    a.call_label(commit.commit);
    a.pop_reg(R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, failed);
    a.mov_reg_reg(R::V0, R::V7);
    a.bind_text_label(failed);
}
