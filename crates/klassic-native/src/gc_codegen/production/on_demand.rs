//! What can grow with the heap: the two remembered sets, the Old mark stack
//! and the Old generation itself.
//!
//! Each of the arrays has room for the worst case, an entry per word of an Old half or per
//! smallest object of one, so none of them can fill up. Together they are
//! larger than the heap, but a program uses little of them. They lie at the
//! end of the metadata mapping (`Layout::near`), out of reach of a disp32.
//! Linux and macOS back a page once it is touched. Windows charges a program
//! for all it commits: there this part is only reserved at the start, and
//! `STEP_BYTES` more are committed whenever an index passes the usable part.
//!
//! The same goes for the Old halves: `OLD_STEP_BYTES` more are committed
//! before `old_top` passes what is usable, and nothing reads above `old_top`.
//! What is committed once stays so. The semispaces of Young take its lowest
//! pages, so it is usable up to the size of both (`young_size.rs`). A program that releases idle pages
//! (`uncommit.rs`) or touches the heap in advance commits all of it at the
//! start.
use super::{Labels, Runtime, d};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const STEP_BYTES: u64 = 1 << 20;
const STEP_ENTRIES: u64 = STEP_BYTES / 8;
/// An Old half is a multiple of it (`geometry::OLD_GRANULE`).
const OLD_STEP_BYTES: u64 = 2 << 20;
/// The heap offset up to which Young is usable.
pub(super) const YOUNG_USABLE: usize = offset_of!(Runtime, young_usable);
const OLD_USABLE: usize = offset_of!(Runtime, old_usable);
const OLD_USABLE_IDLE: usize = offset_of!(Runtime, old_usable_idle);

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
    grow_old: T,
}

impl<T> CommitLabels<T> {
    pub(crate) fn new(mut create: impl FnMut() -> T) -> Self {
        Self {
            reserve: create(),
            commit: create(),
            grow: [create(), create()],
            grow_old: create(),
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
    a.load_ptr(scratch, R::V3, d(array.usable()));
    a.cmp_reg_reg(index, scratch);
    a.jcc_label(C::Below, usable);
    a.call_label(commit.grow[array as usize]);
    a.jmp_label(again);
    a.bind_text_label(usable);
    a.pop_reg(scratch);
}

/// Make the current Old half usable up to the heap offset `end` (V3 =
/// runtime), before `old_top` moves there. Preserves every register.
pub(super) fn ensure_old<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, end: R) {
    let Some(commit) = l.commit else {
        return;
    };
    let again = a.create_text_label();
    let usable = a.create_text_label();
    let scratch = if end == R::V0 { R::V1 } else { R::V0 };
    a.push_reg(scratch);
    a.bind_text_label(again);
    a.load_ptr(scratch, R::V3, d(OLD_USABLE));
    a.cmp_reg_reg(scratch, end);
    a.jcc_label(C::AboveOrEqual, usable);
    a.call_label(commit.grow_old);
    a.jmp_label(again);
    a.bind_text_label(usable);
    a.pop_reg(scratch);
}

/// Make the pages of a Young semispace of `pages` usable beside those of one of
/// `others` pages (a runtime word): both take the lowest pages of Young. Jumps to
/// `failed` when the system has no memory. The caller excludes other calls.
/// Clobbers V0..V2; `pages` is neither of these.
pub(super) fn ensure_young<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    pages: R,
    others: usize,
    failed: E::TextLabel,
) {
    let Some(commit) = l.commit else {
        return;
    };
    let usable = a.create_text_label();
    a.load_ptr(R::V2, R::V3, d(others));
    a.add_reg_reg(R::V2, pages);
    a.add_reg_imm32(R::V2, 1);
    a.shl_reg_imm8(R::V2, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.cmp_reg_u64(R::V2, l.geo.young_end);
    let within = a.create_text_label();
    a.jcc_label(C::Below, within);
    a.mov_imm64(R::V2, l.geo.young_end);
    a.bind_text_label(within);
    a.mov_reg_reg(R::V1, R::V2);
    a.load_ptr(R::V0, R::V3, d(YOUNG_USABLE));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, usable);
    a.sub_reg_reg(R::V1, R::V0);
    a.push_reg(R::V7);
    a.load_ptr(R::V7, R::V3, d(super::RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V0);
    a.call_label(commit.commit);
    a.pop_reg(R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, failed);
    a.store_ptr(R::V3, d(YOUNG_USABLE), R::V2);
    if l.timing {
        a.push_reg(R::V7);
        a.add_shared_word(R::V3, d(super::uncommit::COMMITTED), R::V1, R::V7);
        a.pop_reg(R::V7);
    }
    a.bind_text_label(usable);
}

/// The end of the part of Young that is committed at the start.
pub(super) fn young_at_start<T>(l: &Labels<T>, pre_touch: bool) -> u64 {
    if whole_heap_at_once(l, pre_touch) {
        l.geo.young_end
    } else {
        super::young_size::first_end(&l.geo)
    }
}

/// The Old halves change places (every mutator is stopped). Clobbers V0, V1.
pub(super) fn at_old_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.commit.is_none() {
        return;
    }
    a.load_ptr(R::V0, R::V3, d(OLD_USABLE));
    a.load_ptr(R::V1, R::V3, d(OLD_USABLE_IDLE));
    a.store_ptr(R::V3, d(OLD_USABLE), R::V1);
    a.store_ptr(R::V3, d(OLD_USABLE_IDLE), R::V0);
}

/// `grow_old` (V3 = runtime): commit a step more of the current Old half,
/// with the same tolerance for races as `grow`. Preserves every register.
fn emit_grow_old<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    commit: &CommitLabels<E::TextLabel>,
) {
    a.bind_text_label(commit.grow_old);
    let saved = [R::V0, R::V1, R::V2, R::V6, R::V7];
    for reg in saved {
        a.push_reg(reg);
    }
    a.load_ptr(R::V6, R::V3, d(OLD_USABLE));
    a.load_ptr(R::V7, R::V3, d(super::RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V6);
    a.mov_imm64(R::V1, OLD_STEP_BYTES);
    a.call_label(commit.commit);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, l.oom);
    a.mov_reg_reg(R::V0, R::V6);
    a.mov_reg_reg(R::V2, R::V6);
    a.add_reg_imm32(R::V2, OLD_STEP_BYTES as i32);
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(OLD_USABLE));
    a.atomic_compare_exchange(R::V1, R::V2);
    if l.timing {
        // Count the step once: only the thread whose exchange succeeded.
        let counted = a.create_text_label();
        a.cmp_reg_reg(R::V0, R::V6);
        a.jcc_label(C::NotEqual, counted);
        a.mov_imm64(R::V0, OLD_STEP_BYTES);
        a.add_shared_word(R::V3, d(super::uncommit::COMMITTED), R::V0, R::V7);
        a.bind_text_label(counted);
    }
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// Whether the Old halves are committed at the start.
pub(super) fn whole_heap_at_once<T>(l: &Labels<T>, pre_touch: bool) -> bool {
    l.commit.is_none() || pre_touch || l.geo.uncommit.is_some()
}

/// Map the heap (V0 = its address, or 0). Clobbers the caller-saved
/// registers.
pub(super) fn map_heap<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, pre_touch: bool) {
    let g = &l.geo;
    let Some(commit) = l.commit else {
        a.mov_imm64(R::V7, g.heap_bytes);
        a.call_label(l.heap_map.unwrap_or(l.map));
        return;
    };
    let failed = a.create_text_label();
    let at_once = whole_heap_at_once(l, pre_touch);
    let usable = if at_once { g.old_half } else { 0 };
    super::store_rt_imm(a, YOUNG_USABLE, young_at_start(l, pre_touch));
    super::store_rt_imm(a, OLD_USABLE, g.young_end + usable);
    super::store_rt_imm(a, OLD_USABLE_IDLE, g.young_end + g.old_half + usable);
    a.mov_imm64(R::V1, g.heap_bytes);
    a.call_label(commit.reserve);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, failed);
    a.push_reg(R::V0);
    a.mov_reg_reg(R::V7, R::V0);
    let young = young_at_start(l, pre_touch);
    a.mov_imm64(R::V1, if at_once { g.heap_bytes } else { young });
    a.call_label(commit.commit);
    a.pop_reg(R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, failed);
    a.mov_reg_reg(R::V0, R::V7);
    a.bind_text_label(failed);
}

/// `grow[array]` (V3 = runtime): commit a step more. Threads can do so at the
/// same time: committing twice is harmless, and the length only passes a step
/// that is committed. Preserves every register.
pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(commit) = l.commit else {
        return;
    };
    emit_grow_old(a, l, &commit);
    let layout = &l.geo.layout;
    for array in [Array::Remembered, Array::OldMarks] {
        a.bind_text_label(commit.grow[array as usize]);
        let saved = [R::V0, R::V1, R::V2, R::V6, R::V7];
        for reg in saved {
            a.push_reg(reg);
        }
        a.load_ptr(R::V6, R::V3, d(array.usable()));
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
            a.jcc_label(C::Equal, l.metadata_oom);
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
