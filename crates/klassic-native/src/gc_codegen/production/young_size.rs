//! How much of its reserved range a Young semispace uses.
//!
//! The first write to a page of fresh memory costs a page fault, and memory
//! that was not used for long has left the caches. A program that leaves few
//! survivors is served best by a small semispace that it uses again and
//! again; one with many survivors needs a large one, or it copies them too
//! often. So the first semispace has `START_BYTES`, and each Young flip
//! chooses the size of the next one:
//!
//! - `SURVIVOR_FACTOR` times what the Young lane found alive, so that copying
//!   stays a small part of the allocation that causes it;
//! - `CYCLE_FACTOR` times what the program allocates while a collection
//!   runs, so that it does not catch up with the collector;
//! - `1 << UNKNOWN_FACTOR_SHIFT` times the current size if the program filled
//!   it before the Young lane was done, as nothing is known then;
//! - no less than half of the current size, so that a single quiet interval
//!   does not undo what was learned.
//!
//! What the flip can copy is added to that. Copies and new objects share the
//! semispace while the relocation runs, and a program that finds little room
//! left has to help with the copying. Grow immediately, but shrink only
//! when at least one eighth of the current pages can be released.
//!
//! A program that fills the semispace while the Young lane still traces would
//! have to wait for the lane. `extend` gives it more of the range instead.
//!
//! Slots are bound to the lowest free pages (`collect::plan_young_destination`),
//! so what a smaller semispace leaves alone is the upper part of the range.
//! With a soft max or an uncommit policy (`bounds.rs`) the size is fixed:
//! those have rules of their own for the memory in use.
use super::{
    HeapGeometry, Labels, RT_MARK_TRIGGER_PAGES, Runtime, d, director, store_rt_imm, young_lane,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Pages of the semispace that is allocated from.
pub(super) const PAGES: usize = offset_of!(Runtime, young_pages);
/// Pages of the semispace that is evacuated.
pub(super) const FROM_PAGES: usize = offset_of!(Runtime, young_from_pages);

const START_BYTES: u64 = 32 << 20;
/// What a flip chooses at most. The rest of the range is for `extend`.
const MOST_BYTES: u64 = 64 << 20;
/// log2 of the factor.
const SURVIVOR_FACTOR_SHIFT: u8 = 3;
const CYCLE_FACTOR: u64 = 4;
/// log2 of the growth at a flip that does not know its survivors.
const UNKNOWN_FACTOR_SHIFT: u8 = 2;
/// log2 of the part of its size that a semispace grows by at once.
const EXTENSION_SHIFT: u8 = 2;
/// Minimum reduction before shrinking, as a power-of-two fraction.
const SHRINK_SHIFT: u8 = 3;
/// How often a semispace grew while it was in use.
pub(super) const EXTENSIONS: usize = offset_of!(Runtime, young_extensions);

/// Whether semispaces of this heap change their size.
pub(super) fn varies(g: &HeapGeometry) -> bool {
    start_pages(g) < g.half
}

/// The heap offset behind two semispaces of the first size.
pub(super) fn first_end(g: &HeapGeometry) -> u64 {
    (2 * start_pages(g) + 1) * HEAP_PAGE_BYTES
}

/// The most that a flip chooses.
fn most_pages(g: &HeapGeometry) -> u64 {
    g.half.min(MOST_BYTES / HEAP_PAGE_BYTES)
}

fn start_pages(g: &HeapGeometry) -> u64 {
    if g.soft_max != 0 || g.uncommit.is_some() {
        g.half
    } else {
        g.half.min(START_BYTES / HEAP_PAGE_BYTES)
    }
}

/// Give the first semispace its size. Clobbers V0.
pub(super) fn startup<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let pages = start_pages(g);
    store_rt_imm(a, PAGES, pages);
    store_rt_imm(a, super::RT_SPACE_END, pages);
    store_rt_imm(a, super::RT_BOUNDS, pages << 32);
    let trigger = if pages == g.half {
        g.mark_trigger_pages
    } else {
        pages / 4
    };
    store_rt_imm(a, RT_MARK_TRIGGER_PAGES, trigger);
    super::touch_ahead::startup(a);
}

/// `dst` = the pages of the current semispace, divided by `1 << shift`.
pub(super) fn load_fraction<E: PortableAsm>(a: &mut E, dst: R, shift: u8) {
    a.load_ptr(dst, R::V3, d(PAGES));
    if shift != 0 {
        a.shr_reg_imm8(dst, shift);
    }
}

/// In the flip's stop, after `young_lane::bound_promotions` and
/// `director::open`: choose the size of the semispace to flip to.
/// Clobbers V0..V2 and V6..V8.
pub(super) fn choose<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    a.load_ptr(R::V6, R::V3, d(PAGES));
    a.store_ptr(R::V3, d(FROM_PAGES), R::V6);
    if !varies(g) {
        return;
    }
    let whole = a.create_text_label();
    let cycles = a.create_text_label();
    let save = a.create_text_label();
    // V7 = the size wanted. Survivors that filled Young get all of it.
    a.load_ptr(R::V0, R::V3, d(super::collect::TENURE_YOUNG));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, whole);
    // Without a cut the program was faster than the trace: the survivors are
    // unknown and may be all there is.
    a.mov_reg_reg(R::V7, R::V6);
    a.shl_reg_imm8(R::V7, UNKNOWN_FACTOR_SHIFT);
    a.load_ptr(R::V0, R::V3, d(super::lane::YOUNG.valid));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, cycles);
    a.mov_reg_reg(R::V7, R::V6);
    a.shr_reg_imm8(R::V7, 1);
    young_lane::marked_bytes(a, R::V0, R::V1);
    a.shr_reg_imm8(R::V0, HEAP_PAGE_SHIFT - SURVIVOR_FACTOR_SHIFT);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::Below, cycles);
    a.mov_reg_reg(R::V7, R::V0);
    a.bind_text_label(cycles);
    a.load_ptr(R::V0, R::V3, d(director::ALLOCATION_BYTES_PER_MS));
    a.load_ptr(R::V1, R::V3, d(director::CYCLE_NS));
    a.mul_unsigned_wide(R::V1);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, whole);
    a.mov_imm64(R::V1, HEAP_PAGE_BYTES * 1_000_000 / CYCLE_FACTOR);
    a.div_unsigned(R::V1);
    for least in [None, Some(start_pages(g))] {
        let enough = a.create_text_label();
        if let Some(pages) = least {
            a.mov_imm64(R::V0, pages);
        }
        a.cmp_reg_reg(R::V0, R::V7);
        a.jcc_label(C::Below, enough);
        a.mov_reg_reg(R::V7, R::V0);
        a.bind_text_label(enough);
    }
    a.cmp_reg_u64(R::V7, most_pages(g));
    a.jcc_label(C::Below, save);
    a.bind_text_label(whole);
    a.mov_imm64(R::V7, most_pages(g));
    a.bind_text_label(save);
    // Room for the copies of the relocation besides what is allocated.
    let fits = a.create_text_label();
    a.mov_reg_reg(R::V8, R::V7);
    a.load_ptr(R::V0, R::V3, d(young_lane::PROMOTION_BOUND));
    a.shr_reg_imm8(R::V0, HEAP_PAGE_SHIFT);
    a.add_reg_reg(R::V7, R::V0);
    a.cmp_reg_u64(R::V7, g.half);
    a.jcc_label(C::Below, fits);
    a.mov_imm64(R::V7, g.half);
    a.bind_text_label(fits);
    // A small drop in survival or allocation rate should not cause
    // repeated shrink/grow cycles. Never delay an increase in demand.
    let resize = a.create_text_label();
    a.load_ptr(R::V6, R::V3, d(FROM_PAGES));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, resize);
    a.mov_reg_reg(R::V0, R::V6);
    a.shr_reg_imm8(R::V0, SHRINK_SHIFT);
    a.sub_reg_reg(R::V6, R::V0);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::AboveOrEqual, resize);
    a.load_ptr(R::V7, R::V3, d(FROM_PAGES));
    a.bind_text_label(resize);
    super::on_demand::ensure_young(a, l, R::V7, FROM_PAGES, l.oom);
    a.store_ptr(R::V3, d(PAGES), R::V7);
    // The watermark of the marks keeps its place in what is allocated.
    a.shr_reg_imm8(R::V8, 2);
    a.store_ptr(R::V3, d(RT_MARK_TRIGGER_PAGES), R::V8);
}

/// In the allocator's slow path, with the registry gate held and no free page
/// left: if the Young lane has not finished, add pages to the semispace and
/// jump to `retry`. No relocation is open then, so the pages bound from the
/// top are complete, and all pages of the smaller space can count as bound
/// from the bottom. The slots above it name free pages since the last flip
/// (`collect::plan_young_destination`). Clobbers the caller-saved registers.
pub(super) fn extend<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, retry: E::TextLabel) {
    let g = &l.geo;
    if !varies(g) || l.worker.is_none() {
        return;
    }
    let candidate = a.create_text_label();
    let unfinished = a.create_text_label();
    let no = a.create_text_label();
    let done = a.create_text_label();
    young_lane::if_unfinished(a, candidate);
    a.jmp_label(done);
    a.bind_text_label(candidate);
    super::worker::lock(a, l);
    for flag in [super::RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, no);
    }
    young_lane::if_unfinished(a, unfinished);
    a.jmp_label(no);
    a.bind_text_label(unfinished);
    // V6 = the pages now, V7 = then.
    a.load_ptr(R::V6, R::V3, d(PAGES));
    a.mov_reg_reg(R::V7, R::V6);
    a.shr_reg_imm8(R::V7, EXTENSION_SHIFT);
    a.add_reg_reg(R::V7, R::V6);
    let whole = a.create_text_label();
    a.cmp_reg_u64(R::V7, g.half);
    a.jcc_label(C::Below, whole);
    a.mov_imm64(R::V7, g.half);
    a.bind_text_label(whole);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::AboveOrEqual, no);
    // Full means that both ends met: nobody moves them now.
    a.load_ptr(R::V0, R::V3, d(super::RT_BOUNDS));
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 32);
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, no);
    super::on_demand::ensure_young(a, l, R::V7, FROM_PAGES, no);
    a.store_ptr(R::V3, d(PAGES), R::V7);
    a.load_ptr(R::V0, R::V3, d(super::RT_SPACE_BASE));
    a.add_reg_reg(R::V6, R::V0);
    a.add_reg_reg(R::V7, R::V0);
    a.store_ptr(R::V3, d(super::RT_SPACE_END), R::V7);
    a.store_ptr(R::V3, d(super::RT_NEXT_PAGE), R::V6);
    a.shl_reg_imm8(R::V7, 32);
    a.or_reg_reg(R::V7, R::V6);
    super::lea_rt(a, R::V8, super::RT_BOUNDS);
    a.atomic_store_release(R::V8, R::V7);
    super::copy::bump(a, EXTENSIONS, R::V0);
    super::worker::unlock(a, l);
    a.jmp_label(retry);
    a.bind_text_label(no);
    super::worker::unlock(a, l);
    a.bind_text_label(done);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_large_heaps_without_bounds_start_small() {
        let small = HeapGeometry::new(192 << 20).unwrap();
        assert!(!varies(&small));
        let large = HeapGeometry::new(4 << 30).unwrap();
        assert!(varies(&large));
        assert_eq!(start_pages(&large) * HEAP_PAGE_BYTES, START_BYTES);
        let bounds = super::super::bounds::HeapBounds {
            soft_max: 1 << 30,
            ..Default::default()
        };
        assert!(!varies(&large.with_bounds(bounds).unwrap()));
    }
}
