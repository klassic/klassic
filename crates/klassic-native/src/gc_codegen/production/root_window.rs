//! The bad-granule table behind the inline root load barrier.
//!
//! While a relocation phase is open, a frame root cell can still name a
//! from-space object that the relocation scan has not reached, and
//! `root_load` (`roots.rs`) relocates it and heals the cell. Once healed,
//! a cell names a to-space object and every later load of it only needs
//! the raw value. The backend's inline fast path tells the two apart
//! without a call and without touching the flags: it reads bits 16..31 of
//! the loaded address (a 64 KiB granule, modulo 2^16) and indexes this
//! table, one word per granule. A non-zero entry takes `root_load`.
//!
//! The table over-approximates exactly the addresses `root_load` treats
//! as moving: the Young from-space range, the Old from-space range of a
//! full collection and the pages of an open sparse relocation set. The
//! heap is below 2 GiB, so its granules never alias each other modulo
//! 2^16; an address outside the heap may alias a marked granule, which
//! only sends it through the slow path, where `root_load` decides
//! precisely.
//!
//! A granule must be marked before the phase that moves it opens, and a
//! stale non-zero entry is harmless for the same reason as aliasing. So
//! with a worker (whose lock orders this against every opening and
//! closing) the table is written outside the stops (Step 8b, hole 4.1):
//! the thread that requests a collection, holding the collector lock with
//! no phase open, clears the entries the last phase left and marks the
//! granules the coming flip will move before it stops the mutators
//! (`prepare`): the Young semispace being allocated, and the occupied Old
//! half when a full flip may follow. The opening then marks only what
//! `prepare` did not cover (an unpredicted full flip, a sparse relocation
//! set of at most 16 pages), and the closing clears nothing. Without a
//! worker the opening marks and the closing clears, inside the stops.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE, RT_RO_HI, RT_RO_LO, RT_RY_HI, RT_RY_LO, Runtime, d,
};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Address bits a table index covers: 16..32.
pub(super) const GRANULE_SHIFT: u8 = 16;
const ENTRIES: u64 = 1 << 16;
pub(super) const TABLE_BYTES: u64 = ENTRIES * 8;

const FIRST: usize = offset_of!(Runtime, root_bad_first);
const LAST: usize = offset_of!(Runtime, root_bad_last);
const YOUNG: usize = offset_of!(Runtime, root_bad_young);
const OLD: usize = offset_of!(Runtime, root_bad_old);
pub(super) const PREPARED: usize = offset_of!(Runtime, root_bad_prepared);
pub(super) const MARKED_IN_STOP: usize = offset_of!(Runtime, root_bad_marked_in_stop);

/// In the pause that opens a relocation phase (V3 = runtime, after the
/// from-space ranges and any sparse set are decided): mark every granule
/// the phase moves. Clobbers V0-V2 and V6-V9.
pub(super) fn open<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lazy: bool) {
    if !lazy {
        a.mov_imm64(R::V0, u64::MAX);
        a.store_ptr_disp32(R::V3, d(FIRST), R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V3, d(LAST), R::V0);
    }
    for ((lo, hi), premarked) in [(RT_RY_LO, RT_RY_HI), (RT_RO_LO, RT_RO_HI)]
        .into_iter()
        .zip([YOUNG, OLD])
    {
        let covered = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(lo));
        a.load_ptr_disp32(R::V1, R::V3, d(hi));
        if lazy {
            // Marked before the stop when [lo, hi) lies inside the range
            // `prepare` recorded.
            let unmarked = a.create_text_label();
            a.load_ptr_disp32(R::V2, R::V3, d(premarked));
            a.cmp_reg_reg(R::V0, R::V2);
            a.jcc_label(C::Below, unmarked);
            a.load_ptr_disp32(R::V2, R::V3, d(premarked + 8));
            a.cmp_reg_reg(R::V2, R::V1);
            a.jcc_label(C::AboveOrEqual, covered);
            a.bind_text_label(unmarked);
            // An empty range marks nothing and is not counted.
            a.cmp_reg_reg(R::V0, R::V1);
            a.jcc_label(C::AboveOrEqual, covered);
            super::copy::bump(a, MARKED_IN_STOP, R::V2);
            a.load_ptr_disp32(R::V0, R::V3, d(lo));
        }
        mark(a, g);
        a.bind_text_label(covered);
    }
    let no_set = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_set);
    super::reloc_set::each_set_page(a, |a| {
        a.mov_reg_reg(R::V0, R::V8);
        a.mov_reg_reg(R::V1, R::V8);
        a.add_reg_imm32(R::V1, HEAP_PAGE_BYTES as i32);
        mark(a, g);
    });
    a.bind_text_label(no_set);
}

/// Mark the granules of heap offsets [V0, V1); nothing when V1 <= V0.
/// Preserves V3 and V9.
fn mark<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let table = g.layout.root_bad as i32;
    let done = a.create_text_label();
    let keep_first = a.create_text_label();
    let keep_last = a.create_text_label();
    let each = a.create_text_label();
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V1, R::V2);
    a.sub_reg_imm8(R::V1, 1);
    a.shr_reg_imm8(R::V0, GRANULE_SHIFT);
    a.shr_reg_imm8(R::V1, GRANULE_SHIFT);
    a.load_ptr_disp32(R::V2, R::V3, d(FIRST));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, keep_first);
    a.store_ptr_disp32(R::V3, d(FIRST), R::V0);
    a.bind_text_label(keep_first);
    a.load_ptr_disp32(R::V2, R::V3, d(LAST));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, keep_last);
    a.store_ptr_disp32(R::V3, d(LAST), R::V1);
    a.bind_text_label(keep_last);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(each);
    entry(a, R::V6, R::V0);
    a.store_ptr_disp32(R::V6, table, R::V7);
    a.add_reg_imm32(R::V0, 1);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, each);
    a.bind_text_label(done);
}

/// `out` = V3 + 8 * (granule mod 2^16), the entry less the table offset.
fn entry<E: PortableAsm>(a: &mut E, out: R, granule: R) {
    a.mov_reg_reg(out, granule);
    a.and_reg_imm32(out, (ENTRIES - 1) as i32);
    a.shl_reg_imm8(out, 3);
    a.add_reg_reg(out, R::V3);
}

/// When the relocation phase closes (V3 = runtime): clear every granule
/// `open` marked, unless `prepare` clears them before the next stop.
/// Clobbers V0, V1, V6, V7.
pub(super) fn close<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lazy: bool) {
    if !lazy {
        clear(a, g);
    }
}

/// Clear the granules [FIRST, LAST] and forget the recorded ranges.
/// Clobbers V0, V1, V6, V7.
fn clear<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let table = g.layout.root_bad as i32;
    let done = a.create_text_label();
    let each = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(FIRST));
    a.load_ptr_disp32(R::V1, R::V3, d(LAST));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, done);
    a.mov_imm64(R::V7, 0);
    a.bind_text_label(each);
    entry(a, R::V6, R::V0);
    a.store_ptr_disp32(R::V6, table, R::V7);
    a.add_reg_imm32(R::V0, 1);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, each);
    a.bind_text_label(done);
    a.mov_imm64(R::V0, u64::MAX);
    a.store_ptr_disp32(R::V3, d(FIRST), R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(LAST), R::V0);
    for field in [YOUNG, OLD] {
        a.store_ptr_disp32(R::V3, d(field), R::V0);
        a.store_ptr_disp32(R::V3, d(field + 8), R::V0);
    }
}

/// Before the stop of a Young flip (V3 = runtime, collector lock held):
/// with no phase open, clear what the last phase left and mark the
/// granules the flip will move: the Young semispace being allocated and,
/// when a full flip may follow, the Old half in use. A full flip is
/// possible when it was forced or when Old cannot take a semispace of
/// promotions; one this misses is marked by `open`, and one this marks in
/// vain only sends that phase's Old roots through `root_load`. It also
/// recommits the regions the flip would recommit (`uncommit::prepare`).
/// Clobbers the caller-saved registers and V6-V9.
pub(super) fn prepare<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let done = a.create_text_label();
    let young_only = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    clear(a, g);
    super::copy::bump(a, PREPARED, R::V0);
    // The flip moves [(space_base + 1) << 17, (space_base + half + 1) << 17).
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_SPACE_BASE));
    a.add_reg_imm32(R::V0, 1);
    a.shl_reg_imm8(R::V0, 17);
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, (g.half << 17) as i32);
    a.store_ptr_disp32(R::V3, d(YOUNG), R::V0);
    a.store_ptr_disp32(R::V3, d(YOUNG + 8), R::V1);
    mark(a, g);
    // The flip's recommit is done here too (hole 4.3, `uncommit.rs`).
    super::uncommit::prepare(a, l, super::uncommit::PREPARE_YOUNG);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.test_reg_reg(R::V0, R::V0);
    let full = a.create_text_label();
    a.jcc_label(C::NotEqual, full);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.add_reg_imm32(R::V0, g.young_semi_bytes as i32);
    a.cmp_reg_imm32(R::V0, g.old_capacity as i32);
    a.jcc_label(C::Below, young_only);
    a.bind_text_label(full);
    // The whole Old half: it keeps growing until the stop.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, g.old_half as i32);
    a.store_ptr_disp32(R::V3, d(OLD), R::V0);
    a.store_ptr_disp32(R::V3, d(OLD + 8), R::V1);
    mark(a, g);
    super::uncommit::prepare(a, l, super::uncommit::PREPARE_OLD);
    a.bind_text_label(young_only);
    a.bind_text_label(done);
}

/// Offset of the table in the runtime block, for the backends' fast paths.
pub(crate) fn table_offset(g: &HeapGeometry) -> i32 {
    g.layout.root_bad as i32
}
