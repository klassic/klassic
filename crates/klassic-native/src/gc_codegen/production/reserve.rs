//! Relocation reserve (completion plan step 3.5, contract row G11).
//!
//! The last `HeapGeometry::reserve_bytes` of each Old half sit outside the
//! Old accounting: a large allocation in Old (`alloc.rs`), the Young flip's
//! promotion reservation (`collect.rs`), the stall's prediction of that
//! decision (`stall::unless_full`) and the promotion-age policy all stop at
//! `old_capacity`. Only relocation copies -- worker, helper and mutator
//! promotions, sparse Old evacuation copies and the copies of a full
//! collection -- bump-allocate up to the end of the half (`copy.rs`). They
//! already share the bump frontier through the CAS on `old_top`, so the
//! reserve needs no allocator of its own: whichever copier reserves the
//! bytes owns them.
//!
//! A Young flip proceeds only while the committed Old bytes plus the Young
//! footprint stay below `old_capacity`, and a relocation set holds at most
//! `reloc_set::budget` live bytes, which the reserve covers. A started
//! relocation therefore finishes even if every Young survivor promotes and
//! the set opens beside an Old that allocation has filled to capacity.
//! Exhaustion then follows the allocation path: the large allocation finds
//! Old past its capacity, stalls for the open phase and its reclamation,
//! trims a cleared tail, forces one full collection (which uses the whole
//! other half, reserve included, plus Young) and only then reports the
//! honest out-of-memory error. A Young refill that still finds no page
//! after its flip forces one full collection before reporting.
//!
//! `--gc-log` reports the reserve size, how many relocation phases ended
//! with the bump frontier inside the reserve, and the most reserve bytes
//! one phase used. Both counters are written only in the closing
//! rendezvous (`collect::emit_phase`), with every mutator stopped and the
//! worker holding the collector lock.
use super::{HeapGeometry, RT_OLD_BASE, RT_OLD_TOP, Runtime, d, store_rt_imm};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

#[repr(C)]
#[derive(Default)]
pub(super) struct State {
    /// The reserve size of this build (constant after startup).
    bytes: u64,
    /// Relocation phases that ended with copies in the reserve; closing
    /// rendezvous only.
    phases: u64,
    /// Most reserve bytes in use when a phase closed; closing rendezvous
    /// only.
    used_max: u64,
}

pub(super) const BYTES: usize = offset_of!(Runtime, reserve) + offset_of!(State, bytes);
pub(super) const PHASES: usize = offset_of!(Runtime, reserve) + offset_of!(State, phases);
pub(super) const USED_MAX: usize = offset_of!(Runtime, reserve) + offset_of!(State, used_max);

pub(super) fn startup<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    store_rt_imm(a, BYTES, g.reserve_bytes);
}

/// `dst = old_base + old_capacity`, the end of the accounted Old bytes.
pub(super) fn load_capacity_end<E: PortableAsm>(a: &mut E, g: &HeapGeometry, dst: R) {
    a.load_ptr_disp32(dst, R::V3, d(RT_OLD_BASE));
    a.add_reg_imm32(dst, super::imm(g.old_capacity));
}

/// In the closing rendezvous, after the last copy: count a phase whose
/// copies reached into the reserve and keep the largest use. Clobbers
/// V0 and V1.
pub(super) fn record_use<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let keep = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_TOP));
    load_capacity_end(a, g, R::V1);
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, 0);
    a.jcc_label(C::LessEqual, done);
    super::copy::bump(a, PHASES, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(USED_MAX));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, keep);
    a.store_ptr_disp32(R::V3, d(USED_MAX), R::V0);
    a.bind_text_label(keep);
    a.bind_text_label(done);
}
