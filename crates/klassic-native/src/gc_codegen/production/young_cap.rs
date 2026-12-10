//! Young capacity within the soft max (G12, completion plan step 5.2:
//! "Young and Old capacity move within soft and hard max").
//!
//! The Young semispace stays the mandated fixed layout. With
//! `--gc-soft-max` below the hard max, each Young flip also sets how many
//! pages of the new semispace the mutators may claim for their own
//! allocation (copies are not limited): the room the soft max leaves
//! beside the Old half in use, split over the two semispaces, within a
//! quarter of the semispace and all of it. When Old leaves less room
//! than that quarter, the soft max cannot be met and the capacity goes
//! back to the whole semispace: a smaller Young generation would only
//! promote its survivors sooner and grow Old further. A larger capacity applies at
//! once; a smaller one only when it is at least a sixteenth below the
//! current capacity, and by at most an eighth per flip, so one burst of
//! promotions does not halve the Young generation. The Young mark trigger
//! is lowered to half of the capacity, so a mark still starts before the
//! mutators reach it.
//!
//! Without a soft max nothing here is emitted, and the mutators claim the
//! whole semispace as before.
use super::{
    HeapGeometry, RT_MARK_TRIGGER_PAGES, RT_OLD_BASE, RT_OLD_TOP, RT_SPACE_BASE, Runtime, d,
    store_rt_imm,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const CAP: usize = offset_of!(Runtime, young_cap_pages);
pub(super) const MIN: usize = offset_of!(Runtime, young_cap_min_pages);
pub(super) const SHRINKS: usize = offset_of!(Runtime, young_cap_shrinks);
pub(super) const GROWS: usize = offset_of!(Runtime, young_cap_grows);

/// The soft max that bounds the Young capacity, when one applies.
fn soft_max(g: &HeapGeometry) -> Option<u64> {
    g.young_soft_max
}

fn floor(g: &HeapGeometry) -> u64 {
    (g.half / 4).max(1)
}

/// The capacity with no Old bytes in use.
fn initial(g: &HeapGeometry, soft: u64) -> u64 {
    (soft >> (crate::gc_abi::HEAP_PAGE_SHIFT + 1)).clamp(floor(g), g.half)
}

/// At startup: the capacity the soft max gives an empty Old generation.
pub(super) fn init<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let Some(soft) = soft_max(g) else {
        return;
    };
    store_rt_imm(a, CAP, initial(g, soft));
    store_rt_imm(a, MIN, initial(g, soft));
}

/// In a mutator's page claim (V1 = the next page's index): jump to `full`
/// when the mutators have claimed the capacity of this semispace.
/// Clobbers V9.
pub(super) fn if_reached<E: PortableAsm>(a: &mut E, g: &HeapGeometry, full: E::TextLabel) {
    if soft_max(g).is_none() {
        return;
    }
    a.mov_reg_reg(R::V9, R::V1);
    a.push_reg(R::V8);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V9, R::V8);
    a.load_ptr_disp32(R::V8, R::V3, d(CAP));
    a.cmp_reg_reg(R::V9, R::V8);
    a.pop_reg(R::V8);
    a.jcc_label(C::AboveOrEqual, full);
}

/// At a Young flip, under the rendezvous: choose the capacity of the new
/// semispace. Clobbers V0, V1 and V2.
pub(super) fn at_flip<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let Some(soft) = soft_max(g) else {
        return;
    };
    let low = floor(g);
    let target_set = a.create_text_label();
    let unreachable = a.create_text_label();
    let clamp_high = a.create_text_label();
    let decide = a.create_text_label();
    let grow = a.create_text_label();
    let store = a.create_text_label();
    let done = a.create_text_label();
    let trigger_ok = a.create_text_label();
    // V0 = Old bytes in use; V1 = the room the soft max leaves.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_OLD_TOP));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.mov_imm64(R::V1, soft);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, unreachable);
    a.sub_reg_reg(R::V1, R::V0);
    // Two semispaces of pages share that room.
    a.shr_reg_imm8(R::V1, crate::gc_abi::HEAP_PAGE_SHIFT + 1);
    a.cmp_reg_imm32(R::V1, low as i32);
    a.jcc_label(C::Below, unreachable);
    a.jmp_label(clamp_high);
    // Old alone leaves no room for the smallest capacity: the soft max
    // cannot be met, and a smaller Young generation would only promote
    // its survivors sooner and grow Old further. Use the whole semispace.
    a.bind_text_label(unreachable);
    a.mov_imm64(R::V1, g.half);
    a.bind_text_label(clamp_high);
    a.cmp_reg_imm32(R::V1, g.half as i32);
    a.jcc_label(C::Below, target_set);
    a.mov_imm64(R::V1, g.half);
    a.bind_text_label(target_set);
    // V1 = target, V0 = current capacity.
    a.bind_text_label(decide);
    a.load_ptr_disp32(R::V0, R::V3, d(CAP));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::Equal, done);
    a.jcc_label(C::Above, grow);
    // Shrink only past the dead band: target < capacity - capacity / 16.
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 4);
    a.push_reg(R::V0);
    a.sub_reg_reg(R::V0, R::V2);
    a.mov_reg_reg(R::V2, R::V0);
    a.pop_reg(R::V0);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, done);
    // And by at most an eighth: max(target, capacity - capacity / 8).
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 3);
    a.push_reg(R::V0);
    a.sub_reg_reg(R::V0, R::V2);
    a.mov_reg_reg(R::V2, R::V0);
    a.pop_reg(R::V0);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, store);
    a.mov_reg_reg(R::V1, R::V2);
    a.jmp_label(store);
    a.bind_text_label(grow);
    super::copy::bump(a, GROWS, R::V2);
    a.store_ptr_disp32(R::V3, d(CAP), R::V1);
    a.jmp_label(done);
    a.bind_text_label(store);
    super::copy::bump(a, SHRINKS, R::V2);
    a.store_ptr_disp32(R::V3, d(CAP), R::V1);
    let kept = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(MIN));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, kept);
    a.store_ptr_disp32(R::V3, d(MIN), R::V1);
    a.bind_text_label(kept);
    a.bind_text_label(done);
    // The Young mark trigger stays at or below half of the capacity.
    a.load_ptr_disp32(R::V1, R::V3, d(CAP));
    a.shr_reg_imm8(R::V1, 1);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_TRIGGER_PAGES));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, trigger_ok);
    a.jcc_label(C::Equal, trigger_ok);
    a.store_ptr_disp32(R::V3, d(RT_MARK_TRIGGER_PAGES), R::V1);
    a.bind_text_label(trigger_ok);
}
