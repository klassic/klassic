//! The relocation director (G12, step 5.2). In the semispace layout a
//! Young relocation phase opens at the flip that exhaustion of the
//! mutator's room triggers, and it must close before the next exhaustion:
//! the time to exhaustion runs from an opening to the next collection
//! request, before any stall. The director keeps exponentially weighted
//! averages (weight 1/2) of that time and of the phase's duration, from
//! opening to closing. At every opening it
//! predicts the phase late when the average phase outlasts the average
//! interval. A late phase starts its relocation assists at once instead of
//! when the page count says it fell behind (`worker::unless_behind`), so
//! the relocation work starts before exhaustion rather than in the stall
//! at it. `--gc-log` reports `director_interval_ns`, `director_phase_ns`
//! and `director_late_phases`. Two phases predicted late in a row engage
//! the scanner threads past the first (`scanner.rs`, step 5.3) until a
//! phase is predicted on time again.
use super::{Runtime, copy::bump, d};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const LAST_OPEN: usize = offset_of!(Runtime, director_last_open);
pub(super) const INTERVAL: usize = offset_of!(Runtime, director_interval);
pub(super) const PHASE: usize = offset_of!(Runtime, director_phase);
pub(super) const LATE: usize = offset_of!(Runtime, director_late);
pub(super) const LATE_PHASES: usize = offset_of!(Runtime, director_late_phases);
const STREAK: usize = offset_of!(Runtime, director_late_streak);
pub(super) const ENGAGED: usize = offset_of!(Runtime, director_engaged);
pub(super) const ENGAGED_PHASES: usize = offset_of!(Runtime, director_engaged_phases);

/// Fold `sample` into the average at `field`: the first sample sets it.
/// Clobbers V1.
fn average<E: PortableAsm>(a: &mut E, field: usize, sample: R) {
    let first = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(field));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, first);
    a.add_reg_reg(R::V1, sample);
    a.shr_reg_imm8(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(field), R::V1);
    a.jmp_label(done);
    a.bind_text_label(first);
    a.store_ptr_disp32(R::V3, d(field), sample);
    a.bind_text_label(done);
}

/// A relocation phase opens (V3 = runtime, mutators stopped). Preserves
/// every register but V0.
pub(super) fn open<E: PortableAsm>(a: &mut E) {
    let predict = a.create_text_label();
    let on_time = a.create_text_label();
    let done = a.create_text_label();
    for reg in [R::V1, R::V2] {
        a.push_reg(reg);
    }
    super::pace::monotonic_ns(a);
    a.store_ptr_disp32(R::V3, d(LAST_OPEN), R::V0);
    a.bind_text_label(predict);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(LATE), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(PHASE));
    a.load_ptr_disp32(R::V2, R::V3, d(INTERVAL));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    a.cmp_reg_reg(R::V2, R::V0);
    a.jcc_label(C::AboveOrEqual, on_time);
    super::store_rt_imm(a, LATE, 1);
    bump(a, LATE_PHASES, R::V0);
    bump(a, STREAK, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(STREAK));
    a.cmp_reg_imm32(R::V0, 2);
    a.jcc_label(C::Below, done);
    super::store_rt_imm(a, ENGAGED, 1);
    bump(a, ENGAGED_PHASES, R::V0);
    a.jmp_label(done);
    a.bind_text_label(on_time);
    super::store_rt_imm(a, STREAK, 0);
    super::store_rt_imm(a, ENGAGED, 0);
    a.bind_text_label(done);
    for reg in [R::V2, R::V1] {
        a.pop_reg(reg);
    }
}

/// A collection is requested (Young exhausted, or a stress flip), before
/// its stall: fold the time since the last opening into the interval.
/// Clobbers V0-V2.
pub(super) fn exhausted<E: PortableAsm>(a: &mut E, g: &super::HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(LAST_OPEN));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    super::pace::monotonic_ns(a);
    a.sub_reg_reg(R::V0, R::V2);
    average(a, INTERVAL, R::V0);
    super::admission::exhausted(a, g, R::V0);
    a.bind_text_label(done);
}

/// The open relocation phase closes (mutators stopped). Preserves every
/// register but V0.
pub(super) fn close<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    for reg in [R::V1, R::V2] {
        a.push_reg(reg);
    }
    a.load_ptr_disp32(R::V2, R::V3, d(LAST_OPEN));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, done);
    super::pace::monotonic_ns(a);
    a.sub_reg_reg(R::V0, R::V2);
    average(a, PHASE, R::V0);
    a.bind_text_label(done);
    super::store_rt_imm(a, LATE, 0);
    for reg in [R::V2, R::V1] {
        a.pop_reg(reg);
    }
}

/// Jump to `assist` when the director predicted the open phase late.
/// Clobbers V0.
pub(super) fn assist_if_late<E: PortableAsm>(a: &mut E, assist: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(LATE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, assist);
}
