//! Samples used to predict Young exhaustion and collection duration.
use super::{RT_YOUNG_FROM_BYTES, Runtime, d, pace};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const STARTED: usize = offset_of!(Runtime, young_cycle_started_ns);
pub(super) const CYCLE_NS: usize = offset_of!(Runtime, young_cycle_ewma_ns);
pub(super) const ALLOCATION_BYTES_PER_MS: usize =
    offset_of!(Runtime, young_allocation_ewma_bytes_per_ms);

/// At a Young flip, after the occupied footprint was recorded.
pub(super) fn open<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    pace::monotonic_ns(a);
    a.load_ptr_disp32(R::V1, R::V3, d(STARTED));
    a.store_ptr_disp32(R::V3, d(STARTED), R::V0);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.sub_reg_reg(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V8, R::V0);
    // The effective consumption includes survivors and excludes unused
    // page tails. A millisecond rate retains precision at low speeds.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_YOUNG_FROM_BYTES));
    a.mov_imm64(R::V1, 1_000_000);
    a.mul_unsigned_wide(R::V1);
    a.div_unsigned(R::V8);
    ewma(a, ALLOCATION_BYTES_PER_MS);
    a.bind_text_label(done);
}

/// At the successful close of a Young or Full phase, under the worker
/// lock. Old-only work must not contribute to the Young duration.
pub(super) fn close<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V8, R::V3, d(STARTED));
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, done);
    pace::monotonic_ns(a);
    a.sub_reg_reg(R::V0, R::V8);
    ewma(a, CYCLE_NS);
    a.bind_text_label(done);
}

/// Incorporate V0 at 1/4 weight. Seed the first sample at full weight.
fn ewma<E: PortableAsm>(a: &mut E, field: usize) {
    let save = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(field));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, save);
    a.mov_reg_reg(R::V2, R::V1);
    a.add_reg_reg(R::V1, R::V1);
    a.add_reg_reg(R::V1, R::V2);
    a.add_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 2);
    a.bind_text_label(save);
    a.store_ptr_disp32(R::V3, d(field), R::V0);
}
