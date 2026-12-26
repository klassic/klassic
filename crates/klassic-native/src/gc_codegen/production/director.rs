//! Samples used to predict Young exhaustion and collection duration.
use super::{
    HeapGeometry, Labels, RT_NEXT_PAGE, RT_PHASE_OPEN, RT_RC_STAGE, RT_SPACE_BASE, RT_WORKER_ALIVE,
    Runtime, d, imm, pace, threads,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const STARTED: usize = offset_of!(Runtime, young_cycle_started_ns);
pub(super) const CYCLE_NS: usize = offset_of!(Runtime, young_cycle_ewma_ns);
pub(super) const ALLOCATION_BYTES_PER_MS: usize =
    offset_of!(Runtime, young_allocation_ewma_bytes_per_ms);
pub(super) const EARLY_COLLECTIONS: usize = offset_of!(Runtime, young_early_collections);
pub(super) const EARLY_FREE_BYTES: usize = offset_of!(Runtime, young_early_free_bytes);
pub(super) const YOUNG_SOFT_TARGET: usize = offset_of!(Runtime, young_soft_target_bytes);
pub(super) const ASSUMPTION_VIOLATIONS: usize = offset_of!(Runtime, assumption_violations);
pub(super) const OLD_LIVE: usize = offset_of!(Runtime, assumption_old_live_bytes);
pub(super) const ASSUMPTION_LAST_LIVE: usize = offset_of!(Runtime, assumption_last_live_bytes);
pub(super) const FULL_SURVIVORS: usize = offset_of!(Runtime, full_survivor_bytes);
pub(super) const ASSUMPTION_LAST_FULL_LIVE: usize =
    offset_of!(Runtime, assumption_last_full_live_bytes);
pub(super) const ASSUMPTION_LAST_RATE: usize =
    offset_of!(Runtime, assumption_last_young_bytes_per_ms);

pub(super) const ASSUMPTION_LAST_ALLOCATION_RATE: usize =
    offset_of!(Runtime, assumption_last_allocation_bytes_per_ms);
const ALLOCATION_SAMPLE_NS: usize = offset_of!(Runtime, allocation_rate_sample_ns);
const ALLOCATION_SAMPLE_BYTES: usize = offset_of!(Runtime, allocation_rate_sample_bytes);
pub(super) const TOTAL_ALLOCATION_EWMA: usize = offset_of!(Runtime, allocation_rate_ewma);

pub(super) fn start_allocation_sample<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.allocation_rate_limit != 0 {
        pace::monotonic_ns(a);
        a.store_ptr(R::V3, d(ALLOCATION_SAMPLE_NS), R::V0);
    }
}

/// Sample existing allocation accounting at a Young flip or validated Old
/// cut, while the mutators are stopped. This includes direct Old objects,
/// excludes relocation copies, and does not require a Young flip.
pub(super) fn sample_allocation<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.allocation_rate_limit == 0 {
        return;
    }
    let done = a.create_text_label();
    let rate_ready = a.create_text_label();
    let wide_delta = a.create_text_label();
    let divide = a.create_text_label();
    pace::monotonic_ns(a);
    a.load_ptr(R::V1, R::V3, d(ALLOCATION_SAMPLE_NS));
    a.mov_reg_reg(R::V8, R::V0);
    a.sub_reg_reg(R::V8, R::V1);
    // Keep sub-millisecond samples for the next cycle.
    a.cmp_reg_imm32(R::V8, 1_000_000);
    a.jcc_label(C::Below, done);
    a.store_ptr(R::V3, d(ALLOCATION_SAMPLE_NS), R::V0);
    threads::sum_allocated(a);
    a.load_ptr(R::V1, R::V3, d(ALLOCATION_SAMPLE_BYTES));
    a.store_ptr(R::V3, d(ALLOCATION_SAMPLE_BYTES), R::V0);
    a.sub_reg_reg(R::V0, R::V1);
    a.mov_reg_reg(R::V9, R::V0);
    a.mov_imm64(R::V1, 1_000_000);
    a.mul_unsigned_wide(R::V1);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, wide_delta);
    a.jmp_label(divide);
    a.bind_text_label(wide_delta);
    // For an exceptionally large byte delta, use whole milliseconds
    // so the division has a 64-bit numerator on both architectures.
    a.mov_reg_reg(R::V0, R::V8);
    a.mov_imm64(R::V1, 1_000_000);
    a.mov_imm64(R::V2, 0);
    a.div_unsigned(R::V1);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_reg_reg(R::V0, R::V9);
    a.bind_text_label(divide);
    a.mov_imm64(R::V2, 0);
    a.div_unsigned(R::V8);
    a.mov_imm64(R::V1, (i64::MAX / 4) as u64);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, rate_ready);
    a.mov_reg_reg(R::V0, R::V1);
    a.bind_text_label(rate_ready);
    ewma(a, TOTAL_ALLOCATION_EWMA);
    check_assumption(a, g.allocation_rate_limit, ASSUMPTION_LAST_ALLOCATION_RATE);
    a.bind_text_label(done);
}

/// Report a sample that exceeds a configured bound. V0 is the measured
/// value and remains available to the caller.
pub(super) fn check_assumption<E: PortableAsm>(a: &mut E, limit: u64, field: usize) {
    if limit == 0 {
        return;
    }
    let within = a.create_text_label();
    a.mov_imm64(R::V1, limit);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, within);
    a.store_ptr(R::V3, d(field), R::V0);
    super::copy::bump(a, ASSUMPTION_VIOLATIONS, R::V1);
    a.bind_text_label(within);
}

/// Pages that mutators bind before `maybe_collect` can do anything. Keep an
/// allocation interval for Old reclamation. An explicit soft max can start
/// Young sooner after at least half a semispace has been bound by mutators.
/// `dst` = that many pages. Clobbers `scratch`.
pub(super) fn earliest<E: PortableAsm>(a: &mut E, g: &HeapGeometry, dst: R, scratch: R) {
    if g.soft_max == 0 {
        super::young_size::load_fraction(a, dst, 0);
        super::young_size::load_fraction(a, scratch, 3);
        a.sub_reg_reg(dst, scratch);
    } else {
        super::young_size::load_fraction(a, dst, 1);
    }
}

/// At a TLAB refill, under the registry gate. Start a Young flip when
/// the predicted consumption during a cycle exceeds remaining space.
/// Do not turn a speculative flip into a stall or a Full flip.
pub(super) fn maybe_collect<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let done = a.create_text_label();
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE, super::pins::YOUNG_SCOPES] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    // Preserve the normal allocation interval for Old marking and
    // reclaiming extents when the frontier has less than a semispace
    // of promotion headroom.
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    if g.soft_max != 0 {
        update_soft_target(a, g);
    }
    a.cmp_reg_u64(R::V0, g.old_capacity - g.young_semi_bytes);
    a.jcc_label(C::AboveOrEqual, done);
    a.load_ptr(R::V6, R::V3, d(CYCLE_NS));
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V7, R::V3, d(ALLOCATION_BYTES_PER_MS));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);

    super::copy::load_copy_low(a, R::V8);
    a.load_ptr(R::V1, R::V3, d(RT_NEXT_PAGE));
    a.sub_reg_reg(R::V8, R::V1);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V1, R::V0);
    earliest(a, g, R::V0, R::V2);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::Below, done);

    a.shl_reg_imm8(R::V8, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.mov_reg_reg(R::V0, R::V8);
    if g.soft_max != 0 {
        let remaining = a.create_text_label();
        let positive = a.create_text_label();
        a.load_ptr(R::V1, R::V3, d(YOUNG_SOFT_TARGET));
        a.add_reg_reg(R::V0, R::V1);
        a.cmp_reg_u64(R::V0, g.young_semi_bytes);
        a.jcc_label(C::AboveOrEqual, positive);
        a.mov_imm64(R::V0, 0);
        a.jmp_label(remaining);
        a.bind_text_label(positive);
        a.sub_reg_u64(R::V0, g.young_semi_bytes);
        a.bind_text_label(remaining);
    }
    a.mov_imm64(R::V1, 1_000_000);
    a.mul_unsigned_wide(R::V1);
    a.mov_reg_reg(R::V9, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.mul_unsigned_wide(R::V7);
    let due = a.create_text_label();
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, due);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Below, done);
    a.bind_text_label(due);

    let young = a.create_text_label();
    let ready = a.create_text_label();
    let pending = a.create_text_label();
    a.push_reg(R::V8);
    super::stall::unless_full(a, &l.geo, young);
    a.jmp_label(pending);
    a.bind_text_label(young);
    super::stall::unless_pending(a, l, super::stall::Cause::YoungExhausted, ready);
    a.jmp_label(pending);
    a.bind_text_label(ready);
    a.pop_reg(R::V8);
    a.store_ptr(R::V3, d(EARLY_FREE_BYTES), R::V8);
    super::copy::bump(a, EARLY_COLLECTIONS, R::V0);
    a.call_label(l.collect);
    a.jmp_label(done);
    a.bind_text_label(pending);
    a.pop_reg(R::V8);
    a.bind_text_label(done);
}

/// V0 is the occupied Old frontier span. Reassign the unused part of
/// the soft footprint budget to Young, within its allocation floor and
/// its reserved maximum. The physical relocation reserve remains intact.
pub(super) fn update_soft_target<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let floor = a.create_text_label();
    let save = a.create_text_label();
    let min = g.young_semi_bytes / 2;
    a.cmp_reg_imm32(R::V0, imm(g.soft_max.saturating_sub(min)));
    a.jcc_label(C::AboveOrEqual, floor);
    a.mov_imm64(R::V1, g.soft_max);
    a.sub_reg_reg(R::V1, R::V0);
    a.cmp_reg_u64(R::V1, g.young_semi_bytes);
    a.jcc_label(C::Below, save);
    a.mov_imm64(R::V1, g.young_semi_bytes);
    a.jmp_label(save);
    a.bind_text_label(floor);
    a.mov_imm64(R::V1, min);
    a.bind_text_label(save);
    a.store_ptr(R::V3, d(YOUNG_SOFT_TARGET), R::V1);
}

/// At a Young flip before the allocation frontier is reset.
pub(super) fn open<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    pace::monotonic_ns(a);
    a.load_ptr(R::V1, R::V3, d(STARTED));
    a.store_ptr(R::V3, d(STARTED), R::V0);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.sub_reg_reg(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V8, R::V0);
    // Predict against the same capacity the refill path consumes: whole
    // pages bound from the mutator frontier, including stranded TLAB
    // tails. Worker survivors are charged against remaining space by
    // copy_low and therefore excluded from the allocation rate.
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.mov_imm64(R::V1, 1_000_000);
    a.mul_unsigned_wide(R::V1);
    a.div_unsigned(R::V8);
    ewma(a, ALLOCATION_BYTES_PER_MS);
    check_assumption(a, g.young_rate_limit, ASSUMPTION_LAST_RATE);
    a.bind_text_label(done);
}

/// At the successful close of a Young or Full phase, under the worker
/// lock. Old-only work must not contribute to the Young duration.
pub(super) fn close<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr(R::V8, R::V3, d(STARTED));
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
    a.load_ptr(R::V1, R::V3, d(field));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, save);
    a.mov_reg_reg(R::V2, R::V1);
    a.add_reg_reg(R::V1, R::V1);
    a.add_reg_reg(R::V1, R::V2);
    a.add_reg_reg(R::V0, R::V1);
    a.shr_reg_imm8(R::V0, 2);
    a.bind_text_label(save);
    a.store_ptr(R::V3, d(field), R::V0);
}
