//! `--gc-log` pause accounting for `--gc=generational`.
//!
//! A pause is an interval in which the mutator does collector work instead
//! of running the program. Each is timed from before the collector lock is
//! requested until after it is released, so lock wait is part of the
//! sample, and each falls in exactly one kind (step 3.6):
//!
//! - `max_mark_start_ns`: an Old or Young mark-start snapshot;
//! - `max_relocate_ns`: a Young or Full flip, or an Old-only relocation
//!   start (a phase they finish on the way is part of that pause);
//! - `max_finish_ns`: a pause that finished a relocation phase, wherever
//!   it was reached: an allocation quantum, the worker's hand-off, or an
//!   allocation stall;
//! - `max_mark_finish_ns`: the mark-finish rendezvous;
//! - `max_quantum_ns`: an allocation quantum that stopped nobody.
//!
//! `pauses`, `total_pause_ns`, `max_pause_ns`, `min_pause_ns` and the
//! `pause_le_*` buckets count each pause once. Two other views overlap
//! these on purpose and are not added to them: `stopped_*` /
//! `safepoint_*` (and `--gc-pause-samples`) time every global stop once,
//! from the stop request to the release, whichever pause asked for it;
//! `assist_*` (`pace.rs`) is the lock-hold part of each quantum and stall
//! step. A stall (`stall.rs`) excludes the finish pause inside it. The
//! clock is read only in `--gc-log` builds; without the flag nothing is
//! emitted.
use super::{
    HeapGeometry, Labels, RT_PAUSE_COUNT, RT_PAUSE_LE_1MS, RT_PAUSE_LE_1US, RT_PAUSE_LE_10US,
    RT_PAUSE_LE_100US, RT_PAUSE_MAX, RT_PAUSE_OVER_1MS, RT_PAUSE_START, RT_PAUSE_TOTAL, Runtime, d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Capture the pause start. V3 = runtime; clobbers the caller-saved
/// registers (the platform clock read).
pub(super) fn begin<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    a.plat_read_monotonic_ns();
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_START), R::V0);
}

/// Fold the pause that `begin` opened into the totals, the per-kind maximum
/// at `kind_max` and the decade histogram. V3 = runtime; clobbers the
/// caller-saved registers.
pub(super) fn end<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, kind_max: usize) {
    if !l.timing {
        return;
    }
    a.plat_read_monotonic_ns();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_START));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_TOTAL));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_TOTAL), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_COUNT));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_COUNT), R::V1);
    for max in [RT_PAUSE_MAX, kind_max] {
        let keep = a.create_text_label();
        a.load_ptr_disp32(R::V1, R::V3, d(max));
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, keep);
        a.store_ptr_disp32(R::V3, d(max), R::V0);
        a.bind_text_label(keep);
    }
    // The minimum is kept inverted: the block starts zeroed.
    let longer = a.create_text_label();
    a.mov_imm64(R::V2, u64::MAX);
    a.sub_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_PAUSE_MIN_INVERSE));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, longer);
    a.store_ptr_disp32(R::V3, d(super::RT_PAUSE_MIN_INVERSE), R::V2);
    a.bind_text_label(longer);
    let counted = a.create_text_label();
    for (limit, bucket) in [
        (1_000, RT_PAUSE_LE_1US),
        (10_000, RT_PAUSE_LE_10US),
        (100_000, RT_PAUSE_LE_100US),
        (1_000_000, RT_PAUSE_LE_1MS),
    ] {
        let above = a.create_text_label();
        a.cmp_reg_imm32(R::V0, limit);
        a.jcc_label(C::Above, above);
        a.load_ptr_disp32(R::V1, R::V3, d(bucket));
        a.add_reg_imm32(R::V1, 1);
        a.store_ptr_disp32(R::V3, d(bucket), R::V1);
        a.jmp_label(counted);
        a.bind_text_label(above);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_OVER_1MS));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_OVER_1MS), R::V1);
    a.bind_text_label(counted);
}

const SAVED: [R; 9] = [
    R::V0,
    R::V1,
    R::V2,
    R::V6,
    R::V7,
    R::V8,
    R::V9,
    R::V10,
    R::V11,
];
const DEPTH: i32 = offset_of!(Runtime, pause_depth) as i32;
const SAFEPOINT_START: i32 = offset_of!(Runtime, safepoint_started_ns) as i32;
const STOPPED_START: i32 = offset_of!(Runtime, stopped_started_ns) as i32;

fn record<E: PortableAsm>(a: &mut E, total: usize, max: usize) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(total));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(total), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(max));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, done);
    a.store_ptr_disp32(R::V3, d(max), R::V0);
    a.bind_text_label(done);
}

/// Measure the outer stop only. The safepoint interval ends when all
/// mutators are safe. The global stopped interval ends just before their
/// release. The older allocation/assist samples are recorded separately.
pub(super) fn emit_rendezvous<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    if !l.timing {
        a.bind_text_label(l.timed_stop);
        a.bind_text_label(l.timed_start);
        a.ret();
        return;
    }
    let safe = a.create_text_label();
    a.bind_text_label(l.timed_stop);
    for reg in SAVED {
        a.push_reg(reg);
    }
    a.load_ptr_disp32(R::V1, R::V3, DEPTH);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, DEPTH, R::V1);
    if let Some(hooks) = l.mutators {
        let rendezvous = a.create_text_label();
        a.cmp_reg_imm8(R::V1, 1);
        a.jcc_label(C::NotEqual, rendezvous);
        a.plat_read_monotonic_ns();
        a.store_ptr_disp32(R::V3, SAFEPOINT_START, R::V0);
        a.bind_text_label(rendezvous);
        a.call_label(hooks.stop);
    }
    a.load_ptr_disp32(R::V1, R::V3, DEPTH);
    a.cmp_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, safe);
    a.plat_read_monotonic_ns();
    a.store_ptr_disp32(R::V3, STOPPED_START, R::V0);
    if l.mutators.is_some() {
        a.load_ptr_disp32(R::V1, R::V3, SAFEPOINT_START);
        a.sub_reg_reg(R::V0, R::V1);
        if l.pause_samples {
            a.store_ptr_disp32(R::V3, d(offset_of!(Runtime, safepoint_last_ns)), R::V0);
        }
        record(
            a,
            offset_of!(Runtime, safepoint_total_ns),
            offset_of!(Runtime, safepoint_max_ns),
        );
    }
    a.bind_text_label(safe);
    for reg in SAVED.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();

    let release = a.create_text_label();
    a.bind_text_label(l.timed_start);
    for reg in SAVED {
        a.push_reg(reg);
    }
    a.load_ptr_disp32(R::V1, R::V3, DEPTH);
    a.sub_reg_imm8(R::V1, 1);
    a.store_ptr_disp32(R::V3, DEPTH, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, release);
    a.plat_read_monotonic_ns();
    if l.pause_samples {
        a.store_ptr_disp32(R::V3, d(offset_of!(Runtime, sample_end_ns)), R::V0);
    }
    a.load_ptr_disp32(R::V1, R::V3, STOPPED_START);
    a.sub_reg_reg(R::V0, R::V1);
    record(
        a,
        offset_of!(Runtime, stopped_total_ns),
        offset_of!(Runtime, stopped_max_ns),
    );
    if l.pause_samples {
        record_sample(a, g);
    }
    super::copy::bump(a, offset_of!(Runtime, global_stops), R::V1);
    a.bind_text_label(release);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.start);
    }
    for reg in SAVED.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// V0 = stopped nanoseconds. Keep the first samples in order and count any
/// additional stops so a percentile calculation can reject a truncated run.
fn record_sample<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let full = a.create_text_label();
    let done = a.create_text_label();
    let (samples, len) = super::pause_sample_offsets(g);
    a.load_ptr_disp32(R::V1, R::V3, len);
    a.cmp_reg_imm32(R::V1, super::PAUSE_SAMPLE_CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V2, super::PAUSE_SAMPLE_BYTES.trailing_zeros() as u8);
    a.add_reg_reg(R::V2, R::V3);
    a.add_reg_imm32(R::V2, samples);
    a.store_ptr_disp32(R::V2, 8, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(Runtime, safepoint_last_ns)));
    a.store_ptr_disp32(R::V2, 0, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(offset_of!(Runtime, sample_end_ns)));
    a.store_ptr_disp32(R::V2, 16, R::V0);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, len, R::V1);
    a.jmp_label(done);
    a.bind_text_label(full);
    super::copy::bump(a, offset_of!(Runtime, pause_samples_dropped), R::V1);
    a.bind_text_label(done);
}

/// The poll hook brackets its park/unpark protocol with these leaves.
/// Native I/O and registry waits use the uninstrumented protocol leaves.
pub(super) fn emit_mutator_park<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    if !l.pause_samples || l.mutators.is_none() {
        a.bind_text_label(l.park_clock);
        a.bind_text_label(l.park_end);
        a.ret();
        return;
    }
    a.bind_text_label(l.park_clock);
    for reg in SAVED.into_iter().skip(1) {
        a.push_reg(reg);
    }
    a.plat_read_monotonic_ns();
    for reg in SAVED.into_iter().skip(1).rev() {
        a.pop_reg(reg);
    }
    a.ret();

    let retry = a.create_text_label();
    let full = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(l.park_end); // V0 = start timestamp
    a.push_reg(R::V3);
    for reg in SAVED {
        a.push_reg(reg);
    }
    a.push_reg(R::V0);
    a.call_label(l.park_clock);
    a.pop_reg(R::V6);
    a.mov_reg_reg(R::V8, R::V0); // end timestamp
    a.sub_reg_reg(R::V0, R::V6);
    a.mov_reg_reg(R::V6, R::V0); // duration
    super::load_runtime(a, runtime);
    let (samples, len) = super::park_sample_offsets(g);
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, len);
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, super::PARK_SAMPLE_CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.mov_reg_reg(R::V7, R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.add_reg_imm32(R::V2, 1);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, retry);
    // Each reservation owns one slot. Reporting starts after mutator join.
    a.shl_reg_imm8(R::V7, super::PAUSE_SAMPLE_BYTES.trailing_zeros() as u8);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, samples);
    a.load_mutator_word(R::V2, R::V3, 0, super::threads::TH_SELF);
    a.sub_reg_reg(R::V2, R::V3);
    a.sub_reg_imm32(R::V2, d(super::RT_THREADS));
    a.shr_reg_imm8(R::V2, super::threads::RECORD_SHIFT);
    a.store_ptr_disp32(R::V7, 0, R::V2);
    a.store_ptr_disp32(R::V7, 8, R::V6);
    a.store_ptr_disp32(R::V7, 16, R::V8);
    a.jmp_label(done);
    a.bind_text_label(full);
    a.increment_shared_word(R::V3, d(offset_of!(Runtime, park_samples_dropped)), R::V1);
    a.bind_text_label(done);
    for reg in SAVED.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.pop_reg(R::V3);
    a.ret();
}

/// `l.stall_sample`: V0 = the nanoseconds an allocation stall or a pacing
/// assist just took, V3 = runtime. With `--gc-pause-samples` it records the
/// calling mutator's slot, that duration and the time it ended, so MMU
/// windows count collector work done on a mutator (step 8c). Preserves
/// every register.
pub(super) fn emit_stall_sample<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    a.bind_text_label(l.stall_sample);
    if !l.pause_samples {
        a.ret();
        return;
    }
    let retry = a.create_text_label();
    let full = a.create_text_label();
    let done = a.create_text_label();
    a.push_reg(R::V3);
    for reg in SAVED {
        a.push_reg(reg);
    }
    a.mov_reg_reg(R::V6, R::V0); // duration
    super::pace::monotonic_ns(a);
    a.mov_reg_reg(R::V8, R::V0); // end timestamp
    let (samples, len) = super::stall_sample_offsets(g);
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, len);
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, super::STALL_SAMPLE_CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.mov_reg_reg(R::V7, R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.add_reg_imm32(R::V2, 1);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, retry);
    a.shl_reg_imm8(R::V7, super::PAUSE_SAMPLE_BYTES.trailing_zeros() as u8);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, samples);
    if l.mutators.is_some() {
        a.load_mutator_word(R::V2, R::V3, 0, super::threads::TH_SELF);
        a.sub_reg_reg(R::V2, R::V3);
        a.sub_reg_imm32(R::V2, d(super::RT_THREADS));
        a.shr_reg_imm8(R::V2, super::threads::RECORD_SHIFT);
    } else {
        a.mov_imm64(R::V2, 0);
    }
    a.store_ptr_disp32(R::V7, 0, R::V2);
    a.store_ptr_disp32(R::V7, 8, R::V6);
    a.store_ptr_disp32(R::V7, 16, R::V8);
    a.jmp_label(done);
    a.bind_text_label(full);
    a.increment_shared_word(R::V3, d(offset_of!(Runtime, stall_samples_dropped)), R::V1);
    a.bind_text_label(done);
    for reg in SAVED.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.pop_reg(R::V3);
    a.ret();
}
