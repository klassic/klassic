//! Sample the dedicated collector threads without timing mutator assists
//! or reading an OS clock under the collector lock. Workers live until
//! process exit, so the last reading omits any CPU time since that poll.
use super::worker::{SLEEPERS, Sleeper};
use super::{Labels, Runtime, d, lea_rt};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Each worker writes its own counter frequently. Keep the counters of
/// adjacent workers at least one cache line apart.
#[repr(C)]
pub(super) struct Sample {
    turns: u64,
    latest: u64,
    padding: [u64; 6],
}

fn slot(index: usize) -> usize {
    offset_of!(Runtime, worker_cpu) + index * size_of::<Sample>()
}

/// At the first turn and every 128 turns thereafter while work continues.
pub(super) fn poll<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, worker: Sleeper) {
    if !l.pause_samples {
        return;
    }
    let skip = a.create_text_label();
    let turns = d(slot(worker as usize) + offset_of!(Sample, turns));
    a.load_ptr(R::V0, R::V3, turns);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, turns, R::V0);
    a.and_reg_imm32(R::V0, 127);
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::NotEqual, skip);
    sample(a, l, worker);
    a.bind_text_label(skip);
}

/// Also called before a worker goes to sleep. One release publishes both
/// status and time. Zero means the thread has not sampled yet, one means
/// its clock failed (u64::MAX + 2), and two is a valid zero-duration read.
pub(super) fn sample<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, worker: Sleeper) {
    a.push_reg(R::V3);
    a.call_label(l.worker.as_ref().expect("worker entry").cpu_clock);
    a.pop_reg(R::V3);
    a.add_reg_imm32(R::V0, 2);
    lea_rt(a, R::V1, slot(worker as usize) + offset_of!(Sample, latest));
    a.atomic_store_release(R::V1, R::V0);
}

/// A worker that did not run or could not read the clock contributes
/// neither time nor a successful observation to the exit report.
pub(super) fn summarize<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V2, 0);
    a.mov_imm64(R::V6, 0);
    a.mov_imm64(R::V7, 0);
    for index in 0..SLEEPERS {
        let next = a.create_text_label();
        let failed = a.create_text_label();
        lea_rt(a, R::V1, slot(index) + offset_of!(Sample, latest));
        a.atomic_load_acquire(R::V0, R::V1);
        a.cmp_reg_imm8(R::V0, 1);
        a.jcc_label(C::Below, next);
        a.jcc_label(C::Equal, failed);
        a.sub_reg_imm8(R::V0, 2);
        a.add_reg_reg(R::V2, R::V0);
        a.add_reg_imm32(R::V6, 1);
        a.jmp_label(next);
        a.bind_text_label(failed);
        a.add_reg_imm32(R::V7, 1);
        a.bind_text_label(next);
    }
    a.store_ptr(R::V3, d(offset_of!(Runtime, worker_cpu_ns)), R::V2);
    a.store_ptr(R::V3, d(offset_of!(Runtime, worker_cpu_sampled)), R::V6);
    a.store_ptr(R::V3, d(offset_of!(Runtime, worker_cpu_failed)), R::V7);
}

#[cfg(all(test, target_os = "linux", target_arch = "x86_64"))]
#[test]
fn worker_cpu_distinguishes_a_zero_clock_read_from_missing_or_failed_reads() {
    use crate::gc_barrier_harness_tests::{H, run};

    fn probe(g: &mut crate::X64Runtime, _: u64) {
        let mut h = H::begin(g);
        // Primary read 42 ns, reclaimer read zero, scanner failed, extra
        // marker never started. Publish each as a single encoded word.
        for (index, value) in [44, 2, 1].into_iter().enumerate() {
            super::store_rt_imm(h.g, slot(index) + offset_of!(Sample, latest), value);
        }
        summarize(h.g);
        for (name, offset) in [
            ("ns", offset_of!(Runtime, worker_cpu_ns)),
            ("sampled", offset_of!(Runtime, worker_cpu_sampled)),
            ("failed", offset_of!(Runtime, worker_cpu_failed)),
        ] {
            h.report(name, |h| h.g.load_ptr(R::V0, R::V3, d(offset)));
        }
    }

    let observed = run(probe, 0, false);
    assert_eq!(observed.get("ns"), 42);
    assert_eq!(observed.get("sampled"), 2);
    assert_eq!(observed.get("failed"), 1);
}
