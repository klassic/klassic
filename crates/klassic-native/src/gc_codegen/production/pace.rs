//! Completion-plan step 3.6: time-based pacing.
//!
//! A mutator that works for the collector (an allocation quantum, a
//! hand-off from the worker, or one lock hold of an allocation stall) used
//! to be bounded by an object count alone, so one quantum over large
//! objects or wide arrays could hold the collector lock far longer than
//! its count suggested. Each such quantum now has a deadline: `arm` reads
//! a cheap clock when the quantum starts, and `run` hands the work routine
//! `CHUNK` units at a time (`RECLAIM_CHUNK` qwords for reclamation),
//! reading the clock again only between chunks. The quantum ends at
//! whichever comes first: the work is done, the deadline passed, or the
//! object-count cap that remains as a safety net is spent.
//!
//! The clock is the architectural cycle counter: `rdtsc` on x86-64 and
//! `cntvct_el0` on AArch64. AArch64 states its rate (`cntfrq_el0`). On
//! x86-64 startup checks for an invariant TSC (`cpuid` 0x80000007 EDX bit
//! 8) and calibrates its rate for `CALIBRATE_NS` against the monotonic
//! clock the build already uses (`clock_gettime` on Linux, QPC on
//! Windows). Without an invariant TSC the deadlines use that monotonic
//! clock itself. No mutator fast path reads either clock.
//!
//! Quanta and their caps (units: objects or field blocks, qwords for
//! reclamation):
//!
//! ```text
//! allocation relocation quantum (`quantum`, hand-off)   64
//! allocation mark quantum (`mark_handoff`)             256
//! allocation reclamation quantum (paced by size)  8 x bytes
//! stall step: Cheney scan, boundary walk, Young lane,
//!             Full trace, Old assist chunk           32768
//! stall step: reclamation                           262144
//! ```
//!
//! Allocation quanta keep their counts as the rate at which allocation
//! pays for collection, so the budget only cuts a quantum over large
//! objects short. Stall steps are bounded by the budget: their caps are a
//! safety net far above what the budget allows. The backlog-proportional
//! Old assist (`old_assist.rs`) keeps its quantum in units, a pace towards
//! a Young flip deadline; each of its lock holds is a stall step, and the
//! units a step did not spend return to the quantum. GC-thread quanta stay
//! count-bounded and far below the budget: worker quanta of 64 objects or
//! 64 KiB of zeroing, mark helper batches of 64 fields (read outside the
//! lock, published under it), and uncommit batches of one release call.
//!
//! `--gc-log` reports the budget (`pace_budget_ns`, `pace_budget_ticks`,
//! `pace_counter` = 1 when the cycle counter paces), and the lock-hold time
//! of every mutator quantum, from acquiring the collector lock to the
//! release or to a phase finish it starts, whichever is first (`assists`,
//! `assist_total_ns`, `assist_max_ns`, and `assist_overruns` for holds
//! longer than four budgets; lock wait and a finish rendezvous are pause
//! time, `pause.rs`). `assist_max_ns_<kind>` and `assist_overruns_<kind>`
//! split the longest hold and the overruns by what the quantum worked on
//! (`Kind`): `relocation`, `mark`, `reclamation`, and the stall steps'
//! `stall_relocation`, `stall_reclamation`, `stall_young` and
//! `stall_old`. A quantum overruns by at most one chunk of work, but
//! a thread preempted while it holds the lock, or a first-touch page fault
//! inside a copy, adds time the budget cannot cut. It also reports `retire_latency_ns`: the
//! longest interval from a relocation phase's close (`finish` opens the
//! reclamation job) to the end of that job, when the evacuated semispace
//! is cleared, the retired sparse Old pages are free and the dead extents
//! are offered for reuse (`retired_phases`, `retire_latency_total_ns`).
use super::{Labels, Runtime, d, imm};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// The time one quantum may hold the collector lock.
pub(super) const BUDGET_NS: u64 = 50_000;
/// How long startup calibrates the x86-64 time-stamp counter.
const CALIBRATE_NS: u64 = 200_000;
/// Work units between two clock reads.
pub(super) const CHUNK: u64 = 32;
/// Reclamation qwords between two clock reads (16 KiB).
pub(super) const RECLAIM_CHUNK: u64 = 2048;
/// The cap of one stall step, in work units.
pub(super) const STALL_CAP: u64 = 32 * 1024;
/// The cap of one reclamation stall step, in qwords (2 MiB).
pub(super) const STALL_RECLAIM_CAP: u64 = 256 * 1024;
/// An assist longer than this many budgets is an overrun (`--gc-log`).
const OVERRUN_BUDGETS: u64 = 4;

#[repr(C)]
#[derive(Default)]
pub(super) struct State {
    /// 1 when the cycle counter paces, 0 for the monotonic clock; the
    /// budget in that clock's units and in nanoseconds. Written once by
    /// startup, before any other thread exists.
    counter: u64,
    budget_ticks: u64,
    budget_ns: u64,
    /// The open quantum's deadline and its units left. Written by the
    /// quantum's owner, which holds the collector lock or, without a
    /// worker, is the only thread.
    deadline: u64,
    left: u64,
    /// `--gc-log` assist accounting: the open quantum's start, then the
    /// longest, total and count. Collector lock (as `deadline`).
    assist_start: u64,
    assist_max: u64,
    assist_total: u64,
    assists: u64,
    /// Assists longer than `OVERRUN_BUDGETS` budgets (collector lock).
    overruns: u64,
    /// The open quantum's kind (`Kind`), and the longest hold and the
    /// overruns of each kind (collector lock).
    assist_kind: u64,
    kind_max: [u64; KINDS],
    kind_overruns: [u64; KINDS],
    /// `--gc-log` retirement latency: the open job's phase close time,
    /// then the longest, total and count. Collector lock: `finish` and
    /// `reclaim_step` both run under it.
    retire_start: u64,
    retire_max: u64,
    retire_total: u64,
    retires: u64,
}

const STATE: usize = offset_of!(Runtime, pace);
pub(super) const COUNTER: usize = STATE + offset_of!(State, counter);
pub(super) const BUDGET_TICKS: usize = STATE + offset_of!(State, budget_ticks);
pub(super) const BUDGET: usize = STATE + offset_of!(State, budget_ns);
const DEADLINE: usize = STATE + offset_of!(State, deadline);
const LEFT: usize = STATE + offset_of!(State, left);
const ASSIST_START: usize = STATE + offset_of!(State, assist_start);
pub(super) const ASSIST_MAX: usize = STATE + offset_of!(State, assist_max);
pub(super) const ASSIST_TOTAL: usize = STATE + offset_of!(State, assist_total);
pub(super) const ASSISTS: usize = STATE + offset_of!(State, assists);
pub(super) const OVERRUNS: usize = STATE + offset_of!(State, overruns);
const ASSIST_KIND: usize = STATE + offset_of!(State, assist_kind);
const KIND_MAX: usize = STATE + offset_of!(State, kind_max);
const KIND_OVERRUNS: usize = STATE + offset_of!(State, kind_overruns);
const RETIRE_START: usize = STATE + offset_of!(State, retire_start);
pub(super) const RETIRE_MAX: usize = STATE + offset_of!(State, retire_max);
pub(super) const RETIRE_TOTAL: usize = STATE + offset_of!(State, retire_total);
pub(super) const RETIRES: usize = STATE + offset_of!(State, retires);

/// What a mutator quantum works on, for the per-kind `--gc-log` figures.
#[derive(Clone, Copy)]
pub(super) enum Kind {
    /// An allocation relocation quantum (Cheney scan or boundary walk).
    Relocation = 0,
    /// An allocation mark quantum (`worker::mark_handoff`).
    Mark,
    /// An allocation reclamation quantum.
    Reclamation,
    /// A stall step over the open relocation phase.
    StallRelocation,
    /// A stall step over the reclamation job.
    StallReclamation,
    /// A stall step over pins or the Young lane.
    StallYoung,
    /// A stall step over the Old trace (Full trace or Old assist).
    StallOld,
}
const KINDS: usize = 7;
const KIND_NAMES: [&str; KINDS] = [
    "relocation",
    "mark",
    "reclamation",
    "stall_relocation",
    "stall_reclamation",
    "stall_young",
    "stall_old",
];

/// The per-kind `--gc-log` entries: the longest hold and the overruns.
pub(super) fn kind_stats() -> impl Iterator<Item = (String, usize)> {
    (0..KINDS).flat_map(|k| {
        [
            (format!("assist_max_ns_{}", KIND_NAMES[k]), KIND_MAX + 8 * k),
            (
                format!("assist_overruns_{}", KIND_NAMES[k]),
                KIND_OVERRUNS + 8 * k,
            ),
        ]
    })
}

/// Registers a platform clock read may clobber besides V0.
const KEPT: [R; 8] = [R::V1, R::V2, R::V6, R::V7, R::V8, R::V9, R::V10, R::V11];

/// V0 = monotonic nanoseconds. Preserves every other register.
pub(super) fn monotonic_ns<E: PortableAsm>(a: &mut E) {
    for reg in KEPT {
        a.push_reg(reg);
    }
    a.plat_read_monotonic_ns();
    for reg in KEPT.into_iter().rev() {
        a.pop_reg(reg);
    }
}

/// At startup (V3 = runtime, one thread): choose the pacing clock and
/// convert the budget into its units. Clobbers V0, V1 and V2.
pub(super) fn calibrate<E: PortableAsm>(a: &mut E) {
    let monotonic = a.create_text_label();
    let rated = a.create_text_label();
    let scaled = a.create_text_label();
    let store = a.create_text_label();
    let done = a.create_text_label();
    super::store_rt_imm(a, BUDGET, BUDGET_NS);
    a.cycle_counter_rate();
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, monotonic);
    a.cmp_reg_imm8(R::V0, 1);
    a.jcc_label(C::NotEqual, rated);
    // Invariant TSC: count its ticks over CALIBRATE_NS of the monotonic
    // clock. DEADLINE and LEFT hold the two starting points meanwhile.
    monotonic_ns(a);
    a.store_ptr_disp32(R::V3, d(DEADLINE), R::V0);
    a.read_cycle_counter();
    a.store_ptr_disp32(R::V3, d(LEFT), R::V0);
    let spin = a.create_text_label();
    a.bind_text_label(spin);
    monotonic_ns(a);
    a.load_ptr_disp32(R::V1, R::V3, d(DEADLINE));
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, imm(CALIBRATE_NS));
    a.jcc_label(C::Below, spin);
    a.store_ptr_disp32(R::V3, d(DEADLINE), R::V0);
    a.read_cycle_counter();
    a.load_ptr_disp32(R::V1, R::V3, d(LEFT));
    a.sub_reg_reg(R::V0, R::V1);
    // budget_ticks = ticks * BUDGET_NS / elapsed ns.
    a.mov_imm64(R::V1, BUDGET_NS);
    a.mul_unsigned_wide(R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(DEADLINE));
    a.jmp_label(scaled);
    // A stated rate: budget_ticks = Hz * BUDGET_NS / 1e9.
    a.bind_text_label(rated);
    a.mov_imm64(R::V1, BUDGET_NS);
    a.mul_unsigned_wide(R::V1);
    a.mov_imm64(R::V1, 1_000_000_000);
    a.bind_text_label(scaled);
    a.div_unsigned(R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, store);
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(store);
    a.store_ptr_disp32(R::V3, d(BUDGET_TICKS), R::V0);
    super::store_rt_imm(a, COUNTER, 1);
    a.jmp_label(done);
    a.bind_text_label(monotonic);
    super::store_rt_imm(a, BUDGET_TICKS, BUDGET_NS);
    super::store_rt_imm(a, COUNTER, 0);
    a.bind_text_label(done);
    super::store_rt_imm(a, DEADLINE, 0);
    super::store_rt_imm(a, LEFT, 0);
}

/// V0 = the pacing clock. Clobbers V2.
fn now<E: PortableAsm>(a: &mut E) {
    let counter = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(COUNTER));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, counter);
    monotonic_ns(a);
    a.jmp_label(done);
    a.bind_text_label(counter);
    a.read_cycle_counter();
    a.bind_text_label(done);
}

/// Start a quantum's time budget. Call once per lock hold, after the
/// lock is taken. Clobbers V0 and V2.
pub(super) fn arm<E: PortableAsm>(a: &mut E) {
    now(a);
    a.load_ptr_disp32(R::V2, R::V3, d(BUDGET_TICKS));
    a.add_reg_reg(R::V0, R::V2);
    a.store_ptr_disp32(R::V3, d(DEADLINE), R::V0);
}

/// Give the next `run` a cap held in `src`. Preserves every register.
pub(super) fn set_left<E: PortableAsm>(a: &mut E, src: R) {
    a.store_ptr_disp32(R::V3, d(LEFT), src);
}

/// Call `body` with up to `chunk` units in the runtime word `budget` until
/// the cap (`cap`, or the one `set_left` gave), the armed deadline, or the
/// work runs out. `body` returns V0 = 1 when the work is complete: then
/// jump to `complete`. Fall through when the quantum ends first, or when
/// `body` stopped without spending its chunk (it waits for another
/// thread). Clobbers the caller-saved registers and whatever `body` does.
pub(super) fn run<E: PortableAsm>(
    a: &mut E,
    budget: usize,
    cap: Option<u64>,
    chunk: u64,
    mut body: impl FnMut(&mut E),
    complete: E::TextLabel,
) {
    if let Some(cap) = cap {
        super::store_rt_imm(a, LEFT, cap);
    }
    let top = a.create_text_label();
    let sized = a.create_text_label();
    let out = a.create_text_label();
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, d(LEFT));
    a.mov_reg_reg(R::V1, R::V0);
    a.cmp_reg_imm32(R::V1, imm(chunk));
    a.jcc_label(C::Below, sized);
    a.mov_imm64(R::V1, chunk);
    a.bind_text_label(sized);
    a.sub_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(LEFT), R::V0);
    a.store_ptr_disp32(R::V3, d(budget), R::V1);
    body(a);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, complete);
    a.load_ptr_disp32(R::V0, R::V3, d(budget));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, out);
    a.load_ptr_disp32(R::V0, R::V3, d(LEFT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, out);
    now(a);
    a.load_ptr_disp32(R::V2, R::V3, d(DEADLINE));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Below, top);
    a.bind_text_label(out);
}

/// After a `run` that fell through: `dst` = the units it did not spend.
pub(super) fn unspent<E: PortableAsm>(a: &mut E, budget: usize, dst: R, scratch: R) {
    a.load_ptr_disp32(dst, R::V3, d(LEFT));
    a.load_ptr_disp32(scratch, R::V3, d(budget));
    a.add_reg_reg(dst, scratch);
}

/// `--gc-log`: a mutator quantum of `kind` starts (collector lock held).
/// Preserves every register but V0.
pub(super) fn assist_begin<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, kind: Kind) {
    if !l.timing {
        return;
    }
    monotonic_ns(a);
    a.store_ptr_disp32(R::V3, d(ASSIST_START), R::V0);
    assist_kind(a, l, kind);
}

/// `--gc-log`: the open quantum turns out to work on `kind` (collector
/// lock held). Preserves every register but V0.
pub(super) fn assist_kind<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, kind: Kind) {
    if !l.timing {
        return;
    }
    a.mov_imm64(R::V0, kind as u64);
    a.store_ptr_disp32(R::V3, d(ASSIST_KIND), R::V0);
}

/// `--gc-log`: the quantum `assist_begin` opened ends; a second call is a
/// no-op. Clobbers V0 and V1.
pub(super) fn assist_end<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    close(
        a,
        ASSIST_START,
        [ASSIST_TOTAL, ASSIST_MAX, ASSISTS],
        Some((OVERRUNS, ASSIST_KIND)),
        l.pause_samples.then_some(l.stall_sample),
    );
}

/// `--gc-log`: a relocation phase closed and its reclamation job opened
/// (collector lock held). Preserves every register but V0.
pub(super) fn retire_open<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    monotonic_ns(a);
    a.store_ptr_disp32(R::V3, d(RETIRE_START), R::V0);
}

/// `--gc-log`: the reclamation job ended (collector lock held); a job
/// that no phase close opened is not counted. Clobbers V0 and V1.
pub(super) fn retire_close<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    close(
        a,
        RETIRE_START,
        [RETIRE_TOTAL, RETIRE_MAX, RETIRES],
        None,
        None,
    );
}

/// Fold `now - [start]` into `[total, max, count]` (and `overruns`) and
/// clear `start`, unless `start` is clear. Clobbers V0 and V1.
fn close<E: PortableAsm>(
    a: &mut E,
    start: usize,
    [total, max, count]: [usize; 3],
    overruns: Option<(usize, usize)>,
    sample: Option<E::TextLabel>,
) {
    let done = a.create_text_label();
    let keep = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(start));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    monotonic_ns(a);
    a.load_ptr_disp32(R::V1, R::V3, d(start));
    a.sub_reg_reg(R::V0, R::V1);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(R::V3, d(start), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(total));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(total), R::V1);
    super::copy::bump(a, count, R::V1);
    if let Some((overruns, kind)) = overruns {
        let within = a.create_text_label();
        let kept = a.create_text_label();
        // V1 = the kind's slot address, less the arrays' offsets.
        a.push_reg(R::V2);
        a.load_ptr_disp32(R::V1, R::V3, d(kind));
        a.shl_reg_imm8(R::V1, 3);
        a.add_reg_reg(R::V1, R::V3);
        a.load_ptr_disp32(R::V2, R::V1, d(KIND_MAX));
        a.cmp_reg_reg(R::V2, R::V0);
        a.jcc_label(C::AboveOrEqual, kept);
        a.store_ptr_disp32(R::V1, d(KIND_MAX), R::V0);
        a.bind_text_label(kept);
        a.cmp_reg_imm32(R::V0, imm(OVERRUN_BUDGETS * BUDGET_NS + 1));
        a.jcc_label(C::Below, within);
        a.load_ptr_disp32(R::V2, R::V1, d(KIND_OVERRUNS));
        a.add_reg_imm32(R::V2, 1);
        a.store_ptr_disp32(R::V1, d(KIND_OVERRUNS), R::V2);
        super::copy::bump(a, overruns, R::V1);
        a.bind_text_label(within);
        a.pop_reg(R::V2);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(max));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, keep);
    a.store_ptr_disp32(R::V3, d(max), R::V0);
    a.bind_text_label(keep);
    if let Some(sample) = sample {
        a.call_label(sample);
    }
    a.bind_text_label(done);
}
