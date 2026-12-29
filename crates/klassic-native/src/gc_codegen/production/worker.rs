//! M-G6 steps 4-5: the GC worker thread for `--gc=generational`.
//!
//! The worker marks concurrently (from the root snapshot a short pause
//! takes, alternating quanta between the Old and Young lanes) and, after a relocation pause, runs the resumable Cheney scan
//! (`wcheney`, copying through `wforward` into worker-private to-space
//! pages) while the mutator keeps running. Copies are claimed by a CAS on
//! the source header, so the mutator's load barrier and the worker never
//! need a common lock to copy. One fair ticket lock remains: the worker holds
//! it for one quantum at a time, and the mutator takes it only to stop the
//! worker (relocation pause, mark start, phase finish, `--gc-log` verify)
//! and on the SATB slow path. A worker heal of a heap field is a CAS against
//! the word it read, so a racing mutator store always wins. The worker sets
//! `worker_done` once scanned. A mutator can finish the phase, or the
//! worker can finish it while all registered mutators are blocked.
//! A second worker traces mark batches, copies indexed Old targets and
//! remembered Young referents, and clears retired Young payload outside
//! the lock. Without a worker, allocation quanta drive relocation and
//! reclamation.
use super::{
    Labels, RT_LOCK_NEXT, RT_LOCK_SERVING, RT_LOCK_WAITERS, RT_MARK_ACTIVE, RT_MARK_DONE,
    RT_PHASE_OPEN, RT_WORK_SEQ, RT_WORKER_ALIVE, RT_WORKER_DONE, RT_WORKER_SCANNED, Runtime, d,
    imm, lea_rt, load_runtime,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Polls of `serving` before a lock waiter sleeps. A pause waits here for
/// a collector quantum of a few microseconds; sleeping would add the
/// futex wake-up latency (tens of microseconds to milliseconds) instead.
const SPIN_POLLS: i32 = 16384;
/// Sleeps of a collector thread's polite acquire (`gc_lock`) before it
/// queues a ticket like a mutator, so collector work cannot starve.
const GC_POLITE_SLEEPS: i32 = 4;
/// Of the releases with only collector threads asleep, one in this many (less
/// one, a mask) wakes them. A mutator that helps takes the lock 100,000s of
/// times a second; a wake for each was half of what it did, and those woken
/// mostly found the lock taken again.
const POLITE_WAKE_MASK: i32 = 15;

/// Parks in a row without new work after which a collector thread dozes.
const QUIET_PARKS: u64 = 100;
/// How often a thread lingers (`linger`) before it sleeps after all, and how
/// long: some microseconds.
const LINGERS: i32 = 512;
const LINGER_POLLS: u64 = 4096;
/// How long `WorkerHooks::doze` sleeps: about what the shortest sleep takes
/// on Windows anyway, so a collection that begins after a quiet time finds
/// its helpers as late there as elsewhere.
pub(crate) const DOZE_MILLISECONDS: u64 = 16;

/// Objects the worker scans per lock hold.
const WORKER_QUANTUM: u64 = 64;
/// log2 of a heap page (128 KiB).
const PAGE_SHIFT: u8 = 17;
/// Free pages a relocation phase keeps beyond twice its backlog before the
/// mutator starts assisting.
const ASSIST_MARGIN_PAGES: i32 = 8;
/// The most a mutator allocates between two quanta of help: about the bytes
/// that `QUANTUM_OBJECTS` small objects take.
const ASSIST_CREDIT_BYTES: u64 = 4096;

/// A thread that is not the collector's but starts like one.
#[derive(Clone, Copy)]
pub(crate) struct Clock<T> {
    /// Same contract as `WorkerHooks::spawn`.
    pub spawn: T,
    pub entry: T,
    /// Whether `WorkerHooks::park` sleeps for a millisecond, not longer.
    pub sleeps: bool,
}

/// Backend leaves the worker needs (platform threads and futexes).
#[derive(Clone)]
pub(crate) struct WorkerHooks<T> {
    /// `() -> V0 = 1` when a thread now runs `entry` on its own stack,
    /// else 0. Preserves V3.
    pub spawn: T,
    /// Same contract as `spawn`, for the payload reclamation worker.
    pub spawn_reclaimer: T,
    /// Same contract as `spawn`, for the third collector thread
    /// (`scanner.rs`); also answers 0 on a host with fewer than four
    /// CPUs. Backends without it run two collector threads.
    pub spawn_scanner: Option<T>,
    /// Optional fourth worker, dedicated to marking.
    pub spawn_mark_extra: Option<T>,
    /// The thread of `generator_profile.rs`, in programs that have it.
    pub clock: Option<Clock<T>>,
    /// `(V7 = u32 address, V6 = expected)`: sleep while `*V7 == V6`, for
    /// at most about a millisecond. Clobbers the caller-saved registers.
    pub park: T,
    /// Same contract as `park`, with separate state on backends that need it.
    pub park_reclaimer: T,
    /// Same contract as `park`, for the scanner.
    pub park_scanner: T,
    pub park_mark_extra: T,
    /// Same contract as `park`, but for at most about `DOZE_MILLISECONDS`;
    /// it may look at the word only at its beginning.
    pub doze: T,
    /// `()`: give up the CPU (a lock waiter whose holder was preempted).
    /// Preserves every register.
    pub relax: T,
    /// `(V1 = address of a u64 word, V9 = its observed value)`: sleep while
    /// the low 32 bits are unchanged, for at most about a millisecond, or
    /// until `lock_wake`. Preserves every register.
    pub lock_wait: T,
    /// `(V1 = address)`: wake every `lock_wait` sleeper on that word.
    /// Preserves every register.
    pub lock_wake: T,
}

#[derive(Clone)]
pub(super) struct WorkerLabels<T> {
    pub(super) hooks: WorkerHooks<T>,
    pub(super) entry: T,
    pub(super) reclaim_entry: T,
    pub(super) cpu_clock: T,
    pub(super) lock: T,
    /// The collector threads' acquire (`emit_gc_lock`): same contract as
    /// `lock`, but it takes a ticket only when the lock is free, so a
    /// collector thread never queues ahead of a mutator.
    pub(super) gc_lock: T,
    /// `() -> V0 = 1` when the lock was free and is now held, else 0.
    /// Never waits. Clobbers V1, V2, V8.
    pub(super) try_lock: T,
    pub(super) unlock: T,
    /// Worker-side copy (private to-space pages) and scan.
    pub(super) wforward: T,
    pub(super) wcheney: T,
    pub(super) old_help: T,
    pub(super) old_help_forward: T,
    pub(super) young_help: T,
    pub(super) young_help_copy: T,
    pub(super) young_help_forward: T,
    /// The second worker's to-space page scan (`page_help.rs`).
    pub(super) page_help: T,
    /// The same scan for the primary worker.
    pub(super) page_help_primary: T,
    /// A stalled mutator's bounded claim (`page_help.rs`).
    pub(super) page_help_mutator: T,
    /// The third collector thread (`scanner.rs`): its loop, its copier
    /// and its page claims.
    pub(super) scanner_entry: T,
    pub(super) mark_extra_entry: T,
    pub(super) scanner_forward: T,
    pub(super) page_help_scanner: T,
    /// Marking: `mark_ref` (V2 = payload offset), budgeted `mark_loop`,
    /// and the mark-start pause.
    pub(super) mark_ref: T,
    /// The Old lane's Young boundary walk (`old_boundary.rs`).
    pub(super) old_boundary: T,
    pub(super) mark_loop: T,
    pub(super) mark_assist_loop: T,
    pub(super) mark_help: T,
    pub(super) mark_scanner: T,
    pub(super) mark_extra: T,
    pub(super) mark_start: T,
    pub(super) mark_finish: T,
    /// The Young lane's trace (`young_lane.rs`) and its start pause.
    pub(super) young_mark_ref: T,
    pub(super) young_mark_loop: T,
    pub(super) young_mark_assist_loop: T,
    pub(super) young_mark_start: T,
}

impl<T: Copy> WorkerLabels<T> {
    pub(super) fn new(hooks: WorkerHooks<T>, mut create: impl FnMut() -> T) -> Self {
        Self {
            hooks,
            entry: create(),
            reclaim_entry: create(),
            cpu_clock: create(),
            lock: create(),
            gc_lock: create(),
            try_lock: create(),
            unlock: create(),
            wforward: create(),
            wcheney: create(),
            old_help: create(),
            old_help_forward: create(),
            young_help: create(),
            young_help_copy: create(),
            young_help_forward: create(),
            page_help: create(),
            page_help_primary: create(),
            page_help_mutator: create(),
            scanner_entry: create(),
            mark_extra_entry: create(),
            scanner_forward: create(),
            page_help_scanner: create(),
            mark_ref: create(),
            old_boundary: create(),
            mark_loop: create(),
            mark_assist_loop: create(),
            mark_help: create(),
            mark_scanner: create(),
            mark_extra: create(),
            mark_start: create(),
            mark_finish: create(),
            young_mark_ref: create(),
            young_mark_loop: create(),
            young_mark_assist_loop: create(),
            young_mark_start: create(),
        }
    }
}

/// Take the collector lock (V3 = runtime), stopping mark, relocation, and
/// reclamation metadata work between quanta. A leased payload may still
/// be cleared. No-op without a worker. Preserves every register.
pub(super) fn lock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if let Some(w) = &l.worker {
        a.call_label(w.lock);
    }
}

pub(super) fn unlock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if let Some(w) = &l.worker {
        a.call_label(w.unlock);
    }
}

/// Finish under both the mutator rendezvous and the worker lock. The caller
/// holds the worker lock and either owns the registry gate or has joined
/// the other mutators. Releasing the worker lock before stopping mutators
/// lets any in-flight barrier finish before it parks.
pub(super) fn finish_with_rendezvous<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_some() {
        unlock(a, l);
    }
    super::threads::stop(a, l);
    if l.mutators.is_some() {
        lock(a, l);
    }
    a.call_label(l.finish);
    super::threads::start(a, l);
}

/// V0 = 1 when the collector lock was free and is now held (always 1
/// without a worker), else 0. Never waits. Clobbers V1, V2, V8.
pub(super) fn try_lock<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    match &l.worker {
        Some(w) => a.call_label(w.try_lock),
        None => a.mov_imm64(R::V0, 1),
    }
}

/// Ask the worker to look for work again. The mutator never wakes it with
/// a system call: a wake-up can hand the caller's CPU to the woken thread,
/// which costs the mutator far more than any pause here. The worker parks
/// with a timeout instead and sees the new sequence number (at once if it
/// has not gone to sleep yet, else within about a millisecond).
pub(super) fn request_work<E: PortableAsm>(a: &mut E) {
    a.load_ptr(R::V0, R::V3, d(RT_WORK_SEQ));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(RT_WORK_SEQ), R::V0);
}

/// In `collect`, once the pause opened a phase: hand it to the worker.
pub(super) fn open_phase<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(RT_WORKER_DONE), R::V0);
    request_work(a);
}

/// Jump to `target` unless to-space is running short: fewer free pages than
/// its size divided by `1 << shift` are left between the mutator's pages and the worker's.
/// Clobbers V0, V1.
fn unless_short<E: PortableAsm>(a: &mut E, shift: u8, target: E::TextLabel) {
    super::copy::load_copy_low(a, R::V0);
    a.load_ptr(R::V1, R::V3, d(super::RT_NEXT_PAGE));
    a.sub_reg_reg(R::V0, R::V1);
    super::young_size::load_fraction(a, R::V1, shift);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::GreaterEqual, target);
}

/// Jump to `target` unless a reclamation job needs the mutators' help
/// (`reclaim_handoff`). Clobbers V0, V1.
pub(super) fn unless_reclaim_short<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    unless_short(a, 2, target);
}

/// Jump to `target` unless the open relocation phase is falling behind:
/// the free pages between the two copy chains are fewer than twice the
/// backlog still to scan (mutator pages with unscanned copies, unscanned worker
/// pages and promoted bytes) plus a margin. Every scanned page can fill up
/// to one page with copies while the mutator fills another, hence twice.
/// The words are read without the lock; a torn reading costs one assist
/// too many or too few. Clobbers V0, V1, V2.
pub(super) fn unless_behind<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    free_and_needed(a);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::GreaterEqual, target);
}

/// V1 = the free pages between the two copy chains, V0 = those that
/// `unless_behind` asks for. Clobbers V2.
fn free_and_needed<E: PortableAsm>(a: &mut E) {
    super::scan::backlog_pages(a);
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V2, R::V3, d(super::RT_OLD_SCAN));
    a.sub_reg_reg(R::V1, R::V2);
    a.shr_reg_imm8(R::V1, PAGE_SHIFT);
    a.add_reg_reg(R::V0, R::V1);
    a.add_reg_reg(R::V0, R::V0);
    a.add_reg_imm32(R::V0, ASSIST_MARGIN_PAGES);
    super::copy::load_copy_low(a, R::V1);
    a.load_ptr(R::V2, R::V3, d(super::RT_NEXT_PAGE));
    a.sub_reg_reg(R::V1, R::V2);
}

/// After a quantum of help: let this mutator allocate `ASSIST_CREDIT_BYTES`
/// times free / needed pages before the next one. A mutator that helps at
/// each allocation scans far more than it uses, and stands still for
/// milliseconds; so it scans about as much as it allocates while there is
/// room, and more the less is left. Clobbers V0..V2.
fn pay_assist<E: PortableAsm>(a: &mut E) {
    let some = a.create_text_label();
    let bounded = a.create_text_label();
    // In a full collection the survivors need every free page of Young that they
    // can get: Old may have no room for more.
    let full = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, full);
    free_and_needed(a);
    a.push_reg(R::V0);
    a.mov_reg_reg(R::V0, R::V1);
    a.cmp_reg_imm32(R::V0, 0);
    a.jcc_label(C::GreaterEqual, some);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(some);
    a.shl_reg_imm8(R::V0, ASSIST_CREDIT_BYTES.trailing_zeros() as u8);
    a.pop_reg(R::V1);
    a.div_unsigned(R::V1);
    a.cmp_reg_u64(R::V0, ASSIST_CREDIT_BYTES);
    a.jcc_label(C::Below, bounded);
    a.mov_imm64(R::V0, ASSIST_CREDIT_BYTES);
    a.bind_text_label(bounded);
    super::threads::ALLOCATED.load(a, R::V1);
    a.add_reg_reg(R::V0, R::V1);
    super::threads::PAID.store(a, R::V0);
    a.bind_text_label(full);
}

/// Jump to `target` while this mutator allocates what `pay_assist` allowed.
/// Clobbers V0 and V1.
pub(super) fn if_paid<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    super::threads::PAID.load(a, R::V0);
    super::threads::ALLOCATED.load(a, R::V1);
    a.sub_reg_reg(R::V0, R::V1);
    a.sub_reg_imm8(R::V0, 1);
    a.cmp_reg_u64(R::V0, ASSIST_CREDIT_BYTES);
    a.jcc_label(C::Below, target);
}

/// In `quantum`, no phase open but a reclamation job is: with a live worker
/// the job is the worker's, and the mutator helps (one paced step per
/// allocation, the worker stopped for it) only once to-space runs short, so
/// that the next collection does not have to finish the job in its pause.
/// Jumps to `done` when there is nothing for the mutator to do; falls
/// through to the mutator's own step without a live worker.
pub(super) fn reclaim_handoff<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    done: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let mutator = a.create_text_label();
    let out = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, mutator);
    unless_reclaim_short(a, done);
    // One step for `ASSIST_CREDIT_BYTES` of small objects, not one for each.
    if_paid(a, done);
    super::threads::ALLOCATED.load(a, R::V0);
    a.add_reg_imm32(R::V0, imm(ASSIST_CREDIT_BYTES));
    super::threads::PAID.store(a, R::V0);
    let sized = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_RC_PACE));
    a.cmp_reg_imm32(R::V0, imm(ASSIST_CREDIT_BYTES));
    a.jcc_label(C::Above, sized);
    super::store_rt_imm(a, super::RT_RC_PACE, ASSIST_CREDIT_BYTES);
    a.bind_text_label(sized);
    super::pause::begin(a, l);
    lock(a, l);
    a.load_ptr(R::V0, R::V3, d(super::RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, out);
    super::reclaim::paced_quantum(a, l);
    a.bind_text_label(out);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_QUANTUM);
    a.jmp_label(done);
    a.bind_text_label(mutator);
}

/// In `quantum`, nothing to relocate or reclaim: while a mark cycle is
/// unfinished and the semispace is in its last eighth, every allocation
/// traces one bounded quantum itself (larger than a relocation quantum:
/// taking the lock costs more than tracing 64 objects), so the cycle ends before the
/// relocation pause that would otherwise abandon it. Falls through.
pub(super) fn mark_handoff<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let skip = a.create_text_label();
    let out = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, skip);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, skip);
    unless_short(a, 3, skip);
    super::pause::begin(a, l);
    lock(a, l);
    super::pace::arm(a);
    super::pace::assist_begin(a, l);
    // The worker had the lock in between.
    a.load_ptr(R::V0, R::V3, d(RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, out);
    let drained = a.create_text_label();
    let mark_loop = w.mark_loop;
    super::pace::run(
        a,
        super::RT_BUDGET,
        Some(super::mark::ASSIST_BUDGET),
        super::pace::CHUNK,
        |a| a.call_label(mark_loop),
        drained,
    );
    a.jmp_label(out);
    a.bind_text_label(drained);
    super::mark::complete(a, &super::lane::OLD);
    a.bind_text_label(out);
    super::pace::assist_end(a, l);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_QUANTUM);
    a.bind_text_label(skip);
}

/// In `quantum`: with a live worker the mutator finishes a phase the
/// worker reported scanned (stopping the worker for it). While the worker
/// is still scanning the mutator leaves it alone, unless the phase is
/// falling behind (`unless_behind`): then allocations add bounded quanta
/// of their own (`pay_assist`), so the phase ends before the space does instead of
/// being completed in the next collection's pause. Without a worker, falls through to the mutator quantum.
pub(super) fn quantum_handoff<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let mutator = a.create_text_label();
    let not_done = a.create_text_label();
    let defer_finish = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, mutator);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, not_done);
    // The worker reported done and is going idle, so the lock is free; if
    // it is not (the worker is between its last quantum and its park), try
    // again at the next allocation instead of waiting.
    super::pause::begin(a, l);
    try_lock(a, l);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, not_done);
    // A descheduled helper can hold a claim across many mutator
    // allocations. It needs the collector lock to publish the claim,
    // and the closing pass cannot proceed until it does.
    super::mark_help::if_inflight(a, defer_finish);
    super::page_help::if_inflight(a, defer_finish);
    finish_with_rendezvous(a, l);
    // The reclamation job `finish` opened is the worker's.
    request_work(a);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
    a.ret();
    a.bind_text_label(defer_finish);
    unlock(a, l);
    a.ret();
    let relaxed = a.create_text_label();
    let finish = a.create_text_label();
    let out = a.create_text_label();
    a.bind_text_label(not_done);
    unless_behind(a, relaxed);
    super::pause::begin(a, l);
    lock(a, l);
    super::pace::arm(a);
    super::pace::assist_begin(a, l);
    // The worker had the lock in between.
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, out);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, finish);
    super::old_boundary::paced_step(a, l, super::QUANTUM_OBJECTS, out);
    let cheney = l.cheney;
    super::pace::run(
        a,
        super::RT_BUDGET,
        Some(super::QUANTUM_OBJECTS),
        super::pace::CHUNK,
        |a| a.call_label(cheney),
        finish,
    );
    a.bind_text_label(out);
    super::pace::assist_end(a, l);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_QUANTUM);
    pay_assist(a);
    a.bind_text_label(relaxed);
    a.ret();
    // A pause that finishes the phase is a finish pause.
    a.bind_text_label(finish);
    super::pace::assist_end(a, l);
    super::mark_help::if_inflight(a, defer_finish);
    super::page_help::if_inflight(a, defer_finish);
    finish_with_rendezvous(a, l);
    request_work(a);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
    a.ret();
    a.bind_text_label(mutator);
}

/// A mutator returning from a native wait can finish a phase the worker
/// scanned while it was idle, without making another allocation.
pub(super) fn emit_ready_finish<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    a.bind_text_label(l.finish_ready);
    if l.worker.is_none() {
        a.ret();
        return;
    }
    let done = a.create_text_label();
    let leave = a.create_text_label();
    a.push_reg(R::V0);
    a.push_reg(R::V3);
    load_runtime(a, runtime);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    let saved = [R::V1, R::V2, R::V6, R::V7, R::V8, R::V9, R::V10, R::V11];
    for reg in saved {
        a.push_reg(reg);
    }
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.enter_gate);
    }
    // Unlike an allocation, a return from native code may be the last
    // opportunity to finish. Wait for the worker to release its final
    // scan quantum instead of deferring if its lock is still held.
    let release = a.create_text_label();
    lock(a, l);
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    super::pause::begin(a, l);
    finish_with_rendezvous(a, l);
    request_work(a);
    unlock(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
    a.jmp_label(leave);
    a.bind_text_label(release);
    unlock(a, l);
    a.bind_text_label(leave);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.leave_gate);
    }
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.bind_text_label(done);
    a.pop_reg(R::V3);
    a.pop_reg(R::V0);
    a.ret();
}

/// Keep the field word just read (V0) for `heal`'s CAS (worker builds).
pub(super) fn remember_read<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker_entry().is_some() {
        a.store_ptr(R::V3, d(super::RT_CS_OLD), R::V0);
    }
}

/// `[V2] = V0`. With a worker, a CAS against the word read: an unlocked
/// mutator store that landed in between wins, and the scan moves on to
/// `lost` (that store's own barrier already ran). Preserves V1 and V2.
pub(super) fn heal<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, lost: E::TextLabel) {
    heal_saved(a, l, super::RT_CS_OLD, lost);
}

pub(super) fn heal_saved<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    saved: usize,
    lost: E::TextLabel,
) {
    if l.worker_entry().is_none() {
        a.store_ptr(R::V2, 0, R::V0);
        return;
    }
    a.mov_reg_reg(R::V6, R::V0);
    a.load_ptr(R::V0, R::V3, d(saved));
    a.atomic_compare_exchange(R::V2, R::V6);
    a.load_ptr(R::V7, R::V3, d(saved));
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, lost);
}

/// At the end of `startup` (V3 = runtime): start the worker.
pub(super) fn emit_spawn_call<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    a.call_label(w.hooks.spawn);
    a.store_ptr(R::V3, d(RT_WORKER_ALIVE), R::V0);
    if l.geo.worker_limit == 1 {
        // The primary worker and allocation path can also reclaim pages.
        return;
    }
    let done = a.create_text_label();
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.call_label(w.hooks.spawn_reclaimer);
    a.store_ptr(R::V3, d(super::reclaim::WORKER_ALIVE), R::V0);
    if l.uncommit.is_some() {
        // The primary can already be running. Publish the handoff only
        // on failure, so the timer never has two owners during startup.
        let started = a.create_text_label();
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, started);
        lea_rt(a, R::V1, super::uncommit::USE_PRIMARY);
        a.mov_imm64(R::V0, 1);
        a.atomic_store_release(R::V1, R::V0);
        a.bind_text_label(started);
    }
    if let Some(spawn) = w.hooks.spawn_scanner {
        a.call_label(spawn);
        a.store_ptr(R::V3, d(super::scanner::ALIVE), R::V0);
        if let Some(spawn_extra) = w.hooks.spawn_mark_extra {
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, done);
            a.call_label(spawn_extra);
            a.store_ptr(R::V3, d(super::mark_help::EXTRA_ALIVE), R::V0);
        }
    }
    a.bind_text_label(done);
}

pub(super) fn emit_worker<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    let Some(w) = &l.worker else {
        return;
    };
    // lock: fair ticket lock. V3 = runtime; preserves every register.
    // A waiter polls briefly, then sleeps on `serving`: yielding in a loop
    // starves the next ticket's owner when threads outnumber CPUs.
    let retry = a.create_text_label();
    let wait = a.create_text_label();
    let held = a.create_text_label();
    let sleep = a.create_text_label();
    a.bind_text_label(w.lock);
    for reg in [R::V0, R::V1, R::V2, R::V8, R::V9, R::V10] {
        a.push_reg(reg);
    }
    lea_rt(a, R::V1, RT_LOCK_NEXT);
    a.atomic_load_acquire(R::V0, R::V1);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.add_reg_imm32(R::V2, 1);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::NotEqual, retry);
    // V8 = my ticket.
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    lea_rt(a, R::V10, RT_LOCK_WAITERS);
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(wait);
    a.atomic_load_acquire(R::V9, R::V1);
    a.cmp_reg_reg(R::V9, R::V8);
    a.jcc_label(C::Equal, held);
    a.add_reg_imm32(R::V2, 1);
    a.cmp_reg_imm32(R::V2, SPIN_POLLS);
    a.jcc_label(C::Below, wait);
    // Register as a sleeper, then re-check: `unlock` publishes `serving`
    // before it reads the waiter count, and both sides fence in between.
    a.bind_text_label(sleep);
    add_waiters(a, 1);
    a.atomic_fence();
    a.atomic_load_acquire(R::V9, R::V1);
    let served = a.create_text_label();
    a.cmp_reg_reg(R::V9, R::V8);
    a.jcc_label(C::Equal, served);
    a.call_label(w.hooks.lock_wait);
    add_waiters(a, u64::MAX);
    a.atomic_load_acquire(R::V9, R::V1);
    a.cmp_reg_reg(R::V9, R::V8);
    a.jcc_label(C::NotEqual, sleep);
    a.jmp_label(held);
    a.bind_text_label(served);
    add_waiters(a, u64::MAX);
    a.bind_text_label(held);
    for reg in [R::V10, R::V9, R::V8, R::V2, R::V1, R::V0] {
        a.pop_reg(reg);
    }
    a.ret();

    emit_gc_lock(a, w);

    // try_lock: the lock is free iff next == serving; claim that ticket.
    let busy = a.create_text_label();
    a.bind_text_label(w.try_lock);
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    a.atomic_load_acquire(R::V8, R::V1);
    lea_rt(a, R::V1, RT_LOCK_NEXT);
    a.mov_reg_reg(R::V0, R::V8);
    a.mov_reg_reg(R::V2, R::V8);
    a.add_reg_imm32(R::V2, 1);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V8);
    a.mov_imm64(R::V0, 0);
    a.jcc_label(C::NotEqual, busy);
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(busy);
    a.ret();

    // unlock: only the holder writes `serving`. Preserves every register.
    a.bind_text_label(w.unlock);
    for reg in [R::V0, R::V1, R::V2] {
        a.push_reg(reg);
    }
    a.load_ptr(R::V2, R::V3, d(RT_LOCK_SERVING));
    a.add_reg_imm32(R::V2, 1);
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    a.atomic_store_release(R::V1, R::V2);
    // Pairs with the waiter's fence between its count and its re-check.
    a.atomic_fence();
    let unlocked = a.create_text_label();
    let wake = a.create_text_label();
    lea_rt(a, R::V1, RT_LOCK_WAITERS);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, unlocked);
    // A sleeper with a ticket took it before it counted itself, so whoever
    // reads its count (with acquire) also sees `next` ahead of `serving`. If
    // `next` is not ahead, only collector threads sleep, waiting for a free
    // lock. They sleep for a limited time, and most releases let them.
    a.load_ptr(R::V0, R::V3, d(RT_LOCK_NEXT));
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, wake);
    a.and_reg_imm32(R::V2, POLITE_WAKE_MASK);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, unlocked);
    a.bind_text_label(wake);
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    a.call_label(w.hooks.lock_wake);
    a.bind_text_label(unlocked);
    for reg in [R::V2, R::V1, R::V0] {
        a.pop_reg(reg);
    }
    a.ret();

    if l.pause_samples {
        a.bind_text_label(w.cpu_clock);
        a.plat_read_thread_cpu_ns();
        a.ret();
    }
    // entry: the worker thread's loop. It never returns; the process ends
    // with an exit_group from the mutator (or from a fatal report).
    let top = a.create_text_label();
    let idle = a.create_text_label();
    let scanned = a.create_text_label();
    let relocate = a.create_text_label();
    let release = a.create_text_label();
    a.bind_text_label(w.entry);
    load_runtime(a, runtime);
    a.bind_text_label(top);
    super::worker_cpu::poll(a, l, Sleeper::Primary);
    // Claimed ranges first, without the lock (`page_help.rs`).
    a.call_label(w.page_help_primary);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
    a.call_label(w.gc_lock);
    // The primary scans relocation while the helper can trace the Old queue.
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, relocate);
    // Quanta alternate between the two mark lanes while both have work.
    super::young_lane::worker_turn(a, w, WORKER_QUANTUM, release);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, relocate);
    a.load_ptr(R::V0, R::V3, d(RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, relocate);
    a.mov_imm64(R::V0, WORKER_QUANTUM);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
    // Walk the Young boundary first: mark validation waits for it.
    let walk = a.create_text_label();
    let walked = a.create_text_label();
    super::old_boundary::if_pending(a, walk);
    a.jmp_label(walked);
    a.bind_text_label(walk);
    a.call_label(w.old_boundary);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    a.bind_text_label(walked);
    if w.hooks.spawn_scanner.is_some() {
        super::mark_help::observe_scanner_backlog(a);
    }
    a.call_label(w.mark_loop);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, release);
    super::mark::complete(a, &super::lane::OLD);
    a.bind_text_label(release);
    a.call_label(w.unlock);
    a.jmp_label(top);
    a.bind_text_label(relocate);
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    let ready = a.create_text_label();
    a.jcc_label(C::NotEqual, ready);
    // The phase cannot close while the Old boundary walk reads from-space.
    super::old_boundary::step(a, l, WORKER_QUANTUM, scanned);
    a.mov_imm64(R::V0, WORKER_QUANTUM);
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
    a.call_label(w.wcheney);
    // worker_scanned += quantum - unspent budget.
    a.load_ptr(R::V1, R::V3, d(RT_WORKER_SCANNED));
    a.add_reg_imm32(R::V1, WORKER_QUANTUM as i32);
    a.load_ptr(R::V2, R::V3, d(super::RT_BUDGET));
    a.sub_reg_reg(R::V1, R::V2);
    a.store_ptr(R::V3, d(RT_WORKER_SCANNED), R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, scanned);
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(RT_WORKER_DONE), R::V0);
    a.bind_text_label(scanned);
    a.call_label(w.unlock);
    a.jmp_label(top);
    a.bind_text_label(ready);
    finish_while_blocked(a, l, idle);
    // No phase to scan: reclaim the space the last one evacuated, one
    // bounded step per lock hold, so a pause never waits for more.
    let parked = a.create_text_label();
    a.bind_text_label(idle);
    a.load_ptr(R::V0, R::V3, d(super::RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, parked);
    super::reclaim::set_budget(a, super::reclaim::WORKER_CHUNK);
    a.call_label(l.reclaim_step);
    a.call_label(w.unlock);
    a.jmp_label(top);
    // Nothing to do: read the work sequence under the lock, then sleep
    // until it changes or the park times out (a bump in between makes
    // park return at once).
    a.bind_text_label(parked);
    // Close the Old buffer before parking: nothing fills it meanwhile.
    super::old_lab::close(a, g, super::old_lab::WORKER, l.discard_payload.is_some());
    a.load_ptr(R::V6, R::V3, d(RT_WORK_SEQ));
    a.call_label(w.unlock);
    if l.uncommit.is_some() {
        let park = a.create_text_label();
        if g.worker_limit > 1 {
            lea_rt(a, R::V1, super::uncommit::USE_PRIMARY);
            a.atomic_load_acquire(R::V0, R::V1);
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, park);
        }
        super::uncommit::worker_turn(a, l, top);
        a.bind_text_label(park);
    }
    lea_rt(a, R::V7, RT_WORK_SEQ);
    rest(a, l, Sleeper::Primary, w.hooks.park, w.hooks.doze);
    load_runtime(a, runtime);
    a.jmp_label(top);
    super::old_inbound::emit_helper(a, l);
    super::remset::emit_helper(a, l);
    super::page_help::emit(a, l);
    super::scanner::emit(a, l, w, runtime);
    super::scanner::emit_extra_marker(a, l, w, runtime);
    super::reclaim::emit_worker(a, l, w, runtime);
}

/// The collector threads that sleep when they find nothing to do.
#[derive(Clone, Copy)]
pub(super) enum Sleeper {
    Primary,
    Reclaimer,
    Scanner,
    MarkExtra,
}

pub(super) const SLEEPERS: usize = 4;

/// What a collector thread notes about its sleep.
#[repr(C)]
pub(super) struct Rest {
    /// The work sequence it saw last.
    sequence: u64,
    /// How often in a row it has slept without a new one.
    quiet: u64,
    /// How often it has lingered since it slept.
    lingered: u64,
}

/// While a relocation is open, look for work again (`top`) after a moment
/// instead of sleeping: each page that is scanned brings copies to scan, and a
/// sleep of a millisecond is long compared with a page. Falls through without
/// a relocation, and now and then with one. Clobbers V0 and V1.
pub(super) fn linger<E: PortableAsm>(a: &mut E, sleeper: Sleeper, top: E::TextLabel) {
    let count = d(offset_of!(Runtime, rests)
        + sleeper as usize * size_of::<Rest>()
        + offset_of!(Rest, lingered));
    let sleep = a.create_text_label();
    let wait = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, sleep);
    a.load_ptr(R::V0, R::V3, count);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, count, R::V0);
    a.cmp_reg_imm32(R::V0, LINGERS);
    a.jcc_label(C::AboveOrEqual, sleep);
    a.mov_imm64(R::V1, LINGER_POLLS);
    a.bind_text_label(wait);
    a.load_ptr(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, top);
    a.sub_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, wait);
    a.jmp_label(top);
    a.bind_text_label(sleep);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, count, R::V0);
}

/// Sleep until there may be work: `(V3 = runtime, V7 = address of the work
/// sequence, V6 = its value before the thread looked for work)`. While work
/// keeps coming that is a `park`, which notices more within a millisecond.
/// A program that waits for its user or the network brings none for minutes;
/// waking 1000 times a second would keep the processor from saving power, so
/// after `QUIET_PARKS` in a row the thread dozes. Clobbers the caller-saved
/// registers.
pub(super) fn rest<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    sleeper: Sleeper,
    park: E::TextLabel,
    doze: E::TextLabel,
) {
    if l.pause_samples {
        a.push_reg(R::V6);
        a.push_reg(R::V7);
        super::worker_cpu::sample(a, l, sleeper);
        a.pop_reg(R::V7);
        a.pop_reg(R::V6);
    }
    let entry = offset_of!(Runtime, rests) + sleeper as usize * size_of::<Rest>();
    let sequence = d(entry + offset_of!(Rest, sequence));
    let quiet = d(entry + offset_of!(Rest, quiet));
    let known = a.create_text_label();
    let short = a.create_text_label();
    let rested = a.create_text_label();
    a.load_ptr(R::V0, R::V3, sequence);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::Equal, known);
    a.store_ptr(R::V3, sequence, R::V6);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, quiet, R::V0);
    a.bind_text_label(known);
    a.load_ptr(R::V0, R::V3, quiet);
    a.mov_imm64(R::V1, QUIET_PARKS);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, short);
    a.call_label(doze);
    a.jmp_label(rested);
    a.bind_text_label(short);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, quiet, R::V0);
    a.call_label(park);
    a.bind_text_label(rested);
}

/// The primary holds the collector lock. Claim the registry gate only
/// if free, since a mutator holding it may be waiting for this lock.
/// Pair the pause-request fence with native re-entry's running-word
/// fence. If anyone is still running, abort without waiting for them.
fn finish_while_blocked<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, idle: E::TextLabel) {
    let Some(hooks) = l.mutators else {
        return;
    };
    let o = super::threads::thread_offsets();
    let resume = a.create_text_label();
    let record = a.create_text_label();
    let finish = a.create_text_label();
    // Avoid requesting a pause on the usual path where the main
    // mutator is still doing managed work. Recheck under the gate.
    a.load_ptr(R::V0, R::V3, o.threads + o.running);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, idle);
    lea_rt(a, R::V1, super::RT_GATE_SERVING);
    a.atomic_load_acquire(R::V0, R::V1);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_reg_reg(R::V2, R::V0);
    a.add_reg_imm32(R::V2, 1);
    lea_rt(a, R::V1, super::RT_GATE_NEXT);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::NotEqual, idle);

    a.mov_imm64(R::V0, 1);
    lea_rt(a, R::V1, super::RT_PAUSE_REQUESTED);
    a.atomic_store_release(R::V1, R::V0);
    a.atomic_fence();
    lea_rt(a, R::V1, super::RT_THREADS);
    a.load_ptr(R::V2, R::V3, o.high);
    a.bind_text_label(record);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, finish);
    a.mov_reg_reg(R::V7, R::V1);
    a.add_reg_imm32(R::V7, o.running);
    a.atomic_load_acquire(R::V0, R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, resume);
    a.add_reg_imm32(R::V1, o.record_bytes);
    a.sub_reg_imm32(R::V2, 1);
    a.jmp_label(record);

    a.bind_text_label(finish);
    super::old_lab::close(
        a,
        &l.geo,
        super::old_lab::WORKER,
        l.discard_payload.is_some(),
    );
    a.call_label(l.worker_finish);
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, resume);
    super::copy::bump(a, super::RT_WORKER_FINISHED_PHASES, R::V0);
    a.bind_text_label(resume);
    a.call_label(hooks.start_from_worker);
    a.call_label(hooks.leave_gate);
}

/// gc_lock: the collector threads' acquire. Mutators queue on the fair
/// ticket lock; a collector thread claims a ticket only when none is
/// outstanding (`next == serving`), so a mutator's pause never waits behind
/// a collector thread that is asleep or descheduled with a ticket. A
/// collector thread that finds the lock busy polls, then sleeps on
/// `serving` (woken by `unlock`) and retries; after `GC_POLITE_SLEEPS`
/// sleeps it queues a ticket through `lock`, which bounds its wait when
/// mutators keep the lock busy. V3 = runtime; preserves every register.
fn emit_gc_lock<E: PortableAsm>(a: &mut E, w: &WorkerLabels<E::TextLabel>) {
    let round = a.create_text_label();
    let retry = a.create_text_label();
    let busy = a.create_text_label();
    let woke = a.create_text_label();
    let held = a.create_text_label();
    let queue = a.create_text_label();
    let regs = [R::V0, R::V1, R::V2, R::V8, R::V9, R::V10, R::V11];
    a.bind_text_label(w.gc_lock);
    for reg in regs {
        a.push_reg(reg);
    }
    // V11 = sleeps so far.
    a.mov_imm64(R::V11, 0);
    a.bind_text_label(round);
    // V8 = polls in this round.
    a.mov_imm64(R::V8, 0);
    a.bind_text_label(retry);
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    a.atomic_load_acquire(R::V9, R::V1);
    lea_rt(a, R::V1, RT_LOCK_NEXT);
    a.atomic_load_acquire(R::V0, R::V1);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::NotEqual, busy);
    a.mov_reg_reg(R::V2, R::V0);
    a.add_reg_imm32(R::V2, 1);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Equal, held);
    a.bind_text_label(busy);
    a.add_reg_imm32(R::V8, 1);
    a.cmp_reg_imm32(R::V8, SPIN_POLLS);
    a.jcc_label(C::Below, retry);
    a.cmp_reg_imm32(R::V11, GC_POLITE_SLEEPS);
    a.jcc_label(C::AboveOrEqual, queue);
    a.add_reg_imm32(R::V11, 1);
    // Register as a sleeper, then re-check, as `lock` does.
    lea_rt(a, R::V10, RT_LOCK_WAITERS);
    add_waiters(a, 1);
    a.atomic_fence();
    lea_rt(a, R::V1, RT_LOCK_SERVING);
    a.atomic_load_acquire(R::V9, R::V1);
    lea_rt(a, R::V2, RT_LOCK_NEXT);
    a.atomic_load_acquire(R::V0, R::V2);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Equal, woke);
    a.call_label(w.hooks.lock_wait);
    a.bind_text_label(woke);
    add_waiters(a, u64::MAX);
    a.jmp_label(round);
    a.bind_text_label(queue);
    a.call_label(w.lock);
    a.bind_text_label(held);
    for reg in regs.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// Atomically add `delta` to the lock's waiter count (V10 = its address).
/// Clobbers V0, V2 and V9.
fn add_waiters<E: PortableAsm>(a: &mut E, delta: u64) {
    let retry = a.create_text_label();
    a.atomic_load_acquire(R::V0, R::V10);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V9, R::V0);
    a.mov_imm64(R::V2, delta);
    a.add_reg_reg(R::V2, R::V0);
    a.atomic_compare_exchange(R::V10, R::V2);
    a.cmp_reg_reg(R::V0, R::V9);
    a.jcc_label(C::NotEqual, retry);
}
