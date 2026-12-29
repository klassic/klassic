//! Delayed uncommit of idle free pages (completion plan step 3.2).
//!
//! The heap has two kinds of free space that stay idle for a whole cycle:
//! the Young semispace that is not being allocated from (between two
//! flips), and the Old half that is not in use (between two full
//! collections). Each is a region of `Runtime::uncommit` with a small
//! state machine, guarded by the collector lock:
//!
//! 1. preparing a flip makes the region available again: its released
//!    pages are recommitted first (Windows `VirtualAlloc(MEM_COMMIT)`;
//!    Darwin `MADV_FREE_REUSE`; Linux needs nothing, a discarded page
//!    reads as zero), with an honest out-of-memory exit if the OS refuses,
//!    and the flip makes the space just evacuated the region, `busy`;
//! 2. when that space's relocation phase finishes (`reclaim::open_job`),
//!    the region is `armed`: its pages are garbage the reclamation job is
//!    about to zero;
//! 3. once the job has ended, the reclamation worker stamps the region
//!    with a deadline (`now + --gc-uncommit-delay-ms`): `idle`;
//! 4. after the deadline the worker releases the region's pages in order,
//!    `CHUNK` pages per lock hold (Linux `madvise(MADV_DONTNEED)`, Windows
//!    `VirtualFree(MEM_DECOMMIT)`, Darwin `MADV_FREE_REUSABLE`), never
//!    taking the committed heap below `--gc-min-heap`.
//!
//! A page is released only while the lock is held and the region is idle,
//! and a flip takes the same lock before it hands the region to an
//! allocator, so no allocator can see a page that is being released. The
//! release happens on the reclamation worker, or on the primary worker
//! when the reclaimer is disabled or cannot start. Young recommit runs before
//! requesting the rendezvous. A conservative promotion estimate also
//! prepares Old before any flip that can need its destination.
//! An idle Old half is zero before release (the reclamation job zeroed
//! it, or it was never used). An idle Young semispace may still hold the
//! payload the job left to the next bind (`Runtime::young_dirty`); the
//! release does not clear that record, so the bind zeroes the extent
//! whatever the release call left there. Either way the allocator only
//! ever hands out zeroed memory.
use super::{Labels, RT_HEAP_BASE, RT_PHASE_OPEN, RT_RC_STAGE, Runtime, copy::bump, d, imm};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Pages released per lock hold (1 MiB).
const CHUNK: i32 = 8;
const PAGE_SHIFT: u8 = HEAP_PAGE_BYTES.trailing_zeros() as u8;
const YOUNG: usize = 0;
const OLD: usize = 1;

/// One region: the idle Young semispace or the idle Old half.
#[repr(C)]
pub(super) struct Region {
    /// Heap offset of the region's first page.
    base: u64,
    /// Pages released so far, from `base` upwards.
    done: u64,
    /// Monotonic time from which the pages may be released (0: not idle).
    deadline: u64,
    /// The region's relocation finished; the worker stamps the deadline
    /// once the reclamation job has zeroed it.
    armed: u64,
}

#[repr(C)]
pub(super) struct State {
    /// Monotonic time at which the reclamation worker next takes the
    /// lock to release pages (0: nothing pending). Written under the
    /// collector lock; the worker reads it without the lock as a hint and
    /// rechecks everything under the lock.
    due: u64,
    /// Heap bytes currently committed (`--gc-log`, `committed_bytes`).
    committed: u64,
    uncommitted_pages: u64,
    recommitted_pages: u64,
    young_recommitted_pages: u64,
    old_recommitted_pages: u64,
    failures: u64,
    /// Set (under the lock) when the exit report starts: no page is
    /// released afterwards, so the printed counters agree with each other.
    frozen: u64,
    /// Published only after the optional reclamation thread failed to
    /// start. Zero also covers the time while startup is still trying.
    use_primary: u64,
    regions: [Region; 2],
}

const STATE: usize = offset_of!(Runtime, uncommit);
const DUE: usize = STATE + offset_of!(State, due);
pub(super) const COMMITTED: usize = STATE + offset_of!(State, committed);
pub(super) const UNCOMMITTED_PAGES: usize = STATE + offset_of!(State, uncommitted_pages);
pub(super) const RECOMMITTED_PAGES: usize = STATE + offset_of!(State, recommitted_pages);
pub(super) const YOUNG_RECOMMITTED_PAGES: usize =
    STATE + offset_of!(State, young_recommitted_pages);
pub(super) const OLD_RECOMMITTED_PAGES: usize = STATE + offset_of!(State, old_recommitted_pages);
pub(super) const FAILURES: usize = STATE + offset_of!(State, failures);
const FROZEN: usize = STATE + offset_of!(State, frozen);
pub(super) const USE_PRIMARY: usize = STATE + offset_of!(State, use_primary);

fn region(index: usize, field: usize) -> i32 {
    d(STATE + offset_of!(State, regions) + index * size_of::<Region>() + field)
}
const BASE: usize = offset_of!(Region, base);
const DONE: usize = offset_of!(Region, done);
const DEADLINE: usize = offset_of!(Region, deadline);
const ARMED: usize = offset_of!(Region, armed);

fn pages(g: &super::HeapGeometry, index: usize) -> u64 {
    if index == YOUNG {
        g.half
    } else {
        g.old_half / HEAP_PAGE_BYTES
    }
}

/// At startup: the half of each space that is not allocated from is idle
/// from the start. The whole heap is committed, but for the Old halves where
/// `on_demand.rs` commits them later (never with an uncommit policy).
/// Clobbers V0.
pub(super) fn startup<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, pre_touch: bool) {
    let g = &l.geo;
    if l.timing || g.uncommit.is_some() {
        let end = if super::on_demand::whole_heap_at_once(l, pre_touch) {
            g.heap_bytes
        } else {
            super::on_demand::young_at_start(l, pre_touch)
        };
        super::store_rt_imm(a, COMMITTED, end - HEAP_PAGE_BYTES);
    }
    if g.uncommit.is_none() {
        return;
    }
    for (index, base) in [
        (YOUNG, (g.half + 1) * HEAP_PAGE_BYTES),
        (OLD, g.young_end + g.old_half),
    ] {
        a.mov_imm64(R::V0, base);
        a.store_ptr(R::V3, region(index, BASE), R::V0);
        a.mov_imm64(R::V0, 1);
        a.store_ptr(R::V3, region(index, ARMED), R::V0);
    }
    super::store_rt_imm(a, DUE, 1);
}

/// The registry gate excludes other collectors and new Young page binds.
/// The stopped promotion check refines the conservative estimate here.
pub(super) fn prepare_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    let u = l.uncommit.expect("an uncommit policy has its labels");
    let young_only = a.create_text_label();
    let suspend_old = a.create_text_label();
    super::worker::lock(a, l);
    recommit(a, l, YOUNG, u.recommit_oom.unwrap_or(l.fail));
    suspend_release(a, YOUNG);

    super::stall::unless_full(a, &l.geo, young_only);
    // Old commit failure is fatal only if the stopped check really needs
    // Full. Preserve DONE on failure so a later flip can retry.
    recommit(a, l, OLD, suspend_old);
    a.bind_text_label(suspend_old);
    suspend_release(a, OLD);
    a.bind_text_label(young_only);
    super::worker::unlock(a, l);
}

/// Publish the new idle region while every mutator is stopped.
pub(super) fn at_young_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    a.load_ptr(R::V0, R::V3, d(super::RT_SPACE_BASE));
    a.add_reg_imm32(R::V0, 1);
    a.shl_reg_imm8(R::V0, PAGE_SHIFT);
    a.store_ptr(R::V3, region(YOUNG, BASE), R::V0);
    suspend_release(a, YOUNG);
}

/// In a full flip, after `RT_OLD_FROM` is set and before `RT_OLD_BASE`
/// moves: the same for the Old halves. Leaves `RT_OLD_FROM` in V1.
pub(super) fn at_old_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    let u = l.uncommit.expect("an uncommit policy has its labels");
    a.load_ptr(R::V0, R::V3, region(OLD, DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, u.recommit_oom.unwrap_or(l.fail));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_FROM));
    a.store_ptr(R::V3, region(OLD, BASE), R::V1);
    suspend_release(a, OLD);
}

/// With the collector lock held (exit report): release no further pages.
/// Clobbers V0, V1.
pub(super) fn freeze<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(FROZEN), R::V0);
    lea(a, R::V1, DUE);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
}

fn recommit<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    index: usize,
    failed: E::TextLabel,
) {
    let committed = a.create_text_label();
    a.load_ptr(R::V1, R::V3, region(index, DONE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, committed);
    let u = l.uncommit.expect("an uncommit policy has its labels");
    if let Some(recommit) = u.recommit {
        a.load_ptr(R::V7, R::V3, region(index, BASE));
        a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.call_label(recommit);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, failed);
        a.load_ptr(R::V1, R::V3, region(index, DONE));
    }
    let generation_pages = if index == YOUNG {
        YOUNG_RECOMMITTED_PAGES
    } else {
        OLD_RECOMMITTED_PAGES
    };
    for field in [RECOMMITTED_PAGES, generation_pages] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.add_reg_reg(R::V0, R::V1);
        a.store_ptr(R::V3, d(field), R::V0);
    }
    a.shl_reg_imm8(R::V1, PAGE_SHIFT);
    a.load_ptr(R::V0, R::V3, d(COMMITTED));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr(R::V3, d(COMMITTED), R::V0);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, region(index, DONE), R::V0);
    a.bind_text_label(committed);
}

fn suspend_release<E: PortableAsm>(a: &mut E, index: usize) {
    a.mov_imm64(R::V0, 0);
    for field in [DEADLINE, ARMED] {
        a.store_ptr(R::V3, region(index, field), R::V0);
    }
}

/// In `reclaim::open_job` (lock held): a relocation phase finished, so
/// every region that is not already idle is armed. Clobbers V0, V1.
pub(super) fn arm<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    for index in [YOUNG, OLD] {
        let idle = a.create_text_label();
        a.load_ptr(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, idle);
        a.mov_imm64(R::V0, 1);
        a.store_ptr(R::V3, region(index, ARMED), R::V0);
        a.bind_text_label(idle);
    }
    lea(a, R::V1, DUE);
    a.mov_imm64(R::V0, 1);
    a.atomic_store_release(R::V1, R::V0);
}

fn lea<E: PortableAsm>(a: &mut E, dst: R, offset: usize) {
    a.mov_reg_reg(dst, R::V3);
    a.add_reg_imm32(dst, d(offset));
}

/// `uncommit_step` (reclamation worker, lock not held): V0 = 1 when it
/// released pages (call again without parking), else 0. Clobbers the
/// caller-saved registers.
pub(super) fn emit_step<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let (Some(policy), Some(w), Some(u)) = (l.geo.uncommit, &l.worker, l.uncommit) else {
        return;
    };
    let leaf = u.leaf;
    let idle = a.create_text_label();
    let unlock = a.create_text_label();
    let released = a.create_text_label();
    let reschedule = a.create_text_label();
    let kept = a.create_text_label();
    a.bind_text_label(u.step);
    lea(a, R::V7, DUE);
    a.atomic_load_acquire(R::V0, R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.push_reg(R::V0);
    a.plat_read_monotonic_ns();
    a.pop_reg(R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, idle);
    // An open phase or a running reclamation (or mark scan) job is a
    // cheap hint to wait; both are rechecked under the lock.
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE] {
        lea(a, R::V7, flag);
        a.atomic_load_acquire(R::V1, R::V7);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::NotEqual, idle);
    }
    // The lock preserves every register: V0 is still the time.
    a.call_label(w.gc_lock);
    a.mov_reg_reg(R::V9, R::V0);
    // Nothing is released once the exit report has frozen the counters.
    a.load_ptr(R::V0, R::V3, d(FROZEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, unlock);
    // Nothing is released while a phase is open or the reclamation job
    // (which may still be zeroing a region) runs; `due` stays set.
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, unlock);
    }
    for index in [YOUNG, OLD] {
        let unarmed = a.create_text_label();
        a.load_ptr(R::V0, R::V3, region(index, ARMED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, unarmed);
        a.mov_reg_reg(R::V0, R::V9);
        a.mov_imm64(R::V1, policy.delay_ns.max(1));
        a.add_reg_reg(R::V0, R::V1);
        a.store_ptr(R::V3, region(index, DEADLINE), R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr(R::V3, region(index, ARMED), R::V0);
        a.bind_text_label(unarmed);
    }
    for index in [YOUNG, OLD] {
        let next = a.create_text_label();
        let fits = a.create_text_label();
        let within = a.create_text_label();
        let failed = a.create_text_label();
        a.load_ptr(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, next);
        a.cmp_reg_reg(R::V9, R::V0);
        a.jcc_label(C::Below, next);
        // V1 = min(CHUNK, pages left, pages above the min heap).
        a.mov_imm64(R::V1, pages(&l.geo, index));
        a.load_ptr(R::V0, R::V3, region(index, DONE));
        a.sub_reg_reg(R::V1, R::V0);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, next);
        a.cmp_reg_imm32(R::V1, CHUNK);
        a.jcc_label(C::Below, fits);
        a.mov_imm64(R::V1, CHUNK as u64);
        a.bind_text_label(fits);
        a.load_ptr(R::V2, R::V3, d(COMMITTED));
        a.mov_imm64(R::V0, policy.min_heap);
        a.cmp_reg_reg(R::V0, R::V2);
        a.jcc_label(C::AboveOrEqual, next);
        a.sub_reg_reg(R::V2, R::V0);
        a.shr_reg_imm8(R::V2, PAGE_SHIFT);
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, next);
        a.cmp_reg_reg(R::V2, R::V1);
        a.jcc_label(C::AboveOrEqual, within);
        a.mov_reg_reg(R::V1, R::V2);
        a.bind_text_label(within);
        // V7 = heap base + region base + done pages.
        a.load_ptr(R::V7, R::V3, region(index, DONE));
        a.shl_reg_imm8(R::V7, PAGE_SHIFT);
        a.load_ptr(R::V0, R::V3, region(index, BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.load_ptr(R::V0, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.push_reg(R::V1);
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.call_label(leaf);
        a.pop_reg(R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, failed);
        for field in [region(index, DONE), d(UNCOMMITTED_PAGES)] {
            a.load_ptr(R::V0, R::V3, field);
            a.add_reg_reg(R::V0, R::V1);
            a.store_ptr(R::V3, field, R::V0);
        }
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.load_ptr(R::V0, R::V3, d(COMMITTED));
        a.sub_reg_reg(R::V0, R::V1);
        a.store_ptr(R::V3, d(COMMITTED), R::V0);
        a.jmp_label(released);
        // The OS kept the pages: stop until the region is idle again.
        a.bind_text_label(failed);
        bump(a, FAILURES, R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr(R::V3, region(index, DEADLINE), R::V0);
        a.jmp_label(kept);
        a.bind_text_label(next);
    }
    a.bind_text_label(kept);
    a.mov_imm64(R::V10, 0);
    a.jmp_label(reschedule);
    a.bind_text_label(released);
    a.mov_imm64(R::V10, 1);
    // due = the earliest deadline of a region with pages left, or 0 when
    // none has any (or the min heap allows no further release).
    a.bind_text_label(reschedule);
    let store = a.create_text_label();
    a.mov_imm64(R::V2, 0);
    a.load_ptr(R::V0, R::V3, d(COMMITTED));
    a.mov_imm64(R::V1, policy.min_heap + HEAP_PAGE_BYTES);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, store);
    for index in [YOUNG, OLD] {
        let skip = a.create_text_label();
        a.load_ptr(R::V0, R::V3, region(index, DONE));
        a.cmp_reg_imm32(R::V0, imm(pages(&l.geo, index)));
        a.jcc_label(C::AboveOrEqual, skip);
        a.load_ptr(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, skip);
        let take = a.create_text_label();
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, take);
        a.cmp_reg_reg(R::V0, R::V2);
        a.jcc_label(C::AboveOrEqual, skip);
        a.bind_text_label(take);
        a.mov_reg_reg(R::V2, R::V0);
        a.bind_text_label(skip);
    }
    a.bind_text_label(store);
    lea(a, R::V1, DUE);
    a.atomic_store_release(R::V1, R::V2);
    a.call_label(w.unlock);
    a.mov_reg_reg(R::V0, R::V10);
    a.ret();
    a.bind_text_label(unlock);
    a.call_label(w.unlock);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// In the responsible worker's idle path, before it parks (V3 = runtime):
/// one bounded uncommit step; when it released pages, loop to `top`
/// instead of parking. Preserves V6 (the work sequence the park compares).
pub(super) fn worker_turn<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, top: E::TextLabel) {
    let (Some(_), Some(u)) = (l.geo.uncommit, l.uncommit) else {
        return;
    };
    a.push_reg(R::V6);
    a.call_label(u.step);
    a.pop_reg(R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
}
