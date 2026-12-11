//! Delayed uncommit of idle free pages (completion plan step 3.2).
//!
//! The heap has two kinds of free space that stay idle for a whole cycle:
//! the Young semispace that is not being allocated from (between two
//! flips), and the Old half that is not in use (between two full
//! collections). Each is a region of `Runtime::uncommit` with a small
//! state machine, guarded by the collector lock:
//!
//! 1. a flip makes the region the allocation space again: its released
//!    pages are recommitted first (Windows `VirtualAlloc(MEM_COMMIT)`;
//!    Darwin `MADV_FREE_REUSE`; Linux needs nothing, a discarded page
//!    reads as zero), with an honest out-of-memory exit if the OS refuses,
//!    and the space just evacuated becomes the region, `busy`;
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
//! work happens on the reclamation worker; no step needs a stop-the-world.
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
    /// Of `recommitted_pages`, those recommitted by `prepare` before a
    /// flip's stop rather than inside it.
    prepared_pages: u64,
    failures: u64,
    regions: [Region; 2],
}

const STATE: usize = offset_of!(Runtime, uncommit);
const DUE: usize = STATE + offset_of!(State, due);
pub(super) const COMMITTED: usize = STATE + offset_of!(State, committed);
pub(super) const UNCOMMITTED_PAGES: usize = STATE + offset_of!(State, uncommitted_pages);
pub(super) const RECOMMITTED_PAGES: usize = STATE + offset_of!(State, recommitted_pages);
pub(super) const PREPARED_PAGES: usize = STATE + offset_of!(State, prepared_pages);
pub(super) const FAILURES: usize = STATE + offset_of!(State, failures);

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

/// At startup: the whole heap is committed, and the half of each space
/// that is not allocated from is idle from the start. Clobbers V0.
pub(super) fn startup<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    if l.timing || g.uncommit.is_some() {
        super::store_rt_imm(a, COMMITTED, g.heap_bytes - HEAP_PAGE_BYTES);
    }
    if g.uncommit.is_none() {
        return;
    }
    for (index, base) in [
        (YOUNG, (g.half + 1) * HEAP_PAGE_BYTES),
        (OLD, g.young_end + g.old_half),
    ] {
        a.mov_imm64(R::V0, base);
        a.store_ptr_disp32(R::V3, region(index, BASE), R::V0);
        a.mov_imm64(R::V0, 1);
        a.store_ptr_disp32(R::V3, region(index, ARMED), R::V0);
    }
    super::store_rt_imm(a, DUE, 1);
}

/// In the Young flip, before `RT_SPACE_BASE` changes (lock held, every
/// mutator stopped): recommit the semispace about to become to-space and
/// make the current one the idle region. Clobbers the caller-saved
/// registers.
pub(super) fn at_young_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    flip(a, l, YOUNG, |a| {
        a.load_ptr_disp32(R::V0, R::V3, d(super::RT_SPACE_BASE));
        a.add_reg_imm32(R::V0, 1);
        a.shl_reg_imm8(R::V0, PAGE_SHIFT);
    });
}

/// In a full flip, after `RT_OLD_FROM` is set and before `RT_OLD_BASE`
/// moves: the same for the Old halves. Leaves `RT_OLD_FROM` in V1.
pub(super) fn at_old_flip<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    flip(a, l, OLD, |a| {
        a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_FROM));
    });
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM));
}

fn flip<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    index: usize,
    idle_base: impl FnOnce(&mut E),
) {
    if l.geo.uncommit.is_none() {
        return;
    }
    recommit(a, l, index);
    idle_base(a);
    a.store_ptr_disp32(R::V3, region(index, BASE), R::V0);
    a.mov_imm64(R::V0, 0);
    for field in [DONE, DEADLINE, ARMED] {
        a.store_ptr_disp32(R::V3, region(index, field), R::V0);
    }
}

/// Recommit the released pages of region `index` (lock held) and account
/// them; V1 = the pages recommitted. Clobbers the caller-saved registers.
fn recommit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, index: usize) {
    let committed = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, region(index, DONE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, committed);
    let u = l.uncommit.expect("an uncommit policy has its labels");
    if let (Some(recommit), Some(exit)) = (u.recommit, u.recommit_oom) {
        a.load_ptr_disp32(R::V7, R::V3, region(index, BASE));
        a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.call_label(recommit);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, exit);
        a.load_ptr_disp32(R::V1, R::V3, region(index, DONE));
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RECOMMITTED_PAGES));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(RECOMMITTED_PAGES), R::V0);
    a.shl_reg_imm8(R::V1, PAGE_SHIFT);
    a.load_ptr_disp32(R::V0, R::V3, d(COMMITTED));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(COMMITTED), R::V0);
    a.shr_reg_imm8(R::V1, PAGE_SHIFT);
    a.bind_text_label(committed);
}

/// Step 8b hole 4.3. Before a flip's stop (collector lock held, no phase
/// open, mutators running): recommit the idle Young semispace, which the
/// flip makes the allocation space, and, if `old` (a full flip is
/// predicted), the idle Old half. The region keeps its base but is no
/// longer idle (no deadline, not armed), so the worker releases nothing
/// until the flip, which then finds no released page and makes no call.
/// A flip that does not follow (another thread flipped first) only
/// leaves the region committed until its own flip resets it. Clobbers
/// the caller-saved registers.
pub(super) fn prepare<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, index: usize) {
    if l.geo.uncommit.is_none() {
        return;
    }
    recommit(a, l, index);
    a.load_ptr_disp32(R::V0, R::V3, d(PREPARED_PAGES));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(PREPARED_PAGES), R::V0);
    a.mov_imm64(R::V0, 0);
    for field in [DONE, DEADLINE, ARMED] {
        a.store_ptr_disp32(R::V3, region(index, field), R::V0);
    }
}

/// Region indices for `prepare`.
pub(super) const PREPARE_YOUNG: usize = YOUNG;
pub(super) const PREPARE_OLD: usize = OLD;

/// In `reclaim::open_job` (lock held): a relocation phase finished, so
/// every region that is not already idle is armed. Clobbers V0, V1.
pub(super) fn arm<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.geo.uncommit.is_none() {
        return;
    }
    for index in [YOUNG, OLD] {
        let idle = a.create_text_label();
        if index == OLD {
            // A half that pins keep dirty is not released (`pins.rs`).
            super::pins::if_dirty(a, idle);
        }
        a.load_ptr_disp32(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, idle);
        a.mov_imm64(R::V0, 1);
        a.store_ptr_disp32(R::V3, region(index, ARMED), R::V0);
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
    // The lock preserves every register: V0 is still the time.
    a.call_label(w.gc_lock);
    a.mov_reg_reg(R::V9, R::V0);
    // No region is stamped idle while the reclamation job (which may
    // still be zeroing an armed region) runs: it stays armed. The idle
    // Young semispace is also left unstamped while a phase is open. The
    // idle Old half is not: only a full flip touches it, and that flip
    // takes this lock and resets the region, so an armed Old half is
    // idle whatever Young or Old-only phase is open. A program whose last
    // phase is still open when it stops allocating (the finish waits for
    // the mutator's next allocation), as a slow worker leaves it, still
    // returns that half. A region that already has a deadline is idle
    // whatever phase or job is under way -- an open phase evacuates the
    // space the last flip made the region, which a flip leaves
    // unstamped, and a job zeroes only an armed region -- so its release
    // goes on.
    let stamped = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, stamped);
    for index in [OLD, YOUNG] {
        let unarmed = a.create_text_label();
        if index == YOUNG {
            a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, unarmed);
        }
        a.load_ptr_disp32(R::V0, R::V3, region(index, ARMED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, unarmed);
        a.mov_reg_reg(R::V0, R::V9);
        a.mov_imm64(R::V1, policy.delay_ns.max(1));
        a.add_reg_reg(R::V0, R::V1);
        a.store_ptr_disp32(R::V3, region(index, DEADLINE), R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V3, region(index, ARMED), R::V0);
        a.bind_text_label(unarmed);
    }
    a.bind_text_label(stamped);
    for index in [YOUNG, OLD] {
        let next = a.create_text_label();
        let fits = a.create_text_label();
        let within = a.create_text_label();
        let failed = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, next);
        a.cmp_reg_reg(R::V9, R::V0);
        a.jcc_label(C::Below, next);
        // V1 = min(CHUNK, pages left, pages above the min heap).
        a.mov_imm64(R::V1, pages(&l.geo, index));
        a.load_ptr_disp32(R::V0, R::V3, region(index, DONE));
        a.sub_reg_reg(R::V1, R::V0);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, next);
        a.cmp_reg_imm32(R::V1, CHUNK);
        a.jcc_label(C::Below, fits);
        a.mov_imm64(R::V1, CHUNK as u64);
        a.bind_text_label(fits);
        a.load_ptr_disp32(R::V2, R::V3, d(COMMITTED));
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
        a.load_ptr_disp32(R::V7, R::V3, region(index, DONE));
        a.shl_reg_imm8(R::V7, PAGE_SHIFT);
        a.load_ptr_disp32(R::V0, R::V3, region(index, BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V0);
        a.push_reg(R::V1);
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.call_label(leaf);
        a.pop_reg(R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, failed);
        for field in [region(index, DONE), d(UNCOMMITTED_PAGES)] {
            a.load_ptr_disp32(R::V0, R::V3, field);
            a.add_reg_reg(R::V0, R::V1);
            a.store_ptr_disp32(R::V3, field, R::V0);
        }
        a.shl_reg_imm8(R::V1, PAGE_SHIFT);
        a.load_ptr_disp32(R::V0, R::V3, d(COMMITTED));
        a.sub_reg_reg(R::V0, R::V1);
        a.store_ptr_disp32(R::V3, d(COMMITTED), R::V0);
        a.jmp_label(released);
        // The OS kept the pages: stop until the region is idle again.
        a.bind_text_label(failed);
        bump(a, FAILURES, R::V0);
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V3, region(index, DEADLINE), R::V0);
        a.jmp_label(kept);
        a.bind_text_label(next);
    }
    a.bind_text_label(kept);
    a.mov_imm64(R::V10, 0);
    a.jmp_label(reschedule);
    a.bind_text_label(released);
    a.mov_imm64(R::V10, 1);
    // due = the earliest deadline of a region with pages left (1 for an
    // armed region not yet stamped), or 0 when none has any (or the min
    // heap allows no further release).
    a.bind_text_label(reschedule);
    let store = a.create_text_label();
    a.mov_imm64(R::V2, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(COMMITTED));
    a.mov_imm64(R::V1, policy.min_heap + HEAP_PAGE_BYTES);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, store);
    for index in [YOUNG, OLD] {
        let skip = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, region(index, DONE));
        a.cmp_reg_imm32(R::V0, imm(pages(&l.geo, index)));
        a.jcc_label(C::AboveOrEqual, skip);
        let take = a.create_text_label();
        let dated = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, region(index, DEADLINE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, dated);
        // Armed but not yet stamped: the reclamation job or a phase was
        // still open. Keep the worker coming back (due 1) until it can
        // stamp the deadline; dropping `due` here would leave the region
        // committed until the next phase re-arms it.
        a.load_ptr_disp32(R::V0, R::V3, region(index, ARMED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, skip);
        a.mov_imm64(R::V0, 1);
        a.bind_text_label(dated);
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
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// In the reclamation worker's idle path, before it parks (V3 = runtime):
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
