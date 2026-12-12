//! M-G2 stop-the-world Young evacuation for `--gc=generational`.
//!
//! Every managed reference of the M-G1 subset lives in a RootCell (heap
//! strings carry no references), so a collection is: flip semispaces, copy
//! each object a cell references through the ordinary allocate/publish path,
//! STORE the new reference through the root journal, then recycle the
//! evacuated pages and their metadata for the next flip. Shared referents are
//! copied once: the dead source header is turned into a forwarding record.
use super::{
    CELLS_PER_PAGE, HeapGeometry, Labels, REQUEST_VALUE, ROOT_STORE, RT_ALLOC_ROOT, RT_COLLECTIONS,
    RT_FROM_BASE, RT_FROM_END, RT_FROM_MARKS, RT_MARKS, RT_NEXT_PAGE, RT_REQUEST, RT_SPACE_BASE,
    RT_SPACE_END, d, imm, lea_rt, root_step,
};
use crate::gc_abi::{AllocationRequest, MarkArena, MarkRecord};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Bytes of one semispace's mark-record arena.
pub(super) fn arena_bytes(g: &HeapGeometry) -> u64 {
    g.half * CELLS_PER_PAGE * size_of::<MarkRecord>() as u64
}

/// `dst = mark arena of the semispace starting at page `base``.
pub(super) fn arena<E: PortableAsm>(a: &mut E, g: &HeapGeometry, dst: R, base: R) {
    let first = a.create_text_label();
    lea_rt(a, dst, g.layout.marks as usize);
    a.test_reg_reg(base, base);
    a.jcc_label(C::Equal, first);
    a.add_reg_imm32(dst, imm(arena_bytes(g)));
    a.bind_text_label(first);
}

pub(super) fn emit_collect<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, stress: bool) {
    let g = &l.geo;
    emit_phase(a, l);
    let elements = d(RT_REQUEST + offset_of!(AllocationRequest, elements));
    let descriptor = d(RT_REQUEST + offset_of!(AllocationRequest, descriptor));

    // zero: V7 = exclusive range, V1 = qwords. The caller owns this range
    // through the collector lock or a Young payload lease.
    a.bind_text_label(l.zero);
    a.zero_qwords();
    a.ret();

    // collect: V3 = runtime. Clobbers the caller-saved registers; the
    // interrupted allocation's size and element count are restored.
    a.bind_text_label(l.collect);
    // The interrupted allocation's request is saved before anything copies:
    // `forward` copies through alloc_raw, which overwrites the size, the
    // shape tag and the request descriptor.
    super::threads::ALLOC_SIZE.load(a, R::V0);
    a.push_reg(R::V0);
    a.load_ptr_disp32(R::V0, R::V3, elements);
    a.push_reg(R::V0);
    super::threads::ALLOC_TAG.load(a, R::V0);
    a.push_reg(R::V0);
    a.load_ptr_disp32(R::V0, R::V3, descriptor);
    a.push_reg(R::V0);
    // Work the previous cycle left is done before the pause, as a stall.
    trim_for_promotion_reserve(a, l);
    let stall = if stress {
        super::stall::Cause::StressFlip
    } else {
        super::stall::Cause::YoungExhausted
    };
    if l.worker.is_some() {
        super::director::exhausted(a, &l.geo);
    }
    let resume = a.create_text_label();
    let stalled = a.create_text_label();
    a.bind_text_label(stalled);
    super::stall::emit(a, l, stall);
    trim_for_promotion_reserve(a, l);
    if l.worker.is_some() {
        // Mark the granules this flip moves while the mutators still run.
        for reg in [R::V6, R::V7, R::V8, R::V9] {
            a.push_reg(reg);
        }
        super::worker::lock(a, l);
        super::root_window::prepare(a, l);
        super::worker::unlock(a, l);
        for reg in [R::V9, R::V8, R::V7, R::V6] {
            a.pop_reg(reg);
        }
    }
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    a.call_label(l.flush_remembered);
    // Stop the worker for the whole pause.
    super::worker::lock(a, l);
    a.call_label(l.flush_satb_locked);
    // The stall completed the previous phase and its reclamation; the worker
    // cannot have opened new work since. These are the fallback for a
    // collection that reaches here some other way.
    a.call_label(l.finish);
    a.call_label(l.reclaim_all);
    // Every SATB buffer is published: the mark-end check returns to
    // concurrent marking if they gave the Young lane work, else the
    // lane's cut is decided here.
    let flip = a.create_text_label();
    super::young_lane::mark_end_check(a, l, resume);
    a.jmp_label(flip);
    a.bind_text_label(resume);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_RELOCATE);
    a.jmp_label(stalled);
    a.bind_text_label(flip);
    super::young_lane::at_flip(a, l);
    clear_scratch(a, l);
    // The mutators' allocation pages belong to the space being evacuated.
    super::threads::close_all_tlabs(a, l);
    close_young_footprint(a, l);
    // The idle semispace becomes to-space: recommit what was released.
    super::uncommit::at_young_flip(a, l);

    // Flip: remember from-space, allocate from the other half. Pages
    // [space_base, next_page) were bound by the TLAB, [copy_low,
    // space_end) by the worker.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.store_ptr_disp32(R::V3, d(RT_FROM_BASE), R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_NEXT_PAGE));
    a.store_ptr_disp32(R::V3, d(RT_FROM_END), R::V1);
    super::copy::load_copy_low(a, R::V1);
    a.store_ptr_disp32(R::V3, d(super::RT_FROM_COPY_LOW), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_MARKS + offset_of!(MarkArena, used)));
    a.store_ptr_disp32(R::V3, d(RT_FROM_MARKS), R::V1);
    a.mov_imm64(R::V1, g.half);
    a.sub_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_SPACE_BASE), R::V1);
    a.store_ptr_disp32(R::V3, d(RT_NEXT_PAGE), R::V1);
    arena(a, g, R::V2, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_MARKS + offset_of!(MarkArena, records)), R::V2);
    a.add_reg_imm32(R::V1, imm(g.half));
    a.store_ptr_disp32(R::V3, d(RT_SPACE_END), R::V1);
    // bounds = next_page | copy_low << 32.
    a.shl_reg_imm8(R::V1, 32);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SPACE_BASE));
    a.or_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(super::RT_BOUNDS), R::V1);
    super::young_cap::at_flip(a, g);
    if l.worker.is_some() {
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V3, d(super::RT_W_PAGE), R::V0);
        a.store_ptr_disp32(R::V3, d(super::copy::HELPER_PAGE), R::V0);
        for i in 0..super::scanner::MAX {
            a.store_ptr_disp32(R::V3, d(super::copy::scanner_page(i)), R::V0);
        }
        // So are their Old buffers: a chunk left open would lie below
        // this phase's Old scan frontier (`old_lab.rs`).
        for lab in super::old_lab::LABS {
            super::old_lab::close(a, g, lab, l.discard_payload.is_some());
        }
    }
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_MARKS + offset_of!(MarkArena, used)), R::V0);
    super::mark_bits::reuse_young_half(a, g);
    if l.worker.is_some() {
        super::mark::adopt_cut(a, &super::lane::OLD);
    }
    // Flip Old too if it cannot absorb what this flip may promote: the
    // marked bytes of a valid Young cut, else the footprint of every
    // occupied source block in Young. Closing pages accounts their used
    // bytes, so page-tail slack need not be reserved for promotion.
    let young_only = a.create_text_label();
    let decided = a.create_text_label();
    // A large allocation that did not fit Old asks for one outright.
    let forced = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FORCE_FULL));
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_FORCE_FULL), R::V0);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, forced);
    // The flip that wraps the remembered stamps' low 32 bits empties both
    // sets instead (`epoch_wrap.rs`).
    super::epoch_wrap::remset_full_due(a, forced);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_YOUNG_FROM_BYTES));
    a.mov_reg_reg(R::V7, R::V2);
    super::young_lane::bound_by_live(a, R::V2, R::V6);
    a.add_reg_reg(R::V2, R::V0);
    // Promotions are reserved against the accounted capacity; the
    // relocation reserve beyond it is left to evacuation copies.
    let over = a.create_text_label();
    a.cmp_reg_imm32(R::V2, imm(g.old_capacity));
    a.jcc_label(C::AboveOrEqual, over);
    a.add_reg_reg(R::V7, R::V0);
    a.cmp_reg_imm32(R::V7, imm(g.old_capacity));
    a.jcc_label(C::Below, young_only);
    super::copy::bump(a, super::young_lane::FULL_AVERTED, R::V0);
    a.jmp_label(young_only);
    a.bind_text_label(over);
    // A dead Old run can take the promotions the frontier cannot: open
    // its window now, so the phase is certain to have it. A page of its
    // room is left for a copy that does not fit its tail.
    if l.worker.is_some() && l.discard_payload.is_none() {
        a.push_reg(R::V1);
        a.push_reg(R::V2);
        super::old_window::room(a, l);
        a.pop_reg(R::V2);
        a.pop_reg(R::V1);
        a.sub_reg_imm32(R::V0, crate::gc_abi::HEAP_PAGE_BYTES as i32);
        a.jcc_label(C::LessEqual, forced);
        a.sub_reg_reg(R::V2, R::V0);
        a.cmp_reg_imm32(R::V2, imm(g.old_capacity));
        a.jcc_label(C::AboveOrEqual, forced);
        a.push_reg(R::V1);
        super::old_window::open(a, l, true);
        a.pop_reg(R::V1);
        super::copy::bump(a, super::old_window::AVERTED, R::V0);
        a.jmp_label(young_only);
    }
    a.bind_text_label(forced);
    if l.worker.is_some() {
        // A full flip can recycle Old addresses as well. Finish or
        // abandon the marker before changing the Old mapping.
        super::mark::drain(a, g, &super::lane::OLD, true);
        a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_BASE));
    }
    super::pins::before_full_flip(a, l);
    super::reclaim::reset_old_candidate(a, true);
    super::store_rt_imm(a, super::sparse_old::FREE, 0);
    // The sparse list names pages of the half this flip leaves. Forget it
    // unless reclamation still indexes it: the page walk treats a listed
    // page as owned by the list (`sparse_old::listed_page`).
    let retiring = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, retiring);
    a.store_ptr_disp32(R::V3, d(super::sparse_old::LEN), R::V0);
    a.bind_text_label(retiring);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(super::RT_FULL), R::V0);
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_FROM), R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_FROM_END), R::V0);
    super::uncommit::at_old_flip(a, l);
    let second = a.create_text_label();
    let flipped = a.create_text_label();
    a.cmp_reg_imm32(R::V1, imm(g.young_end));
    a.jcc_label(C::Equal, second);
    a.mov_imm64(R::V1, g.young_end);
    a.jmp_label(flipped);
    a.bind_text_label(second);
    a.mov_imm64(R::V1, g.young_end + g.old_half);
    a.bind_text_label(flipped);
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_BASE), R::V1);
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_TOP), R::V1);
    super::mark_bits::reuse_old_half(a, g);
    if l.worker.is_some() {
        super::mark::reset_old_trigger(a, g);
    }
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 1);
    clear_survived(a);
    // Old holders move, invalidating both remembered sets. Cheney
    // registers surviving Old-to-Young edges at their new slot addresses.
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_REMSET_LEN), R::V0);
    a.store_ptr_disp32(R::V3, d(super::RT_REMSET_PREV_LEN), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(super::RT_FULL_COLLECTIONS), R::V0);
    a.jmp_label(decided);
    a.bind_text_label(young_only);
    super::admission::survived(a, g);
    choose_promotion_age(a, g);
    if l.worker.is_some() {
        super::mark::after_young_flip(a, g, &super::lane::OLD);
    }
    // G07: the current remembered set becomes the previous one.
    super::remset::emit_flip(a, g);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_FULL), R::V0);
    a.bind_text_label(decided);
    // Every mutator published its buffered slots before either set changed.
    super::copy::bump(a, super::RT_REMSET_EPOCH, R::V0);
    super::weak::begin_relocation(a);
    super::fields::publish_field_color(a, g);
    // From-space ranges: exactly the objects this collection moves.
    let full_range = a.create_text_label();
    let ranges = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    a.add_reg_imm32(R::V0, 1);
    a.shl_reg_imm8(R::V0, 17);
    a.store_ptr_disp32(R::V3, d(super::RT_RY_LO), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FROM_BASE));
    a.add_reg_imm32(R::V0, imm(g.half + 1));
    a.shl_reg_imm8(R::V0, 17);
    a.store_ptr_disp32(R::V3, d(super::RT_RY_HI), R::V0);
    a.mov_imm64(R::V0, 0);
    a.mov_imm64(R::V1, 0);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, ranges);
    a.bind_text_label(full_range);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_FROM));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.bind_text_label(ranges);
    a.store_ptr_disp32(R::V3, d(super::RT_RO_LO), R::V0);
    a.store_ptr_disp32(R::V3, d(super::RT_RO_HI), R::V1);
    // Objects promoted from here on are scanned by the Cheney pass.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_SCAN), R::V0);
    super::sparse_old::open(a, l, true);
    // Stale remembered batches must not read slots of holders moved here.
    super::remset_lease::note_old_moves(a, g, true);
    // The lanes were validated or abandoned above, the remembered-set
    // epoch advanced and a sparse move is decided: every input of the bad
    // masks is final.
    super::masks::publish(a);
    start_relocation(a, l);
    if l.worker.is_some() {
        super::store_rt_imm(a, super::mark_help::PAUSED, 0);
    }

    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_COLLECTIONS), R::V0);
    a.pop_reg(R::V0);
    a.store_ptr_disp32(R::V3, descriptor, R::V0);
    a.pop_reg(R::V0);
    super::threads::ALLOC_TAG.store(a, R::V0);
    a.pop_reg(R::V0);
    a.store_ptr_disp32(R::V3, elements, R::V0);
    a.pop_reg(R::V0);
    super::threads::ALLOC_SIZE.store(a, R::V0);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_RELOCATE);
    a.ret();
    emit_old_only(a, l);
}

/// Open a selected Old page without changing Young's spaces or TLABs.
/// The allocation slow path holds the registry gate.
fn emit_old_only<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    a.bind_text_label(l.collect_old);
    if l.worker.is_none() {
        a.ret();
        return;
    }
    let done = a.create_text_label();
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    super::worker::lock(a, l);
    // Recheck the allocator's hints under the lock. The candidate belongs
    // to the preceding validated mark and its finished reclamation job.
    for flag in [
        super::RT_PHASE_OPEN,
        super::RT_RC_STAGE,
        super::RT_MARK_ACTIVE,
        super::RT_MARK_VALID,
        super::RT_FORCE_FULL,
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    // This relocation flips the remembered sets too: leave the flip that
    // wraps their stamps to the forced full collection.
    let not_wrapping = a.create_text_label();
    super::epoch_wrap::remset_at_wrap(a, not_wrapping);
    a.jmp_label(done);
    a.bind_text_label(not_wrapping);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr_disp32(R::V3, d(super::RT_OLD_SCAN), R::V0);
    super::sparse_old::open(a, l, false);
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    // The sparse page moves before Young can use this snapshot. Its saved
    // starts govern the move, and reclamation will retire the old epoch.
    super::store_rt_imm(a, super::lane::OLD.cut, 0);
    super::store_rt_imm(a, super::sparse_old::OLD_ONLY, 1);
    // The Young lane reads the current remembered set, which this
    // relocation flips, and its holders, which it moves: give it up.
    super::young_lane::abandon(a);
    a.call_label(l.flush_remembered);
    // Old holders can move even though all their Young referents stay.
    // Re-register kept slots and discover moved holders' new slot addresses.
    super::remset::emit_flip(a, g);
    super::copy::bump(a, super::RT_REMSET_EPOCH, R::V0);
    super::remset_lease::note_old_moves(a, g, false);
    // The remap color stays; the epoch and the Young lane changed, and the
    // sparse move makes every remap color bad for loads (`masks.rs`).
    super::masks::publish(a);
    super::weak::begin_relocation(a);
    clear_scratch(a, l);
    start_relocation(a, l);
    a.bind_text_label(done);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_RELOCATE);
    a.ret();
}

fn start_relocation<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    // Frame roots are not evacuated here: the relocation scan visits the
    // cells of every thread live now, concurrently with the mutators, and the
    // root load barrier covers a cell it has not reached (`roots.rs`).
    // Cell 0 is the scratch root, empty by now.
    super::threads::snapshot(
        a,
        super::threads::TH_SNAP,
        super::RT_ROOT_REC,
        super::RT_ROOT_SCAN,
    );
    // The relocation scan consumes the previous remembered set from its start.
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_RS_INDEX), R::V0);
    super::remset::open_scan(a);
    // Legacy shadow-stack targets still have raw slots to repair here.
    a.call_label(l.literals);
    // The pause ends here: to-space and promoted objects are scanned by the
    // open relocation phase (allocation quanta, load barriers), and
    // from-space is recycled when that phase finishes.
    super::scan::emit_cheney_init(a, g);
    for reg in [R::V6, R::V7, R::V8, R::V9] {
        a.push_reg(reg);
    }
    super::old_window::open(a, l, false);
    super::root_window::open(a, g, l.worker.is_some());
    for reg in [R::V9, R::V8, R::V7, R::V6] {
        a.pop_reg(reg);
    }
    if l.worker.is_some() {
        super::director::open(a);
    }
    // Released: Young page claims read the phase's state without the lock
    // once they see it open (`page_help.rs`).
    super::lea_rt(a, R::V1, super::RT_PHASE_OPEN);
    a.mov_imm64(R::V0, 1);
    a.atomic_store_release(R::V1, R::V0);
    super::worker::open_phase(a, l);
    clear_scratch(a, l);
}

/// Make cleared tail bytes available to the promotion reserve before the
/// stop. Check again after stalling, since a job may have prepared the tail.
fn trim_for_promotion_reserve<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    super::stall::unless_full(a, g, done);
    a.call_label(l.trim_old_tail);
    a.bind_text_label(done);
}

fn close_young_footprint<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_some() {
        let scanners = (0..super::scanner::MAX).map(|i| {
            (
                super::copy::scanner_page(i),
                super::copy::scanner_closed_bytes(i),
            )
        });
        for (page, closed_bytes) in [
            (super::RT_W_PAGE, super::RT_YOUNG_WORKER_CLOSED_BYTES),
            (super::copy::HELPER_PAGE, super::copy::HELPER_CLOSED_BYTES),
        ]
        .into_iter()
        .chain(scanners)
        {
            let unbound = a.create_text_label();
            a.load_ptr_disp32(R::V6, R::V3, d(page));
            a.test_reg_reg(R::V6, R::V6);
            a.jcc_label(C::Equal, unbound);
            super::alloc::account_closed_young_page(a, R::V6, closed_bytes);
            a.bind_text_label(unbound);
        }
    }
    let closed: Vec<usize> = if l.worker.is_some() {
        [
            super::RT_YOUNG_MUTATOR_CLOSED_BYTES,
            super::RT_YOUNG_WORKER_CLOSED_BYTES,
            super::copy::HELPER_CLOSED_BYTES,
        ]
        .into_iter()
        .chain((0..super::scanner::MAX).map(super::copy::scanner_closed_bytes))
        .collect()
    } else {
        vec![super::RT_YOUNG_MUTATOR_CLOSED_BYTES]
    };
    a.mov_imm64(R::V0, 0);
    for &field in &closed {
        a.load_ptr_disp32(R::V1, R::V3, d(field));
        a.add_reg_reg(R::V0, R::V1);
    }
    a.store_ptr_disp32(R::V3, d(super::RT_YOUNG_FROM_BYTES), R::V0);
    for &field in &closed {
        super::store_rt_imm(a, field, 0);
    }
}

/// `finish`: close an open relocation phase with all mutators stopped;
/// `quantum`: advance it by a bounded number of objects. V3 = runtime.
fn emit_phase<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let closed = a.create_text_label();
    let reclaim = a.create_text_label();
    a.bind_text_label(l.quantum);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, reclaim);
    super::worker::quantum_handoff(a, l);
    let more = a.create_text_label();
    let scanned = a.create_text_label();
    super::pause::begin(a, l);
    super::pace::arm(a);
    super::pace::assist_begin(a, l, super::pace::Kind::Relocation);
    super::old_boundary::paced_step(a, l, super::QUANTUM_OBJECTS, more);
    let cheney = l.cheney;
    super::pace::run(
        a,
        super::RT_BUDGET,
        Some(super::QUANTUM_OBJECTS),
        super::pace::CHUNK,
        |a| a.call_label(cheney),
        scanned,
    );
    a.bind_text_label(more);
    super::pace::assist_end(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_QUANTUM);
    a.ret();
    // A pause that finishes the phase is a finish pause.
    a.bind_text_label(scanned);
    super::pace::assist_end(a, l);
    super::threads::stop(a, l);
    a.call_label(l.finish);
    super::threads::start(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_FINISH);
    a.ret();
    // No phase open: without a live worker the mutator reclaims the
    // evacuated space one bounded step per allocation.
    a.bind_text_label(reclaim);
    let job = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, job);
    super::worker::mark_handoff(a, l);
    a.ret();
    a.bind_text_label(job);
    super::worker::reclaim_handoff(a, l, closed);
    super::pause::begin(a, l);
    super::reclaim::paced_quantum(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_QUANTUM);
    a.ret();

    a.bind_text_label(l.finish);
    let finish_done = a.create_text_label();
    // With a worker, or with other mutators to publish copies, the closing
    // pass is budgeted and hands any remainder back (step 8b): a single
    // mutator with a worker no longer runs an unbounded closing pass.
    let bounded = l.mutators.is_some() || l.worker.is_some();
    let resume = bounded.then(|| a.create_text_label());
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, finish_done);
    if l.worker.is_some() {
        // The helper may still hold encoded field words from Young
        // from-space. It needs the lock to publish them into the mark
        // queues. Keep the phase open and let the next pass remap them.
        a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.helper_inflight));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, finish_done);
        // A page the second worker claimed may still be scanning.
        super::page_help::if_inflight(a, finish_done);
        // Every Old buffer is closed, so its chunk is scanned whole.
        super::old_lab::if_open(a, &l.geo, l.discard_payload.is_some(), finish_done);
        // The Old lane's boundary walk may still read from-space. Keep the
        // phase open and hand the walk back to the worker until it is
        // complete (`old_boundary.rs`).
        let held = a.create_text_label();
        let walked = a.create_text_label();
        super::old_boundary::if_pending(a, held);
        a.jmp_label(walked);
        a.bind_text_label(held);
        a.load_ptr_disp32(R::V0, R::V3, d(super::old_boundary::HOLDS));
        a.add_reg_imm32(R::V0, 1);
        a.store_ptr_disp32(R::V3, d(super::old_boundary::HOLDS), R::V0);
        a.jmp_label(resume.expect("a worker build resumes"));
        a.bind_text_label(walked);
    }
    a.call_label(l.flush_satb_locked);
    // Other mutators may have published copies since the worker's last
    // complete pass. Give the closing pass a budget and reopen concurrent
    // scanning if it needs more work.
    a.mov_imm64(R::V0, if bounded { 1024 } else { u64::MAX });
    a.store_ptr_disp32(R::V3, d(super::RT_BUDGET), R::V0);
    let scan = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_CS_RESUME));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, scan);
    super::scan::rewind_chain_a(a);
    a.bind_text_label(scan);
    // Mutators are stopped: wait for a held promotion stripe rather than
    // give the closing pass up (`copy::if_promotion_busy`).
    super::store_rt_imm(a, offset_of!(super::Runtime, scan_waits_for_stripes), 1);
    a.call_label(l.cheney);
    a.mov_imm64(R::V1, 0);
    a.store_ptr_disp32(
        R::V3,
        d(offset_of!(super::Runtime, scan_waits_for_stripes)),
        R::V1,
    );
    if let Some(resume) = resume {
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, resume);
    }
    clear_scratch(a, l);
    // Weak handles follow the objects that moved and lose the rest.
    super::weak::relocated(a, g, resume.filter(|_| bounded));
    super::sparse_old::retire(a, g);
    super::old_window::close(a, l);
    // Every copy of the phase is placed: note any that used the reserve.
    super::reserve::record_use(a, g);
    // The scan consumed the previous remembered set.
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_REMSET_PREV_LEN), R::V0);
    // From-space is garbage now. Zeroing it (payload, start bits, forward
    // cells, mark records, and after a full collection the old Old half)
    // is not done here: it becomes a reclamation job that the worker, or
    // allocation quanta, complete before the next flip.
    super::reclaim::open_job(a, l);
    super::pace::retire_open(a, l);
    let no_old_only = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_old_only);
    super::copy::bump(a, super::sparse_old::OLD_ONLY_COLLECTIONS, R::V0);
    super::store_rt_imm(a, super::sparse_old::OLD_ONLY, 0);
    a.bind_text_label(no_old_only);
    super::events::relocated(a);
    let no_full = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_full);
    super::admission::full_collected(a, g);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(super::RT_FULL), R::V0);
    a.bind_text_label(no_full);
    for reg in [R::V6, R::V7] {
        a.push_reg(reg);
    }
    super::root_window::close(a, g, l.worker.is_some());
    for reg in [R::V7, R::V6] {
        a.pop_reg(reg);
    }
    if l.worker_entry().is_some() {
        super::director::close(a);
    }
    a.mov_imm64(R::V0, 0);
    for field in [
        super::RT_PHASE_OPEN,
        super::RT_RY_LO,
        super::RT_RY_HI,
        super::RT_RO_LO,
        super::RT_RO_HI,
    ] {
        a.store_ptr_disp32(R::V3, d(field), R::V0);
    }
    if l.worker_entry().is_some() {
        a.store_ptr_disp32(R::V3, d(super::RT_WORKER_DONE), R::V0);
        a.store_ptr_disp32(R::V3, d(super::RT_MARK_VALID), R::V0);
        // The relocation has consumed the Young lane's cut.
        a.store_ptr_disp32(R::V3, d(super::lane::YOUNG.valid), R::V0);
        // Fold the worker's private counters (it is stopped).
        for (total, part) in [
            (super::RT_PROMOTED, super::RT_W_PROMOTED),
            (super::RT_PROMOTED, super::copy::HELPER_PROMOTED),
            (super::RT_UNMARKED, super::RT_W_UNMARKED),
            (super::RT_UNMARKED, super::copy::HELPER_UNMARKED),
            (super::RT_REMSET_KEPT, super::remset::HELPER_KEPT),
            (super::RT_REMSET_DROPPED, super::remset::HELPER_DROPPED),
        ] {
            a.load_ptr_disp32(R::V1, R::V3, d(total));
            a.load_ptr_disp32(R::V2, R::V3, d(part));
            a.add_reg_reg(R::V1, R::V2);
            a.store_ptr_disp32(R::V3, d(total), R::V1);
            a.store_ptr_disp32(R::V3, d(part), R::V0);
        }
    }
    // A retired sparse move narrows the load mask again. Every inbound
    // slot and weak handle has been resolved, and the caller has stopped
    // the mutators, which reread their masks when released.
    super::masks::publish(a);
    a.bind_text_label(finish_done);
    super::page_help::finished(a, l);
    a.bind_text_label(closed);
    a.ret();
    if let Some(resume) = resume {
        a.bind_text_label(resume);
        super::page_help::finished(a, l);
        a.mov_imm64(R::V0, 0);
        a.store_ptr_disp32(R::V3, d(super::RT_WORKER_DONE), R::V0);
        a.ret();
    }
}

/// Survival-driven tenuring (step 5.1). S1-S4 are the footprints of the
/// Young survivors the phase before this flip copied, by the age their
/// copies reached. A threshold T keeps sources younger than T in Young:
/// the next phase is expected to keep S1 new survivors and the survivors
/// of ages 1 to T - 1. T is the largest age up to 4 whose expected bytes
/// fit the to-space reserve, half a semispace (`copy.rs` promotes a copy
/// that finds less), and at least 1. To-space overflow still promotes
/// regardless of age. `promotion_age_cap` bounds T. Clobbers V0-V2.
fn choose_promotion_age<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let survived = |age: usize| d(super::RT_YOUNG_SURVIVED + 8 * (age - 1));
    let done = a.create_text_label();
    a.mov_imm64(R::V2, g.young_semi_bytes / 2);
    a.load_ptr_disp32(R::V0, R::V3, survived(1));
    for age in 1..4 {
        a.load_ptr_disp32(R::V1, R::V3, survived(age));
        a.add_reg_reg(R::V0, R::V1);
        a.mov_imm64(R::V1, age as u64);
        a.cmp_reg_reg(R::V0, R::V2);
        a.jcc_label(C::Above, done);
    }
    a.mov_imm64(R::V1, 4);
    a.bind_text_label(done);
    let capped = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PROMOTION_AGE_CAP));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, capped);
    a.mov_reg_reg(R::V1, R::V0);
    a.bind_text_label(capped);
    a.store_ptr_disp32(R::V3, d(super::RT_PROMOTION_AGE), R::V1);
    let lower = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PROMOTION_AGE_MAX));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, lower);
    a.store_ptr_disp32(R::V3, d(super::RT_PROMOTION_AGE_MAX), R::V1);
    a.bind_text_label(lower);
    clear_survived(a);
}

/// The next phase counts its own survivors.
fn clear_survived<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, 0);
    for age in 0..4 {
        a.store_ptr_disp32(R::V3, d(super::RT_YOUNG_SURVIVED + 8 * age), R::V0);
    }
}

/// Publish the pending object, then empty the scratch root (cell 0).
fn clear_scratch<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    a.call_label(l.publish_pending);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_ALLOC_ROOT + REQUEST_VALUE), R::V0);
    root_step(a, l, RT_ALLOC_ROOT, ROOT_STORE);
}

const _: () = assert!(size_of::<MarkRecord>() == 168);
