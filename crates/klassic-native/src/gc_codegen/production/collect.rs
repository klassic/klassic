//! M-G2 stop-the-world Young evacuation for `--gc=generational`.
//!
//! Every managed reference of the M-G1 subset lives in a RootCell (heap
//! strings carry no references), so a collection is: flip semispaces, copy
//! each object a cell references through the ordinary allocate/publish path,
//! STORE the new reference through the root journal, then recycle the
//! evacuated pages and their metadata for the next flip. Shared referents are
//! copied once: the dead source header is turned into a forwarding record.
use super::{
    HeapGeometry, Labels, REQUEST_VALUE, ROOT_STORE, RT_ALLOC_ROOT, RT_COLLECTIONS, RT_FROM_BASE,
    RT_FROM_END, RT_NEXT_PAGE, RT_REQUEST, RT_SPACE_BASE, RT_SPACE_END, d, imm, lea_rt, root_step,
};
use crate::gc_abi::{AllocationPage, AllocationRequest, MarkRecord};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const TENURE_YOUNG: usize = offset_of!(super::Runtime, tenure_young);
const YOUNG_PRESSURE_TRACE: usize = offset_of!(super::Runtime, young_pressure_trace);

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
    a.load_ptr(R::V0, R::V3, elements);
    a.push_reg(R::V0);
    super::threads::ALLOC_TAG.load(a, R::V0);
    a.push_reg(R::V0);
    a.load_ptr(R::V0, R::V3, descriptor);
    a.push_reg(R::V0);
    if !stress && l.worker.is_some() {
        super::store_rt_imm(a, YOUNG_PRESSURE_TRACE, 0);
    }
    // Work the previous cycle left is done before the pause, as a stall.
    let retry = a.create_text_label();
    a.bind_text_label(retry);
    trim_for_promotion_reserve(a, l);
    let stall = if stress {
        super::stall::Cause::StressFlip
    } else {
        super::stall::Cause::YoungExhausted
    };
    super::stall::emit(a, l, stall);
    super::old_assist::enforce_limit(a, l, retry);
    trim_for_promotion_reserve(a, l);
    if !stress {
        prepare_old_for_promotion(a, l, retry);
    }
    super::pins::wait_before_flip(a, l, retry);
    if l.mutators.is_some() && l.worker.is_some() {
        a.load_ptr(R::V0, R::V3, d(super::pins::YOUNG_SCOPES));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, l.fail);
    }
    super::epoch_wrap::prepare_scan_epoch(a, l);
    super::uncommit::prepare_flip(a, l);
    super::mark_bits::prepare_flip(a, l);
    // Mutators can bind pages until they stop (`alloc::refill_ungated`). The
    // plan holds if none claimed one since before it was made.
    let binds_go_on = l.uncommit.is_none() && l.mutators.is_some() && l.worker.is_some();
    if binds_go_on {
        lea_rt(a, R::V0, super::RT_BOUNDS);
        a.atomic_load_acquire(R::V0, R::V0);
        a.push_reg(R::V0);
        note_claimed_pages(a, g);
    }
    if l.uncommit.is_none() {
        plan_young_destination(a, l);
    }
    let resume = a.create_text_label();
    let unlock = a.create_text_label();
    super::pause::begin(a, l);
    super::threads::stop(a, l);
    if binds_go_on {
        a.pop_reg(R::V0);
        a.load_ptr(R::V1, R::V3, d(super::RT_BOUNDS));
        a.cmp_reg_reg(R::V0, R::V1);
        // A mutator bound a page during planning. Rebuild the free-page
        // list outside the stop. Only the remaining Young pages can bind.
        a.jcc_label(C::NotEqual, resume);
    }
    a.call_label(l.flush_remembered);
    // Stop the worker for the whole pause.
    super::worker::lock(a, l);
    a.call_label(l.flush_satb_locked);
    // The stall must have closed the previous phase and drained its job.
    // The registry gate keeps any other mutator from opening new work.
    // The worker can only open reclamation while closing an existing
    // phase, and publishes the job before clearing RT_PHASE_OPEN.
    for field in [super::RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, l.fail);
    }
    // Every SATB buffer is published: the Young lane's cut is decided here.
    if l.worker.is_some() {
        super::young_lane::at_flip(a, g, unlock);
    }
    clear_scratch(a, l);
    // The mutators' allocation pages belong to the space being evacuated.
    super::threads::close_all_tlabs(a, l);
    super::young_lane::account_post_snapshot(a);
    close_young_footprint(a, l);
    super::young_lane::bound_promotions(a);
    super::director::sample_allocation(a, g);
    if !stress && l.worker.is_some() {
        super::director::open(a, g);
    }
    super::young_size::choose(a, l);
    // Rotate the idle-region record after preparing to-space.
    super::uncommit::at_young_flip(a, l);

    // Flip: remember from-space, allocate from the other half. Pages
    // [space_base, next_page) were bound by the TLAB, [copy_low,
    // space_end) by the worker.
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_BASE));
    a.store_ptr(R::V3, d(RT_FROM_BASE), R::V0);
    a.load_ptr(R::V1, R::V3, d(RT_NEXT_PAGE));
    a.store_ptr(R::V3, d(RT_FROM_END), R::V1);
    super::copy::load_copy_low(a, R::V1);
    a.store_ptr(R::V3, d(super::RT_FROM_COPY_LOW), R::V1);
    a.mov_imm64(R::V1, g.half);
    a.sub_reg_reg(R::V1, R::V0);
    a.store_ptr(R::V3, d(RT_SPACE_BASE), R::V1);
    a.store_ptr(R::V3, d(RT_NEXT_PAGE), R::V1);
    super::young_size::load_fraction(a, R::V0, 0);
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr(R::V3, d(RT_SPACE_END), R::V1);
    // bounds = next_page | copy_low << 32.
    a.shl_reg_imm8(R::V1, 32);
    a.load_ptr(R::V0, R::V3, d(RT_SPACE_BASE));
    a.or_reg_reg(R::V1, R::V0);
    a.store_ptr(R::V3, d(super::RT_BOUNDS), R::V1);
    if l.worker.is_some() {
        a.mov_imm64(R::V0, 0);
        a.store_ptr(R::V3, d(super::RT_W_PAGE), R::V0);
        a.store_ptr(R::V3, d(super::copy::HELPER_PAGE), R::V0);
        a.store_ptr(R::V3, d(super::copy::SCANNER_PAGE), R::V0);
        // So are their Old buffers: a chunk left open would lie below
        // this phase's Old scan frontier (`old_lab.rs`).
        for lab in super::old_lab::LABS {
            super::old_lab::close(a, g, lab, l.discard_payload.is_some());
        }
    }
    super::mark_bits::reuse_young_half(a, l);
    if l.worker.is_some() {
        super::mark::adopt_cut(a, &super::lane::OLD);
    }
    // Flip Old too if it cannot absorb everything in Young that may survive.
    // Closing pages accounts their used bytes, so page-tail slack need not
    // be reserved for promotion.
    let young_only = a.create_text_label();
    let decided = a.create_text_label();
    // An Old allocation can explicitly request a Full flip.
    let forced = a.create_text_label();
    let mut reason = || {
        if l.timing {
            a.create_text_label()
        } else {
            forced
        }
    };
    let requested = reason();
    let promotion_bound = reason();
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.load_ptr(R::V2, R::V3, d(super::RT_FORCE_FULL));
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(super::RT_FORCE_FULL), R::V0);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, requested);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr(R::V2, R::V3, d(super::young_lane::PROMOTION_BOUND));
    a.add_reg_reg(R::V2, R::V0);
    // Promotions are reserved against the accounted capacity; the
    // relocation reserve beyond it is left to evacuation copies.
    a.cmp_reg_u64(R::V2, g.old_capacity);
    a.jcc_label(C::Below, young_only);
    // A dead Old run can take the promotions the frontier cannot: open
    // its window now, so the phase is certain to have it. A page of its
    // room is left for a copy that does not fit its tail.
    if l.worker.is_some() {
        a.push_reg(R::V1);
        a.push_reg(R::V2);
        super::old_window::room(a, l);
        a.pop_reg(R::V2);
        a.pop_reg(R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, promotion_bound);
        a.sub_reg_reg(R::V2, R::V0);
        a.cmp_reg_u64(R::V2, g.old_capacity);
        a.jcc_label(C::AboveOrEqual, promotion_bound);
        a.push_reg(R::V1);
        super::old_window::open(a, l, true);
        a.pop_reg(R::V1);
        super::copy::bump(a, super::old_window::AVERTED, R::V0);
        a.jmp_label(young_only);
    }
    if l.timing {
        let young_retry = a.create_text_label();
        a.bind_text_label(promotion_bound);
        a.load_ptr(R::V0, R::V3, d(TENURE_YOUNG));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, young_retry);
        super::copy::bump(a, offset_of!(super::Runtime, full_promotion_bound), R::V0);
        a.jmp_label(forced);
        a.bind_text_label(requested);
        super::copy::bump(a, offset_of!(super::Runtime, full_old_allocation), R::V0);
        a.jmp_label(forced);
        a.bind_text_label(young_retry);
        super::copy::bump(a, offset_of!(super::Runtime, full_young_retry), R::V0);
    }
    a.bind_text_label(forced);
    if l.mutators.is_some() && l.worker.is_some() {
        a.load_ptr(R::V0, R::V3, d(super::pins::SCOPES));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, l.fail);
    }
    if l.worker.is_some() {
        // A full flip can recycle Old addresses as well. Finish or
        // abandon the marker before changing the Old mapping.
        super::mark::drain(a, g, &super::lane::OLD, true);
        a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    }
    super::reclaim::reset_old_candidate(a, true);
    super::store_rt_imm(a, super::sparse_old::FREE, 0);
    // The sparse list names pages of the half this flip leaves. Forget it
    // unless reclamation still indexes it: the page walk treats a listed
    // page as owned by the list (`sparse_old::listed_page`).
    let retiring = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::RETIRED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, retiring);
    a.store_ptr(R::V3, d(super::sparse_old::LEN), R::V0);
    a.bind_text_label(retiring);
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(super::RT_FULL), R::V0);
    a.store_ptr(R::V3, d(super::RT_OLD_FROM), R::V1);
    if g.live_limit != 0 {
        super::store_rt_imm(a, super::director::FULL_SURVIVORS, 0);
    }
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr(R::V3, d(super::RT_OLD_FROM_END), R::V0);
    super::uncommit::at_old_flip(a, l);
    let second = a.create_text_label();
    let flipped = a.create_text_label();
    a.cmp_reg_u64(R::V1, g.young_end);
    a.jcc_label(C::Equal, second);
    a.mov_imm64(R::V1, g.young_end);
    a.jmp_label(flipped);
    a.bind_text_label(second);
    a.mov_imm64(R::V1, g.young_end + g.old_half);
    a.bind_text_label(flipped);
    a.store_ptr(R::V3, d(super::RT_OLD_BASE), R::V1);
    a.store_ptr(R::V3, d(super::RT_OLD_TOP), R::V1);
    super::on_demand::at_old_flip(a, l);
    super::mark_bits::reuse_old_half(a, l);
    super::old_lab::at_full_flip(a, g);
    if l.worker.is_some() {
        super::mark::reset_old_trigger(a, g);
    }
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 1);
    // Old holders move, invalidating both remembered sets. Cheney
    // registers surviving Old-to-Young edges at their new slot addresses.
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(super::RT_REMSET_LEN), R::V0);
    a.store_ptr(R::V3, d(super::RT_REMSET_PREV_LEN), R::V0);
    a.load_ptr(R::V0, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(super::RT_FULL_COLLECTIONS), R::V0);
    a.jmp_label(decided);
    a.bind_text_label(young_only);
    adjust_promotion_age(a, g);
    super::old_lab::at_young_flip(a, g);
    if l.worker.is_some() {
        super::mark::after_young_flip(a, g, &super::lane::OLD);
    }
    // G07: the current remembered set becomes the previous one.
    super::remset::emit_flip(a, g);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(super::RT_FULL), R::V0);
    a.bind_text_label(decided);
    super::store_rt_imm(a, TENURE_YOUNG, 0);
    // Every mutator published its buffered slots before either set changed.
    super::remset::advance_epoch(a);
    super::weak::begin_relocation(a);
    super::fields::publish_field_color(a, g);
    // Start the new allocation epoch before opening the phase. Literal
    // root repair can forward objects and bind destination pages there.
    a.load_ptr(R::V0, R::V3, d(super::RT_YOUNG_ALLOCATION_EPOCH));
    a.store_ptr(R::V3, d(super::RT_YOUNG_FROM_EPOCH), R::V0);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(super::RT_YOUNG_ALLOCATION_EPOCH), R::V0);
    // From-space ranges: exactly the objects this collection moves.
    let full_range = a.create_text_label();
    let ranges = a.create_text_label();
    a.mov_imm64(R::V0, 0);
    a.mov_imm64(R::V1, 0);
    a.load_ptr(R::V2, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, ranges);
    a.bind_text_label(full_range);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_FROM));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_FROM_END));
    a.bind_text_label(ranges);
    a.store_ptr(R::V3, d(super::RT_RO_LO), R::V0);
    a.store_ptr(R::V3, d(super::RT_RO_HI), R::V1);
    // Objects promoted from here on are scanned by the Cheney pass.
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr(R::V3, d(super::RT_OLD_SCAN), R::V0);
    super::mark::old_usage(a, R::V0, R::V1);
    a.store_ptr(
        R::V3,
        d(offset_of!(super::Runtime, old_used_at_young_flip)),
        R::V0,
    );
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

    a.load_ptr(R::V0, R::V3, d(RT_COLLECTIONS));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(RT_COLLECTIONS), R::V0);
    a.pop_reg(R::V0);
    a.store_ptr(R::V3, descriptor, R::V0);
    a.pop_reg(R::V0);
    super::threads::ALLOC_TAG.store(a, R::V0);
    a.pop_reg(R::V0);
    a.store_ptr(R::V3, elements, R::V0);
    a.pop_reg(R::V0);
    super::threads::ALLOC_SIZE.store(a, R::V0);
    super::worker::unlock(a, l);
    super::threads::start(a, l);
    super::pause::end(a, l, super::RT_PAUSE_MAX_RELOCATE);
    a.ret();
    if l.worker.is_some() {
        // Neither failed check changed spaces or closed TLABs. Keep the
        // registry gate and the saved allocation request across the retry.
        a.bind_text_label(unlock);
        super::worker::unlock(a, l);
        a.bind_text_label(resume);
        super::threads::start(a, l);
        super::pause::end(a, l, super::RT_PAUSE_MAX_RELOCATE);
        a.jmp_label(retry);
    }
    emit_old_only(a, l);
}

/// V0 = `RT_BOUNDS`. Give every page mutators have claimed in this half the
/// epoch that says so. A mutator claims a page first and writes the same epoch
/// there a little later (`reclaim::emit_clean_young_page`).
fn note_claimed_pages<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.mov_reg_reg(R::V9, R::V0);
    a.shl_reg_imm8(R::V9, 32);
    a.shr_reg_imm8(R::V9, 32);
    a.load_ptr(R::V8, R::V3, d(RT_SPACE_BASE));
    a.load_ptr(R::V0, R::V3, d(super::RT_YOUNG_ALLOCATION_EPOCH));
    a.bind_text_label(next);
    a.cmp_reg_reg(R::V8, R::V9);
    a.jcc_label(C::AboveOrEqual, done);
    super::scan::page_ptr(a, R::V6, R::V8, R::V1);
    super::scan::physical_page_word(a, R::V6, R::V2);
    a.add_reg_imm32(R::V2, g.layout.young_page_epochs as i32);
    a.atomic_store_release(R::V2, R::V0);
    a.add_reg_imm32(R::V8, 1);
    a.jmp_label(next);
    a.bind_text_label(done);
}

/// Fill the inactive logical slots with free physical Young pages.
/// The drained relocation excludes new copies, and the caller sees whether a
/// mutator has bound another page since. Planning again changes nothing else.
/// Current bound slots stay valid until their pages are reclaimed.
fn plan_young_destination<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let scan = a.create_text_label();
    let advance = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V0, g.half);
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.load_ptr(R::V6, R::V3, d(super::RT_YOUNG_SLOTS));
    a.add_reg_reg(R::V6, R::V0);
    lea_rt(a, R::V7, g.layout.young_page_epochs as usize);
    lea_rt(a, R::V8, g.layout.pages as usize);
    a.mov_imm64(R::V9, g.pages);
    a.mov_imm64(R::V2, g.half);
    a.bind_text_label(scan);
    a.load_ptr(R::V0, R::V7, 0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, advance);
    a.store_ptr(R::V6, 0, R::V8);
    a.add_reg_imm32(R::V6, 8);
    a.sub_reg_imm8(R::V2, 1);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(advance);
    a.add_reg_imm32(R::V7, 8);
    a.add_reg_imm32(R::V8, d(size_of::<AllocationPage>()));
    a.sub_reg_imm8(R::V9, 1);
    a.jcc_label(C::NotEqual, scan);
    a.jmp_label(l.fail);
    a.bind_text_label(done);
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
    super::epoch_wrap::prepare_scan_epoch(a, l);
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
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.store_ptr(R::V3, d(super::RT_OLD_SCAN), R::V0);
    super::old_lab::at_old_only_flip(a);
    super::sparse_old::open(a, l, false);
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    if l.timing {
        // The registry gate is held. LIVE_THREADS counts the children;
        // the main mutator also has a registered record.
        let observed = a.create_text_label();
        a.load_ptr(R::V0, R::V3, d(super::RT_LIVE_THREADS));
        a.add_reg_imm32(R::V0, 1);
        let offset = d(super::sparse_old::OLD_ONLY_MUTATORS_MAX);
        a.load_ptr(R::V1, R::V3, offset);
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, observed);
        a.store_ptr(R::V3, offset, R::V0);
        a.bind_text_label(observed);
    }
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
    super::remset::advance_epoch(a);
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
    super::cycle_log::record(a, l, false);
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
    a.store_ptr(R::V3, d(super::RT_RS_INDEX), R::V0);
    super::remset::open_scan(a);
    // The pause ends here: to-space and promoted objects are scanned by the
    // open relocation phase (allocation quanta, load barriers), and
    // from-space is recycled when that phase finishes.
    super::scan::emit_cheney_init(a);
    for reg in [R::V6, R::V7, R::V8, R::V9] {
        a.push_reg(reg);
    }
    super::old_window::open(a, l, false);
    for reg in [R::V9, R::V8, R::V7, R::V6] {
        a.pop_reg(reg);
    }
    a.mov_imm64(R::V0, 1);
    a.store_ptr(R::V3, d(super::RT_PHASE_OPEN), R::V0);
    super::worker::open_phase(a, l);
    clear_scratch(a, l);
}

/// Make cleared tail bytes available to the promotion reserve before the
/// stop. A successful trim can expose another cleared extent. Check again
/// after stalling, since a job may have prepared the tail.
fn trim_for_promotion_reserve<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let done = a.create_text_label();
    let retry = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.bind_text_label(retry);
    super::stall::unless_full(a, g, done);
    a.call_label(l.trim_old_tail);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, retry);
    a.bind_text_label(done);
}

/// If what may survive in the closed Young pages exhausts promotion room,
/// finish an Old trace or evacuate its prepared set before flipping Young.
fn prepare_old_for_promotion<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    retry: E::TextLabel,
) {
    let g = &l.geo;
    let Some(w) = &l.worker else {
        return;
    };
    let done = a.create_text_label();
    let trace = a.create_text_label();
    let finish = a.create_text_label();
    let active = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr(R::V2, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V2, R::V0);
    a.push_reg(R::V2);
    super::young_lane::estimate_survivors(a);
    a.pop_reg(R::V2);
    a.add_reg_reg(R::V2, R::V1);
    a.cmp_reg_u64(R::V2, g.old_capacity);
    a.jcc_label(C::Below, done);
    // A window already in the pool can avoid the extra relocation.
    a.push_reg(R::V2);
    super::old_window::room(a, l);
    a.pop_reg(R::V2);
    a.sub_reg_reg(R::V2, R::V0);
    a.cmp_reg_u64(R::V2, g.old_capacity);
    a.jcc_label(C::Below, done);
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::READY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, trace);
    a.call_label(l.collect_old);
    for flag in [super::RT_PHASE_OPEN, super::RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, retry);
    }
    a.jmp_label(done);

    a.bind_text_label(trace);
    a.load_ptr(R::V0, R::V3, d(super::lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, super::mark::CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, finish);
    a.load_ptr(R::V0, R::V3, d(super::RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, active);
    for flag in [YOUNG_PRESSURE_TRACE, super::RT_MARK_VALID] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    super::store_rt_imm(a, YOUNG_PRESSURE_TRACE, 1);
    super::store_rt_imm(a, super::mark::OLD_START_PENDING, 1);
    a.call_label(w.mark_start);
    a.jmp_label(retry);

    a.bind_text_label(active);
    a.load_ptr(R::V0, R::V3, d(super::RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, retry);
    a.bind_text_label(finish);
    super::store_rt_imm(a, YOUNG_PRESSURE_TRACE, 1);
    a.call_label(w.mark_finish);
    a.jmp_label(retry);
    a.bind_text_label(done);
}

fn close_young_footprint<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_some() {
        for (page, closed_bytes) in [
            (super::RT_W_PAGE, super::RT_YOUNG_WORKER_CLOSED_BYTES),
            (super::copy::HELPER_PAGE, super::copy::HELPER_CLOSED_BYTES),
            (super::copy::SCANNER_PAGE, super::copy::SCANNER_CLOSED_BYTES),
        ] {
            let unbound = a.create_text_label();
            a.load_ptr(R::V6, R::V3, d(page));
            a.test_reg_reg(R::V6, R::V6);
            a.jcc_label(C::Equal, unbound);
            super::alloc::account_closed_young_page(a, R::V6, closed_bytes);
            a.bind_text_label(unbound);
        }
    }
    let closed: &[usize] = if l.worker.is_some() {
        &[
            super::RT_YOUNG_MUTATOR_CLOSED_BYTES,
            super::RT_YOUNG_WORKER_CLOSED_BYTES,
            super::copy::HELPER_CLOSED_BYTES,
            super::copy::SCANNER_CLOSED_BYTES,
        ]
    } else {
        &[super::RT_YOUNG_MUTATOR_CLOSED_BYTES]
    };
    a.mov_imm64(R::V0, 0);
    for &field in closed {
        a.load_ptr(R::V1, R::V3, d(field));
        a.add_reg_reg(R::V0, R::V1);
    }
    a.store_ptr(R::V3, d(super::RT_YOUNG_FROM_BYTES), R::V0);
    for &field in closed {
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
    a.load_ptr(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, reclaim);
    super::worker::quantum_handoff(a, l);
    let more = a.create_text_label();
    let scanned = a.create_text_label();
    super::pause::begin(a, l);
    super::pace::arm(a);
    super::pace::assist_begin(a, l);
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
    a.load_ptr(R::V0, R::V3, d(super::RT_RC_STAGE));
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
    let finish_checks = a.create_text_label();
    let finish_scan = a.create_text_label();
    let finish_skip = a.create_text_label();
    a.mov_imm64(R::V0, 0);
    a.jmp_label(finish_checks);
    a.bind_text_label(l.worker_finish);
    // A blocked mutator flushed its buffers before clearing its running
    // word. The collector thread has no mutator TLS to flush.
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(finish_checks);
    a.push_reg(R::V0);
    if l.timing {
        super::copy::bump(
            a,
            std::mem::offset_of!(super::Runtime, relocation_finish_attempts),
            R::V0,
        );
    }
    // A single mutator also experiences this pause. With a worker,
    // unfinished closure work can resume concurrently on any build.
    let bounded = l.mutators.is_some() || l.worker.is_some();
    let resume = bounded.then(|| a.create_text_label());
    a.load_ptr(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, finish_skip);
    if l.worker.is_some() {
        // The helper may still hold encoded field words from Young
        // from-space. It needs the lock to publish them into the mark
        // queues. Keep the phase open and let the next pass remap them.
        super::mark_help::if_inflight(a, finish_skip);
        // A page the second worker claimed may still be scanning.
        super::page_help::if_inflight(a, finish_skip);
        // Every Old buffer is closed, so its chunk is scanned whole.
        super::old_lab::if_open(a, &l.geo, l.discard_payload.is_some(), finish_skip);
        // The Old lane's boundary walk may still read from-space. Keep the
        // phase open and hand the walk back to the worker until it is
        // complete (`old_boundary.rs`).
        let boundary_pending = a.create_text_label();
        let boundary_done = a.create_text_label();
        super::old_boundary::if_pending(a, boundary_pending);
        a.jmp_label(boundary_done);
        a.bind_text_label(boundary_pending);
        a.pop_reg(R::V0);
        a.jmp_label(resume.expect("a worker build resumes"));
        a.bind_text_label(boundary_done);
    }
    a.pop_reg(R::V0);
    a.push_reg(R::V0);
    let flushed = a.create_text_label();
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, flushed);
    a.call_label(l.flush_satb_locked);
    a.bind_text_label(flushed);
    // Other mutators may have published copies since the worker's last
    // complete pass. Give the closing pass a budget and reopen concurrent
    // scanning if it needs more work.
    a.mov_imm64(R::V0, if bounded { 1024 } else { u64::MAX });
    a.store_ptr(R::V3, d(super::RT_BUDGET), R::V0);
    let scan = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_CS_RESUME));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, scan);
    super::scan::rewind_chain_a(a);
    a.bind_text_label(scan);
    a.pop_reg(R::V0);
    if let Some(worker) = &l.worker {
        let mutator_scan = a.create_text_label();
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, mutator_scan);
        a.call_label(worker.wcheney);
        a.push_reg(R::V0);
        super::old_lab::close(a, g, super::old_lab::WORKER, l.discard_payload.is_some());
        a.pop_reg(R::V0);
        a.jmp_label(finish_scan);
        a.bind_text_label(mutator_scan);
    }
    a.call_label(l.cheney);
    a.bind_text_label(finish_scan);
    if let Some(resume) = resume {
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, resume);
    }
    clear_scratch(a, l);
    // Weak handles follow the objects that moved and lose the rest.
    super::weak::relocated(a, g, resume);
    for reg in [R::V6, R::V7, R::V8, R::V9] {
        a.push_reg(reg);
    }
    for reg in [R::V9, R::V8, R::V7, R::V6] {
        a.pop_reg(reg);
    }
    super::sparse_old::retire(a, g);
    super::old_window::close(a, l);
    // Every copy of the phase is placed: note any that used the reserve.
    super::reserve::record_use(a, g);
    // The scan consumed the previous remembered set.
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(super::RT_REMSET_PREV_LEN), R::V0);
    // From-space is garbage now. Zeroing it (payload, start bits, forward
    // cells, mark records, and after a full collection the old Old half)
    // is not done here: it becomes a reclamation job that the worker, or
    // allocation quanta, complete before the next flip.
    super::reclaim::open_job(a, l);
    super::pace::retire_open(a, l);
    if l.worker.is_some() {
        super::director::close(a);
    }
    super::cycle_log::record(a, l, true);
    let no_old_only = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_old_only);
    super::copy::bump(a, super::sparse_old::OLD_ONLY_COLLECTIONS, R::V0);
    super::store_rt_imm(a, super::sparse_old::OLD_ONLY, 0);
    a.bind_text_label(no_old_only);
    let no_full = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, no_full);
    if g.live_limit != 0 {
        a.load_ptr(R::V0, R::V3, d(super::director::FULL_SURVIVORS));
        super::director::check_assumption(
            a,
            g.live_limit,
            super::director::ASSUMPTION_LAST_FULL_LIVE,
        );
    }
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(super::RT_FULL), R::V0);
    a.bind_text_label(no_full);
    a.mov_imm64(R::V0, 0);
    for field in [
        super::RT_PHASE_OPEN,
        super::RT_YOUNG_FROM_EPOCH,
        super::RT_RO_LO,
        super::RT_RO_HI,
    ] {
        a.store_ptr(R::V3, d(field), R::V0);
    }
    if l.worker_entry().is_some() {
        a.store_ptr(R::V3, d(super::RT_WORKER_DONE), R::V0);
        a.store_ptr(R::V3, d(super::RT_MARK_VALID), R::V0);
        // The relocation has consumed the Young lane's cut.
        a.store_ptr(R::V3, d(super::lane::YOUNG.valid), R::V0);
        // Fold the worker's private counters (it is stopped).
        for (total, part) in [
            (super::RT_PROMOTED, super::RT_W_PROMOTED),
            (super::RT_PROMOTED, super::copy::HELPER_PROMOTED),
            (super::RT_UNMARKED, super::RT_W_UNMARKED),
            (super::RT_UNMARKED, super::copy::HELPER_UNMARKED),
            (super::RT_REMSET_KEPT, super::remset::HELPER_KEPT),
            (super::RT_REMSET_DROPPED, super::remset::HELPER_DROPPED),
        ] {
            a.load_ptr(R::V1, R::V3, d(total));
            a.load_ptr(R::V2, R::V3, d(part));
            a.add_reg_reg(R::V1, R::V2);
            a.store_ptr(R::V3, d(total), R::V1);
            a.store_ptr(R::V3, d(part), R::V0);
        }
    }
    // A retired sparse move narrows the load mask again. Every inbound
    // slot and weak handle has been resolved, and the caller has stopped
    // the mutators, which reread their masks when released.
    super::masks::publish(a);
    a.bind_text_label(closed);
    a.ret();
    a.bind_text_label(finish_skip);
    a.pop_reg(R::V0);
    a.ret();
    if let Some(resume) = resume {
        a.bind_text_label(resume);
        a.mov_imm64(R::V0, 0);
        a.store_ptr(R::V3, d(super::RT_WORKER_DONE), R::V0);
        a.ret();
    }
}

/// Retain cohorts within the copy budget. Require one more page of
/// headroom to raise the threshold than to keep it, so small changes in
/// survival do not toggle promotion. Copy-time checks enforce capacity
/// when the estimate is stale or a burst alone exceeds the budget.
fn adjust_promotion_age<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let adaptive = a.create_text_label();
    let no_cut = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(TENURE_YOUNG));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, adaptive);
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 0);
    a.jmp_label(done);
    a.bind_text_label(adaptive);
    a.load_ptr(R::V1, R::V3, d(super::lane::YOUNG.valid));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, no_cut);

    // Half of the semispace, less a page.
    super::young_size::load_fraction(a, R::V0, 0);
    a.shl_reg_imm8(R::V0, crate::gc_abi::HEAP_PAGE_SHIFT - 1);
    a.sub_reg_imm32(R::V0, imm(super::HEAP_PAGE_BYTES));
    let ages = super::young_lane::CUT_AGE_BYTES;
    a.load_ptr(R::V1, R::V3, d(super::young_lane::CUT_ALLOCATED_BYTES));
    a.load_ptr(R::V2, R::V3, d(ages));
    a.add_reg_reg(R::V1, R::V2);
    // Age zero always gets the first chance to survive. Each additional
    // cohort must fit before the threshold can move one age higher.
    for age in 1..super::MAX_YOUNG_AGE {
        let fits = a.create_text_label();
        // Charge the extra page once, at the first cohort that would
        // have been promoted under the previous threshold.
        let compare = a.create_text_label();
        a.load_ptr(R::V2, R::V3, d(super::RT_PROMOTION_AGE));
        a.cmp_reg_imm8(R::V2, age as i8);
        a.jcc_label(C::NotEqual, compare);
        a.sub_reg_imm32(R::V0, imm(super::HEAP_PAGE_BYTES));
        a.bind_text_label(compare);
        a.load_ptr(R::V2, R::V3, d(ages + 8 * age));
        a.add_reg_reg(R::V1, R::V2);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::AboveOrEqual, fits);
        super::store_rt_imm(a, super::RT_PROMOTION_AGE, age as u64);
        a.jmp_label(done);
        a.bind_text_label(fits);
    }
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, super::MAX_YOUNG_AGE as u64);
    a.jmp_label(done);

    // A fallback flip has no reliable live-size estimate. Under Old
    // pressure retain survivors longer, with hysteresis between flips.
    a.bind_text_label(no_cut);
    let limit = g.old_capacity - g.young_semi_bytes;
    let high = a.create_text_label();
    let pressure = a.create_text_label();
    // Do not carry the retry threshold through the hysteresis band.
    a.load_ptr(R::V0, R::V3, d(super::RT_PROMOTION_AGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, pressure);
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 1);
    a.bind_text_label(pressure);
    a.load_ptr(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.cmp_reg_u64(R::V0, 3 * limit / 4);
    a.jcc_label(C::AboveOrEqual, high);
    a.cmp_reg_u64(R::V0, limit / 2);
    a.jcc_label(C::Above, done);
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 1);
    a.jmp_label(done);
    a.bind_text_label(high);
    super::store_rt_imm(a, super::RT_PROMOTION_AGE, 2);
    a.bind_text_label(done);
}

/// Publish the pending object, then empty the scratch root (cell 0).
fn clear_scratch<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    a.call_label(l.publish_pending);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(RT_ALLOC_ROOT + REQUEST_VALUE), R::V0);
    root_step(a, l, RT_ALLOC_ROOT, ROOT_STORE);
}

const _: () = assert!(size_of::<MarkRecord>() == 168);
