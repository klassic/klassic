//! The M-G1/M-G2 allocator: the legacy `gc_alloc` ABI over `alloc_into`,
//! with close/bind refill, journal drains, evacuation on exhaustion and an
//! honest OOM.
use super::*;

pub(super) fn emit_alloc<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
    stress: bool,
) {
    let g = &l.geo;
    a.bind_text_label(l.alloc);
    a.push_reg(R::V3);
    load_runtime(a, runtime);
    if !stress {
        {
            // An ordinary allocation from an owned page needs no registry
            // lock (nor, with one mutator, any collector work: the checks
            // below send it to the slow path whenever a quantum, a finish
            // or a mark start could be due). A poll precedes the checks so
            // the page cannot flip between the capacity check and the bump.
            let slow = a.create_text_label();
            let fits = a.create_text_label();
            if let Some(hooks) = l.mutators {
                a.call_label(hooks.poll);
            }
            a.cmp_reg_imm32(R::V7, imm(MAX_PAYLOAD));
            a.jcc_label(C::Above, slow);
            let idle = a.create_text_label();
            a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, idle);
            a.load_ptr_disp32(R::V0, R::V3, d(sparse_old::OLD_ONLY));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, slow);
            a.load_ptr_disp32(R::V0, R::V3, d(RT_WORKER_ALIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, slow);
            // Old-only leaves this TLAB bound. Enter the slow path once
            // there is a finished scan to close under a rendezvous.
            a.load_ptr_disp32(R::V0, R::V3, d(RT_WORKER_DONE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, slow);
            a.jmp_label(fits);
            a.bind_text_label(idle);
            for field in [
                RT_RC_STAGE,
                RT_MARK_DONE,
                sparse_old::READY,
                mark::OLD_START_PENDING,
            ] {
                a.load_ptr_disp32(R::V0, R::V3, d(field));
                a.test_reg_reg(R::V0, R::V0);
                a.jcc_label(C::NotEqual, slow);
            }
            a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.cut));
            a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
            a.jcc_label(C::Equal, slow);
            a.load_ptr_disp32(R::V0, R::V3, d(RT_WORKER_ALIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, fits);
            mark::compare_trigger(a);
            a.jcc_label(C::Below, fits);
            // At the watermark either lane may start (`mark::trigger`).
            let old_lane = a.create_text_label();
            a.load_ptr_disp32(R::V0, R::V3, d(super::lane::YOUNG.active));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, old_lane);
            super::young_lane::unless_startable(a, old_lane);
            a.jmp_label(slow);
            a.bind_text_label(old_lane);
            a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.cut));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, fits);
            a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, fits);
            mark::skip_if_already_started(a, fits);
            a.jmp_label(slow);
            a.bind_text_label(fits);
            threads::TLAB_TOP.load(a, R::V0);
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, slow);
            // Max(16, align_up(size, 16)) plus the header. Using one
            // padding quantum extra is conservative for the fast-path test.
            a.add_reg_reg(R::V0, R::V7);
            a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>() + 16));
            threads::TLAB_END.load(a, R::V1);
            a.cmp_reg_reg(R::V0, R::V1);
            a.jcc_label(C::Above, slow);
            threads::ALLOC_SIZE.store(a, R::V7);
            threads::ALLOC_TAG.store(a, R::V6);
            a.call_label(l.alloc_raw);
            a.pop_reg(R::V3);
            a.ret();
            a.bind_text_label(slow);
        }
    }
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.enter_gate);
    }
    // Advance an open relocation phase by one bounded quantum (or, with a
    // worker, finish one it scanned); maybe start a mark cycle.
    a.push_reg(R::V7);
    a.push_reg(R::V6);
    a.store_ptr_disp32(R::V3, d(RT_RC_PACE), R::V7);
    a.call_label(l.quantum);
    mark::try_finish(a, l, &super::lane::OLD);
    if !stress {
        sparse_old::trigger(a, l);
    }
    mark::trigger(a, l);
    a.pop_reg(R::V6);
    a.pop_reg(R::V7);
    super::threads::ALLOC_SIZE.store(a, R::V7);
    // Legacy shape tags equal the builtin descriptor ids (1, 2, 4).
    super::threads::ALLOC_TAG.store(a, R::V6);
    if stress {
        // --gc-stress: evacuate before every allocation, so any reference
        // left outside a RootCell across an allocation is caught at once.
        a.call_label(l.collect);
    }
    a.call_label(l.alloc_raw);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.leave_gate);
    }
    a.pop_reg(R::V3);
    a.ret();
    identity::emit_fresh(a, l);

    // alloc_raw: V3 = runtime, size in alloc_size -> V0 = payload address.
    //
    // A bump allocation in the bound TLAB page. The header is complete
    // (payload size, descriptor, age record, PUBLISHED) before the page's
    // `allocated_top` moves past it, which is all the relocation scan and
    // the heap walk need; a fresh object carries the shared age-0 record.
    // (This used to go through `alloc_into` and a deferred publication:
    // several hundred instructions, a journal entry and a 168-byte mark
    // record per object.)
    let large = a.create_text_label();
    let no_space = a.create_text_label();
    let setup = a.create_text_label();
    a.bind_text_label(l.alloc_copy);
    a.mov_imm64(R::V0, 1); // reserve a copy without publishing its top
    a.jmp_label(setup);
    a.bind_text_label(l.alloc_raw);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(setup);
    threads::COPY_TOP.store(a, R::V0);
    super::threads::ALLOC_SIZE.load(a, R::V0);
    a.mov_imm64(R::V1, MAX_PAYLOAD);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, large);
    // Legacy shape tags equal the builtin descriptor ids: 1 raw bytes, 2
    // pointer record, 4 pointer list.
    let known = a.create_text_label();
    super::threads::ALLOC_TAG.load(a, R::V1);
    for tag in [1, 2, 4] {
        a.cmp_reg_imm8(R::V1, tag);
        a.jcc_label(C::Equal, known);
    }
    a.jmp_label(l.fail);
    a.bind_text_label(known);
    let attempt = a.create_text_label();
    let refill = a.create_text_label();
    let sized = a.create_text_label();
    let raw = a.create_text_label();
    let allocated = d(RT_CTX + offset_of!(MutatorContext, allocated_bytes));
    a.bind_text_label(attempt);
    // V2 = footprint = header + max(16, round_up(payload, 16)).
    super::threads::ALLOC_SIZE.load(a, R::V2);
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V2, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    // V6 = header address, V7 = new top.
    threads::TLAB_TOP.load(a, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, refill);
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    threads::TLAB_END.load(a, R::V1);
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::Above, refill);
    // Reference-bearing shapes hold whole words.
    super::threads::ALLOC_SIZE.load(a, R::V0);
    super::threads::ALLOC_TAG.load(a, R::V1);
    a.cmp_reg_imm8(R::V1, 1);
    a.jcc_label(C::Equal, raw);
    a.and_reg_imm32(R::V0, -8);
    a.bind_text_label(raw);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, descriptor_id)), R::V1);
    lea_rt(a, R::V0, RT_NURSERY);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, mark_record)), R::V0);
    threads::TLAB_TOP.store(a, R::V7);
    // Publish ordinary allocations immediately. A relocation copy publishes
    // its top only after it has a payload and has won the forwarding CAS
    // or become a filler.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V7, R::V1);
    let delay = a.create_text_label();
    let top_ready = a.create_text_label();
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, delay);
    a.call_label(l.fresh_identity);
    a.store_ptr_disp32(R::V6, identity::STATE, R::V0);
    threads::TLAB_PAGE.load(a, R::V8);
    a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V8, R::V7);
    a.jmp_label(top_ready);
    a.bind_text_label(delay);
    threads::COPY_TOP.store(a, R::V7);
    a.bind_text_label(top_ready);
    a.add_shared_word(R::V3, allocated, R::V2, R::V0);
    // V0 = the object's reference bits.
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>()));
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    super::threads::LAST_REF.store(a, R::V0);
    let copying = a.create_text_label();
    threads::COPY_TOP.load(a, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, copying);
    super::starts::publish(a, g, false);
    mark::alloc_black(a, l);
    a.bind_text_label(copying);
    decode(a, R::V0, R::V1);
    a.ret();
    // A relocation copy found the semispace full: answer null, and the
    // copier promotes the object instead (`copy.rs`).
    a.bind_text_label(no_space);
    a.mov_imm64(R::V0, 0);
    a.ret();
    emit_large(a, l, large);
    let closed = a.create_text_label();
    a.bind_text_label(l.close_tlab);
    threads::TLAB_PAGE.load(a, R::V6);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, closed);
    account_closed_young_page(a, R::V6, RT_YOUNG_MUTATOR_CLOSED_BYTES);
    threads::tlab_context(a);
    a.mov_imm64(R::V2, 1);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    a.mov_imm64(R::V0, 0);
    threads::TLAB_PAGE.store(a, R::V0);
    a.bind_text_label(closed);
    a.ret();
    // Refill: close the current page (if any) and bind the next prepared one.
    a.bind_text_label(refill);
    a.call_label(l.close_tlab);
    let have_page = a.create_text_label();
    if l.worker.is_some() {
        // The worker takes pages from the top: claim next_page by a CAS on
        // the packed bounds (next_page | copy_low << 32).
        let retry = a.create_text_label();
        let full = a.create_text_label();
        let claim = a.create_text_label();
        a.bind_text_label(retry);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_BOUNDS));
        a.mov_reg_reg(R::V1, R::V0);
        a.shl_reg_imm8(R::V1, 32);
        a.shr_reg_imm8(R::V1, 32);
        a.mov_reg_reg(R::V2, R::V0);
        a.shr_reg_imm8(R::V2, 32);
        a.cmp_reg_reg(R::V1, R::V2);
        a.jcc_label(C::AboveOrEqual, full);
        threads::COPY_TOP.load(a, R::V9);
        a.test_reg_reg(R::V9, R::V9);
        let mutator = a.create_text_label();
        a.jcc_label(C::Equal, mutator);
        // A copy leaves the final free page available for a new object.
        a.mov_reg_reg(R::V9, R::V2);
        a.sub_reg_reg(R::V9, R::V1);
        a.cmp_reg_imm32(R::V9, 2);
        a.jcc_label(C::Below, full);
        a.jmp_label(claim);
        // A mutator's own allocation stops at the Young capacity.
        a.bind_text_label(mutator);
        super::young_cap::if_reached(a, &l.geo, full);
        a.bind_text_label(claim);
        a.mov_reg_reg(R::V8, R::V0);
        a.mov_reg_reg(R::V6, R::V0);
        a.add_reg_imm32(R::V6, 1);
        a.mov_reg_reg(R::V7, R::V3);
        a.add_reg_imm32(R::V7, d(RT_BOUNDS));
        a.atomic_compare_exchange(R::V7, R::V6);
        a.cmp_reg_reg(R::V0, R::V8);
        a.jcc_label(C::NotEqual, retry);
        a.mov_reg_reg(R::V0, R::V1);
        a.jmp_label(have_page);
        a.bind_text_label(full);
    } else {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_NEXT_PAGE));
        a.load_ptr_disp32(R::V1, R::V3, d(RT_SPACE_END));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Below, have_page);
    }
    // The semispace is full: evacuate once; a second exhaustion (or one
    // while evacuating) means the live data does not fit.
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, no_space);
    a.call_label(l.collect);
    // Evacuation may have bound a to-space page into the TLAB already, so
    // retry the allocation instead of binding another page here.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, attempt);
    // Survivors still fill Young: one full collection makes both
    // generations destinations before the honest out-of-memory error.
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(super::RT_FORCE_FULL), R::V0);
    a.call_label(l.collect);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, l.oom);
    a.jmp_label(attempt);
    a.bind_text_label(have_page);
    // page = pages + index * 112 (= index*128 - index*16).
    a.mov_reg_reg(R::V6, R::V0);
    a.shl_reg_imm8(R::V6, 7);
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 4);
    a.sub_reg_reg(R::V6, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAGES));
    a.add_reg_reg(R::V6, R::V1);
    // The claim made the page ours: zero the payload its last reclamation
    // left (`reclaim::emit_clean_young_page`) before any object lands.
    a.push_reg(R::V0);
    a.call_label(l.clean_young_page);
    a.pop_reg(R::V0);
    a.add_reg_imm32(R::V0, 1);
    if l.mutators.is_some() {
        // Mutator copies can refill during another allocation. Publish the
        // largest bound, even if page reservations finish out of order.
        let retry = a.create_text_label();
        let sent = a.create_text_label();
        a.mov_reg_reg(R::V8, R::V0);
        lea_rt(a, R::V7, RT_NEXT_PAGE);
        a.bind_text_label(retry);
        a.atomic_load_acquire(R::V0, R::V7);
        a.cmp_reg_reg(R::V0, R::V8);
        a.jcc_label(C::AboveOrEqual, sent);
        a.mov_reg_reg(R::V1, R::V0);
        a.atomic_compare_exchange(R::V7, R::V8);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, retry);
        a.bind_text_label(sent);
    } else {
        a.store_ptr_disp32(R::V3, d(RT_NEXT_PAGE), R::V0);
    }
    super::threads::BIND_PAGE.store(a, R::V6);
    threads::tlab_context(a);
    a.mov_imm64(R::V2, 0);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    super::threads::BIND_PAGE.load(a, R::V0);
    threads::TLAB_PAGE.store(a, R::V0);
    count_background_page(a, l);
    a.jmp_label(attempt);
}

/// Pages bound for a mutator's own allocation (not for a copy it makes)
/// while a relocation phase is open, and while an Old mark is active:
/// evidence that the mutators progress during the background phases
/// (G02). Clobbers V0 and V1.
pub(super) const PHASE_PAGES: usize = offset_of!(Runtime, alloc_pages_phase_open);
pub(super) const MARK_PAGES: usize = offset_of!(Runtime, alloc_pages_mark_active);

fn count_background_page<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    let mark = a.create_text_label();
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, mark);
    copy::bump(a, PHASE_PAGES, R::V1);
    a.bind_text_label(mark);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    copy::bump(a, MARK_PAGES, R::V1);
    a.bind_text_label(done);
}

/// Add the published footprint of an about-to-close Young page. The
/// owner calls once, before replacing the page pointer. Clobbers V0/V1/V7.
pub(super) fn account_closed_young_page<E: PortableAsm>(a: &mut E, page: R, total: usize) {
    a.load_ptr_disp32(R::V0, page, d(offset_of!(AllocationPage, allocated_top)));
    a.load_ptr_disp32(R::V1, page, d(offset_of!(AllocationPage, start)));
    a.sub_reg_reg(R::V0, R::V1);
    a.add_shared_word(R::V3, d(total), R::V0, R::V7);
}

/// An object larger than a page (V0 = payload bytes, V3 = runtime)
/// allocates in the current Old half. Any kind can use a cleared extent,
/// whose payload is zero. Otherwise a CAS on `old_top` reserves space (the
/// worker promotes there too). In both cases, the
/// descriptor is written last, as for a promotion, so the relocation scan of
/// the promoted range parses it or waits. If Old cannot hold it, one full
/// collection is forced and the allocation retried in the new half.
/// Pointer record and list construction and updates use the field-store
/// barrier, so references to Young are registered even before the object's
/// first GC, wherever it was placed.
fn emit_large<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, entry: E::TextLabel) {
    let g = &l.geo;
    let supported = a.create_text_label();
    let attempt = a.create_text_label();
    let retry = a.create_text_label();
    let wait = a.create_text_label();
    let collect = a.create_text_label();
    let allocated_header = a.create_text_label();
    let allocated = d(RT_CTX + offset_of!(MutatorContext, allocated_bytes));
    a.bind_text_label(entry);
    a.mov_imm64(R::V1, g.max_large_payload);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, l.too_large);
    super::threads::ALLOC_TAG.load(a, R::V1);
    for tag in [1, 2] {
        a.cmp_reg_imm8(R::V1, tag);
        a.jcc_label(C::Equal, supported);
    }
    a.cmp_reg_imm8(R::V1, 4);
    a.jcc_label(C::NotEqual, l.too_large);
    a.bind_text_label(supported);
    threads::COPY_TOP.load(a, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, l.fail);
    a.mov_imm64(R::V0, 0);
    super::threads::LARGE_RETRY.store(a, R::V0);
    a.bind_text_label(attempt);
    // Old to-space belongs to the in-flight relocation until it closes.
    // Keep this allocation's request across the collector's copy calls.
    let settled = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, wait);
    super::old_reuse::wait_if_preparing(a, wait);
    a.jmp_label(settled);
    a.bind_text_label(wait);
    threads::ALLOC_SIZE.load(a, R::V0);
    a.push_reg(R::V0);
    threads::ALLOC_TAG.load(a, R::V0);
    a.push_reg(R::V0);
    super::stall::emit(a, l, super::stall::Cause::LargeAllocation);
    a.pop_reg(R::V0);
    threads::ALLOC_TAG.store(a, R::V0);
    a.pop_reg(R::V0);
    threads::ALLOC_SIZE.store(a, R::V0);
    a.bind_text_label(settled);
    // V2 = footprint.
    super::threads::ALLOC_SIZE.load(a, R::V2);
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    super::old_reuse::take(a, l, allocated_header);
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    // Allocation stops at the capacity: the reserve is for copies.
    super::reserve::load_capacity_end(a, g, R::V9);
    a.cmp_reg_reg(R::V7, R::V9);
    a.jcc_label(C::Above, collect);
    if l.worker.is_some() {
        a.mov_reg_reg(R::V0, R::V6);
        a.atomic_compare_exchange(R::V8, R::V7);
        a.cmp_reg_reg(R::V0, R::V6);
        a.jcc_label(C::NotEqual, retry);
    } else {
        a.store_ptr_disp32(R::V3, d(RT_OLD_TOP), R::V7);
    }
    a.bind_text_label(allocated_header);
    // V8 = header address, V6 = header offset.
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    super::threads::ALLOC_SIZE.load(a, R::V0);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
    lea_rt(a, R::V0, RT_SURVIVOR);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, mark_record)), R::V0);
    a.call_label(l.fresh_identity);
    a.store_ptr_disp32(R::V8, identity::STATE, R::V0);
    super::threads::ALLOC_TAG.load(a, R::V0);
    a.add_reg_imm32(R::V8, d(offset_of!(ObjectHeader, descriptor_id)));
    a.atomic_store_release(R::V8, R::V0);
    a.add_shared_word(R::V3, allocated, R::V2, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>()));
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    super::threads::LAST_REF.store(a, R::V0);
    super::old_reuse::record(a, g);
    if l.discard_payload.is_some() {
        super::starts::protect_old_header(a, g);
    }
    super::starts::publish(a, g, l.worker.is_some());
    mark::alloc_black(a, l);
    mark::latch_old_pressure(a, l);
    decode(a, R::V0, R::V1);
    a.ret();
    // Old is full: force one full collection, then the object must fit.
    a.bind_text_label(collect);
    // Finish reclamation before forcing a flip. A prepared extent may
    // satisfy the request itself or extend the bump room at the tail.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, wait);
    a.call_label(l.trim_old_tail);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, attempt);
    super::threads::LARGE_RETRY.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.old_full);
    a.mov_imm64(R::V0, 1);
    super::threads::LARGE_RETRY.store(a, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_FORCE_FULL), R::V0);
    a.call_label(l.collect);
    a.jmp_label(attempt);
}

fn source_access<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, op: u64) {
    a.load_ptr_disp32(R::V7, R::V3, d(RT_PENDING_CELL));
    lea_rt(a, R::V6, RT_ACCESS);
    a.mov_imm64(R::V2, op);
    a.call_label(l.source_access);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
}

/// ENTER the pending object's source guard, publish readiness, EXIT.
pub(super) fn emit_publish_pending<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let done = a.create_text_label();
    a.bind_text_label(l.publish_pending);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PENDING_REF));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    let access = |field: usize| d(RT_ACCESS + field);
    let publish = |field: usize| d(RT_PUBLISH + field);
    let lease = |field: usize| d(RT_PUBLISH + offset_of!(GuardedMarkPrepare, lease) + field);
    lea_rt(a, R::V1, RT_CTX);
    a.store_ptr_disp32(
        R::V3,
        access(offset_of!(SourceAccessRequest, context)),
        R::V1,
    );
    a.store_ptr_disp32(
        R::V3,
        publish(offset_of!(GuardedMarkPrepare, reference)),
        R::V0,
    );
    a.shr_reg_imm8(R::V0, 16);
    a.store_ptr_disp32(
        R::V3,
        access(offset_of!(SourceAccessRequest, source_offset)),
        R::V0,
    );
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PENDING_PAGE));
    a.store_ptr_disp32(R::V3, publish(offset_of!(GuardedMarkPrepare, page)), R::V1);
    a.store_ptr_disp32(R::V3, lease(offset_of!(MetadataLeaseRequest, page)), R::V1);
    a.load_ptr_disp32(R::V1, R::V1, d(offset_of!(AllocationPage, incarnation)));
    a.store_ptr_disp32(
        R::V3,
        access(offset_of!(SourceAccessRequest, incarnation)),
        R::V1,
    );
    a.store_ptr_disp32(
        R::V3,
        lease(offset_of!(MetadataLeaseRequest, incarnation)),
        R::V1,
    );
    a.mov_imm64(R::V1, PUBLISH_LEASE_TOKEN);
    a.store_ptr_disp32(R::V3, lease(offset_of!(MetadataLeaseRequest, token)), R::V1);
    lea_rt(a, R::V1, RT_ACCESS);
    a.store_ptr_disp32(R::V3, publish(offset_of!(GuardedMarkPrepare, scope)), R::V1);
    source_access(a, l, SOURCE_ENTER);
    lea_rt(a, R::V7, RT_PUBLISH);
    a.call_label(l.publish);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    source_access(a, l, SOURCE_EXIT);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_PENDING_REF), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PUBLISHED));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_PUBLISHED), R::V0);
    a.bind_text_label(done);
    a.ret();
}

/// How long one `idle_assist` call may help: lock holds of at most a time
/// budget (`pace.rs`) and `pace::STALL_CAP` units each, with the CPU given
/// away between holds that found nothing to trace.
const IDLE_NS: i32 = 1_000_000;
const IDLE_DEADLINE: usize = std::mem::offset_of!(Runtime, idle_rounds);
pub(super) const IDLE_QUANTA: usize = std::mem::offset_of!(Runtime, idle_quanta);
pub(super) const IDLE_DRAINED: usize = std::mem::offset_of!(Runtime, idle_drained);
pub(super) const IDLE_FINISHES: usize = std::mem::offset_of!(Runtime, idle_finishes);

/// `idle_assist`: a mutator about to block in `sleep` helps the active
/// Old mark, as an allocation does at its watermark (`worker::mark_handoff`),
/// for at most `IDLE_NS`, and then validates
/// it if it drained (`mark::try_finish`). An Old mark is otherwise
/// validated only from an allocation's slow path, so a program that went
/// to sleep with one still tracing kept its dead Old extents until it
/// allocated again. Relocation and reclamation stay with the workers.
/// With V0 = 0 it only validates a mark the workers drained. Returns
/// V0 = 1 while an Old mark is still active afterwards, so the caller
/// sleeps in short slices and calls again with V0 = 0; 0 otherwise. Preserves every
/// other register.
pub(super) fn emit_idle_assist<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    a.bind_text_label(l.idle_assist);
    let Some(w) = &l.worker else {
        a.mov_imm64(R::V0, 0);
        a.ret();
        return;
    };
    let saved = [
        R::V1,
        R::V2,
        R::V3,
        R::V6,
        R::V7,
        R::V8,
        R::V9,
        R::V10,
        R::V11,
    ];
    // Ten words keep the stack as aligned as at the call.
    a.push_reg(R::V1);
    for reg in saved {
        a.push_reg(reg);
    }
    load_runtime(a, runtime);
    a.push_reg(R::V0);
    a.push_reg(R::V0);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.enter_gate);
    }
    let round = a.create_text_label();
    let finish = a.create_text_label();
    let out = a.create_text_label();
    let drained = a.create_text_label();
    // V0 = 0: only validate a drained mark (kept across the gate).
    let check_only = a.create_text_label();
    let deadline = a.create_text_label();
    a.pop_reg(R::V0);
    a.pop_reg(R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, check_only);
    super::pace::monotonic_ns(a);
    a.add_reg_imm32(R::V0, IDLE_NS);
    a.jmp_label(deadline);
    a.bind_text_label(check_only);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(deadline);
    a.store_ptr_disp32(R::V3, d(IDLE_DEADLINE), R::V0);
    a.bind_text_label(round);
    for (flag, idle_when) in [
        (RT_MARK_ACTIVE, C::Equal),
        (RT_MARK_DONE, C::NotEqual),
        (RT_PHASE_OPEN, C::NotEqual),
        (super::RT_RC_STAGE, C::NotEqual),
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(idle_when, finish);
    }
    super::pace::monotonic_ns(a);
    a.load_ptr_disp32(R::V1, R::V3, d(IDLE_DEADLINE));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, finish);
    super::pause::begin(a, l);
    super::worker::lock(a, l);
    super::pace::arm(a);
    super::pace::assist_begin(a, l, super::pace::Kind::Mark);
    // The workers had the lock in between.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, out);
    copy::bump(a, IDLE_QUANTA, R::V0);
    let mark_loop = w.mark_loop;
    super::pace::run(
        a,
        RT_BUDGET,
        Some(super::pace::STALL_CAP),
        super::pace::CHUNK,
        |a| a.call_label(mark_loop),
        drained,
    );
    // A hold that left budget unspent waited for another tracer.
    let waited = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_BUDGET));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, waited);
    a.jmp_label(out);
    a.bind_text_label(drained);
    mark::complete(a, g, &super::lane::OLD);
    copy::bump(a, IDLE_DRAINED, R::V0);
    a.bind_text_label(out);
    super::pace::assist_end(a, l);
    super::worker::unlock(a, l);
    super::pause::end(a, l, RT_PAUSE_MAX_QUANTUM);
    a.jmp_label(round);
    a.bind_text_label(waited);
    super::pace::assist_end(a, l);
    super::worker::unlock(a, l);
    super::pause::end(a, l, RT_PAUSE_MAX_QUANTUM);
    a.call_label(w.hooks.relax);
    a.jmp_label(round);
    a.bind_text_label(finish);
    let validated = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, validated);
    mark::try_finish(a, l, &super::lane::OLD);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, validated);
    copy::bump(a, IDLE_FINISHES, R::V0);
    a.bind_text_label(validated);
    if let Some(hooks) = l.mutators {
        a.call_label(hooks.leave_gate);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_ACTIVE));
    a.test_reg_reg(R::V0, R::V0);
    let inactive = a.create_text_label();
    a.jcc_label(C::Equal, inactive);
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(inactive);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.pop_reg(R::V1);
    a.ret();
}
