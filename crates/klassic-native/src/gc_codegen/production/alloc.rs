//! The M-G1/M-G2 allocator: the legacy `gc_alloc` ABI over `alloc_into`,
//! with close/bind refill, journal drains, evacuation on exhaustion and an
//! honest OOM.
use super::*;

pub(super) const LARGE_TRACE_RETRY: i8 = 1;
const LARGE_SPARSE_RETRY: i8 = 2;
pub(super) const LARGE_FULL_RETRY: i8 = 3;
/// The largest object that `beside_young_collection` places.
const MAX_BESIDE_BYTES: u64 = 16 << 20;

/// In `COPY_TOP`: `refill_tlab` binds a page and allocates nothing. Like a
/// copy, it never collects. No address is that low.
const REFILL_ONLY: u64 = 2;

/// Bind another page while the other mutators go on allocating: a turn at the
/// registry gate for every page costs more than filling the page. Pages are
/// claimed one by one in any case, since copies need them too. Jump to `slow`,
/// with V6 and V7 unchanged, when a collection may be due or no page is left.
fn refill_ungated<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, slow: E::TextLabel) {
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, slow);
    a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, slow);
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    super::director::earliest(a, &l.geo, R::V1, R::V2);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, slow);
    a.push_reg(R::V7);
    a.push_reg(R::V6);
    a.call_label(l.refill_tlab);
    // The next copy would take what is left there for a top to publish.
    a.mov_imm64(R::V1, 0);
    threads::COPY_TOP.store(a, R::V1);
    a.pop_reg(R::V6);
    a.pop_reg(R::V7);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, slow);
}

/// The common allocation: V7 payload bytes and V6 shape tag in a bound TLAB
/// page with room, else `slow` with both unchanged. Leaves the payload
/// address in V0. The order of the writes is the one of `alloc_raw`, which
/// also serves copies, refills and large objects.
fn emit_bump<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, slow: E::TextLabel) {
    let g = &l.geo;
    let known = a.create_text_label();
    let sized = a.create_text_label();
    let raw = a.create_text_label();
    for tag in [1, 2, 4] {
        a.cmp_reg_imm8(R::V6, tag);
        a.jcc_label(C::Equal, known);
    }
    a.jmp_label(slow);
    a.bind_text_label(known);
    // V2 = header address, V9 = footprint, V8 = new top.
    threads::TLAB_TOP.load(a, R::V2);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, slow);
    a.mov_reg_reg(R::V9, R::V7);
    a.add_reg_imm32(R::V9, 15);
    a.and_reg_imm32(R::V9, -16);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V9, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V9, d(size_of::<ObjectHeader>()));
    a.mov_reg_reg(R::V8, R::V2);
    a.add_reg_reg(R::V8, R::V9);
    threads::TLAB_END.load(a, R::V1);
    a.cmp_reg_reg(R::V8, R::V1);
    a.jcc_label(C::Above, slow);
    // Reference-bearing shapes hold whole words.
    a.cmp_reg_imm8(R::V6, 1);
    a.jcc_label(C::Equal, raw);
    a.and_reg_imm32(R::V7, -8);
    a.bind_text_label(raw);
    super::header::store_new(a, R::V2, R::V7, 0);
    a.store_ptr(R::V2, d(offset_of!(ObjectHeader, descriptor_id)), R::V6);
    threads::TLAB_TOP.store(a, R::V8);
    // The object is complete: move the page's published top past it.
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V8, R::V1);
    threads::TLAB_PAGE.load(a, R::V7);
    a.add_reg_imm32(R::V7, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V7, R::V8);
    threads::ALLOCATED.load(a, R::V0);
    a.add_reg_reg(R::V0, R::V9);
    threads::ALLOCATED.store(a, R::V0);
    // V0 = the object's reference bits.
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>()));
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    super::starts::publish(a, g, false);
    mark::alloc_black(a, l);
    decode(a, R::V0, R::V1);
}

/// The shortest way to a new object, in a program without managed threads: V7
/// payload bytes and V6 shape tag as in `alloc`, which gets them unchanged at
/// `slow` if this cannot serve them. Keeps every register but V0, which has the
/// payload address.
///
/// `alloc` asks on every call whether the collector needs something. Only the
/// mutator's own call of `alloc` starts a relocation or a trace, though, and what
/// the worker has finished can wait until the page is full. So `alloc` opens
/// the rest of a page once it has asked, and closes it when it comes there again.
pub(crate) fn emit_in_window<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
    slow: E::TextLabel,
) {
    const HEADER: i32 = size_of::<ObjectHeader>() as i32;
    let saved = [R::V1, R::V2, R::V3, R::V8];
    let full = a.create_text_label();
    let raw = a.create_text_label();
    for reg in saved {
        a.push_reg(reg);
    }
    load_runtime(a, runtime);
    // V2 = header address, V8 = new top.
    a.cmp_reg_imm32(R::V7, imm(MAX_PAYLOAD));
    a.jcc_label(C::Above, full);
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, full);
    threads::TLAB_TOP.load(a, R::V2);
    a.mov_reg_reg(R::V8, R::V7);
    a.add_reg_imm32(R::V8, HEADER + 15);
    a.and_reg_imm32(R::V8, -16);
    a.add_reg_reg(R::V8, R::V2);
    threads::WINDOW.load(a, R::V1);
    a.cmp_reg_reg(R::V8, R::V1);
    a.jcc_label(C::Above, full);
    // Reference-bearing shapes hold whole words.
    a.mov_reg_reg(R::V0, R::V7);
    a.cmp_reg_imm8(R::V6, 1);
    a.jcc_label(C::Equal, raw);
    a.and_reg_imm32(R::V0, -8);
    a.bind_text_label(raw);
    super::header::store_new(a, R::V2, R::V0, 0);
    a.store_ptr(R::V2, d(offset_of!(ObjectHeader, descriptor_id)), R::V6);
    threads::TLAB_TOP.store(a, R::V8);
    threads::ALLOCATED.load(a, R::V0);
    a.add_reg_reg(R::V0, R::V8);
    a.sub_reg_reg(R::V0, R::V2);
    threads::ALLOCATED.store(a, R::V0);
    // The object is complete: move the page's published top past it.
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V8, R::V1);
    threads::TLAB_PAGE.load(a, R::V0);
    a.add_reg_imm32(R::V0, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V0, R::V8);
    a.mov_reg_reg(R::V0, R::V2);
    a.add_reg_imm32(R::V0, HEADER);
    // Its start, as in `starts::publish`, at the offset V2.
    a.mov_reg_reg(R::V2, R::V0);
    a.sub_reg_reg(R::V2, R::V1);
    starts::location(a, l.geo.layout.object_starts, R::V2, R::V2, R::V8);
    a.load_ptr(R::V1, R::V2, 0);
    a.or_reg_reg(R::V1, R::V8);
    a.atomic_store_release(R::V2, R::V1);
    let restored: Vec<R> = saved.into_iter().rev().collect();
    for reg in &restored {
        a.pop_reg(*reg);
    }
    a.ret();
    a.bind_text_label(full);
    for reg in &restored {
        a.pop_reg(*reg);
    }
    a.jmp_label(slow);
}

/// Behind an allocation from the TLAB page that V0, the new object, does not
/// need any more: open the rest of the page, unless there is no worker or a
/// Young trace wants the objects marked one by one. An open relocation is no
/// obstacle: whether the worker is done or falls behind is asked once a page,
/// and `unless_behind` keeps a margin of several pages.
fn open_window<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if l.mutators.is_some() || l.worker.is_none() {
        return;
    }
    let closed = a.create_text_label();
    let open = a.create_text_label();
    a.push_reg(R::V0);
    a.load_ptr(R::V1, R::V3, d(RT_WORKER_ALIVE));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, closed);
    a.load_ptr(R::V1, R::V3, d(super::lane::YOUNG.active));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, open);
    threads::BLACK_PAGE.load(a, R::V1);
    a.load_ptr(R::V0, R::V3, d(super::young_lane::STARTED));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::NotEqual, closed);
    a.bind_text_label(open);
    threads::TLAB_END.load(a, R::V1);
    threads::WINDOW.store(a, R::V1);
    a.bind_text_label(closed);
    a.pop_reg(R::V0);
}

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
        if l.mutators.is_none() {
            a.mov_imm64(R::V0, 0);
            threads::WINDOW.store(a, R::V0);
        }
        {
            // An ordinary allocation from an owned page needs no registry
            // lock (nor, with one mutator, any collector work: the checks
            // below send it to the slow path whenever a quantum, a finish
            // or a mark start could be due). A poll precedes the checks so
            // the page cannot flip between the capacity check and the bump.
            let slow = a.create_text_label();
            let fits = a.create_text_label();
            let paid = a.create_text_label();
            if let Some(hooks) = l.mutators {
                a.call_label(hooks.poll);
            }
            a.cmp_reg_imm32(R::V7, imm(MAX_PAYLOAD));
            a.jcc_label(C::Above, slow);
            let idle = a.create_text_label();
            a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, idle);
            // The worker does the relocation. Enter the slow path, where all
            // threads wait for each other, only to close a finished scan
            // under a rendezvous, or to help with one that falls behind.
            a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, slow);
            a.load_ptr(R::V0, R::V3, d(RT_WORKER_DONE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, slow);
            // Old-only leaves this TLAB bound.
            a.load_ptr(R::V0, R::V3, d(sparse_old::OLD_ONLY));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, fits);
            super::worker::unless_behind(a, fits);
            super::worker::if_paid(a, paid);
            a.jmp_label(slow);
            // Without a window for the rest of the page, which is not paid.
            a.bind_text_label(paid);
            emit_bump(a, l, slow);
            a.pop_reg(R::V3);
            a.ret();
            a.bind_text_label(idle);
            // A reclamation job is the worker's too, until space runs short.
            // Meanwhile only a Young trace can start.
            let no_job = a.create_text_label();
            let watermark = a.create_text_label();
            a.load_ptr(R::V0, R::V3, d(RT_RC_STAGE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, no_job);
            a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, slow);
            super::worker::unless_reclaim_short(a, watermark);
            super::worker::if_paid(a, paid);
            a.jmp_label(slow);
            a.bind_text_label(no_job);
            for field in [RT_MARK_DONE, sparse_old::READY, mark::OLD_START_PENDING] {
                a.load_ptr(R::V0, R::V3, d(field));
                a.test_reg_reg(R::V0, R::V0);
                a.jcc_label(C::NotEqual, slow);
            }
            a.load_ptr(R::V0, R::V3, d(super::lane::OLD.cut));
            a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
            a.jcc_label(C::Equal, slow);
            a.load_ptr(R::V0, R::V3, d(RT_WORKER_ALIVE));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, fits);
            a.bind_text_label(watermark);
            mark::compare_trigger(a);
            a.jcc_label(C::Below, fits);
            // At the watermark either lane may start (`mark::trigger`).
            let old_lane = a.create_text_label();
            a.load_ptr(R::V0, R::V3, d(super::lane::YOUNG.active));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, old_lane);
            super::young_lane::unless_startable(a, old_lane);
            a.jmp_label(slow);
            a.bind_text_label(old_lane);
            for flag in [super::lane::OLD.cut, RT_MARK_ACTIVE, RT_RC_STAGE] {
                a.load_ptr(R::V0, R::V3, d(flag));
                a.test_reg_reg(R::V0, R::V0);
                a.jcc_label(C::NotEqual, fits);
            }
            mark::skip_if_already_started(a, fits);
            a.jmp_label(slow);
            a.bind_text_label(fits);
            let full = a.create_text_label();
            emit_bump(a, l, full);
            open_window(a, l);
            a.pop_reg(R::V3);
            a.ret();
            a.bind_text_label(full);
            if l.mutators.is_some() && l.worker.is_some() {
                refill_ungated(a, l, slow);
                emit_bump(a, l, slow);
                a.pop_reg(R::V3);
                a.ret();
            }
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
    a.store_ptr(R::V3, d(RT_RC_PACE), R::V7);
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
    let refill = a.create_text_label();
    a.bind_text_label(l.alloc_copy);
    a.mov_imm64(R::V0, 1); // reserve a copy without publishing its top
    a.jmp_label(setup);
    a.bind_text_label(l.refill_tlab);
    a.mov_imm64(R::V0, REFILL_ONLY);
    threads::COPY_TOP.store(a, R::V0);
    a.jmp_label(refill);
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
    let sized = a.create_text_label();
    let raw = a.create_text_label();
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
    super::header::store_new(a, R::V6, R::V0, 0);
    a.store_ptr(R::V6, d(offset_of!(ObjectHeader, descriptor_id)), R::V1);
    threads::TLAB_TOP.store(a, R::V7);
    // Publish ordinary allocations immediately. A relocation copy publishes
    // its top only after it has a payload and has won the forwarding CAS
    // or become a filler.
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V7, R::V1);
    let delay = a.create_text_label();
    let top_ready = a.create_text_label();
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, delay);
    threads::TLAB_PAGE.load(a, R::V8);
    a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V8, R::V7);
    a.jmp_label(top_ready);
    a.bind_text_label(delay);
    threads::COPY_TOP.store(a, R::V7);
    a.bind_text_label(top_ready);
    threads::ALLOCATED.load(a, R::V0);
    a.add_reg_reg(R::V0, R::V2);
    threads::ALLOCATED.store(a, R::V0);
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
    // The mutator's own copies come here too, between two allocations.
    if l.mutators.is_none() {
        a.mov_imm64(R::V0, 0);
        threads::WINDOW.store(a, R::V0);
    }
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
        if !stress {
            super::director::maybe_collect(a, l);
        }
        // The worker takes pages from the top: claim next_page by a CAS on
        // the packed bounds (next_page | copy_low << 32).
        let retry = a.create_text_label();
        let full = a.create_text_label();
        let claim = a.create_text_label();
        a.bind_text_label(retry);
        a.load_ptr(R::V0, R::V3, d(RT_BOUNDS));
        a.mov_reg_reg(R::V1, R::V0);
        a.shl_reg_imm8(R::V1, 32);
        a.shr_reg_imm8(R::V1, 32);
        a.mov_reg_reg(R::V2, R::V0);
        a.shr_reg_imm8(R::V2, 32);
        a.cmp_reg_reg(R::V1, R::V2);
        a.jcc_label(C::AboveOrEqual, full);
        threads::COPY_TOP.load(a, R::V9);
        a.test_reg_reg(R::V9, R::V9);
        a.jcc_label(C::Equal, claim);
        // A copy leaves the final free page available for a new object.
        a.mov_reg_reg(R::V9, R::V2);
        a.sub_reg_reg(R::V9, R::V1);
        a.cmp_reg_imm32(R::V9, 2);
        a.jcc_label(C::Below, full);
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
        a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
        a.load_ptr(R::V1, R::V3, d(RT_SPACE_END));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Below, have_page);
    }
    // The semispace is full: evacuate once; a second exhaustion (or one
    // while evacuating) means the live data does not fit.
    threads::COPY_TOP.load(a, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, no_space);
    if !stress {
        super::young_size::extend(a, l, attempt);
    }
    a.call_label(l.collect);
    // Evacuation may have bound a to-space page into the TLAB already, so
    // retry the allocation instead of binding another page here.
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, attempt);
    // Survivors still fill Young. Retry with all survivors promoted when
    // Old can reserve room for them.
    super::store_rt_imm(a, super::collect::TENURE_YOUNG, 1);
    a.call_label(l.collect);
    a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, l.oom);
    a.jmp_label(attempt);
    a.bind_text_label(have_page);
    super::scan::page_ptr(a, R::V6, R::V0, R::V1);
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
        a.store_ptr(R::V3, d(RT_NEXT_PAGE), R::V0);
    }
    super::threads::BIND_PAGE.store(a, R::V6);
    threads::tlab_context(a);
    a.mov_imm64(R::V2, 0);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    super::threads::BIND_PAGE.load(a, R::V6);
    threads::TLAB_PAGE.store(a, R::V6);
    mark::blacken_page(a, l);
    threads::COPY_TOP.load(a, R::V0);
    a.cmp_reg_imm8(R::V0, REFILL_ONLY as i8);
    a.jcc_label(C::NotEqual, attempt);
    a.ret();
}

/// Add the published footprint of an about-to-close Young page. The
/// owner calls once, before replacing the page pointer. Clobbers V0/V1/V7.
pub(super) fn account_closed_young_page<E: PortableAsm>(a: &mut E, page: R, total: usize) {
    a.load_ptr(R::V0, page, d(offset_of!(AllocationPage, allocated_top)));
    a.load_ptr(R::V1, page, d(offset_of!(AllocationPage, start)));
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
    let bump = a.create_text_label();
    // Old tracing treats even unreachable Young wrappers as roots. When
    // large allocations grow Old much faster than their wrappers fill Young,
    // retire those wrappers before another Old trace has to retain them.
    // Count reused bytes as well: those allocations also have wrappers.
    if l.worker.is_some() && g.old_capacity >= super::geometry::MAX_OLD_TRIGGER {
        let proceed = a.create_text_label();
        // This is an opportunistic flip. Never wait for another relocation
        // or for background clearing just to collect the wrappers early.
        for field in [RT_PHASE_OPEN, RT_RC_STAGE] {
            a.load_ptr(R::V0, R::V3, d(field));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, proceed);
        }
        threads::LARGE_RETRY.load(a, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, proceed);
        mark::old_usage(a, R::V0, R::V1);
        a.load_ptr(R::V1, R::V3, d(offset_of!(Runtime, old_used_at_young_flip)));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Below, proceed);
        a.sub_reg_reg(R::V0, R::V1);
        a.cmp_reg_u64(R::V0, super::geometry::MAX_OLD_TRIGGER / 2);
        a.jcc_label(C::Below, proceed);
        a.load_ptr(R::V0, R::V3, d(RT_NEXT_PAGE));
        a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Equal, proceed);
        a.call_label(l.collect);
        a.bind_text_label(proceed);
    }
    beside_young_collection(a, l, bump);
    // Old to-space belongs to the in-flight relocation until it closes.
    // Keep this allocation's request across the collector's copy calls.
    let settled = a.create_text_label();
    a.load_ptr(R::V0, R::V3, d(RT_PHASE_OPEN));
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
    a.bind_text_label(bump);
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.bind_text_label(retry);
    a.load_ptr(R::V6, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    // Allocation stops at the capacity: the reserve is for copies.
    super::reserve::load_capacity_end(a, g, R::V9);
    a.cmp_reg_reg(R::V7, R::V9);
    a.jcc_label(C::Above, collect);
    super::on_demand::ensure_old(a, l, R::V7);
    if l.worker.is_some() {
        a.mov_reg_reg(R::V0, R::V6);
        a.atomic_compare_exchange(R::V8, R::V7);
        a.cmp_reg_reg(R::V0, R::V6);
        a.jcc_label(C::NotEqual, retry);
    } else {
        a.store_ptr(R::V3, d(RT_OLD_TOP), R::V7);
    }
    a.bind_text_label(allocated_header);
    // V8 = header address, V6 = header offset.
    a.load_ptr(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    super::threads::ALLOC_SIZE.load(a, R::V0);
    super::header::store_new(a, R::V8, R::V0, 1);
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
    // Old is full. Finish an Old trace and try its prepared relocation
    // before falling back to one Full collection.
    a.bind_text_label(collect);
    // After Full relocation the new half contains only survivors. Clearing
    // the retired half cannot create space in this one.
    super::threads::LARGE_RETRY.load(a, R::V0);
    a.cmp_reg_imm8(R::V0, LARGE_FULL_RETRY);
    a.jcc_label(C::Equal, l.old_full);
    // Finish reclamation before forcing a flip. A prepared extent may
    // satisfy the request itself or extend the bump room at the tail.
    a.load_ptr(R::V0, R::V3, d(RT_RC_STAGE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, wait);
    a.call_label(l.trim_old_tail);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, attempt);
    super::threads::LARGE_RETRY.load(a, R::V0);
    if let Some(w) = &l.worker {
        let full = a.create_text_label();
        let mark = a.create_text_label();
        let finish = a.create_text_label();
        a.cmp_reg_imm8(R::V0, LARGE_SPARSE_RETRY);
        a.jcc_label(C::Equal, full);
        a.load_ptr(R::V0, R::V3, d(super::sparse_old::READY));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, mark);
        a.mov_imm64(R::V0, LARGE_SPARSE_RETRY as u64);
        super::threads::LARGE_RETRY.store(a, R::V0);
        a.call_label(l.collect_old);
        a.jmp_label(attempt);

        a.bind_text_label(mark);
        a.load_ptr(R::V0, R::V3, d(super::lane::OLD.cut));
        a.cmp_reg_imm8(R::V0, mark::CUT_SWEEP_PENDING);
        a.jcc_label(C::Equal, finish);
        a.load_ptr(R::V0, R::V3, d(RT_MARK_ACTIVE));
        a.test_reg_reg(R::V0, R::V0);
        let active = a.create_text_label();
        a.jcc_label(C::NotEqual, active);
        super::threads::LARGE_RETRY.load(a, R::V0);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, full);
        a.load_ptr(R::V0, R::V3, d(RT_MARK_VALID));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, full);
        a.mov_imm64(R::V0, LARGE_TRACE_RETRY as u64);
        super::threads::LARGE_RETRY.store(a, R::V0);
        super::store_rt_imm(a, mark::OLD_START_PENDING, 1);
        a.call_label(w.mark_start);
        a.jmp_label(attempt);

        a.bind_text_label(active);
        a.load_ptr(R::V0, R::V3, d(RT_MARK_DONE));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, finish);
        a.mov_imm64(R::V0, LARGE_TRACE_RETRY as u64);
        super::threads::LARGE_RETRY.store(a, R::V0);
        a.jmp_label(wait);
        a.bind_text_label(finish);
        a.mov_imm64(R::V0, LARGE_TRACE_RETRY as u64);
        super::threads::LARGE_RETRY.store(a, R::V0);
        a.call_label(w.mark_finish);
        a.jmp_label(attempt);
        a.bind_text_label(full);
    }
    a.mov_imm64(R::V0, LARGE_FULL_RETRY as u64);
    super::threads::LARGE_RETRY.store(a, R::V0);
    super::store_rt_imm(a, RT_FORCE_FULL, 1);
    a.call_label(l.collect);
    a.jmp_label(attempt);
}

/// Jump to `bump`, with V2 = the footprint, if a large object can go behind the
/// Old frontier while a Young collection relocates or reclaims: then its
/// thread need not wait for the whole collection. Workers promote there in the
/// same way, by a CAS on `old_top`, and the scan of the promoted range takes
/// objects of any size. Old must have room for whatever Young can still
/// promote, and an object that the closing pause could have to scan is bounded.
/// Clobbers V0..V2 and V6..V9.
fn beside_young_collection<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    bump: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let g = &l.geo;
    let open = a.create_text_label();
    let no = a.create_text_label();
    for flag in [RT_PHASE_OPEN, RT_RC_STAGE] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, open);
    }
    a.jmp_label(no);
    a.bind_text_label(open);
    for flag in [super::RT_FULL, sparse_old::LIMIT, sparse_old::OLD_ONLY] {
        a.load_ptr(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, no);
    }
    threads::ALLOC_SIZE.load(a, R::V2);
    a.cmp_reg_u64(R::V2, MAX_BESIDE_BYTES);
    a.jcc_label(C::Above, no);
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    super::reserve::load_capacity_end(a, g, R::V9);
    a.load_ptr(R::V6, R::V3, d(RT_OLD_TOP));
    a.add_reg_reg(R::V6, R::V2);
    a.mov_imm64(R::V0, 2 * g.young_semi_bytes);
    a.add_reg_reg(R::V6, R::V0);
    a.cmp_reg_reg(R::V6, R::V9);
    a.jcc_label(C::Below, bump);
    a.bind_text_label(no);
}

fn source_access<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, op: u64) {
    a.load_ptr(R::V7, R::V3, d(RT_PENDING_CELL));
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
    a.load_ptr(R::V0, R::V3, d(RT_PENDING_REF));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    let access = |field: usize| d(RT_ACCESS + field);
    let publish = |field: usize| d(RT_PUBLISH + field);
    let lease = |field: usize| d(RT_PUBLISH + offset_of!(GuardedMarkPrepare, lease) + field);
    lea_rt(a, R::V1, RT_CTX);
    a.store_ptr(
        R::V3,
        access(offset_of!(SourceAccessRequest, context)),
        R::V1,
    );
    a.store_ptr(
        R::V3,
        publish(offset_of!(GuardedMarkPrepare, reference)),
        R::V0,
    );
    a.shr_reg_imm8(R::V0, 16);
    a.store_ptr(
        R::V3,
        access(offset_of!(SourceAccessRequest, source_offset)),
        R::V0,
    );
    a.load_ptr(R::V1, R::V3, d(RT_PENDING_PAGE));
    a.store_ptr(R::V3, publish(offset_of!(GuardedMarkPrepare, page)), R::V1);
    a.store_ptr(R::V3, lease(offset_of!(MetadataLeaseRequest, page)), R::V1);
    a.load_ptr(R::V1, R::V1, d(offset_of!(AllocationPage, incarnation)));
    a.store_ptr(
        R::V3,
        access(offset_of!(SourceAccessRequest, incarnation)),
        R::V1,
    );
    a.store_ptr(
        R::V3,
        lease(offset_of!(MetadataLeaseRequest, incarnation)),
        R::V1,
    );
    a.mov_imm64(R::V1, PUBLISH_LEASE_TOKEN);
    a.store_ptr(R::V3, lease(offset_of!(MetadataLeaseRequest, token)), R::V1);
    lea_rt(a, R::V1, RT_ACCESS);
    a.store_ptr(R::V3, publish(offset_of!(GuardedMarkPrepare, scope)), R::V1);
    source_access(a, l, SOURCE_ENTER);
    lea_rt(a, R::V7, RT_PUBLISH);
    a.call_label(l.publish);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    source_access(a, l, SOURCE_EXIT);
    a.mov_imm64(R::V0, 0);
    a.store_ptr(R::V3, d(RT_PENDING_REF), R::V0);
    a.load_ptr(R::V0, R::V3, d(RT_PUBLISHED));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr(R::V3, d(RT_PUBLISHED), R::V0);
    a.bind_text_label(done);
    a.ret();
}
