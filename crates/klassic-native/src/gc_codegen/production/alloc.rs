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
    a.bind_text_label(l.alloc);
    a.push_reg(R::V3);
    load_runtime(a, runtime);
    // Advance an open relocation phase by one bounded quantum (or, with a
    // worker, finish one it scanned); maybe start a mark cycle.
    a.push_reg(R::V7);
    a.push_reg(R::V6);
    a.store_ptr_disp32(R::V3, d(RT_RC_PACE), R::V7);
    a.call_label(l.quantum);
    mark::trigger(a, l);
    a.pop_reg(R::V6);
    a.pop_reg(R::V7);
    a.store_ptr_disp32(R::V3, d(RT_ALLOC_SIZE), R::V7);
    // Legacy shape tags equal the builtin descriptor ids (1, 2, 4).
    a.store_ptr_disp32(R::V3, d(RT_ALLOC_TAG), R::V6);
    if stress {
        // --gc-stress: evacuate before every allocation, so any reference
        // left outside a RootCell across an allocation is caught at once.
        a.call_label(l.collect);
    }
    a.call_label(l.alloc_raw);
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
    a.bind_text_label(l.alloc_raw);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_ALLOC_SIZE));
    a.mov_imm64(R::V1, MAX_PAYLOAD);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, large);
    // Legacy shape tags equal the builtin descriptor ids: 1 raw bytes, 2
    // pointer record, 4 pointer list.
    let known = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_ALLOC_TAG));
    for tag in [1, 2, 4] {
        a.cmp_reg_imm8(R::V1, tag);
        a.jcc_label(C::Equal, known);
    }
    a.jmp_label(l.fail);
    a.bind_text_label(known);
    let attempt = a.create_text_label();
    let refill = a.create_text_label();
    let bind = a.create_text_label();
    let sized = a.create_text_label();
    let raw = a.create_text_label();
    let tlab_top = d(RT_CTX + offset_of!(MutatorContext, tlab_top));
    let tlab_end = d(RT_CTX + offset_of!(MutatorContext, tlab_end));
    let allocated = d(RT_CTX + offset_of!(MutatorContext, allocated_bytes));
    a.bind_text_label(attempt);
    // V2 = footprint = header + max(16, round_up(payload, 16)).
    a.load_ptr_disp32(R::V2, R::V3, d(RT_ALLOC_SIZE));
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(R::V2, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    // V6 = header address, V7 = new top.
    a.load_ptr_disp32(R::V6, R::V3, tlab_top);
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, refill);
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    a.load_ptr_disp32(R::V1, R::V3, tlab_end);
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::Above, refill);
    // Reference-bearing shapes hold whole words.
    a.load_ptr_disp32(R::V0, R::V3, d(RT_ALLOC_SIZE));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_ALLOC_TAG));
    a.cmp_reg_imm8(R::V1, 1);
    a.jcc_label(C::Equal, raw);
    a.and_reg_imm32(R::V0, -8);
    a.bind_text_label(raw);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, descriptor_id)), R::V1);
    lea_rt(a, R::V0, RT_NURSERY);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, mark_record)), R::V0);
    a.mov_imm64(R::V0, crate::gc_abi::OBJECT_PUBLISHED);
    a.store_ptr_disp32(R::V6, d(offset_of!(ObjectHeader, state)), R::V0);
    a.store_ptr_disp32(R::V3, tlab_top, R::V7);
    // Publish the object to scanners: the page's allocated_top.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(
        R::V8,
        R::V3,
        d(RT_REQUEST + offset_of!(AllocationRequest, page)),
    );
    a.add_reg_imm32(R::V8, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V8, R::V7);
    a.load_ptr_disp32(R::V0, R::V3, allocated);
    a.add_reg_reg(R::V0, R::V2);
    a.store_ptr_disp32(R::V3, allocated, R::V0);
    // V0 = the object's reference bits.
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>()));
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, color());
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_LAST_REF), R::V0);
    mark::alloc_black(a, l);
    decode(a, R::V0, R::V1);
    a.ret();
    // A relocation copy found the semispace full: answer null, and the
    // copier promotes the object instead (`copy.rs`).
    a.bind_text_label(no_space);
    a.mov_imm64(R::V0, 0);
    a.ret();
    emit_large(a, l, large);
    // Refill: close the current page (if any) and bind the next prepared one.
    a.bind_text_label(refill);
    a.load_ptr_disp32(
        R::V6,
        R::V3,
        d(RT_REQUEST + offset_of!(AllocationRequest, page)),
    );
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, bind);
    lea_rt(a, R::V7, RT_CTX);
    a.mov_imm64(R::V2, 1);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(
        R::V3,
        d(RT_REQUEST + offset_of!(AllocationRequest, page)),
        R::V0,
    );
    a.bind_text_label(bind);
    let have_page = a.create_text_label();
    if l.worker.is_some() {
        // The worker takes pages from the top: claim next_page by a CAS on
        // the packed bounds (next_page | copy_low << 32).
        let retry = a.create_text_label();
        let full = a.create_text_label();
        a.bind_text_label(retry);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_BOUNDS));
        a.mov_reg_reg(R::V1, R::V0);
        a.shl_reg_imm8(R::V1, 32);
        a.shr_reg_imm8(R::V1, 32);
        a.mov_reg_reg(R::V2, R::V0);
        a.shr_reg_imm8(R::V2, 32);
        a.cmp_reg_reg(R::V1, R::V2);
        a.jcc_label(C::AboveOrEqual, full);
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
    a.load_ptr_disp32(R::V0, R::V3, d(RT_COLLECTING));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, no_space);
    a.call_label(l.collect);
    // Evacuation may have bound a to-space page into the TLAB already, so
    // retry the allocation instead of binding another page here.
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
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_NEXT_PAGE), R::V0);
    a.store_ptr_disp32(R::V3, d(RT_BIND_PAGE), R::V6);
    lea_rt(a, R::V7, RT_CTX);
    a.mov_imm64(R::V2, 0);
    a.call_label(l.tlab_page);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_BIND_PAGE));
    a.store_ptr_disp32(
        R::V3,
        d(RT_REQUEST + offset_of!(AllocationRequest, page)),
        R::V0,
    );
    a.jmp_label(attempt);
}

/// A raw-bytes object larger than a page (V0 = payload bytes, V3 =
/// runtime) is bump-allocated in the current Old half: reserved by a CAS on
/// `old_top` (the worker promotes there too), header complete and the
/// descriptor written last, as for a promotion, so the relocation scan of
/// the promoted range parses it or waits. If Old cannot hold it, one full
/// collection is forced and the allocation retried in the new half.
/// Reference-bearing objects stay limited to a page: their fields are
/// initialised by stores that do not all pass the remembered-set barrier.
fn emit_large<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, entry: E::TextLabel) {
    let attempt = a.create_text_label();
    let retry = a.create_text_label();
    let collect = a.create_text_label();
    let allocated = d(RT_CTX + offset_of!(MutatorContext, allocated_bytes));
    a.bind_text_label(entry);
    a.mov_imm64(R::V1, MAX_LARGE_PAYLOAD);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Above, l.too_large);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_ALLOC_TAG));
    a.cmp_reg_imm8(R::V1, 1);
    a.jcc_label(C::NotEqual, l.too_large);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_COLLECTING));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, l.fail);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_LARGE_RETRY), R::V0);
    a.bind_text_label(attempt);
    // V2 = footprint.
    a.load_ptr_disp32(R::V2, R::V3, d(RT_ALLOC_SIZE));
    a.add_reg_imm32(R::V2, 15);
    a.and_reg_imm32(R::V2, -16);
    a.add_reg_imm32(R::V2, d(size_of::<ObjectHeader>()));
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_OLD_BASE));
    a.add_reg_imm32(R::V9, OLD_HALF as i32);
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
    // V8 = header address, V6 = header offset.
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_ALLOC_SIZE));
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
    lea_rt(a, R::V0, RT_SURVIVOR);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, mark_record)), R::V0);
    a.mov_imm64(R::V0, crate::gc_abi::OBJECT_PUBLISHED);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, state)), R::V0);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, descriptor_id)), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, allocated);
    a.add_reg_reg(R::V0, R::V2);
    a.store_ptr_disp32(R::V3, allocated, R::V0);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, d(size_of::<ObjectHeader>()));
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, color());
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(RT_LAST_REF), R::V0);
    mark::alloc_black(a, l);
    decode(a, R::V0, R::V1);
    a.ret();
    // Old is full: force one full collection, then the object must fit.
    a.bind_text_label(collect);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_LARGE_RETRY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.old_full);
    a.mov_imm64(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_LARGE_RETRY), R::V0);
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
