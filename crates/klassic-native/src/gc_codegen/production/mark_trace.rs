//! Tracing for the concurrent mark: marking a reference, the budgeted
//! mark loop, the two work stacks in the mark arena, and the remap of
//! pending work when Young relocation moves it. Split from `mark.rs`.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE,
    copy::{DESCRIPTOR, HEADER, PAYLOAD, bump, footprint},
    d,
    lane::Lane,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) use super::mark_bits::test as test_mark;

/// Copy the mark of a relocated object. The destination can be in either
/// generation. V2 is a source address and V0 is the destination reference.
pub(super) fn preserve_copy_mark<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lane: &Lane) {
    let tracing = a.create_text_label();
    let mark = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(lane.active));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, tracing);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.valid));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    // A promotion can replace storage below the validated Old frontier.
    // Keep the published replacement live for Old reclamation.
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    super::scan::page_generation(a, g, R::V2, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V1, R::V3, d(offset_of!(super::Runtime, old_mark_limit)));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.jmp_label(mark);

    a.bind_text_label(tracing);
    let destination = a.create_text_label();
    if lane.ignores_young {
        // A promotion during the trace is born black. The boundary walk
        // offers its source's Old children (from-space stays until the
        // walk is complete), or the source was allocated after the
        // snapshot and SATB covers it.
        a.mov_reg_reg(R::V1, R::V0);
        a.shr_reg_imm8(R::V1, 16);
        super::scan::page_generation(a, g, R::V1, R::V1);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::NotEqual, destination);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    test_mark(a, g, R::V2, R::V6, R::V7);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(destination);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 16);
    a.bind_text_label(mark);
    a.push_reg(R::V0);
    set_mark(a, g, R::V2, R::V6, R::V7);
    a.pop_reg(R::V0);
    a.bind_text_label(done);
}

/// Pending Young objects are relocation roots. The separate Old stack
/// holds stable objects and can be consumed during Young relocation.
/// Cursors zero and one point to the primary and helper's partial objects.
/// Subsequent cursor values index the Young stack.
pub(super) fn remap_pending<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    lane: &Lane,
    fwd: E::TextLabel,
    paused: E::TextLabel,
) {
    let g = &l.geo;
    if l.worker.is_none() {
        return;
    }
    let top = a.create_text_label();
    let helper = a.create_text_label();
    let forward = a.create_text_label();
    let advance = a.create_text_label();
    let done = a.create_text_label();
    let cursor = d(super::RT_MARK_RELOC_CURSOR);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.bind_text_label(top);
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, helper);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.count));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, advance);
    super::lea_rt(a, R::V2, lane.obj);
    a.jmp_label(forward);
    a.bind_text_label(helper);
    let mut stack_base = 1;
    for slot in super::mark_help::slots(lane) {
        let next = a.create_text_label();
        a.cmp_reg_imm8(R::V0, stack_base);
        a.jcc_label(C::NotEqual, next);
        a.load_ptr_disp32(R::V0, R::V3, d(slot.count));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, advance);
        super::lea_rt(a, R::V2, slot.object);
        a.jmp_label(forward);
        a.bind_text_label(next);
        stack_base += 1;
    }
    a.sub_reg_imm8(R::V0, stack_base);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.young_stack_len));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.shl_reg_imm8(R::V0, 3);
    a.mov_reg_reg(R::V2, R::V3);
    a.add_reg_u64(R::V2, lane.stack(g));
    a.add_reg_reg(R::V2, R::V0);
    a.bind_text_label(forward);
    super::scan::spend(a, paused);
    a.push_reg(R::V2);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.shl_reg_imm8(R::V0, 16);
    a.mov_imm64(R::V1, super::ref_tag());
    a.or_reg_reg(R::V0, R::V1);
    a.call_label(fwd);
    a.shr_reg_imm8(R::V0, 16);
    a.pop_reg(R::V1);
    a.store_ptr_disp32(R::V1, 0, R::V0);
    // The old slot can have been marked after the object was forwarded.
    a.mov_reg_reg(R::V2, R::V0);
    set_mark(a, g, R::V2, R::V6, R::V7);
    let counted = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, counted);
    a.cmp_reg_imm8(R::V0, stack_base);
    a.jcc_label(C::AboveOrEqual, counted);
    bump(a, super::mark_help::REMAPS, R::V0);
    a.bind_text_label(counted);
    a.bind_text_label(advance);
    a.load_ptr_disp32(R::V0, R::V3, cursor);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, cursor, R::V0);
    a.jmp_label(top);
    a.bind_text_label(done);
}

/// Atomically set the mark bit of payload offset `off` (preserved); V0 =
/// the previous current-epoch bits, `bit` = the mask. Clobbers V1, V8,
/// V9 and `addr`.
pub(super) fn set_mark<E: PortableAsm>(a: &mut E, g: &HeapGeometry, off: R, addr: R, bit: R) {
    super::mark_bits::set(a, g, off, addr, bit);
    account_old_mark(a, g, off, addr, bit);
}

/// The first mark of an Old object charges its footprint to the page that
/// owns its header. Large objects can span pages, so a start-page charge is
/// an ownership count and must not be used as a physical occupancy bitmap.
/// Each CAS publishes the epoch and the count together. A new mark can reuse
/// the table without clearing it in the snapshot pause.
pub(super) fn account_old_mark<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    off: R,
    addr: R,
    bit: R,
) {
    let done = a.create_text_label();
    a.test_reg_reg(R::V0, bit);
    a.jcc_label(C::NotEqual, done);
    super::scan::page_generation(a, g, off, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.push_reg(R::V0);
    a.push_reg(bit);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, off);
    a.load_ptr_disp32(R::V8, R::V8, PAYLOAD);
    footprint(a, R::V8, R::V8);
    old_mark_page_address(a, g, addr, off);
    a.load_ptr_disp32(bit, R::V3, d(super::epoch_wrap::MARK_TAG));
    let retry = a.create_text_label();
    let current = a.create_text_label();
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, addr);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 32);
    a.mov_reg_reg(R::V9, R::V0);
    a.cmp_reg_reg(R::V1, bit);
    a.jcc_label(C::Equal, current);
    a.mov_reg_reg(R::V9, bit);
    a.shl_reg_imm8(R::V9, 32);
    a.bind_text_label(current);
    a.add_reg_reg(R::V9, R::V8);
    a.mov_reg_reg(R::V1, R::V0);
    a.atomic_compare_exchange(addr, R::V9);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, retry);
    if g.live_limit != 0 {
        // Mark helpers can claim different objects concurrently.
        a.push_reg(addr);
        super::lea_rt(a, addr, super::director::OLD_LIVE);
        let charge = a.create_text_label();
        a.bind_text_label(charge);
        a.atomic_load_acquire(R::V0, addr);
        a.mov_reg_reg(R::V1, R::V0);
        a.mov_reg_reg(R::V9, R::V0);
        a.add_reg_reg(R::V9, R::V8);
        a.atomic_compare_exchange(addr, R::V9);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, charge);
        a.pop_reg(addr);
    }
    let no_span = a.create_text_label();
    a.mov_reg_reg(R::V1, off);
    a.sub_reg_imm32(R::V1, super::HEAP_PAGE_BYTES as i32 + HEADER);
    a.mov_reg_reg(R::V9, R::V1);
    a.and_reg_imm32(R::V9, super::HEAP_PAGE_BYTES as i32 - 1);
    a.add_reg_reg(R::V9, R::V8);
    a.cmp_reg_imm32(R::V9, super::HEAP_PAGE_BYTES as i32 + 1);
    a.jcc_label(C::Below, no_span);
    // An Old bump-allocation page can own only one object that extends
    // past its boundary. Its first mark owns this span word.
    a.add_reg_reg(R::V1, R::V8);
    a.mov_reg_reg(R::V9, bit);
    a.shl_reg_imm8(R::V9, 32);
    a.or_reg_reg(R::V9, R::V1);
    a.add_reg_imm32(addr, old_mark_span_disp(g));
    a.atomic_store_release(addr, R::V9);
    a.bind_text_label(no_span);
    a.pop_reg(bit);
    a.pop_reg(R::V0);
    a.bind_text_label(done);
}

/// Map an Old payload offset to its header page's mark accounting word.
pub(super) fn old_mark_page_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, addr: R, off: R) {
    a.mov_reg_reg(addr, off);
    a.sub_reg_imm32(addr, super::HEAP_PAGE_BYTES as i32 + HEADER);
    a.shr_reg_imm8(addr, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(addr, 3);
    a.add_reg_reg(addr, R::V3);
    a.add_reg_imm32(addr, g.layout.old_mark_pages as i32);
}

pub(super) fn old_mark_span_disp(g: &HeapGeometry) -> i32 {
    (g.layout.old_mark_span_ends - g.layout.old_mark_pages) as i32
}

/// mark_loop: pop and trace objects until the stack is empty (V0 = 1) or
/// the budget runs out (V0 = 0). The overdue assist entry prefers Old
/// after finishing the same root snapshot and partial cursor. Caller holds
/// the lock. V10 preserves the queue preference across calls to mark_ref.
pub(super) fn emit_mark_loop<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &super::worker::WorkerLabels<E::TextLabel>,
    lane: &Lane,
) {
    let g = &l.geo;
    let lb = lane.labels(w);
    let resume = a.create_text_label();
    let top = a.create_text_label();
    let field_loop = a.create_text_label();
    let object_done = a.create_text_label();
    let next_field = a.create_text_label();
    let empty = a.create_text_label();
    let paused = a.create_text_label();
    let stack = a.create_text_label();
    let young_first = a.create_text_label();
    let take_young = a.create_text_label();
    let take_old = a.create_text_label();
    let take_object = a.create_text_label();
    let snapshot_done = a.create_text_label();
    a.bind_text_label(lb.mark_assist_loop);
    a.push_reg(R::V10);
    a.mov_imm64(R::V10, 1);
    a.jmp_label(resume);
    a.bind_text_label(lb.mark_loop);
    a.push_reg(R::V10);
    a.mov_imm64(R::V10, 0);
    a.bind_text_label(resume);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.count));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, field_loop);
    a.bind_text_label(top);
    // The root snapshot first: one live-at-start cell per budget unit.
    let after_roots = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(lane.roots_pending));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, after_roots);
    super::threads::peek(a, lane.snap, lane.root_rec, lane.root_scan, snapshot_done);
    super::scan::spend(a, paused);
    super::threads::advance(a, lane.root_scan);
    a.atomic_load_acquire(R::V0, R::V2);
    // A cell holds a raw word: a reference iff it addresses the heap.
    super::enums::heap_offset(a, g, R::V0, R::V2, top);
    a.call_label(lb.mark_ref);
    a.jmp_label(top);
    a.bind_text_label(snapshot_done);
    super::lane::set_roots_pending(a, lane, 0);
    a.bind_text_label(after_roots);
    // Then the remembered-set roots, for a lane that has them.
    if let Some(roots) = lane.remset_roots {
        super::young_lane::remset_roots(a, l, lb.mark_ref, roots, paused);
    }
    a.bind_text_label(stack);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.young_stack_len));
    a.load_ptr_disp32(R::V1, R::V3, d(lane.old_stack_len));
    a.or_reg_reg(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    super::scan::spend(a, paused);
    // Leave Old work for the helper during relocation. The overdue
    // allocation-side quantum reserves progress for Old.
    a.test_reg_reg(R::V10, R::V10);
    a.jcc_label(C::Equal, young_first);
    pop_old(a, g, lane, take_young);
    a.jmp_label(take_object);
    a.bind_text_label(take_young);
    pop_young(a, g, lane, empty);
    a.jmp_label(take_object);
    a.bind_text_label(young_first);
    pop_young(a, g, lane, take_old);
    a.jmp_label(take_object);
    a.bind_text_label(take_old);
    pop_old(a, g, lane, empty);
    a.bind_text_label(take_object);
    a.store_ptr_disp32(R::V3, d(lane.obj), R::V2);
    object_fields(a, top);
    a.store_ptr_disp32(R::V3, d(lane.count), R::V6);
    a.store_ptr_disp32(R::V3, d(lane.field), R::V7);
    a.bind_text_label(field_loop);
    a.load_ptr_disp32(R::V7, R::V3, d(lane.field));
    a.load_ptr_disp32(R::V6, R::V3, d(lane.count));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, object_done);
    super::scan::spend_field_block(a, paused);
    a.shl_reg_imm8(R::V7, 3);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.obj));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V0, R::V7, 0);
    super::fields::field_offset(a, g, R::V0, R::V2, next_field);
    a.call_label(lb.mark_ref);
    a.bind_text_label(next_field);
    a.load_ptr_disp32(R::V7, R::V3, d(lane.field));
    a.add_reg_imm32(R::V7, 1);
    a.store_ptr_disp32(R::V3, d(lane.field), R::V7);
    a.jmp_label(field_loop);
    a.bind_text_label(object_done);
    super::store_rt_imm(a, lane.count, 0);
    a.jmp_label(top);
    a.bind_text_label(empty);
    if let Some(pending) = lane.boundary_pending {
        // The Young boundary walk feeds the drained stacks. The primary
        // worker runs it first (`worker.rs`); assists reach it here.
        let walked = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(pending));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, walked);
        a.call_label(w.old_boundary);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, paused);
        a.jmp_label(top);
        a.bind_text_label(walked);
    }
    // When the helper is between batches, the primary can adopt its
    // partial object. A Full stall uses this after pausing helper claims.
    for slot in super::mark_help::slots(lane) {
        a.load_ptr_disp32(R::V0, R::V3, d(slot.inflight));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, paused);
    }
    for slot in super::mark_help::slots(lane) {
        let empty = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(slot.count));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, empty);
        for (src, dst) in [
            (slot.object, lane.obj),
            (slot.field, lane.field),
            (slot.count, lane.count),
        ] {
            a.load_ptr_disp32(R::V0, R::V3, d(src));
            a.store_ptr_disp32(R::V3, d(dst), R::V0);
        }
        super::store_rt_imm(a, slot.count, 0);
        a.jmp_label(field_loop);
        a.bind_text_label(empty);
    }
    a.mov_imm64(R::V0, 1);
    a.pop_reg(R::V10);
    a.ret();
    a.bind_text_label(paused);
    a.mov_imm64(R::V0, 0);
    a.pop_reg(R::V10);
    a.ret();
}

/// Index in V0, slot address in V1. `len` selects one of the lane's
/// stacks: the Old stack grows down from the end of the arena.
pub(super) fn stack_slot<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lane: &Lane, len: usize) {
    a.shl_reg_imm8(R::V0, 3);
    if len == lane.old_stack_len {
        let last = (lane.stack_entries(g) - 1) * 8;
        a.mov_reg_reg(R::V1, R::V3);
        a.add_reg_u64(R::V1, lane.stack(g) + last);
        a.sub_reg_reg(R::V1, R::V0);
    } else {
        a.mov_reg_reg(R::V1, R::V3);
        a.add_reg_u64(R::V1, lane.stack(g));
        a.add_reg_reg(R::V1, R::V0);
    }
}

pub(super) fn push_object<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    lane: &Lane,
    index: R,
    len: usize,
) {
    a.mov_reg_reg(R::V0, index);
    stack_slot(a, g, lane, len);
    a.store_ptr_disp32(R::V1, 0, R::V2);
    a.mov_reg_reg(R::V0, index);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(len), R::V0);
}

/// Pop Young work into V2, or jump when the stack is empty.
pub(super) fn pop_young<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    lane: &Lane,
    empty: E::TextLabel,
) {
    pop_object(a, g, lane, lane.young_stack_len, empty);
}

/// Pop stable Old work into V2, or jump when the stack is empty.
pub(super) fn pop_old<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    lane: &Lane,
    empty: E::TextLabel,
) {
    pop_object(a, g, lane, lane.old_stack_len, empty);
}

pub(super) fn pop_object<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    lane: &Lane,
    len: usize,
    empty: E::TextLabel,
) {
    a.load_ptr_disp32(R::V0, R::V3, d(len));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, empty);
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(len), R::V0);
    stack_slot(a, g, lane, len);
    a.load_ptr_disp32(R::V2, R::V1, 0);
}

/// Payload offset in V2. Return first and end field indices in V7 and V6,
/// or jump to `leaf` for a descriptor without reference fields.
pub(super) fn object_fields<E: PortableAsm>(a: &mut E, leaf: E::TextLabel) {
    let fields = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V1, R::V2);
    a.load_ptr_disp32(R::V0, R::V1, DESCRIPTOR);
    a.load_ptr_disp32(R::V6, R::V1, PAYLOAD);
    a.shr_reg_imm8(R::V6, 3);
    a.mov_imm64(R::V7, 0);
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Equal, fields);
    a.cmp_reg_imm8(R::V0, 4);
    a.jcc_label(C::NotEqual, leaf);
    a.mov_imm64(R::V7, 1);
    a.bind_text_label(fields);
}
