//! The second GC worker traces fields while the primary traces other
//! objects or the root snapshot. The collector lock protects the mark
//! queue and both cursors. A bounded batch reads fields outside the lock
//! and publishes its referents under the lock before releasing its lease.
use super::{
    HeapGeometry, Labels, RT_HEAP_BASE, RT_MARKED, RT_PHASE_OPEN, Runtime, d,
    lane::{self, Lane},
    lea_rt, mark, store_rt_imm,
    worker::WorkerLabels,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const BATCH_FIELDS: i32 = 64;
pub(super) const PAUSED: usize = offset_of!(Runtime, mark_helper_paused);
const BATCH: usize = offset_of!(Runtime, mark_helper_batch);
pub(super) const FIELDS: usize = offset_of!(Runtime, mark_helper_fields);
pub(super) const MARKED: usize = offset_of!(Runtime, mark_helper_marked);
pub(super) const REMAPS: usize = offset_of!(Runtime, mark_helper_remaps);
pub(super) const OLD_FIELDS_DURING_YOUNG: usize =
    offset_of!(Runtime, old_fields_traced_during_young);

/// With the registry gate held, prevent new batches before a flip.
pub(super) fn pause_claims<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let done = a.create_text_label();
    for flag in [lane::OLD.active, super::reclaim::WORKER_ALIVE] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, done);
    }
    a.call_label(w.lock);
    store_rt_imm(a, PAUSED, 1);
    a.call_label(w.unlock);
    a.bind_text_label(done);
}

/// Finish publishing the outstanding batch before stopping mutators.
/// The helper can still acquire the collector lock here.
pub(super) fn wait_for_batch<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let wait = a.create_text_label();
    let done = a.create_text_label();
    lea_rt(a, R::V1, lane::OLD.helper_inflight);
    a.bind_text_label(wait);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.call_label(w.hooks.relax);
    a.jmp_label(wait);
    a.bind_text_label(done);
}

/// V3 = runtime. Return one if this worker made progress. The caller
/// holds no lock. Clobbers caller-saved registers.
pub(super) fn emit<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    w: &WorkerLabels<E::TextLabel>,
    lane: &Lane,
) {
    let idle = a.create_text_label();
    let unlock_idle = a.create_text_label();
    let unlock_progress = a.create_text_label();
    let take_old = a.create_text_label();
    let take_object = a.create_text_label();
    let claim = a.create_text_label();
    let close_cursor = a.create_text_label();
    let bounded = a.create_text_label();
    let scan = a.create_text_label();
    let scalar = a.create_text_label();
    let buffer = a.create_text_label();
    let publish = a.create_text_label();
    let publish_next = a.create_text_label();
    let release = a.create_text_label();
    let count_fields = a.create_text_label();

    a.bind_text_label(w.mark_help);
    check_trace(a, lane, idle);
    // The unlocked check is only a hint, so the reclaimer can park
    // without competing for the lock on every idle poll.
    a.load_ptr_disp32(R::V0, R::V3, d(lane.helper_count));
    a.load_ptr_disp32(R::V1, R::V3, d(lane.old_stack_len));
    a.or_reg_reg(R::V0, R::V1);
    let ready = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, ready);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.young_stack_len));
    a.or_reg_reg(R::V0, R::V1);
    a.bind_text_label(ready);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.call_label(w.gc_lock);
    check_trace(a, lane, unlock_idle);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.helper_inflight));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, unlock_idle);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.helper_count));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, claim);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, take_old);
    mark::pop_young(a, g, lane, take_old);
    a.jmp_label(take_object);
    a.bind_text_label(take_old);
    mark::pop_old(a, g, lane, unlock_idle);
    a.bind_text_label(take_object);
    mark::object_fields(a, unlock_progress);
    a.store_ptr_disp32(R::V3, d(lane.helper_object), R::V2);
    a.store_ptr_disp32(R::V3, d(lane.helper_field), R::V7);
    a.store_ptr_disp32(R::V3, d(lane.helper_count), R::V6);

    a.bind_text_label(claim);
    a.load_ptr_disp32(R::V7, R::V3, d(lane.helper_field));
    a.load_ptr_disp32(R::V6, R::V3, d(lane.helper_count));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, close_cursor);
    a.sub_reg_reg(R::V6, R::V7);
    a.cmp_reg_imm32(R::V6, BATCH_FIELDS);
    a.jcc_label(C::Below, bounded);
    a.mov_imm64(R::V6, BATCH_FIELDS as u64);
    a.bind_text_label(bounded);
    a.mov_reg_reg(R::V1, R::V7);
    a.add_reg_reg(R::V1, R::V6);
    a.store_ptr_disp32(R::V3, d(lane.helper_field), R::V1);

    // V7 = next field address. V10 and V11 bound the private batch.
    a.shl_reg_imm8(R::V7, 3);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.helper_object));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    lea_rt(a, R::V10, BATCH);
    a.mov_reg_reg(R::V11, R::V6);
    a.shl_reg_imm8(R::V11, 3);
    a.add_reg_reg(R::V11, R::V10);
    a.mov_reg_reg(R::V9, R::V10);
    store_rt_imm(a, lane.helper_inflight, 1);
    a.call_label(w.unlock);

    a.bind_text_label(scan);
    a.atomic_load_acquire(R::V0, R::V7);
    super::fields::field_offset(a, g, R::V0, R::V2, scalar);
    a.jmp_label(buffer);
    a.bind_text_label(scalar);
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(buffer);
    a.store_private_word(R::V9, 0, R::V2);
    a.add_reg_imm32(R::V7, 8);
    a.add_reg_imm32(R::V9, 8);
    a.cmp_reg_reg(R::V9, R::V11);
    a.jcc_label(C::Below, scan);

    // A flip waits before moving the holder. If Young relocation is
    // already open, phase close waits before retiring buffered referents.
    a.call_label(w.gc_lock);
    a.mov_reg_reg(R::V0, R::V11);
    a.sub_reg_reg(R::V0, R::V10);
    a.shr_reg_imm8(R::V0, 3);
    a.add_shared_word(R::V3, d(FIELDS), R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, count_fields);
    a.load_ptr_disp32(R::V1, R::V3, d(lane.helper_object));
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::Below, count_fields);
    a.add_shared_word(R::V3, d(OLD_FIELDS_DURING_YOUNG), R::V0, R::V1);
    a.bind_text_label(count_fields);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARKED));
    a.push_reg(R::V0);
    a.bind_text_label(publish);
    a.load_ptr_disp32(R::V2, R::V10, 0);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, publish_next);
    a.call_label(w.mark_ref);
    a.bind_text_label(publish_next);
    a.add_reg_imm32(R::V10, 8);
    a.cmp_reg_reg(R::V10, R::V11);
    a.jcc_label(C::Below, publish);
    a.pop_reg(R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARKED));
    a.sub_reg_reg(R::V0, R::V1);
    a.add_shared_word(R::V3, d(MARKED), R::V0, R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.helper_field));
    a.load_ptr_disp32(R::V1, R::V3, d(lane.helper_count));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, release);
    store_rt_imm(a, lane.helper_count, 0);
    a.bind_text_label(release);
    lea_rt(a, R::V1, lane.helper_inflight);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.jmp_label(unlock_progress);

    a.bind_text_label(close_cursor);
    store_rt_imm(a, lane.helper_count, 0);
    a.bind_text_label(unlock_progress);
    a.call_label(w.unlock);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(unlock_idle);
    a.call_label(w.unlock);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

fn check_trace<E: PortableAsm>(a: &mut E, lane: &Lane, idle: E::TextLabel) {
    let ready = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(lane.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, idle);
    a.load_ptr_disp32(R::V0, R::V3, d(PAUSED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, idle);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, ready);
    // A phase can overlap marking only when it moves Young. Wait until
    // Cheney has repaired the two partial holders. The helper can resume
    // that repaired cursor or take new work from the independent Old stack.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_RELOC_CURSOR));
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Below, idle);
    // Once Cheney reports completion, let the closing pass retire
    // Young space without a new batch immediately claiming it again.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, idle);
    a.bind_text_label(ready);
}
