//! Auxiliary GC workers trace fields while the primary traces other
//! objects or the root snapshot. The collector lock protects the mark
//! queue and each cursor. A bounded batch reads fields outside the lock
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

#[derive(Clone, Copy)]
pub(super) struct Slot {
    pub object: usize,
    pub field: usize,
    pub count: usize,
    pub inflight: usize,
    batch: usize,
    backlog: Option<Backlog>,
}

const SCANNER: Slot = Slot {
    object: offset_of!(Runtime, mark_scanner_object),
    field: offset_of!(Runtime, mark_scanner_field),
    count: offset_of!(Runtime, mark_scanner_count),
    inflight: offset_of!(Runtime, mark_scanner_inflight),
    batch: offset_of!(Runtime, mark_scanner_batch),
    backlog: Some(SCANNER_BACKLOG),
};
const EXTRA: Slot = Slot {
    object: offset_of!(Runtime, mark_extra_object),
    field: offset_of!(Runtime, mark_extra_field),
    count: offset_of!(Runtime, mark_extra_count),
    inflight: offset_of!(Runtime, mark_extra_inflight),
    batch: offset_of!(Runtime, mark_extra_batch),
    backlog: Some(EXTRA_BACKLOG),
};
pub(super) const SCANNER_FIELDS: usize = offset_of!(Runtime, mark_scanner_fields);
pub(super) const EXTRA_FIELDS: usize = offset_of!(Runtime, mark_extra_fields);
pub(super) const EXTRA_ALIVE: usize = offset_of!(Runtime, mark_extra_alive);
pub(super) const EXTRA_SEQUENCE: usize = offset_of!(Runtime, mark_extra_sequence);

#[derive(Clone, Copy)]
struct Backlog {
    cycle: usize,
    streak: usize,
    alive: usize,
    fields: usize,
    objects: i32,
    sequence: usize,
}

const SCANNER_BACKLOG: Backlog = Backlog {
    cycle: offset_of!(Runtime, mark_backlog_cycle),
    streak: offset_of!(Runtime, mark_backlog_streak),
    alive: super::scanner::ALIVE,
    fields: SCANNER_FIELDS,
    objects: 2 * BATCH_FIELDS,
    sequence: super::RT_WORK_SEQ,
};

const EXTRA_BACKLOG: Backlog = Backlog {
    cycle: offset_of!(Runtime, mark_extra_backlog_cycle),
    streak: offset_of!(Runtime, mark_extra_backlog_streak),
    alive: EXTRA_ALIVE,
    fields: EXTRA_FIELDS,
    objects: 3 * BATCH_FIELDS,
    sequence: EXTRA_SEQUENCE,
};

pub(super) fn slots(lane: &Lane) -> impl Iterator<Item = Slot> {
    let primary = Slot {
        object: lane.helper_object,
        field: lane.helper_field,
        count: lane.helper_count,
        inflight: lane.helper_inflight,
        batch: BATCH,
        backlog: None,
    };
    [
        Some(primary),
        lane.ignores_young.then_some(SCANNER),
        lane.ignores_young.then_some(EXTRA),
    ]
    .into_iter()
    .flatten()
}

/// Under the collector lock, qualify an auxiliary worker after two
/// consecutive Old cycles with enough queued objects.
fn observe_backlog<E: PortableAsm>(a: &mut E, backlog: Backlog) {
    let done = a.create_text_label();
    let same_or_next = a.create_text_label();
    let record = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(lane::OLD.old_stack_len));
    a.cmp_reg_imm32(R::V0, backlog.objects);
    a.jcc_label(C::Below, done);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_CYCLES));
    a.load_ptr_disp32(R::V1, R::V3, d(backlog.cycle));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, same_or_next);
    a.store_ptr_disp32(R::V3, d(backlog.cycle), R::V0);
    a.add_reg_imm32(R::V1, 1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.mov_imm64(R::V0, 1);
    a.jcc_label(C::NotEqual, record);
    a.load_ptr_disp32(R::V0, R::V3, d(backlog.streak));
    a.add_reg_imm32(R::V0, 1);
    a.bind_text_label(record);
    a.store_ptr_disp32(R::V3, d(backlog.streak), R::V0);
    a.bind_text_label(same_or_next);
    a.load_ptr_disp32(R::V0, R::V3, d(backlog.streak));
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Below, done);
    a.load_ptr_disp32(R::V0, R::V3, d(backlog.sequence));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(backlog.sequence), R::V0);
    a.bind_text_label(done);
}

/// The native helpers are optional even when a backend can launch them.
pub(super) fn observe_scanner_backlog<E: PortableAsm>(a: &mut E) {
    for backlog in [SCANNER_BACKLOG, EXTRA_BACKLOG] {
        let idle = a.create_text_label();
        a.load_ptr_disp32(R::V0, R::V3, d(backlog.alive));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
        observe_backlog(a, backlog);
        a.bind_text_label(idle);
    }
}

#[cfg(test)]
pub(super) fn observe_test_backlog<E: PortableAsm>(a: &mut E) {
    for backlog in [SCANNER_BACKLOG, EXTRA_BACKLOG] {
        observe_backlog(a, backlog);
    }
}

pub(super) fn if_inflight<E: PortableAsm>(a: &mut E, target: E::TextLabel) {
    for slot in slots(&lane::OLD) {
        lea_rt(a, R::V1, slot.inflight);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, target);
    }
}

/// With the registry gate held, prevent new batches before a flip.
pub(super) fn pause_claims<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(lane::OLD.active));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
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
    let relax = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(wait);
    if_inflight(a, relax);
    a.jmp_label(done);
    a.bind_text_label(relax);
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
    for (slot, entry) in slots(lane).zip([w.mark_help, w.mark_scanner, w.mark_extra]) {
        emit_slot(a, g, w, lane, slot, entry);
    }
}

fn emit_slot<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    w: &WorkerLabels<E::TextLabel>,
    lane: &Lane,
    slot: Slot,
    entry: E::TextLabel,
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

    a.bind_text_label(entry);
    check_trace(a, lane, idle);
    // The unlocked check is only a hint, so the reclaimer can park
    // without competing for the lock on every idle poll.
    a.load_ptr_disp32(R::V0, R::V3, d(slot.count));
    if let Some(backlog) = slot.backlog {
        let resume = a.create_text_label();
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, resume);
        require_backlog(a, lane, backlog, idle);
        a.bind_text_label(resume);
    }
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
    a.load_ptr_disp32(R::V0, R::V3, d(slot.inflight));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, unlock_idle);
    a.load_ptr_disp32(R::V0, R::V3, d(slot.count));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, claim);
    if let Some(backlog) = slot.backlog {
        require_backlog(a, lane, backlog, unlock_idle);
        a.jmp_label(take_old);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, take_old);
    mark::pop_young(a, g, lane, take_old);
    a.jmp_label(take_object);
    a.bind_text_label(take_old);
    mark::pop_old(a, g, lane, unlock_idle);
    a.bind_text_label(take_object);
    mark::object_fields(a, unlock_progress);
    a.store_ptr_disp32(R::V3, d(slot.object), R::V2);
    a.store_ptr_disp32(R::V3, d(slot.field), R::V7);
    a.store_ptr_disp32(R::V3, d(slot.count), R::V6);

    a.bind_text_label(claim);
    a.load_ptr_disp32(R::V7, R::V3, d(slot.field));
    a.load_ptr_disp32(R::V6, R::V3, d(slot.count));
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, close_cursor);
    a.sub_reg_reg(R::V6, R::V7);
    a.cmp_reg_imm32(R::V6, BATCH_FIELDS);
    a.jcc_label(C::Below, bounded);
    a.mov_imm64(R::V6, BATCH_FIELDS as u64);
    a.bind_text_label(bounded);
    a.mov_reg_reg(R::V1, R::V7);
    a.add_reg_reg(R::V1, R::V6);
    a.store_ptr_disp32(R::V3, d(slot.field), R::V1);

    // V7 = next field address. V10 and V11 bound the private batch.
    a.shl_reg_imm8(R::V7, 3);
    a.load_ptr_disp32(R::V1, R::V3, d(slot.object));
    a.add_reg_reg(R::V7, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    lea_rt(a, R::V10, slot.batch);
    a.mov_reg_reg(R::V11, R::V6);
    a.shl_reg_imm8(R::V11, 3);
    a.add_reg_reg(R::V11, R::V10);
    a.mov_reg_reg(R::V9, R::V10);
    store_rt_imm(a, slot.inflight, 1);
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
    if let Some(backlog) = slot.backlog {
        a.add_shared_word(R::V3, d(backlog.fields), R::V0, R::V1);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, count_fields);
    a.load_ptr_disp32(R::V1, R::V3, d(slot.object));
    super::scan::page_generation(a, g, R::V1, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, count_fields);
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
    a.load_ptr_disp32(R::V0, R::V3, d(slot.field));
    a.load_ptr_disp32(R::V1, R::V3, d(slot.count));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, release);
    store_rt_imm(a, slot.count, 0);
    a.bind_text_label(release);
    lea_rt(a, R::V1, slot.inflight);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.jmp_label(unlock_progress);

    a.bind_text_label(close_cursor);
    store_rt_imm(a, slot.count, 0);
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

fn require_backlog<E: PortableAsm>(
    a: &mut E,
    lane: &Lane,
    backlog: Backlog,
    unavailable: E::TextLabel,
) {
    a.load_ptr_disp32(R::V0, R::V3, d(backlog.cycle));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_MARK_CYCLES));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, unavailable);
    a.load_ptr_disp32(R::V0, R::V3, d(backlog.streak));
    a.cmp_reg_imm8(R::V0, 2);
    a.jcc_label(C::Below, unavailable);
    a.load_ptr_disp32(R::V0, R::V3, d(lane.old_stack_len));
    a.cmp_reg_imm32(R::V0, backlog.objects);
    a.jcc_label(C::Below, unavailable);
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
    // Cheney has repaired the partial holders. The helper can resume
    // that repaired cursor or take new work from the independent Old stack.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_MARK_RELOC_CURSOR));
    a.cmp_reg_imm8(R::V0, 1 + slots(lane).count() as i8);
    a.jcc_label(C::Below, idle);
    // Once Cheney reports completion, let the closing pass retire
    // Young space without a new batch immediately claiming it again.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_WORKER_DONE));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, idle);
    a.bind_text_label(ready);
}
