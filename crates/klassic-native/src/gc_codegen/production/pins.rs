//! Scoped pins for heap objects. The caller retains its registered
//! RootCell throughout the scope and runs no managed allocation inside
//! it. The collector leaves the registry gate and managed execution
//! while it waits for a pin to release before flipping its semispace.
use super::header::ObjectHeader;
use super::{Labels, Runtime, copy, d, load_runtime, stall, worker};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const SCOPES: usize = offset_of!(Runtime, old_pin_scopes);
pub(super) const WAITS: usize = offset_of!(Runtime, old_pin_waits);
pub(super) const ACQUIRED: usize = offset_of!(Runtime, old_pins_acquired);
pub(super) const YOUNG_SCOPES: usize = offset_of!(Runtime, young_pin_scopes);
pub(super) const YOUNG_ACQUIRED: usize = offset_of!(Runtime, young_pins_acquired);
pub(super) const YOUNG_WAITS: usize = offset_of!(Runtime, young_pin_waits);
const HEADER: i32 = size_of::<ObjectHeader>() as i32;

/// Hold the registry gate and have finished the previous relocation.
/// The conservative bound covers every open Young page, so no other
/// mutator can make this allocation require a Full flip after the check.
pub(super) fn wait_before_flip<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    retry: E::TextLabel,
) {
    let (Some(hooks), Some(worker)) = (l.mutators, &l.worker) else {
        return;
    };
    let done = a.create_text_label();
    let old = a.create_text_label();
    let wait = a.create_text_label();
    super::lea_rt(a, R::V1, YOUNG_SCOPES);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, old);
    copy::bump(a, YOUNG_WAITS, R::V0);
    a.jmp_label(wait);
    a.bind_text_label(old);
    super::lea_rt(a, R::V1, SCOPES);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    stall::unless_full(a, &l.geo, done);
    copy::bump(a, WAITS, R::V0);
    a.bind_text_label(wait);
    // Take this allocation's request with us. Another mutator can
    // start an ordinary Young flip while we wait for our Full flip.
    a.load_ptr(R::V0, R::V3, d(super::RT_FORCE_FULL));
    a.push_reg(R::V0);
    super::store_rt_imm(a, super::RT_FORCE_FULL, 0);
    a.call_label(hooks.block);
    a.call_label(hooks.leave_gate);
    super::lea_rt(a, R::V7, super::RT_WORK_SEQ);
    a.atomic_load_acquire(R::V6, R::V7);
    a.push_reg(R::V3);
    a.call_label(worker.hooks.park);
    a.pop_reg(R::V3);
    a.call_label(hooks.enter_gate);
    a.pop_reg(R::V0);
    a.store_ptr(R::V3, d(super::RT_FORCE_FULL), R::V0);
    a.jmp_label(retry);
    a.bind_text_label(done);
}

pub(super) fn emit<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, data: E::DataLabel) {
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
    let (Some(hooks), Some(_)) = (l.mutators, &l.worker) else {
        a.bind_text_label(l.pin_begin);
        a.bind_text_label(l.pin_end);
        a.mov_imm64(R::V0, 0);
        a.ret();
        return;
    };
    let reject = a.create_text_label();
    let leave = a.create_text_label();
    let exit = a.create_text_label();
    // V0 = registered source RootCell. Returns the stable payload, or
    // zero for external values. Keep the source cell live.
    a.bind_text_label(l.pin_begin);
    for reg in saved {
        a.push_reg(reg);
    }
    load_runtime(a, data);
    a.call_label(hooks.enter_gate);
    a.call_label(l.root_load);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_reg_reg(R::V1, R::V0);
    super::fields::heap_offset(a, &l.geo, R::V1, R::V2, reject);
    worker::lock(a, l);
    update(a, l, 1);
    worker::unlock(a, l);
    a.jmp_label(leave);
    a.bind_text_label(reject);
    a.mov_imm64(R::V8, 0);
    a.bind_text_label(leave);
    a.call_label(hooks.leave_gate);
    a.mov_reg_reg(R::V0, R::V8);
    a.jmp_label(exit);

    // V0 = payload returned by pin_begin. Each successful acquisition
    // has exactly one release, before removing the source RootCell.
    a.bind_text_label(l.pin_end);
    for reg in saved {
        a.push_reg(reg);
    }
    load_runtime(a, data);
    a.mov_reg_reg(R::V8, R::V0);
    a.load_ptr(R::V1, R::V3, d(super::RT_HEAP_BASE));
    a.mov_reg_reg(R::V2, R::V0);
    a.sub_reg_reg(R::V2, R::V1);
    worker::lock(a, l);
    update(a, l, -1);
    worker::request_work(a);
    worker::unlock(a, l);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(exit);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// V8 = payload, V2 = payload offset. The worker lock serializes every
/// update against reclamation and other scopes. Cover split headers and
/// tails as well as all intervening pages.
fn update<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, delta: i32) {
    let page = a.create_text_label();
    let young = a.create_text_label();
    a.mov_reg_reg(R::V6, R::V2);
    a.sub_reg_imm32(R::V6, HEADER);
    super::header::load_size(a, R::V1, R::V8, super::header::AT_PAYLOAD);
    copy::footprint(a, R::V7, R::V1);
    a.add_reg_reg(R::V7, R::V6);
    a.and_reg_imm32(R::V6, -(HEAP_PAGE_BYTES as i32));
    super::scan::page_generation(a, &l.geo, R::V2, R::V1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, young);
    super::lea_rt(a, R::V10, SCOPES);
    if delta > 0 {
        copy::bump(a, ACQUIRED, R::V0);
    }
    a.jmp_label(page);
    a.bind_text_label(young);
    super::lea_rt(a, R::V10, YOUNG_SCOPES);
    if delta > 0 {
        copy::bump(a, YOUNG_ACQUIRED, R::V0);
    }
    a.bind_text_label(page);
    a.mov_reg_reg(R::V1, R::V6);
    count_address(a, &l.geo, R::V1);
    a.load_ptr(R::V0, R::V1, 0);
    a.add_reg_imm32(R::V0, delta);
    a.atomic_store_release(R::V1, R::V0);
    a.add_reg_imm32(R::V6, HEAP_PAGE_BYTES as i32);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Below, page);
    a.load_ptr(R::V0, R::V10, 0);
    a.add_reg_imm32(R::V0, delta);
    a.atomic_store_release(R::V10, R::V0);
}

/// Address the pin count for the heap page containing `reg`.
pub(super) fn count_address<E: PortableAsm>(a: &mut E, g: &super::HeapGeometry, reg: R) {
    a.sub_reg_imm32(reg, HEAP_PAGE_BYTES as i32);
    a.shr_reg_imm8(reg, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(reg, 3);
    a.add_reg_reg(reg, R::V3);
    a.add_reg_imm32(reg, g.layout.pin_counts as i32);
}
