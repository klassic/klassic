//! Pointer objects in reused Old runs (completion plan step 3.4).
//!
//! A free run (`old_reuse.rs`: a cleared extent or its split tail, or a
//! freed sparse page from `sparse_old.rs`) lies below the Old frontier, so
//! the Cheney scan of a relocation phase, which starts at that frontier,
//! never reaches an object copied into it. RawBytes needs no scan. A copy
//! of a pointer record or list does: its fields still name from-space
//! referents and its Young children must be remembered at the new slot
//! addresses. Only the GC worker's copier takes a run during a relocation
//! (`copy::promote_copy`), so it alone appends the copy's header offset to
//! this phase's scan list once the copy's header is complete, and takes a
//! run for a pointer object only while the list has room. The Cheney pass
//! visits the listed objects after the promoted range, with the same field
//! loop (`scan.rs`), so everything the bump-allocated copies get --
//! forwarding, healing, remembered registration and Old edge recording --
//! applies here too. The opening rendezvous empties the list.
//!
//! A run taken by a direct (large) allocation needs no entry: such an
//! allocation waits for any open phase, the run's payload is already
//! zero, and every later field store goes through the store barrier.
use super::{Runtime, copy, d, old_reuse::RAW_BYTES, store_rt_imm};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const CAPACITY: usize = 128;
const LIST: i32 = offset_of!(Runtime, old_hole_scan) as i32;
const LEN: usize = offset_of!(Runtime, old_hole_len);
const INDEX: usize = offset_of!(Runtime, old_hole_index);
/// Header offset of the listed object the Cheney pass is scanning.
pub(super) const CURSOR: usize = offset_of!(Runtime, old_hole_cursor);
pub(super) const POINTER_OBJECTS: usize = offset_of!(Runtime, old_reuse_pointer_objects);

/// In the opening rendezvous, before any copy of the phase.
pub(super) fn reset<E: PortableAsm>(a: &mut E) {
    store_rt_imm(a, LEN, 0);
    store_rt_imm(a, INDEX, 0);
}

/// Branch to `full` when the list has no entry left for this phase.
/// Worker copier only (the sole appender). Clobbers V0.
pub(super) fn unless_room<E: PortableAsm>(a: &mut E, full: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(LEN));
    a.cmp_reg_imm32(R::V0, CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
}

/// Count an object of descriptor `desc` placed in a reused run unless it
/// is RawBytes. Clobbers `scratch`.
pub(super) fn count_pointer<E: PortableAsm>(a: &mut E, desc: R, scratch: R) {
    let raw = a.create_text_label();
    a.cmp_reg_imm8(desc, RAW_BYTES);
    a.jcc_label(C::Equal, raw);
    copy::bump(a, POINTER_OBJECTS, scratch);
    a.bind_text_label(raw);
}

/// After a worker copy has written its header: V0 = the copy's reference
/// bits, `desc` its descriptor. List a pointer object below the Cheney
/// cursor. Its state is still INITIALIZING, so a scanner that reaches the
/// entry waits for the forwarding claim (or the filler) to publish it.
/// Clobbers V1, V7 and V8.
pub(super) fn enqueue<E: PortableAsm>(a: &mut E, desc: R) {
    let done = a.create_text_label();
    a.cmp_reg_imm8(desc, RAW_BYTES);
    a.jcc_label(C::Equal, done);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 16);
    a.sub_reg_imm32(R::V1, copy::HEADER);
    a.load_ptr_disp32(R::V7, R::V3, d(super::RT_OLD_SCAN));
    a.cmp_reg_reg(R::V1, R::V7);
    a.jcc_label(C::AboveOrEqual, done);
    // The window has its own Cheney range (`old_window.rs`).
    let listed = a.create_text_label();
    a.load_ptr_disp32(R::V7, R::V3, d(super::old_window::END));
    a.cmp_reg_reg(R::V1, R::V7);
    a.jcc_label(C::AboveOrEqual, listed);
    a.load_ptr_disp32(R::V7, R::V3, d(super::old_window::BASE));
    a.cmp_reg_reg(R::V1, R::V7);
    a.jcc_label(C::AboveOrEqual, done);
    a.bind_text_label(listed);
    a.load_ptr_disp32(R::V7, R::V3, d(LEN));
    a.mov_reg_reg(R::V8, R::V7);
    a.shl_reg_imm8(R::V8, 3);
    a.add_reg_reg(R::V8, R::V3);
    a.store_ptr_disp32(R::V8, LIST, R::V1);
    a.add_reg_imm32(R::V7, 1);
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(LEN));
    a.atomic_store_release(R::V8, R::V7);
    a.bind_text_label(done);
}

/// Load the next unscanned entry into `CURSOR`, or branch to `done`.
/// Clobbers V0 and V1.
pub(super) fn next<E: PortableAsm>(a: &mut E, done: E::TextLabel) {
    a.mov_reg_reg(R::V1, R::V3);
    a.add_reg_imm32(R::V1, d(LEN));
    a.atomic_load_acquire(R::V1, R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(INDEX));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.load_ptr_disp32(R::V0, R::V0, LIST);
    a.store_ptr_disp32(R::V3, d(CURSOR), R::V0);
}

/// The object at `CURSOR` is scanned. Clobbers V0.
pub(super) fn advance<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(INDEX));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(INDEX), R::V0);
}
