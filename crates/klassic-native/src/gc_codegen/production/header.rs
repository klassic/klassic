//! The two words in front of a production object, and the only place that knows
//! what the second one holds.
//!
//! The first is the descriptor: 1 raw bytes, 2 record of references, 4 list of
//! references. When the object moves it becomes the forwarding reference. The size is
//! read after that too, so it is not kept there.
//!
//! The second, `about`, is the size, the age and the state in one word. It is written
//! before the object can be found and never changes while it is alive, except
//! that a promotion ends OBJECT_INITIALIZING.
use crate::gc_abi::{OBJECT_INITIALIZING, OBJECT_PUBLISHED};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

#[repr(C)]
pub(crate) struct ObjectHeader {
    pub descriptor_id: u64,
    pub about: u64,
}

/// Where the header begins, from the address in the register at hand: that of
/// the header itself, or that of the payload, which references hold.
pub(super) const AT_HEADER: i32 = 0;
pub(super) const AT_PAYLOAD: i32 = -(size_of::<ObjectHeader>() as i32);

pub(super) const ABOUT: i32 = offset_of!(ObjectHeader, about) as i32;
/// The lowest bits: OBJECT_INITIALIZING or OBJECT_PUBLISHED.
pub(super) const STATE_MASK: i32 = 3;
const AGE_SHIFT: u8 = 2;
const AGE_MASK: i32 = 7;
/// Set in objects of the program. What only fills space has it clear.
const OBJECT: i32 = 1 << 5;
const SIZE_SHIFT: u8 = 8;
const _: () = assert!(super::MAX_YOUNG_AGE == 4);

/// `about` of a new object, without its size.
const fn fresh(age: i32) -> i32 {
    OBJECT | age << AGE_SHIFT | OBJECT_PUBLISHED as i32
}

/// Load the object's size, without its header, into `to`. Changes the flags of
/// the processor.
pub(super) fn load_size<E: PortableAsm>(a: &mut E, to: R, object: R, at: i32) {
    a.load_ptr(to, object, at + ABOUT);
    a.shr_reg_imm8(to, SIZE_SHIFT);
}

/// Load the number of Young collections the object has survived into `to`.
pub(super) fn load_age<E: PortableAsm>(a: &mut E, to: R, object: R, at: i32) {
    a.load_ptr(to, object, at + ABOUT);
    a.shr_reg_imm8(to, AGE_SHIFT);
    a.and_reg_imm32(to, AGE_MASK);
}

/// Say that `object` is a new one of the program. Overwrites `size`.
pub(super) fn store_new<E: PortableAsm>(a: &mut E, object: R, size: R, age: i32) {
    a.shl_reg_imm8(size, SIZE_SHIFT);
    a.add_reg_imm32(size, fresh(age));
    a.store_ptr(object, ABOUT, size);
}

/// Turn the size in `size` into the word of a published filler.
pub(super) fn filler_word<E: PortableAsm>(a: &mut E, size: R) {
    a.shl_reg_imm8(size, SIZE_SHIFT);
    a.add_reg_imm32(size, OBJECT_PUBLISHED as i32);
}

/// Say that a published filler, or a dead object, takes `size` bytes. Overwrites
/// `size`.
pub(super) fn store_filler<E: PortableAsm>(a: &mut E, object: R, size: R) {
    filler_word(a, size);
    a.store_ptr(object, ABOUT, size);
}

/// Turn the word in `about` into that of a copy which has survived one more
/// collection.
pub(super) fn survived<E: PortableAsm>(a: &mut E, about: R, scratch: R) {
    let oldest = a.create_text_label();
    a.mov_reg_reg(scratch, about);
    a.and_reg_imm32(scratch, (super::MAX_YOUNG_AGE as i32) << AGE_SHIFT);
    a.jcc_label(C::NotEqual, oldest);
    a.add_reg_imm32(about, 1 << AGE_SHIFT);
    a.bind_text_label(oldest);
}

/// Turn the word in `about` into that of a promotion which nobody may walk yet.
pub(super) fn initializing<E: PortableAsm>(a: &mut E, about: R) {
    a.and_reg_imm32(about, !STATE_MASK);
    a.add_reg_imm32(about, OBJECT_INITIALIZING as i32);
}

pub(super) fn published<E: PortableAsm>(a: &mut E, about: R) {
    a.and_reg_imm32(about, !STATE_MASK);
    a.add_reg_imm32(about, OBJECT_PUBLISHED as i32);
}

/// Turn the word of a copy that lost its race into that of a filler.
pub(super) fn abandoned<E: PortableAsm>(a: &mut E, about: R) {
    a.shr_reg_imm8(about, SIZE_SHIFT);
    filler_word(a, about);
}

/// Jump to `filler` unless `about` is the word of an object of the program.
/// Overwrites it.
pub(super) fn unless_object<E: PortableAsm>(a: &mut E, about: R, filler: E::TextLabel) {
    a.and_reg_imm32(about, OBJECT);
    a.jcc_label(C::Equal, filler);
}
