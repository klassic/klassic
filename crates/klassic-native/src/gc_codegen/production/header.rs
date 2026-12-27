//! The words in front of a production object, and the only place that knows how
//! its size is kept there.
//!
//! The descriptor word becomes the forwarding reference when the object moves.
//! Its size is read after that too, so the two must not share a word.
use crate::gc_abi::ObjectHeader;
use crate::portable_asm::{PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Where the header begins, from the address in the register at hand: that of
/// the header itself, or that of the payload, which references hold.
pub(super) const AT_HEADER: i32 = 0;
pub(super) const AT_PAYLOAD: i32 = -(size_of::<ObjectHeader>() as i32);

const SIZE: i32 = offset_of!(ObjectHeader, payload_bytes) as i32;

/// Load the object's size, without its header, into `to`.
pub(super) fn load_size<E: PortableAsm>(a: &mut E, to: R, object: R, at: i32) {
    a.load_ptr(to, object, at + SIZE);
}

/// Set the size of an object that is not published yet, or is dead.
pub(super) fn store_size<E: PortableAsm>(a: &mut E, object: R, at: i32, size: R) {
    a.store_ptr(object, at + SIZE, size);
}
