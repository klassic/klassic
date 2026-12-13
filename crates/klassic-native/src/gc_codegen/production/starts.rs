//! Object-start publication, independent of mark liveness. Each bit names
//! a 16-byte-aligned payload address. Young writers own disjoint pages;
//! concurrent Old reservations can share a bitmap word.
use super::HeapGeometry;
use super::d;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Compute the address and bit of an offset in a start bitmap. The address
/// register may alias the offset. Clobbers V1, the shift count.
pub(super) fn location<E: PortableAsm>(a: &mut E, table: u64, offset: R, address: R, bit: R) {
    a.mov_reg_reg(address, offset);
    a.mov_reg_reg(R::V1, address);
    a.shr_reg_imm8(R::V1, 4);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(bit, 1);
    a.shl_reg_count(bit);
    a.shr_reg_imm8(address, 10);
    a.shl_reg_imm8(address, 3);
    a.add_reg_reg(address, R::V3);
    a.add_reg_imm32(address, d(table as usize));
}

/// Reject an offset that has no published object start.
pub(super) fn require<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    offset: R,
    address: R,
    bit: R,
    fail: E::TextLabel,
) {
    a.mov_reg_reg(bit, offset);
    a.and_reg_imm32(bit, 15);
    a.jcc_label(C::NotEqual, fail);
    location(a, g.layout.object_starts, offset, address, bit);
    a.atomic_load_acquire(R::V1, address);
    a.test_reg_reg(R::V1, bit);
    a.jcc_label(C::Equal, fail);
}

/// Register the start of an initialized allocation or a complete copy.
/// V0 contains the encoded reference and survives; clobbers V1, V6..V9.
pub(super) fn publish<E: PortableAsm>(a: &mut E, g: &HeapGeometry, shared: bool) {
    a.push_reg(R::V0);
    a.shr_reg_imm8(R::V0, 16);
    location(a, g.layout.object_starts, R::V0, R::V6, R::V7);
    if shared {
        a.atomic_fetch_or(R::V6, R::V7);
    } else {
        a.load_ptr_disp32(R::V1, R::V6, 0);
        a.or_reg_reg(R::V1, R::V7);
        a.atomic_store_release(R::V6, R::V1);
    }
    a.pop_reg(R::V0);
}

/// Protect the pages containing an Old reservation's header. A losing
/// promotion clears its object-start bit but leaves an iterable filler,
/// whose header must remain protected. V0 holds the encoded reference.
pub(super) fn protect_old_header<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    a.mov_reg_reg(R::V6, R::V0);
    a.shr_reg_imm8(R::V6, 16);
    a.sub_reg_imm32(R::V6, super::copy::HEADER);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_FULL_COLLECTIONS));
    a.add_reg_imm32(R::V1, 1);
    stamp_old_header_pages(a, g, R::V6, R::V1);
}

/// Stamp both pages if a header at the given heap offset straddles a page.
/// Clobbers V6 and V7. A zero stamp removes header protection.
pub(super) fn stamp_old_header_pages<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    header: R,
    stamp: R,
) {
    a.mov_reg_reg(R::V6, header);
    a.sub_reg_imm32(R::V6, crate::gc_abi::HEAP_PAGE_BYTES as i32);
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_imm32(R::V7, super::copy::HEADER - 1);
    for page in [R::V6, R::V7] {
        a.shr_reg_imm8(page, crate::gc_abi::HEAP_PAGE_SHIFT);
        a.shl_reg_imm8(page, 3);
        a.add_reg_reg(page, R::V3);
        a.add_reg_imm32(page, g.layout.old_headers as i32);
        a.atomic_store_release(page, stamp);
    }
}

/// Clear an object start before leaving a filler or absorbing a dead extent.
/// V0 contains the encoded reference; clobbers V0, V1, V6..V9.
pub(super) fn unpublish<E: PortableAsm>(a: &mut E, g: &HeapGeometry, shared: bool) {
    a.shr_reg_imm8(R::V0, 16);
    location(a, g.layout.object_starts, R::V0, R::V6, R::V7);
    a.mov_imm64(R::V1, u64::MAX);
    a.xor_reg_reg(R::V7, R::V1);
    if shared {
        let retry = a.create_text_label();
        a.atomic_load_acquire(R::V0, R::V6);
        a.bind_text_label(retry);
        a.mov_reg_reg(R::V8, R::V0);
        a.mov_reg_reg(R::V9, R::V0);
        a.and_reg_reg(R::V9, R::V7);
        a.atomic_compare_exchange(R::V6, R::V9);
        a.cmp_reg_reg(R::V0, R::V8);
        a.jcc_label(C::NotEqual, retry);
    } else {
        a.load_ptr_disp32(R::V1, R::V6, 0);
        a.and_reg_reg(R::V1, R::V7);
        a.atomic_store_release(R::V6, R::V1);
    }
}
