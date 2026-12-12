//! The inline root load barrier selects a prebuilt map for the active
//! Young/Old from-space combination. The sparse set adds at most two
//! 64 KiB granules per aligned heap page (three if the heap is unaligned).
//! Granule indices are address bits 16..31. Aliases outside the heap only
//! take the slow path, which checks exact bounds before moving anything.
use super::{HeapGeometry, RT_HEAP_BASE, RT_RO_LO, RT_RY_LO, Runtime, d, lea_rt};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const GRANULE_SHIFT: u8 = 16;
const ENTRIES: u64 = 1 << GRANULE_SHIFT;
const MAPS: u64 = 9;
// The byte edits use an unaligned word to preserve neighbouring entries.
pub(super) const TABLE_BYTES: u64 = MAPS * ENTRIES + 8;

const ACTIVE: usize = offset_of!(Runtime, root_bad_active);

pub(super) fn startup<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    for old in 0..3 {
        for young in 0..3 {
            lea_rt(
                a,
                R::V6,
                (g.layout.root_bad + (old * 3 + young) * ENTRIES) as usize,
            );
            a.store_ptr_disp32(R::V3, d(ACTIVE), R::V6);
            for (half, base, bytes) in [
                (young, HEAP_PAGE_BYTES, g.young_semi_bytes),
                (old, g.young_end, g.old_half),
            ] {
                if half != 0 {
                    let lo = base + (half - 1) * bytes;
                    a.mov_imm64(R::V0, lo);
                    a.mov_imm64(R::V1, lo + bytes);
                    edit_range(a, Edit::Set(1));
                }
            }
        }
    }
    reset(a, g);
}

/// Publish the map for the two from-spaces, then add the sparse overlay.
pub(super) fn open<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let old = a.create_text_label();
    let publish = a.create_text_label();
    let second_old = a.create_text_label();
    a.mov_imm64(R::V2, 0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RY_LO));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, old);
    a.mov_imm64(R::V2, 1);
    a.cmp_reg_imm32(R::V0, HEAP_PAGE_BYTES as i32);
    a.jcc_label(C::Equal, old);
    a.add_reg_imm32(R::V2, 1);
    a.bind_text_label(old);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RO_LO));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, publish);
    a.cmp_reg_imm32(R::V0, g.young_end as i32);
    a.jcc_label(C::NotEqual, second_old);
    a.add_reg_imm32(R::V2, 3);
    a.jmp_label(publish);
    a.bind_text_label(second_old);
    a.add_reg_imm32(R::V2, 6);
    a.bind_text_label(publish);
    a.shl_reg_imm8(R::V2, GRANULE_SHIFT);
    lea_rt(a, R::V6, g.layout.root_bad as usize);
    a.add_reg_reg(R::V6, R::V2);
    a.store_ptr_disp32(R::V3, d(ACTIVE), R::V6);
    edit_sparse(a, Edit::Set(2));
}

/// Clear the sparse overlay while the set still names its source pages.
pub(super) fn close<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    edit_sparse(a, Edit::ClearSparse);
    reset(a, g);
}

fn reset<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    lea_rt(a, R::V6, g.layout.root_bad as usize);
    a.store_ptr_disp32(R::V3, d(ACTIVE), R::V6);
}

#[derive(Clone, Copy)]
enum Edit {
    Set(i32),
    ClearSparse,
}

fn edit_sparse<E: PortableAsm>(a: &mut E, edit: Edit) {
    super::reloc_set::each_set_page(a, |a| {
        a.mov_reg_reg(R::V0, R::V8);
        a.mov_reg_reg(R::V1, R::V8);
        a.add_reg_imm32(R::V1, HEAP_PAGE_BYTES as i32);
        edit_range(a, edit);
    });
}

/// Update the granules of heap offsets [V0, V1). Sparse updates use a
/// separate bit so clearing them cannot change the prebuilt ranges.
fn edit_range<E: PortableAsm>(a: &mut E, edit: Edit) {
    let each = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V2);
    a.add_reg_reg(R::V1, R::V2);
    a.sub_reg_imm8(R::V1, 1);
    a.shr_reg_imm8(R::V0, GRANULE_SHIFT);
    a.shr_reg_imm8(R::V1, GRANULE_SHIFT);
    a.bind_text_label(each);
    a.mov_reg_reg(R::V6, R::V0);
    a.and_reg_imm32(R::V6, (ENTRIES - 1) as i32);
    a.load_ptr_disp32(R::V2, R::V3, d(ACTIVE));
    a.add_reg_reg(R::V6, R::V2);
    a.load_ptr_disp32(R::V7, R::V6, 0);
    match edit {
        Edit::Set(bit) => {
            a.mov_imm64(R::V2, bit as u64);
            a.or_reg_reg(R::V7, R::V2);
        }
        Edit::ClearSparse => {
            a.mov_imm64(R::V2, !2_u64);
            a.and_reg_reg(R::V7, R::V2);
        }
    }
    a.store_ptr_disp32(R::V6, 0, R::V7);
    a.add_reg_imm32(R::V0, 1);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, each);
}

pub(crate) fn active_offset() -> i32 {
    d(ACTIVE)
}
