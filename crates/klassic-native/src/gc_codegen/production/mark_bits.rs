//! The tracing bitmap stores a 32-bit epoch alongside 32 mark bits.
//! The four semispaces have separate epochs. Reusing a Young semispace
//! invalidates its marks without changing the Old or Young source epochs.
//! The Old lane owns the Old epochs and the Young lane the Young ones.
//! Epoch changes hold the collector lock and either stop mutators or
//! retire a snapshot that no reader or writer can still use.
use super::{
    HEAP_PAGE_BYTES, HeapGeometry, RT_MARK_ACTIVE, RT_MARK_CYCLES, RT_MARK_VALID, RT_OLD_BASE,
    RT_SPACE_BASE, Runtime, STARTS_WORDS, d, lea_rt, store_rt_imm,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const EPOCHS: usize = offset_of!(Runtime, mark_epochs);
const RETIRED_CYCLE: i32 = offset_of!(Runtime, retired_mark_cycle) as i32;
pub(super) const WORD_SHIFT: u8 = 9; // 32 marks at 16-byte granularity.

pub(super) fn initialize<E: PortableAsm>(a: &mut E) {
    for space in 0..4 {
        store_rt_imm(a, EPOCHS + space * 8, 1);
    }
}

/// Start a lane's trace with fresh marks in its own generation: spaces 0
/// and 1 are the Young semispaces, 2 and 3 the Old halves. The other lane's
/// marks are untouched.
pub(super) fn advance_trace_epochs<E: PortableAsm>(
    a: &mut E,
    l: &super::Labels<E::TextLabel>,
    lane: &super::lane::Lane,
) {
    let spaces = if lane.ignores_old { 0..2 } else { 2..4 };
    for space in spaces {
        lea_rt(a, R::V2, EPOCHS + space * 8);
        advance_prepared(a, l);
    }
}

/// Reclamation has consumed the Old mark and weak sweep has finished. A
/// standalone cut or a continuing trace still has readers and writers.
/// Only the Old epochs advance: the Young lane may be tracing.
pub(super) fn retire_trace<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    for field in [RT_MARK_ACTIVE, RT_MARK_VALID, super::lane::OLD.cut] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, done);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(RT_MARK_CYCLES));
    a.load_ptr_disp32(R::V1, R::V3, RETIRED_CYCLE);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Equal, done);
    a.store_ptr_disp32(R::V3, RETIRED_CYCLE, R::V0);
    for space in 2..4 {
        lea_rt(a, R::V2, EPOCHS + space * 8);
        super::epoch_wrap::advance_mark_epoch(a, g);
    }
    a.bind_text_label(done);
}

/// The stall drained previous relocation and reclamation. Neither
/// inactive half can hold a live reference, and the registry gate keeps
/// both mappings fixed until the flip.
pub(super) fn prepare_flip<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    let g = &l.geo;
    a.load_ptr_disp32(R::V2, R::V3, d(RT_SPACE_BASE));
    a.shr_reg_imm8(R::V2, g.half.trailing_zeros() as u8);
    a.mov_imm64(R::V0, 1);
    a.xor_reg_reg(R::V2, R::V0);
    epoch_address(a, R::V2);
    super::epoch_wrap::prepare_bitmap_reuse(a, l);

    a.load_ptr_disp32(R::V2, R::V3, d(RT_OLD_BASE));
    old_space_index(a, g, R::V2);
    a.mov_imm64(R::V0, 1);
    a.xor_reg_reg(R::V2, R::V0);
    epoch_address(a, R::V2);
    super::epoch_wrap::prepare_bitmap_reuse(a, l);
}

pub(super) fn reuse_young_half<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    let g = &l.geo;
    a.load_ptr_disp32(R::V2, R::V3, d(RT_SPACE_BASE));
    a.shr_reg_imm8(R::V2, g.half.trailing_zeros() as u8);
    epoch_address(a, R::V2);
    advance_prepared(a, l);
}

pub(super) fn reuse_old_half<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    let g = &l.geo;
    a.load_ptr_disp32(R::V2, R::V3, d(RT_OLD_BASE));
    old_space_index(a, g, R::V2);
    epoch_address(a, R::V2);
    advance_prepared(a, l);
}

/// The rendezvous only publishes epochs prepared by its caller.
fn advance_prepared<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.mov_imm64(R::V1, u32::MAX as u64);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, l.fail);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V2, 0, R::V0);
}

/// dst = an Old heap offset -> its space index, 2 or 3. An Old half that
/// is not a power of two (`HeapGeometry`) compares instead of shifting.
fn old_space_index<E: PortableAsm>(a: &mut E, g: &HeapGeometry, dst: R) {
    a.sub_reg_imm32(dst, d(g.young_end as usize));
    if g.old_half.is_power_of_two() {
        a.shr_reg_imm8(dst, g.old_half.trailing_zeros() as u8);
        a.add_reg_imm32(dst, 2);
        return;
    }
    let low = a.create_text_label();
    let done = a.create_text_label();
    a.cmp_reg_imm32(dst, d(g.old_half as usize));
    a.jcc_label(C::Below, low);
    a.mov_imm64(dst, 3);
    a.jmp_label(done);
    a.bind_text_label(low);
    a.mov_imm64(dst, 2);
    a.bind_text_label(done);
}

fn epoch_address<E: PortableAsm>(a: &mut E, dst: R) {
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.add_reg_imm32(dst, d(EPOCHS));
}

/// The shifted tag for an offset in the heap.
fn tag<E: PortableAsm>(a: &mut E, g: &HeapGeometry, off: R, dst: R) {
    let old = a.create_text_label();
    let lookup = a.create_text_label();
    a.mov_reg_reg(dst, off);
    a.cmp_reg_imm32(dst, d(g.young_end as usize));
    a.jcc_label(C::AboveOrEqual, old);
    a.sub_reg_imm32(dst, d(HEAP_PAGE_BYTES as usize));
    a.shr_reg_imm8(dst, g.young_semi_bytes.trailing_zeros() as u8);
    a.jmp_label(lookup);
    a.bind_text_label(old);
    old_space_index(a, g, dst);
    a.bind_text_label(lookup);
    epoch_address(a, dst);
    a.load_ptr_disp32(dst, dst, 0);
    a.shl_reg_imm8(dst, 32);
}

fn word_address<E: PortableAsm>(a: &mut E, g: &HeapGeometry, off: R, dst: R) {
    a.mov_reg_reg(dst, off);
    a.shr_reg_imm8(dst, WORD_SHIFT);
    a.shl_reg_imm8(dst, 3);
    a.add_reg_reg(dst, R::V3);
    a.add_reg_imm32(dst, d(g.layout.mbits as usize));
}

fn bit_mask<E: PortableAsm>(a: &mut E, off: R, bit: R) {
    a.mov_reg_reg(R::V1, off);
    a.shr_reg_imm8(R::V1, 4);
    a.and_reg_imm32(R::V1, 31);
    a.mov_imm64(bit, 1);
    a.shl_reg_count(bit);
}

/// Test the mark at a payload offset. NotEqual means marked.
/// Clobbers V1 and the two scratch registers.
pub(super) fn test<E: PortableAsm>(a: &mut E, g: &HeapGeometry, off: R, bit: R, word: R) {
    let stale = a.create_text_label();
    let done = a.create_text_label();
    bit_mask(a, off, bit);
    word_address(a, g, off, word);
    a.atomic_load_acquire(word, word);
    tag(a, g, off, R::V1);
    a.xor_reg_reg(R::V1, word);
    a.shr_reg_imm8(R::V1, 32);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, stale);
    a.test_reg_reg(word, bit);
    a.jmp_label(done);
    a.bind_text_label(stale);
    a.xor_reg_reg(word, word);
    a.test_reg_reg(word, bit);
    a.bind_text_label(done);
}

/// Mark an offset. Return its previous current-epoch bits in V0 and mask
/// in `bit`. A writer into a stale word replaces its tag and bits by CAS.
pub(super) fn set<E: PortableAsm>(a: &mut E, g: &HeapGeometry, off: R, addr: R, bit: R) {
    let retry = a.create_text_label();
    let stale = a.create_text_label();
    let publish = a.create_text_label();
    let done = a.create_text_label();
    bit_mask(a, off, bit);
    word_address(a, g, off, addr);
    tag(a, g, off, R::V8);
    a.atomic_load_acquire(R::V0, addr);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V1, R::V0);
    a.xor_reg_reg(R::V1, R::V8);
    a.shr_reg_imm8(R::V1, 32);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, stale);
    a.mov_reg_reg(R::V9, R::V0);
    a.jmp_label(publish);
    a.bind_text_label(stale);
    a.mov_reg_reg(R::V9, R::V8);
    a.bind_text_label(publish);
    a.or_reg_reg(R::V9, bit);
    a.mov_reg_reg(R::V1, R::V0);
    a.atomic_compare_exchange(addr, R::V9);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, retry);
    a.xor_reg_reg(R::V1, R::V8);
    a.shr_reg_imm8(R::V1, 32);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(done);
}

/// Copy one Old page's marks into an ordinary bitmap for relocation.
/// Offsets in the saved bitmap do not depend on further epoch changes.
/// V0 is the page offset, V8 the destination address. Clobbers V0, V1,
/// V2, V6..V9.
pub(super) fn snapshot_old_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let next_pair = a.create_text_label();
    let low_stale = a.create_text_label();
    let high_stale = a.create_text_label();
    word_address(a, g, R::V0, R::V6);
    tag(a, g, R::V0, R::V7);
    a.mov_reg_reg(R::V9, R::V8);
    a.add_reg_imm32(R::V9, (STARTS_WORDS * 8) as i32);
    a.bind_text_label(next_pair);
    a.mov_imm64(R::V2, 0);
    for (high, stale) in [(false, low_stale), (true, high_stale)] {
        a.atomic_load_acquire(R::V0, R::V6);
        a.add_reg_imm32(R::V6, 8);
        a.mov_reg_reg(R::V1, R::V0);
        a.xor_reg_reg(R::V1, R::V7);
        a.shr_reg_imm8(R::V1, 32);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::NotEqual, stale);
        a.shl_reg_imm8(R::V0, 32);
        if !high {
            a.shr_reg_imm8(R::V0, 32);
        }
        a.or_reg_reg(R::V2, R::V0);
        a.bind_text_label(stale);
    }
    a.store_ptr_disp32(R::V8, 0, R::V2);
    a.add_reg_imm32(R::V8, 8);
    a.cmp_reg_reg(R::V8, R::V9);
    a.jcc_label(C::Below, next_pair);
}
