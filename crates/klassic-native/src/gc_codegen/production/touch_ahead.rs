//! First writes to fresh memory, made before the program gets there.
//!
//! The system hands out memory at the first write to a page, and clears it
//! then: 0.1 to 0.5 ms for a page of 2 MiB, more while several threads ask
//! for some. The scanner thread (`scanner.rs`) has nothing to do while a
//! collection only marks, so it writes to what will be used next:
//!
//! - `YOUNG_AHEAD_PAGES` behind what the program allocates in Young. A new
//!   semispace takes the lowest pages that the other one leaves;
//! - `OLD_AHEAD` behind the Old frontier, where the system backs all of Old.
//!
//! A program that ends before its first flip is left alone: it would pay for
//! memory that it never needs.
//!
//! The write replaces a zero by a zero with a compare-and-exchange, so it
//! changes nothing, whoever uses the memory at the same time. With a soft max
//! or an uncommit policy idle memory is to be given back: nothing is touched.
use super::{
    Labels, RT_HEAP_BASE, RT_NEXT_PAGE, RT_OLD_TOP, RT_SPACE_BASE, Runtime, d, young_size,
};
use crate::gc_abi::{HEAP_PAGE_BYTES, HEAP_PAGE_SHIFT};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

const YOUNG: usize = offset_of!(Runtime, touched_young);
const OLD: usize = offset_of!(Runtime, touched_old);
const OLD_AHEAD: u64 = 8 << 20;
/// 16 MiB.
const YOUNG_AHEAD_PAGES: i32 = 128;
/// What one call touches at most.
const CHUNK: u64 = 1 << 20;
/// The smallest page of any target.
const STRIDE: u64 = 4096;

/// `(V3 = runtime) -> V0 = 1` when it touched something, else 0. Only the
/// scanner thread calls it. Clobbers the caller-saved registers.
pub(super) fn step<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    a.mov_imm64(R::V0, 0);
    if !young_size::varies(g) {
        return;
    }
    let old = a.create_text_label();
    let touch = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(super::RT_COLLECTIONS));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);

    // V6 = where to begin, V7 = where to end, both as heap offsets.
    a.load_ptr(R::V7, R::V3, d(RT_NEXT_PAGE));
    a.load_ptr(R::V1, R::V3, d(RT_SPACE_BASE));
    a.sub_reg_reg(R::V7, R::V1);
    a.load_ptr(R::V1, R::V3, d(young_size::FROM_PAGES));
    a.add_reg_reg(R::V7, R::V1);
    a.add_reg_imm32(R::V7, YOUNG_AHEAD_PAGES + 1);
    a.shl_reg_imm8(R::V7, HEAP_PAGE_SHIFT);
    match l.commit {
        Some(_) => a.load_ptr(R::V1, R::V3, d(super::on_demand::YOUNG_USABLE)),
        None => a.mov_imm64(R::V1, g.young_end),
    }
    let usable = a.create_text_label();
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::Below, usable);
    a.mov_reg_reg(R::V7, R::V1);
    a.bind_text_label(usable);
    a.load_ptr(R::V6, R::V3, d(YOUNG));
    a.mov_imm64(R::V8, YOUNG as u64);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Below, touch);

    // The frontier can have passed what was touched, or be in the other half.
    a.bind_text_label(old);
    if l.commit.is_some() {
        // `on_demand.rs` commits Old in steps, and a flip can change the
        // half between reading its frontier and its usable end.
        a.jmp_label(done);
    }
    let near = a.create_text_label();
    let far = a.create_text_label();
    a.load_ptr(R::V1, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V1);
    a.add_reg_u64(R::V7, OLD_AHEAD);
    limit(a, R::V7, g.young_end + 2 * g.old_half);
    a.load_ptr(R::V6, R::V3, d(OLD));
    a.cmp_reg_reg(R::V6, R::V1);
    a.jcc_label(C::Below, far);
    a.mov_reg_reg(R::V2, R::V1);
    a.add_reg_u64(R::V2, OLD_AHEAD);
    a.cmp_reg_reg(R::V6, R::V2);
    a.jcc_label(C::Below, near);
    a.bind_text_label(far);
    a.shr_reg_imm8(R::V1, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(R::V1, HEAP_PAGE_SHIFT);
    a.mov_reg_reg(R::V6, R::V1);
    a.bind_text_label(near);
    a.mov_imm64(R::V8, OLD as u64);
    // Not for less than a chunk: the frontier moves by small steps.
    a.mov_reg_reg(R::V1, R::V6);
    a.add_reg_u64(R::V1, CHUNK);
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::Below, done);

    a.bind_text_label(touch);
    let whole = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V6);
    a.add_reg_u64(R::V1, CHUNK);
    a.cmp_reg_reg(R::V7, R::V1);
    a.jcc_label(C::Below, whole);
    a.mov_reg_reg(R::V7, R::V1);
    a.bind_text_label(whole);
    a.add_reg_reg(R::V8, R::V3);
    a.store_ptr(R::V8, 0, R::V7);
    a.load_ptr(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V6, R::V1);
    a.add_reg_reg(R::V7, R::V1);
    let next = a.create_text_label();
    a.bind_text_label(next);
    a.mov_reg_reg(R::V1, R::V6);
    a.mov_imm64(R::V0, 0);
    a.mov_imm64(R::V2, 0);
    a.atomic_compare_exchange(R::V1, R::V2);
    a.add_reg_u64(R::V6, STRIDE);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Below, next);
    a.mov_imm64(R::V0, 1);
    let out = a.create_text_label();
    a.jmp_label(out);
    a.bind_text_label(done);
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(out);
}

fn limit<E: PortableAsm>(a: &mut E, reg: R, most: u64) {
    let within = a.create_text_label();
    a.cmp_reg_u64(reg, most);
    a.jcc_label(C::Below, within);
    a.mov_imm64(reg, most);
    a.bind_text_label(within);
}

/// Young memory starts behind the page that no object lies in.
pub(super) fn startup<E: PortableAsm>(a: &mut E) {
    super::store_rt_imm(a, YOUNG, HEAP_PAGE_BYTES);
}
