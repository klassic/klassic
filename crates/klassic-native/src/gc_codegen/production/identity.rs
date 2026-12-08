//! Stable IDs for production objects. The low state bits retain the ABI
//! publication flags. The direct collector stores an identity in the high
//! bits and copies the complete state word when moving the object.
use super::{Labels, RT_IDENTITY_HIGH, lea_rt, threads};
use crate::gc_abi::{OBJECT_PUBLISHED, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

pub(super) const STATE_SHIFT: u8 = 2;
pub(super) const STATE_MASK: i32 = (1 << STATE_SHIFT) - 1;
pub(super) const STATE: i32 = offset_of!(ObjectHeader, state) as i32;
pub(super) const PAYLOAD_STATE: i32 = STATE - size_of::<ObjectHeader>() as i32;
const BATCH: i32 = 1024;
const LIMIT: u64 = 1 << (64 - STATE_SHIFT);

/// Return a freshly published state in V0, preserving the other registers.
/// Contention happens only when a mutator reserves another batch of IDs.
pub(super) fn emit_fresh<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let saved = [R::V1, R::V2, R::V6, R::V7];
    let retry = a.create_text_label();
    let have = a.create_text_label();
    a.bind_text_label(l.fresh_identity);
    for reg in saved {
        a.push_reg(reg);
    }
    threads::IDENTITY_NEXT.load(a, R::V0);
    threads::IDENTITY_END.load(a, R::V1);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, have);
    lea_rt(a, R::V7, RT_IDENTITY_HIGH);
    a.mov_imm64(R::V6, LIMIT);
    a.bind_text_label(retry);
    a.atomic_load_acquire(R::V0, R::V7);
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, BATCH);
    a.cmp_reg_reg(R::V1, R::V6);
    a.jcc_label(C::Above, l.fail);
    a.mov_reg_reg(R::V2, R::V0);
    a.atomic_compare_exchange(R::V7, R::V1);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, retry);
    threads::IDENTITY_END.store(a, R::V1);
    a.bind_text_label(have);
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, 1);
    threads::IDENTITY_NEXT.store(a, R::V1);
    a.shl_reg_imm8(R::V0, STATE_SHIFT);
    a.mov_imm64(R::V1, OBJECT_PUBLISHED);
    a.or_reg_reg(R::V0, R::V1);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}
