//! Step 2.6: remap a remembered slot whose holder is moving.
//!
//! While sparse Old pages move (`sparse_old.rs`, `reloc_set.rs`), a
//! previous-set entry may name a slot inside one of them. Until Step 2.6 the relocation scan
//! dropped such an entry and relied on the Cheney scan of the holder's
//! copy to register its Young fields at the new address: correct, but the
//! Old-to-Young edge then existed only as "some later scan will reach the
//! copy". Now the entry is remapped where it is consumed:
//!
//! 1. The holder is the live object (a set bit of the slot page's own
//!    slice of the saved mark bitmaps, `reclaim::OLD_CANDIDATE_STARTS`)
//!    with the highest payload offset at or below the slot, found by a
//!    bounded backward walk over that slice (at most one word per 1 KiB
//!    of the page, then at most 63 shifts; it never crosses into another
//!    page's slice). The slot must lie inside that object's payload;
//!    otherwise its holder was not marked live by the mark that selected
//!    the page, so nothing reachable depends on the entry and it is
//!    dropped, exactly as `require_source` treats such objects.
//! 2. The holder is forwarded with the scanner's own copier (copied once,
//!    or the winner's copy taken), and the slot becomes the copy's payload
//!    address plus the slot's offset in the holder.
//! 3. The rewritten slot then goes through the ordinary path of
//!    `remset::scan_entry`: the Young referent is forwarded, the slot
//!    healed by a CAS and registered in the current set while it holds a
//!    Young word. Mutators write the copy only (every load of the source
//!    page is a barrier miss while it moves, `masks.rs`), so the rewritten
//!    slot is the one their stores register too.
//!
//! The Cheney scan of the copy still visits the same field; registering a
//! slot twice is a no-op (the slot bit), so the two paths need no order.
//! Each scanner keeps the slot and the offset in its own scratch words, and
//! the helper's claim holds the phase open until it releases its lease.
use super::{
    RT_HEAP_BASE, Runtime, STARTS_WORDS, copy::PAYLOAD, d, fields::forward_field, lea_rt,
    reclaim::OLD_CANDIDATE_STARTS, reloc_set,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const REMAPPED: usize = offset_of!(Runtime, remset_remapped);

/// V6 = the slot's relocation-set offset (`sparse_old::source_offset`).
/// `slot` holds the absolute slot address and `scratch` is a private
/// word of the same scanner. On success the remapped slot address is in
/// `slot` and control continues at `remapped`; a slot outside every live
/// holder continues at `dropped`. Clobbers every caller-saved register.
pub(super) fn remap<E: PortableAsm>(
    a: &mut E,
    fwd: E::TextLabel,
    slot: usize,
    scratch: usize,
    remapped: E::TextLabel,
    dropped: E::TextLabel,
) {
    let word = a.create_text_label();
    let found = a.create_text_label();
    let top = a.create_text_label();
    let located = a.create_text_label();
    // V8 = bitmap word index, V1 = left shift that puts the slot's own
    // 16-byte unit at bit 63 (bits for higher units fall out).
    a.mov_reg_reg(R::V8, R::V6);
    a.shr_reg_imm8(R::V8, 10);
    a.mov_reg_reg(R::V0, R::V6);
    a.shr_reg_imm8(R::V0, 4);
    a.and_reg_imm32(R::V0, 63);
    a.mov_imm64(R::V1, 63);
    a.sub_reg_reg(R::V1, R::V0);
    a.bind_text_label(word);
    a.mov_reg_reg(R::V2, R::V8);
    a.shl_reg_imm8(R::V2, 3);
    a.add_reg_reg(R::V2, R::V3);
    a.load_ptr_disp32(R::V2, R::V2, d(OLD_CANDIDATE_STARTS));
    a.shl_reg_count(R::V2);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, found);
    // Nothing live at or below the slot in this word: the previous one,
    // unless this is the first word of the slot page's slice.
    a.mov_reg_reg(R::V2, R::V8);
    a.and_reg_imm32(R::V2, STARTS_WORDS as i32 - 1);
    a.jcc_label(C::Equal, dropped);
    a.sub_reg_imm8(R::V8, 1);
    a.mov_imm64(R::V1, 0);
    a.jmp_label(word);
    // The highest set bit: shift until it reaches bit 63, counting in V1.
    a.bind_text_label(found);
    a.bind_text_label(top);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Less, located);
    a.shl_reg_imm8(R::V2, 1);
    a.add_reg_imm32(R::V1, 1);
    a.jmp_label(top);
    a.bind_text_label(located);
    // V0 = the holder's payload set offset: (word * 64 + 63 - shifts) *
    // 16.
    a.mov_reg_reg(R::V0, R::V8);
    a.shl_reg_imm8(R::V0, 6);
    a.add_reg_imm32(R::V0, 63);
    a.sub_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 4);
    // V7 = the slot's offset in the holder; it must lie in the payload.
    a.mov_reg_reg(R::V7, R::V6);
    a.sub_reg_reg(R::V7, R::V0);
    reloc_set::heap_offset(a, R::V0, R::V2);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V2, R::V0);
    // A forwarding claim rewrites the descriptor word, never the size.
    a.load_ptr_disp32(R::V2, R::V2, PAYLOAD);
    a.cmp_reg_reg(R::V7, R::V2);
    a.jcc_label(C::AboveOrEqual, dropped);
    a.store_ptr_disp32(R::V3, d(scratch), R::V7);
    // Forward the holder (V0 = its heap payload offset).
    a.shl_reg_imm8(R::V0, 16);
    forward_field(a, fwd);
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(scratch));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(slot), R::V0);
    // The primary scanner and the helper both count: a CAS loop.
    let retry = a.create_text_label();
    lea_rt(a, R::V1, REMAPPED);
    a.atomic_load_acquire(R::V0, R::V1);
    a.bind_text_label(retry);
    a.mov_reg_reg(R::V6, R::V0);
    a.mov_reg_reg(R::V7, R::V0);
    a.add_reg_imm32(R::V7, 1);
    a.atomic_compare_exchange(R::V1, R::V7);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, retry);
    a.jmp_label(remapped);
}
