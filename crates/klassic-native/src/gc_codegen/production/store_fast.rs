//! The inline store fast path (completion plan step 2.4) and its
//! `--gc-verify` check.
//!
//! Every backend store site (`lib.rs` `Assembler::emit_field_store_fast`,
//! `generator.rs` `Assembler::emit_field_store_fast`) reads the slot's old
//! word and tests it against its own thread's `TH_STORE_BAD` (`masks.rs`)
//! before calling `field_store`, the slow path:
//!
//! ```text
//!   old = [slot]
//!   old & TH_STORE_BAD != 0                      -> call field_store
//!   old == 0 (see "Null slots" below)            -> CAS null -> encoded value, or call field_store
//!   value == 0                                   -> [slot] = 0
//!   value is on a Young heap page                -> [slot] = (value - TH_HEAP_BASE) << 16
//!                                                      | (old & 0xffff)
//!   otherwise (an Old or external value)         -> call field_store
//! ```
//!
//! # Null slots
//!
//! A null old word in a Young holder (an initializing store, mostly) with
//! a null or Young value needs none of `field_store`'s four extra steps
//! even while a lane marks: there is no overwritten referent (SATB), the
//! value is not an Old target (sparse resolution, Old edge) and a Young
//! holder is never remembered. The site encodes the value with its thread
//! record's `TH_FIELD_COLOR` (a copy of `field_color` that `masks::publish`
//! writes with the masks, so it changes only in a rendezvous) and installs
//! it by CAS against null, as `field_store` does for a null slot, so a
//! concurrent writer that filled the slot first is never overwritten
//! unrecorded: a failed CAS calls `field_store`. The CAS is a locked
//! access, so this path sits outside the hit range the decoder tests
//! check; any other holder or value calls `field_store`.
//!
//! # Why a hit may skip `field_store`
//!
//! A hit is legal only where `field_store` would do nothing but encode the
//! value and store it (and certify the slot). `field_store` does four
//! things beyond that, and a hit excludes each:
//!
//! 1. *SATB*: while either lane marks it records the overwritten referent.
//!    The store mask then holds the whole mark field of each marking lane
//!    (`masks.rs`), and every managed word has one bit in each mark field,
//!    so a managed old word misses; a null old word misses explicitly.
//!    Lane `active` flags and the masks change only in a rendezvous, so the
//!    mask a mutator reads agrees with the flags `field_store` would read.
//! 2. *Sparse resolution*: while a sparse Old page moves, a store resolves
//!    a stale Old target first. The store mask includes the load mask,
//!    which then covers every remap color, so every non-null old word
//!    misses.
//! 3. *Old edge*: an Old holder storing an Old value records the edge in
//!    the Old inbound index. Only a null or Young value can hit.
//! 4. *Remembering*: an Old holder storing a Young value records the slot
//!    in the current remembered set and then certifies the word it stored
//!    (`fields.rs`, the remembered parity `0x10 << (epoch & 1)` alone). A
//!    hit needs an old word certified for the current parity, so the slot
//!    is already remembered for this epoch (argued below), and storing the
//!    Young value with the old word's color keeps it certified. A null
//!    value needs no remembering and loses the certification; the next
//!    Young store into the slot misses on the null old word and remembers
//!    it again (the slot bit makes that a no-op while it is still in a set).
//!
//! A hit keeps the old word's mark parities, which may predate the last
//! lane start. Outside marking nothing reads them (`field_offset` accepts
//! either parity, and while a lane marks the store mask covers both).
//!
//! # Why a certified old word means "remembered this epoch"
//!
//! Only two writers produce a certified word: `field_store`, after it has
//! recorded the slot (an Old holder, a Young value), and a fast-path hit,
//! which keeps the certification of a word that already had it. A
//! collector copy, a heal and an Old move write `field_color`, which has
//! both remembered bits and never passes; the settled load recolor keeps
//! the remembered bits but changes nothing else. Fresh Young pages and the
//! Old bump space are zeroed before reuse, so no stale word survives into
//! a new object (its old words are null and miss). Young holders are never
//! certified, so a certified word sits in an Old holder (the verify check
//! asserts it).
//!
//! The slot was recorded in the epoch `e` the certification names. A slot
//! recorded in `e` stays in the current set (or this mutator's buffer, or
//! another's, which is published before any flip, or the previous set,
//! whose scan re-registers it while it holds a Young address) until the
//! flip that ends `e`. So a certified word with the current parity proves
//! the slot remembered if it was certified in the current epoch. It cannot
//! have been certified two (or any even number of) epochs earlier: the
//! word then held a Young referent, and at the next flip every Young
//! object moves, so before that relocation phase closes the slot is healed
//! by its remembered-set scan entry (writing `field_color`, both bits) or
//! overwritten by a store (which misses on the stale remap color and
//! writes through `field_store`), or the Young cut proved its holder dead,
//! after which nothing can store into it. Within the phase the old word's
//! remap color is stale and every store misses. A batch held past the
//! flip that ends its epoch (`remset_lease.rs`) is not published as it
//! stands: each slot is healed through `field_load`, registered at the
//! current epoch, and only then certified for the current parity, so a
//! certification left over from the held epoch is replaced by one that
//! names an epoch in which the slot was recorded.
//!
//! A hit loads the old word and stores without a lock and with no
//! safepoint in between, so the epoch, the masks and the lane flags
//! cannot change under it. A concurrent store by another mutator can
//! change the slot in between; the hit then overwrites a value whose own
//! barrier work (a remembered slot, a conservative Old edge entry, a
//! certification) stays valid. A concurrent remembered-set scan of the slot
//! (the previous set's entry during a relocation phase) clears the slot
//! bit and then reads the slot: it sees a Young value (from the hit or
//! from the certified store before it) and re-registers the slot, or a
//! value stored after it re-decides from the slot.
use super::{
    HeapGeometry, Labels, RT_FIELD_COLOR, RT_HEAP_BASE, RT_PHASE_OPEN, RT_REMSET_EPOCH,
    RT_THREAD_HIGH, RT_THREADS, d, fields, lane, load_runtime, remset, sparse_old, threads,
};
use crate::gc_abi::{REMAP_MASK, REMEMBERED_MASK};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

pub(super) const SLOW_STORES: usize = std::mem::offset_of!(super::Runtime, slow_stores);

/// `field_store_check` (`--gc-verify`): V0 = the old word of a store
/// fast-path hit, V6 = the value, V7 = the slot address, called before the
/// hit stores. Fail unless `field_store` would have done nothing but
/// encode and store: no lane marks, no sparse Old page moves, the old word
/// is a managed word with the current remap color certified for the
/// current remembered parity, the holder is Old, the value is null or
/// Young. With no relocation phase open the slot must also be remembered:
/// its slot bit is set or a mutator's buffer holds it. (During a phase the
/// previous set's scan clears a bit before it re-registers the slot, so
/// membership is not checked then.) Preserves every register.
pub(super) fn emit_check<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let g = &l.geo;
    a.bind_text_label(l.field_store_check);
    if !l.verify_heap {
        a.ret();
        return;
    }
    let saved = [R::V0, R::V1, R::V2, R::V3, R::V8, R::V9, R::V10, R::V11];
    for reg in saved {
        a.push_reg(reg);
    }
    let remembered = a.create_text_label();
    let done = a.create_text_label();
    // Order the reads below after the hit's read of the old word: the
    // certifying mutator wrote its buffer entry before the certified word.
    a.atomic_fence();
    a.mov_reg_reg(R::V9, R::V0);
    load_runtime(a, runtime);
    for flag in [lane::YOUNG.active, lane::OLD.active, sparse_old::LIMIT] {
        a.load_ptr_disp32(R::V1, R::V3, d(flag));
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::NotEqual, l.fail);
    }
    // A managed old word (null fails) with the current remap color.
    fields::field_offset(a, g, R::V9, R::V1, l.fail);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_FIELD_COLOR));
    a.xor_reg_reg(R::V1, R::V9);
    a.and_reg_imm32(R::V1, i32::from(REMAP_MASK));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, l.fail);
    // Certified for the current parity alone.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
    a.and_reg_imm32(R::V1, 1);
    a.mov_imm64(R::V2, 1 << REMEMBERED_MASK.trailing_zeros());
    a.shl_reg_count(R::V2);
    a.mov_reg_reg(R::V1, R::V9);
    a.and_reg_imm32(R::V1, i32::from(REMEMBERED_MASK));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::NotEqual, l.fail);
    // An Old holder.
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.mov_reg_reg(R::V1, R::V7);
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, fields::YOUNG_LOW);
    a.jcc_label(C::Below, l.fail);
    a.mov_imm64(R::V8, g.heap_bytes);
    a.cmp_reg_reg(R::V1, R::V8);
    a.jcc_label(C::AboveOrEqual, l.fail);
    super::scan::page_generation(a, g, R::V1, R::V8);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, l.fail);
    // A null or Young value.
    a.test_reg_reg(R::V6, R::V6);
    a.jcc_label(C::Equal, remembered);
    a.mov_reg_reg(R::V1, R::V6);
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, g.young_payloads().start);
    a.jcc_label(C::Below, l.fail);
    a.cmp_reg_imm32(R::V1, g.heap_bytes as i32);
    a.jcc_label(C::AboveOrEqual, l.fail);
    super::scan::page_generation(a, g, R::V1, R::V8);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::NotEqual, l.fail);

    a.bind_text_label(remembered);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PHASE_OPEN));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, done);
    slot_bit_set(a, g, done);
    // Not yet published: some mutator's buffer holds the slot. A flush
    // sets the slot bit before it empties the buffer, so a slot missed
    // here because its owner was flushing has its bit set by the recheck.
    let each = a.create_text_label();
    let entry = a.create_text_label();
    let next = a.create_text_label();
    let recheck = a.create_text_label();
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_THREADS));
    a.load_ptr_disp32(R::V9, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(each);
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, recheck);
    a.load_ptr_disp32(R::V1, R::V8, threads::TH_REMEMBERED_TOP);
    a.mov_reg_reg(R::V2, R::V8);
    a.add_reg_imm32(R::V2, threads::TH_REMEMBERED_SLOTS);
    a.bind_text_label(entry);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, next);
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::Equal, done);
    a.add_reg_imm32(R::V2, 8);
    a.sub_reg_imm8(R::V1, 1);
    a.jmp_label(entry);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V8, 1 << threads::RECORD_SHIFT);
    a.sub_reg_imm8(R::V9, 1);
    a.jmp_label(each);
    a.bind_text_label(recheck);
    slot_bit_set(a, g, done);
    a.jmp_label(l.fail);

    a.bind_text_label(done);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// Jump to `set` if the slot bit of V7 is set. Clobbers V0, V1, V10, V11.
fn slot_bit_set<E: PortableAsm>(a: &mut E, g: &HeapGeometry, set: E::TextLabel) {
    remset::slot_bit(a, g, R::V7, R::V11, R::V10);
    a.atomic_load_acquire(R::V0, R::V11);
    a.test_reg_reg(R::V0, R::V10);
    a.jcc_label(C::NotEqual, set);
}
