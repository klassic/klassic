//! Step 2.5: epoch leases on mutator remembered batches.
//!
//! A mutator buffers the Old slots its stores make point at Young objects
//! (`remset::record_store`) and stamps the batch with the remembered epoch
//! current when its first slot went in: the batch holds a lease on that
//! epoch. `flush_remembered` publishes a batch whose lease is still
//! current as before. A batch whose epoch has ended (a flip happened while
//! it was held) is not trusted entry by entry: it is re-recorded here, one
//! slot at a time, against what the slot holds now.
//!
//! For each slot:
//!
//! 1. If an Old move since the stamp may have taken the holder elsewhere,
//!    the address is not read at all and the slot is dropped. A full
//!    collection (`remset_full_moved_epoch`) moved every Old holder and
//!    rebuilt both sets from the moved objects' fields; a sparse Old move
//!    (`remset_page_moved`, per source page) copied the page's live
//!    holders, and the relocation scan registers their Young fields at
//!    the new slots. The moved words were written with `field_color`
//!    (both remembered bits), so no dropped slot is left looking
//!    certified. Holders outside the moved page keep their addresses and
//!    are re-recorded. The relocation scan remaps a *published* entry of
//!    a moving page to the holder's copy (`remset_remap.rs`, Step 2.6), but
//!    a held batch is not remapped: it can outlive the move and the page's
//!    retirement, after which neither the page's saved starts nor its
//!    forwarding records exist to find the holder, and the move has
//!    registered the copy's Young fields already.
//! 2. The slot is re-read. Null, external, Old and malformed words are
//!    dropped: nothing in the Young generation depends on the slot.
//! 3. A Young word goes through the load barrier's slow path
//!    (`field_load`): during a relocation phase a from-space referent is
//!    forwarded (copied once, or the winner's copy taken) and the slot
//!    healed by a CAS; outside one a stale remap color is healed. A
//!    referent promoted by that forwarding records its Old edge there.
//! 4. The slot is read again. If it still holds a Young word it is
//!    registered with `remset::remember` at the current epoch (the slot
//!    bit makes that a no-op when either set already holds the slot), and
//!    the word read is then certified for the current remembered parity by
//!    a CAS, exactly as `field_store` certifies a stored word after
//!    recording its slot (`store_fast.rs`: a certified word means
//!    "remembered this epoch"). A word whose remap color is not current is
//!    left uncertified. A CAS that loses to a concurrent store leaves the
//!    newer word to its own barrier, which records and certifies it.
//!
//! The flush runs on the mutator that owns the batch, concurrently with
//! other mutators, the worker and the relocation scan, without a lock:
//! slot reads are acquire loads, heals and certification are CASes, the
//! slot bit is set by an atomic OR and a set entry is reserved by a CAS
//! on the length (`remember`), and the counters are atomic increments. A
//! scanner that consumes the slot's previous-set entry concurrently clears
//! the slot bit before it reads the slot, so whichever of the two runs
//! second re-registers a slot that still holds a Young word.
//!
//! The production protocol publishes every buffer before any pause that
//! flips the sets or moves Old holders (`collect.rs`, `young_lane.rs`,
//! the rendezvous park paths), so today a stale batch arises only when a
//! batch is held across a flip; the harness holds one deliberately. A
//! holder that died and whose memory was reused in the meantime is
//! excluded the same way: Old reuse follows an Old mark finish, which is
//! also a rendezvous that publishes every buffer.
use super::HeapGeometry;
use super::threads::{TH_REMEMBERED_SLOTS, TH_SELF};
use super::{
    Labels, RT_FIELD_COLOR, RT_FULL, RT_HEAP_BASE, RT_REMSET_EPOCH, Runtime, copy::bump, d,
    fields::young_field_offset, remset::remember,
};
use crate::gc_abi::{HEAP_PAGE_SHIFT, REMAP_MASK, REMEMBERED_MASK};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const RERECORDED: usize = offset_of!(Runtime, remset_rerecorded);
pub(super) const STALE_DROPPED: usize = offset_of!(Runtime, remset_stale_dropped);
const FULL_MOVED: usize = offset_of!(Runtime, remset_full_moved_epoch);

/// Address base for the movement epoch of a validated heap offset.
fn page_stamp<E: PortableAsm>(a: &mut E, offset: R) {
    a.sub_reg_imm32(offset, crate::gc_abi::HEAP_PAGE_BYTES as i32);
    a.shr_reg_imm8(offset, HEAP_PAGE_SHIFT);
    a.shl_reg_imm8(offset, 3);
    a.add_reg_reg(offset, R::V3);
}

/// After the remembered epoch advanced in a pause that may move Old
/// holders (V3 = runtime, every mutator parked; clobbers V0, V1): stamp
/// the new epoch on a full collection (`full_flip`: this pause decided
/// `RT_FULL`) and on every source page of a sparse Old move that opened.
/// Clobbers V0, V1, V7..V9 as well.
pub(super) fn note_old_moves<E: PortableAsm>(a: &mut E, g: &HeapGeometry, full_flip: bool) {
    let sparse = a.create_text_label();
    let done = a.create_text_label();
    if full_flip {
        a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, sparse);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
        a.store_ptr_disp32(R::V3, d(FULL_MOVED), R::V1);
        // A full flip never opens a sparse move.
        a.jmp_label(done);
    }
    a.bind_text_label(sparse);
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    super::reloc_set::each_set_page(a, |a| {
        a.mov_reg_reg(R::V7, R::V8);
        page_stamp(a, R::V7);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
        a.store_ptr_disp32(R::V7, d(g.layout.remset_page_moved), R::V1);
    });
    a.bind_text_label(done);
}

/// Re-record the calling mutator's stale batch (see the module comment).
/// V3 = runtime, V7 = the batch's epoch, V8 = its length (non-zero).
/// Clobbers V0-V2 and V6-V11; leaves V8 zero. The caller empties the
/// buffer afterwards.
pub(super) fn rerecord<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let g = &l.geo;
    let each = a.create_text_label();
    let dropped = a.create_text_label();
    let next = a.create_text_label();
    a.mov_reg_reg(R::V6, R::V7);
    a.load_mutator_word(R::V9, R::V3, 0, TH_SELF);
    a.add_reg_imm32(R::V9, TH_REMEMBERED_SLOTS);
    a.bind_text_label(each);
    a.load_ptr_disp32(R::V7, R::V9, 0);
    // 1. A holder moved since the stamp: do not read the stale address.
    a.load_ptr_disp32(R::V0, R::V3, d(FULL_MOVED));
    a.cmp_reg_reg(R::V6, R::V0);
    a.jcc_label(C::Below, dropped);
    a.mov_reg_reg(R::V0, R::V7);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    // The field store recorded a validated heap slot. Its page stamp
    // remains meaningful even after the holder moves.
    page_stamp(a, R::V0);
    a.load_ptr_disp32(R::V0, R::V0, d(g.layout.remset_page_moved));
    a.cmp_reg_reg(R::V6, R::V0);
    a.jcc_label(C::Below, dropped);
    // 2. Re-read: only a slot that still holds a Young word matters.
    a.atomic_load_acquire(R::V0, R::V7);
    young_field_offset(a, g, R::V0, R::V1, R::V2, dropped);
    // 3. Heal a from-space referent or a stale remap color.
    a.mov_reg_reg(R::V10, R::V7);
    a.call_label(l.field_load);
    // 4. Read again, register at the current epoch, then certify.
    a.atomic_load_acquire(R::V0, R::V7);
    young_field_offset(a, g, R::V0, R::V1, R::V2, dropped);
    a.mov_reg_reg(R::V11, R::V0);
    remember(a, l, R::V7, R::V1, R::V2);
    bump(a, RERECORDED, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_FIELD_COLOR));
    a.xor_reg_reg(R::V1, R::V11);
    a.and_reg_imm32(R::V1, i32::from(REMAP_MASK));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, next);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
    a.and_reg_imm32(R::V1, 1);
    a.mov_imm64(R::V2, 1 << REMEMBERED_MASK.trailing_zeros());
    a.shl_reg_count(R::V2);
    a.mov_reg_reg(R::V0, R::V11);
    a.mov_reg_reg(R::V1, R::V11);
    a.and_reg_imm32(R::V1, !i32::from(REMEMBERED_MASK));
    a.or_reg_reg(R::V1, R::V2);
    a.atomic_compare_exchange(R::V7, R::V1);
    a.jmp_label(next);
    a.bind_text_label(dropped);
    bump(a, STALE_DROPPED, R::V0);
    a.bind_text_label(next);
    a.add_reg_imm32(R::V9, 8);
    a.sub_reg_imm8(R::V8, 1);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::NotEqual, each);
}
