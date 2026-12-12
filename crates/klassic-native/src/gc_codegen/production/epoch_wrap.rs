//! Step 2.6: what happens when a collector epoch wraps.
//!
//! Several words are compared as 32-bit tags. Each one used to stop the
//! program at its wrap point (or, for the remembered set, relied on the
//! wrap being harmless without saying so). Every wrap is now handled
//! where the epoch advances, in a context that already excludes the
//! readers that matter, and is counted in `epoch_wraps`:
//!
//! - **Remembered-set epoch** (`remset_epoch`). The word is 64 bits, but a
//!   set entry keeps only its low 32 bits next to the slot offset
//!   (`remset::ENTRY_OFFSET_BITS`). Only the current and the previous set
//!   ever hold entries, and `checked_entry` compares stamps modulo 2^32,
//!   so the stamps are unambiguous anyway; the guard makes that
//!   independent of the argument: the Young collection whose flip would
//!   take the low 32 bits from 2^32 - 1 to 0 is forced to be a full
//!   collection (`collect.rs`), which empties both sets before any entry
//!   carries a post-wrap stamp, and an Old-only relocation is not opened
//!   at that epoch (it flips the sets too). The full collection is the
//!   existing path, so the forced stop is the ordinary full-collection
//!   pause, once per 2^32 flips. Everything else that reads the epoch
//!   uses all 64 bits and never wraps in practice: mutator batch stamps
//!   (`TH_REMEMBERED_EPOCH`), `remset_full_moved_epoch` and
//!   `remset_page_moved` (`remset_lease.rs` compares them with an
//!   unsigned below), and the certified-bit parity `epoch & 1`, which
//!   keeps alternating across the 32-bit boundary because 2^32 is even.
//! - **Per-space mark epochs** (`mark_epochs`, `mark_bits.rs`). A bitmap
//!   word carries the 32-bit epoch it was written in. At the wrap the
//!   space's bitmap words are zeroed (tag 0, never current) and then the
//!   epoch restarts at 1 with a release store. A reader in between sees
//!   either a current mark or nothing, which is what the advance itself
//!   allows. Zeroing is one pass over the space's bitmap (1/512 of its
//!   bytes) inside the advance's existing rendezvous or retirement.
//! - **Liveness tag** (`mark_tag`). The per-Old-page accounting
//!   (`old_mark_pages`, `old_mark_span_ends`) and the weak cutoff
//!   (`weak_mark_epoch`) are tagged with the lane start's 32-bit tag. It
//!   used to be `mark_cycles`, which made the program fail after 2^32
//!   lane starts; `mark_cycles` now only counts. At the wrap both page
//!   tables (two words per Old page) are zeroed and the tag restarts at
//!   1, so tag 0 still means "no mark" to the weak sweep. A weak entry's
//!   stamp is rewritten by every sweep, so no stale stamp can equal a
//!   restarted tag.
//! - **Relocation scan frontiers** (`young_scan_epoch`, `scan.rs`). The
//!   upper 32 bits tag each page's saved frontier. At the wrap the
//!   frontier table (one word per Young page) is cleared under the
//!   collector lock while no scanner runs.
//! - **Old inbound holder incarnations** (`old_inbound.rs`). A row entry
//!   carries its holder page's 32-bit incarnation. When a page's
//!   incarnation wraps, every inbound row is marked saturated: no entry of
//!   any row is read again until reclamation reformats the row, and a
//!   saturated row sends its page's relocation through the full inbound
//!   walk, which is always correct.
//!
//! Mark colors and the remembered parity are one-hot bits that flip at
//! each lane start or flip (`fields.rs`, `masks.rs`); they have no counter
//! to wrap.
//!
//! `--gc-epoch-stress` starts every one of these just below its wrap point
//! so that ordinary programs cross each wrap within a few collections.
use super::{
    HEAP_PAGE_BYTES, HeapGeometry, RT_REMSET_EPOCH, RT_YOUNG_SCAN_EPOCH, Runtime, copy::bump, d,
    lea_rt, store_rt_imm,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const WRAPS: usize = offset_of!(Runtime, epoch_wraps);
pub(super) const MARK_TAG: usize = offset_of!(Runtime, mark_tag);
const MARK_EPOCHS: usize = offset_of!(Runtime, mark_epochs);
const U32_MAX: u64 = u32::MAX as u64;
/// Bitmap words per Young semispace and per Old half (`mark_bits.rs`:
/// one word per 512 heap bytes).
const BITMAP_SHIFT: u8 = 9;

/// Start values under `--gc-epoch-stress`. Each wraps within three
/// advances (the inbound incarnation at its page's first retirement).
pub(super) const STRESS_REMSET_EPOCH: u64 = (1 << 32) - 3;
pub(super) const STRESS_MARK_EPOCH: u64 = U32_MAX - 2;
pub(super) const STRESS_MARK_TAG: u64 = U32_MAX - 2;
pub(super) const STRESS_SCAN_EPOCH: u64 = ((1 << 32) - 3) << 32;
pub(super) const STRESS_INBOUND: u64 = U32_MAX;

/// Startup under `--gc-epoch-stress` (V3 = runtime; clobbers V0, V1).
/// Before any thread exists, so plain stores.
pub(super) fn stress<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    store_rt_imm(a, RT_REMSET_EPOCH, STRESS_REMSET_EPOCH);
    for space in 0..4 {
        store_rt_imm(a, MARK_EPOCHS + space * 8, STRESS_MARK_EPOCH);
    }
    store_rt_imm(a, MARK_TAG, STRESS_MARK_TAG);
    store_rt_imm(a, RT_YOUNG_SCAN_EPOCH, STRESS_SCAN_EPOCH);
    let each = a.create_text_label();
    a.push_reg(R::V2);
    lea_rt(a, R::V1, g.layout.old_inbound_epochs as usize);
    lea_rt(
        a,
        R::V2,
        (g.layout.old_inbound_epochs + g.old_pages * 8) as usize,
    );
    a.mov_imm64(R::V0, STRESS_INBOUND);
    a.bind_text_label(each);
    a.store_ptr_disp32(R::V1, 0, R::V0);
    a.add_reg_imm32(R::V1, 8);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, each);
    a.pop_reg(R::V2);
}

/// In a Young collection's pause, before the full/young decision (V3 =
/// runtime; clobbers V0, V2, preserves V1): jump to `full` and count a
/// wrap when this flip would take the stamp's low 32 bits to zero.
pub(super) fn remset_full_due<E: PortableAsm>(a: &mut E, full: E::TextLabel) {
    let not_due = a.create_text_label();
    remset_at_wrap(a, not_due);
    bump(a, WRAPS, R::V0);
    a.jmp_label(full);
    a.bind_text_label(not_due);
}

/// Jump to `not_due` unless the remembered epoch's low 32 bits are
/// 2^32 - 1. Clobbers V0 and V2.
pub(super) fn remset_at_wrap<E: PortableAsm>(a: &mut E, not_due: E::TextLabel) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_EPOCH));
    a.shl_reg_imm8(R::V0, 32);
    a.shr_reg_imm8(R::V0, 32);
    a.mov_imm64(R::V2, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, not_due);
}

/// Rebase the frontier epoch before a relocation rendezvous. The caller
/// owns the registry gate, so a closed phase cannot be reopened in between.
pub(super) fn prepare_scan_epoch<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    let g = &l.geo;
    let done = a.create_text_label();
    let unlock = a.create_text_label();
    let each = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RT_YOUNG_SCAN_EPOCH));
    a.mov_imm64(R::V1, U32_MAX << 32);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::NotEqual, done);
    super::worker::lock(a, l);
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_PHASE_OPEN));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, unlock);
    lea_rt(a, R::V1, g.layout.young_scan_top);
    lea_rt(a, R::V2, g.layout.young_scan_top + g.pages as usize * 8);
    a.bind_text_label(each);
    // Under the collector lock with no scanner: a plain store.
    a.store_ptr_disp32(R::V1, 0, R::V0);
    a.add_reg_imm32(R::V1, 8);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, each);
    bump(a, WRAPS, R::V0);
    // The next Cheney initialization advances 0 to the first live epoch.
    store_rt_imm(a, RT_YOUNG_SCAN_EPOCH, 0);
    a.bind_text_label(unlock);
    super::worker::unlock(a, l);
    a.bind_text_label(done);
}

/// Clear a wrapping destination bitmap while the space is idle. V2
/// addresses its epoch, and remains live across the collector lock.
pub(super) fn prepare_bitmap_reuse<E: PortableAsm>(a: &mut E, l: &super::Labels<E::TextLabel>) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.mov_imm64(R::V1, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, done);
    super::worker::lock(a, l);
    reset_bitmap(a, &l.geo);
    super::worker::unlock(a, l);
    a.bind_text_label(done);
}

/// Prepare a lane's bitmap wrap when its previous trace no longer has
/// readers. The registry gate excludes new traces and flips until the
/// snapshot. The other lane uses a disjoint bitmap.
pub(super) fn prepare_trace_bitmaps<E: PortableAsm>(
    a: &mut E,
    l: &super::Labels<E::TextLabel>,
    lane: &super::lane::Lane,
    defer: E::TextLabel,
) {
    let first = if lane.ignores_old { 0 } else { 2 };
    let prepare = a.create_text_label();
    let busy = a.create_text_label();
    let done = a.create_text_label();
    a.mov_imm64(R::V1, U32_MAX);
    for space in first..first + 2 {
        a.load_ptr_disp32(R::V0, R::V3, d(MARK_EPOCHS + space * 8));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::AboveOrEqual, prepare);
    }
    a.jmp_label(done);
    a.bind_text_label(prepare);
    super::worker::lock(a, l);
    for field in [super::RT_PHASE_OPEN, lane.active, lane.valid] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, busy);
    }
    if lane.ignores_young {
        for field in [super::RT_RC_STAGE, super::sparse_old::READY] {
            a.load_ptr_disp32(R::V0, R::V3, d(field));
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::NotEqual, busy);
        }
        a.load_ptr_disp32(R::V0, R::V3, d(lane.cut));
        a.cmp_reg_imm8(R::V0, super::mark::CUT_SWEEP_PENDING);
        a.jcc_label(C::Equal, busy);
    }
    for slot in super::mark_help::slots(lane) {
        lea_rt(a, R::V1, slot.inflight);
        a.atomic_load_acquire(R::V0, R::V1);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, busy);
    }
    for space in first..first + 2 {
        let skip = a.create_text_label();
        lea_rt(a, R::V2, MARK_EPOCHS + space * 8);
        a.load_ptr_disp32(R::V0, R::V2, 0);
        a.mov_imm64(R::V1, U32_MAX);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::Below, skip);
        reset_bitmap(a, &l.geo);
        a.bind_text_label(skip);
    }
    super::worker::unlock(a, l);
    a.jmp_label(done);
    a.bind_text_label(busy);
    super::worker::unlock(a, l);
    a.jmp_label(defer);
    a.bind_text_label(done);
}

fn reset_bitmap<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    clear_space_bitmap(a, g);
    bump(a, WRAPS, R::V0);
    // The next trace or flip publishes epoch 1 via the ordinary increment.
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V2, R::V0);
}

/// Advance the mark epoch at address V2 during retirement, wrapping
/// from 2^32 - 1 to 1 after zeroing the space's bitmap words. Clobbers
/// V0, V1.
pub(super) fn advance_mark_epoch<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let normal = a.create_text_label();
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.mov_imm64(R::V1, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, normal);
    clear_space_bitmap(a, g);
    bump(a, WRAPS, R::V0);
    a.mov_imm64(R::V0, 1);
    // Readers must see the zeroed words before the restarted epoch.
    a.atomic_store_release(R::V2, R::V0);
    a.jmp_label(done);
    a.bind_text_label(normal);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V2, 0, R::V0);
    a.bind_text_label(done);
}

/// Zero the bitmap words of the space whose epoch is at V2. Clobbers V0,
/// V1; preserves the rest.
fn clear_space_bitmap<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let old = a.create_text_label();
    let words = a.create_text_label();
    let each = a.create_text_label();
    a.push_reg(R::V6);
    a.push_reg(R::V7);
    // V6 = space index: 0 and 1 are Young semispaces, 2 and 3 Old halves.
    a.mov_reg_reg(R::V6, R::V2);
    a.sub_reg_reg(R::V6, R::V3);
    a.sub_reg_imm32(R::V6, d(MARK_EPOCHS));
    a.shr_reg_imm8(R::V6, 3);
    a.mov_reg_reg(R::V7, R::V6);
    a.cmp_reg_imm32(R::V6, 2);
    a.jcc_label(C::AboveOrEqual, old);
    let young_words = g.young_semi_bytes >> BITMAP_SHIFT;
    let old_words = g.old_half >> BITMAP_SHIFT;
    debug_assert!(young_words.is_power_of_two());
    a.shl_reg_imm8(R::V7, young_words.trailing_zeros() as u8);
    a.add_reg_imm32(R::V7, (HEAP_PAGE_BYTES >> BITMAP_SHIFT) as i32);
    a.mov_imm64(R::V1, young_words);
    a.jmp_label(words);
    a.bind_text_label(old);
    a.sub_reg_imm32(R::V7, 2);
    // V7 = 0 or 1: the Old half's first word.
    if old_words.is_power_of_two() {
        a.shl_reg_imm8(R::V7, old_words.trailing_zeros() as u8);
    } else {
        let first = a.create_text_label();
        a.test_reg_reg(R::V7, R::V7);
        a.jcc_label(C::Equal, first);
        a.mov_imm64(R::V7, old_words);
        a.bind_text_label(first);
    }
    a.add_reg_imm32(R::V7, (g.young_end >> BITMAP_SHIFT) as i32);
    a.mov_imm64(R::V1, old_words);
    a.bind_text_label(words);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, d(g.layout.mbits as usize));
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(each);
    // A concurrent `mark_bits::set` CASes against whatever it read.
    a.atomic_store_release(R::V7, R::V0);
    a.add_reg_imm32(R::V7, 8);
    a.sub_reg_imm8(R::V1, 1);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::NotEqual, each);
    a.pop_reg(R::V7);
    a.pop_reg(R::V6);
}

/// At the tag wrap, clear both Old liveness tables before asking
/// mutators to park. The registry gate excludes other mark starts.
/// If the previous cut still owns the tables, defer the new mark.
pub(super) fn prepare_mark_tag<E: PortableAsm>(
    a: &mut E,
    l: &super::Labels<E::TextLabel>,
    defer: E::TextLabel,
) {
    let g = &l.geo;
    let done = a.create_text_label();
    let busy = a.create_text_label();
    let each = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(MARK_TAG));
    a.mov_imm64(R::V2, U32_MAX);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, done);
    super::worker::lock(a, l);
    for field in [
        super::RT_PHASE_OPEN,
        super::RT_RC_STAGE,
        super::lane::OLD.active,
        super::lane::OLD.valid,
        super::sparse_old::READY,
    ] {
        a.load_ptr_disp32(R::V0, R::V3, d(field));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::NotEqual, busy);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(super::lane::OLD.cut));
    a.cmp_reg_imm8(R::V0, super::mark::CUT_SWEEP_PENDING);
    a.jcc_label(C::Equal, busy);
    super::mark_help::if_inflight(a, busy);
    debug_assert_eq!(
        g.layout.old_mark_span_ends,
        g.layout.old_mark_pages + g.old_pages * 8
    );
    lea_rt(a, R::V1, g.layout.old_mark_pages as usize);
    lea_rt(
        a,
        R::V2,
        (g.layout.old_mark_pages + 2 * g.old_pages * 8) as usize,
    );
    a.mov_imm64(R::V0, 0);
    a.bind_text_label(each);
    a.store_ptr_disp32(R::V1, 0, R::V0);
    a.add_reg_imm32(R::V1, 8);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, each);
    store_rt_imm(a, MARK_TAG, 0);
    bump(a, WRAPS, R::V0);
    super::worker::unlock(a, l);
    a.jmp_label(done);
    a.bind_text_label(busy);
    super::worker::unlock(a, l);
    a.jmp_label(defer);
    a.bind_text_label(done);
}

/// V2 = an Old page's next holder incarnation (V1 = its address, both
/// preserved). If it passed 2^32 - 1, mark every inbound row saturated
/// and restart at 0. Mutators are parked. Clobbers V0.
pub(super) fn inbound_incarnation<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let each = a.create_text_label();
    a.mov_imm64(R::V0, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, done);
    a.push_reg(R::V6);
    a.push_reg(R::V7);
    lea_rt(a, R::V6, g.layout.old_inbound_rows as usize);
    lea_rt(
        a,
        R::V7,
        (g.layout.old_inbound_rows + g.old_pages * super::old_inbound::ROW_BYTES) as usize,
    );
    a.mov_imm64(R::V0, 1);
    a.bind_text_label(each);
    // Recorders read the row word with acquire loads (`old_inbound.rs`).
    a.atomic_store_release(R::V6, R::V0);
    a.add_reg_imm32(R::V6, super::old_inbound::ROW_BYTES as i32);
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::Below, each);
    a.pop_reg(R::V7);
    a.pop_reg(R::V6);
    bump(a, WRAPS, R::V0);
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(done);
}
