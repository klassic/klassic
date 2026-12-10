//! Step 2.6: what happens when a collector epoch wraps.
//!
//! Several words are compared as 32-bit tags. Each one used to stop the
//! program at its wrap point (or, for the remembered set, relied on the
//! wrap being harmless without saying so), and later cleared a whole
//! table at the wrap. Except for the remembered set, every table is now
//! swept a few words per advance (Step 8b hole 4.2), so no advance does
//! work proportional to the heap; wraps are counted in `epoch_wraps`:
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
//!   word carries the 32-bit epoch it was written in. Every advance
//!   zeroes the next few words of that space's bitmap whose tag is
//!   neither 0 nor current (`sweep_space_bitmap`), so the whole bitmap is
//!   swept long before the epoch can come back to a stale tag; the wrap
//!   then only restarts the epoch at 1 with a release store.
//! - **Liveness tag** (`mark_tag`). The per-Old-page accounting
//!   (`old_mark_pages`, `old_mark_span_ends`) and the weak cutoff
//!   (`weak_mark_epoch`) are tagged with the lane start's 32-bit tag. It
//!   used to be `mark_cycles`, which made the program fail after 2^32
//!   lane starts; `mark_cycles` now only counts. Every lane start zeroes
//!   a few page-table words whose tag is stale, and the wrap restarts the
//!   tag, so tag 0 still means "no mark" to the weak sweep. A weak entry's
//!   stamp is rewritten by every sweep, so no stale stamp can equal a
//!   restarted tag.
//! - **Relocation scan frontiers** (`young_scan_epoch`, `scan.rs`). The
//!   upper 32 bits tag each page's saved frontier. Every advance clears a
//!   few frontiers with a stale tag, and the wrap only restarts the
//!   counter.
//! - **Old inbound holder incarnations** (`old_inbound.rs`). A row entry
//!   carries its holder page's 32-bit incarnation. Every advance sweeps a
//!   few entries and removes those whose holder has moved on
//!   (`sweep_inbound`), so the wrap itself only restarts the counter.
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
pub(super) const INBOUND_SWEPT: usize = offset_of!(Runtime, old_inbound_swept);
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

/// Saved frontiers each advance of `young_scan_epoch` visits.
const SCAN_SWEEP_PAGES: u64 = 2;
const SCAN_SWEEP_CURSOR: usize = offset_of!(Runtime, scan_sweep_cursor);

/// `young_scan_epoch` advanced to V0 (the epoch in the upper 32 bits). At
/// the wrap (V0 = 0) restart at the first epoch; then zero the next
/// `SCAN_SWEEP_PAGES` saved frontiers whose tag is not V0. The caller
/// holds the collector lock in a pause and no relocation scan is running.
/// Clobbers V1; V0 = the epoch.
///
/// Step 8b, hole 4.2: the wrap used to clear every page's frontier in the
/// stop. A frontier with another tag is already read as absent
/// (`scan::load_frontiers`), so zeroing it changes nothing; a pass over
/// the pages takes pages / `SCAN_SWEEP_PAGES` advances (at most 1024), so
/// no stale tag survives to equal an epoch after the wrap.
pub(super) fn scan_epoch<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let advanced = a.create_text_label();
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, advanced);
    bump(a, WRAPS, R::V0);
    a.mov_imm64(R::V0, 1 << 32);
    a.bind_text_label(advanced);
    a.push_reg(R::V2);
    a.push_reg(R::V6);
    a.load_ptr_disp32(R::V2, R::V3, d(SCAN_SWEEP_CURSOR));
    for _ in 0..SCAN_SWEEP_PAGES {
        let keep = a.create_text_label();
        let wrapped = a.create_text_label();
        a.mov_reg_reg(R::V1, R::V2);
        a.shl_reg_imm8(R::V1, 3);
        a.add_reg_reg(R::V1, R::V3);
        a.load_ptr_disp32(R::V6, R::V1, d(g.layout.young_scan_top));
        a.shr_reg_imm8(R::V6, 32);
        a.shl_reg_imm8(R::V6, 32);
        a.cmp_reg_reg(R::V6, R::V0);
        a.jcc_label(C::Equal, keep);
        // Under the collector lock with no scanner: a plain store.
        a.mov_imm64(R::V6, 0);
        a.store_ptr_disp32(R::V1, d(g.layout.young_scan_top), R::V6);
        a.bind_text_label(keep);
        a.add_reg_imm32(R::V2, 1);
        a.cmp_reg_imm32(R::V2, g.pages as i32);
        a.jcc_label(C::Below, wrapped);
        a.mov_imm64(R::V2, 0);
        a.bind_text_label(wrapped);
    }
    a.store_ptr_disp32(R::V3, d(SCAN_SWEEP_CURSOR), R::V2);
    a.pop_reg(R::V6);
    a.pop_reg(R::V2);
}

/// Bitmap words each advance of a space's epoch visits
/// (`sweep_space_bitmap`).
const SWEEP_WORDS: u64 = 4;
const SWEEP_CURSORS: usize = offset_of!(Runtime, mark_sweep_cursors);

/// Advance the mark epoch at address V2 (`mark_bits::advance`), wrapping
/// from 2^32 - 1 to 1, then sweep a few of the space's bitmap words.
/// Clobbers V0, V1.
///
/// Step 8b, hole 4.2: the wrap used to zero the whole space's bitmap in
/// the stop (up to 2M words for a 1 GiB Old half). Instead every advance
/// zeroes the next `SWEEP_WORDS` words whose tag is not the new epoch: a
/// word with another tag holds no current mark, so zeroing it changes
/// nothing a reader can see, and a concurrent `mark_bits::set` makes the
/// compare-and-swap fail. A pass over the space takes at most
/// words / `SWEEP_WORDS` advances (2^19 at 2 GiB), so a non-zero tag is
/// never older than that, far less than 2^32: no stale tag can equal an
/// epoch after the wrap, and the wrap only restarts the counter.
pub(super) fn advance_mark_epoch<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let normal = a.create_text_label();
    let advanced = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V2, 0);
    a.mov_imm64(R::V1, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, normal);
    bump(a, WRAPS, R::V0);
    a.mov_imm64(R::V0, 1);
    a.atomic_store_release(R::V2, R::V0);
    a.jmp_label(advanced);
    a.bind_text_label(normal);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V2, 0, R::V0);
    a.bind_text_label(advanced);
    sweep_space_bitmap(a, g);
}

/// Zero the next `SWEEP_WORDS` bitmap words of the space whose epoch is
/// at V2 unless they carry that epoch. Clobbers V0, V1; preserves the
/// rest.
fn sweep_space_bitmap<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let saved = [R::V6, R::V7, R::V8, R::V9, R::V10, R::V11];
    for reg in saved {
        a.push_reg(reg);
    }
    space_bitmap(a, g);
    // V7 = the space's first word, V1 = its word count, V6 = its index.
    a.shl_reg_imm8(R::V6, 3);
    a.add_reg_reg(R::V6, R::V3);
    a.add_reg_imm32(R::V6, d(SWEEP_CURSORS));
    a.mov_reg_reg(R::V8, R::V6);
    a.load_ptr_disp32(R::V9, R::V8, 0);
    a.load_ptr_disp32(R::V10, R::V2, 0);
    for _ in 0..SWEEP_WORDS {
        let keep = a.create_text_label();
        let wrapped = a.create_text_label();
        a.mov_reg_reg(R::V6, R::V9);
        a.shl_reg_imm8(R::V6, 3);
        a.add_reg_reg(R::V6, R::V7);
        a.load_ptr_disp32(R::V0, R::V6, 0);
        a.mov_reg_reg(R::V11, R::V0);
        a.shr_reg_imm8(R::V11, 32);
        a.test_reg_reg(R::V11, R::V11);
        a.jcc_label(C::Equal, keep);
        a.cmp_reg_reg(R::V11, R::V10);
        a.jcc_label(C::Equal, keep);
        a.mov_imm64(R::V11, 0);
        // A concurrent `mark_bits::set` wins: its word is current.
        a.atomic_compare_exchange(R::V6, R::V11);
        a.bind_text_label(keep);
        a.add_reg_imm32(R::V9, 1);
        a.cmp_reg_reg(R::V9, R::V1);
        a.jcc_label(C::Below, wrapped);
        a.mov_imm64(R::V9, 0);
        a.bind_text_label(wrapped);
    }
    a.store_ptr_disp32(R::V8, 0, R::V9);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
}

/// Harness: V2 = the address of space `space`'s mark epoch.
#[cfg(test)]
pub(super) fn epoch_address<E: PortableAsm>(a: &mut E, space: usize) {
    lea_rt(a, R::V2, MARK_EPOCHS + space * 8);
}

/// Harness: V7 = the address of bitmap word `index` of space `space`.
/// Clobbers V0-V2 and V6.
#[cfg(test)]
pub(super) fn bitmap_word_address<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    space: usize,
    index: u64,
) {
    epoch_address(a, space);
    space_bitmap(a, g);
    a.add_reg_imm32(R::V7, (index * 8) as i32);
}

/// For the space whose epoch is at V2: V7 = the address of its first
/// bitmap word, V1 = its word count, V6 = its index (0 and 1 Young, 2 and
/// 3 Old). Clobbers V0.
fn space_bitmap<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let old = a.create_text_label();
    let words = a.create_text_label();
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
}

/// Words of the per-Old-page mark tables each lane start visits.
const TAG_SWEEP_WORDS: u64 = 2;
const TAG_SWEEP_CURSOR: usize = offset_of!(Runtime, tag_sweep_cursor);

/// At a lane start, before `mark_tag` is incremented (V3 = runtime, every
/// mutator parked, collector lock held; clobbers V0, V1, V2): at the wrap
/// restart the tag, so the increment that follows yields 1; then zero the
/// next `TAG_SWEEP_WORDS` words of the two per-Old-page tables whose tag
/// is not the coming one.
///
/// Step 8b, hole 4.2: the wrap used to zero both tables (two words per Old
/// page) in this stop. A word with another tag is read as unmarked, so
/// zeroing it changes nothing; an Old marker that still accounts a page
/// writes with a compare-and-swap or a release store, which either makes
/// this swap fail or leaves a stale tag. A pass over both tables takes
/// old pages lane starts (at most about 16,000), so no stale tag survives
/// to equal a tag after the wrap.
pub(super) fn mark_tag<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let advanced = a.create_text_label();
    debug_assert_eq!(
        g.layout.old_mark_span_ends,
        g.layout.old_mark_pages + g.old_pages * 8
    );
    a.load_ptr_disp32(R::V1, R::V3, d(MARK_TAG));
    a.mov_imm64(R::V2, U32_MAX);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, advanced);
    store_rt_imm(a, MARK_TAG, 0);
    bump(a, WRAPS, R::V0);
    a.bind_text_label(advanced);
    a.push_reg(R::V6);
    a.push_reg(R::V7);
    // V7 = the coming tag.
    a.load_ptr_disp32(R::V7, R::V3, d(MARK_TAG));
    a.add_reg_imm32(R::V7, 1);
    a.load_ptr_disp32(R::V2, R::V3, d(TAG_SWEEP_CURSOR));
    for _ in 0..TAG_SWEEP_WORDS {
        let keep = a.create_text_label();
        let wrapped = a.create_text_label();
        a.mov_reg_reg(R::V6, R::V2);
        a.shl_reg_imm8(R::V6, 3);
        a.add_reg_reg(R::V6, R::V3);
        a.add_reg_imm32(R::V6, d(g.layout.old_mark_pages as usize));
        a.atomic_load_acquire(R::V0, R::V6);
        a.mov_reg_reg(R::V1, R::V0);
        a.shr_reg_imm8(R::V1, 32);
        a.test_reg_reg(R::V1, R::V1);
        a.jcc_label(C::Equal, keep);
        a.cmp_reg_reg(R::V1, R::V7);
        a.jcc_label(C::Equal, keep);
        a.mov_imm64(R::V1, 0);
        a.atomic_compare_exchange(R::V6, R::V1);
        a.bind_text_label(keep);
        a.add_reg_imm32(R::V2, 1);
        a.cmp_reg_imm32(R::V2, (2 * g.old_pages) as i32);
        a.jcc_label(C::Below, wrapped);
        a.mov_imm64(R::V2, 0);
        a.bind_text_label(wrapped);
    }
    a.store_ptr_disp32(R::V3, d(TAG_SWEEP_CURSOR), R::V2);
    a.pop_reg(R::V7);
    a.pop_reg(R::V6);
}

/// V2 = an Old page's next holder incarnation (V1 = its address, both
/// preserved). If it passed 2^32 - 1, restart at 0. No row is touched:
/// `sweep_inbound` removes every entry whose holder incarnation is not
/// current long before a counter can come back to an entry's value.
/// Clobbers V0.
pub(super) fn inbound_incarnation<E: PortableAsm>(a: &mut E, _g: &HeapGeometry) {
    let done = a.create_text_label();
    a.mov_imm64(R::V0, U32_MAX);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::AboveOrEqual, done);
    bump(a, WRAPS, R::V0);
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(done);
}

const INBOUND_SWEEP_ENTRIES: u64 = 4;
const INBOUND_SWEEP_CURSOR: usize = offset_of!(Runtime, inbound_sweep_cursor);

/// After a holder incarnation advance (mutators parked): visit the next
/// `INBOUND_SWEEP_ENTRIES` inbound row entries and remove each whose
/// holder page's incarnation differs from the one it carries. Such an
/// entry is already dead (consumers recheck the incarnation and skip it),
/// so a compare-and-swap to 0 against a concurrent recorder or scanner
/// changes nothing they rely on. A pass over every entry takes
/// `old_pages * 128 / 4` advances, far fewer than the 2^32 advances of one page that
/// a wrap needs, and an entry outlives at most one pass once its holder
/// has advanced: no stale entry can match a restarted incarnation.
/// Clobbers V0..V2.
pub(super) fn sweep_inbound<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    use super::old_inbound::{ENTRIES, ENTRY_BASE, ROW_BYTES, epoch_address};
    let total = g.old_pages * ENTRIES as u64;
    a.push_reg(R::V6);
    a.push_reg(R::V7);
    a.load_ptr_disp32(R::V2, R::V3, d(INBOUND_SWEEP_CURSOR));
    for _ in 0..INBOUND_SWEEP_ENTRIES {
        let keep = a.create_text_label();
        let wrapped = a.create_text_label();
        // V6 = the entry's address.
        a.mov_reg_reg(R::V6, R::V2);
        a.shr_reg_imm8(R::V6, ENTRIES.trailing_zeros() as u8);
        a.shl_reg_imm8(R::V6, ROW_BYTES.trailing_zeros() as u8);
        a.mov_reg_reg(R::V7, R::V2);
        a.and_reg_imm32(R::V7, ENTRIES - 1);
        a.shl_reg_imm8(R::V7, 3);
        a.add_reg_reg(R::V6, R::V7);
        a.add_reg_reg(R::V6, R::V3);
        a.add_reg_imm32(R::V6, d(g.layout.old_inbound_rows as usize) + ENTRY_BASE);
        a.atomic_load_acquire(R::V0, R::V6);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, keep);
        a.mov_reg_reg(R::V7, R::V0);
        a.shl_reg_imm8(R::V7, 32);
        a.shr_reg_imm8(R::V7, 32);
        epoch_address(a, g, R::V7);
        a.atomic_load_acquire(R::V7, R::V7);
        a.mov_reg_reg(R::V1, R::V0);
        a.shr_reg_imm8(R::V1, 32);
        a.cmp_reg_reg(R::V1, R::V7);
        a.jcc_label(C::Equal, keep);
        a.mov_imm64(R::V1, 0);
        a.atomic_compare_exchange(R::V6, R::V1);
        bump(a, INBOUND_SWEPT, R::V0);
        a.bind_text_label(keep);
        a.add_reg_imm32(R::V2, 1);
        a.cmp_reg_imm32(R::V2, total as i32);
        a.jcc_label(C::Below, wrapped);
        a.mov_imm64(R::V2, 0);
        a.bind_text_label(wrapped);
    }
    a.store_ptr_disp32(R::V3, d(INBOUND_SWEEP_CURSOR), R::V2);
    a.pop_reg(R::V7);
    a.pop_reg(R::V6);
}
