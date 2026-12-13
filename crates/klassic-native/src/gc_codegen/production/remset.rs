//! G07: double-buffered remembered sets for `--gc=generational`.
//!
//! An Old field that holds a Young payload address is recorded as a
//! heap-relative slot offset tagged with the low 32 bits of its publication
//! epoch. Two arrays of `REMSET_ENTRIES` words exist; `remset_base`
//! names the *current* one. Mutators (`field_store`) and the relocation
//! scan (promoted objects whose children stay Young) append to the current
//! set. Linux mutators batch stores and publish their buffer before leaving
//! managed execution; a batch held past the end of its epoch is
//! re-recorded against the slots' current contents (`remset_lease.rs`).
//! At a Young flip the current set becomes the previous
//! one and an empty set becomes current. The relocation scan that
//! follows the pause consumes the previous set concurrently with the
//! mutator (`scan_entries`, a part of every Cheney pass) -- each referent
//! is forwarded, and an entry whose slot still holds a Young address is
//! re-registered in the new current set, so everything stores did during
//! the cycle lands in a set the scan is not reading, and a live Young
//! referent is kept for the next cycle. The load barrier covers a slot the
//! scan has not reached. When the phase finishes the previous set is
//! empty. A full collection rebuilds both sets as Old objects move; while
//! a sparse Old page moves, a previous-set entry inside it is rewritten to
//! the holder's copy before it is used (`remset_remap.rs`).
//!
//! A slot bitmap (`rbits`, one bit per 8-byte heap word) records which slots
//! are in either set, so a slot is appended at most once however often it is
//! stored to: a set is bounded by the number of distinct Old slots, and
//! consuming an entry clears its bit before a kept one is re-registered.
use super::HeapGeometry;
use super::threads::{
    REMEMBERED_CAPACITY, TH_REMEMBERED_EPOCH, TH_REMEMBERED_SLOTS, TH_REMEMBERED_TOP, TH_SELF,
};
use super::{
    Labels, RT_HEAP_BASE, RT_PHASE_OPEN, RT_REMSET_BASE, RT_REMSET_DROPPED, RT_REMSET_EPOCH,
    RT_REMSET_FLIPPED, RT_REMSET_FLIPS, RT_REMSET_KEPT, RT_REMSET_LEN, RT_REMSET_PREV_LEN,
    RT_RS_INDEX, RT_RS_SLOT, RT_RY_HI, Runtime,
    copy::bump,
    d,
    fields::{forward_field, young_field_offset},
    lea_rt, store_rt_imm,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Sum of the two arrays' offsets: `other = sum - current`. A heap offset
/// fits an entry's low 32 bits (`HeapGeometry::check`).
fn sum(g: &HeapGeometry) -> u64 {
    g.layout.remset + g.layout.remset2
}
pub(super) const ENTRY_OFFSET_BITS: u8 = 32;

pub(super) const SCAN_END: usize = offset_of!(Runtime, remset_scan_end);
const HELPER_INFLIGHT: usize = offset_of!(Runtime, remset_helper_inflight);
const HELPER_DIRTY: usize = offset_of!(Runtime, remset_helper_dirty);
pub(super) const HELPER_KEPT: usize = offset_of!(Runtime, remset_helper_kept);
pub(super) const HELPER_DROPPED: usize = offset_of!(Runtime, remset_helper_dropped);

struct EntryScan {
    slot: usize,
    observed: usize,
    kept: usize,
    dropped: usize,
}

const PRIMARY: EntryScan = EntryScan {
    slot: RT_RS_SLOT,
    observed: super::RT_CS_OLD,
    kept: RT_REMSET_KEPT,
    dropped: RT_REMSET_DROPPED,
};
const HELPER: EntryScan = EntryScan {
    slot: offset_of!(Runtime, remset_helper_slot),
    observed: offset_of!(Runtime, remset_helper_word),
    kept: HELPER_KEPT,
    dropped: HELPER_DROPPED,
};

/// Record a mutator store to the current Old half. Linux batches the slot
/// addresses locally while their owner is running. The owner publishes
/// them before a pause can move Old slots or flip the remembered set.
pub(super) fn record_store<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !a.mutator_uses_tls() {
        remember(a, l, R::V7, R::V1, R::V2);
        return;
    }
    let append = a.create_text_label();
    let stamp = a.create_text_label();
    let done = a.create_text_label();
    a.load_mutator_word(R::V1, R::V3, 0, TH_REMEMBERED_TOP);
    a.load_mutator_word(R::V2, R::V3, 0, TH_SELF);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, stamp);
    // A tight loop often writes the same slot repeatedly.
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V2);
    a.load_ptr_disp32(R::V0, R::V0, TH_REMEMBERED_SLOTS - 8);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::Equal, done);
    a.cmp_reg_imm32(R::V1, REMEMBERED_CAPACITY);
    a.jcc_label(C::Below, append);
    a.call_label(l.flush_remembered);
    a.mov_imm64(R::V1, 0);
    a.bind_text_label(stamp);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_EPOCH));
    a.store_mutator_word(R::V3, 0, TH_REMEMBERED_EPOCH, R::V0);
    a.bind_text_label(append);
    a.mov_reg_reg(R::V0, R::V1);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V2, R::V0);
    a.store_ptr_disp32(R::V2, TH_REMEMBERED_SLOTS, R::V7);
    a.add_reg_imm32(R::V1, 1);
    a.store_mutator_word(R::V3, 0, TH_REMEMBERED_TOP, R::V1);
    a.bind_text_label(done);
}

/// Publish the calling mutator's buffer, preserving every register. A
/// batch stamped in an epoch that has since ended is re-recorded slot by
/// slot against the slots' current contents (`remset_lease.rs`).
pub(super) fn emit_flush_remembered<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    a.bind_text_label(l.flush_remembered);
    if a.mutator_uses_tls() {
        let regs = [
            R::V0,
            R::V1,
            R::V2,
            R::V3,
            R::V6,
            R::V7,
            R::V8,
            R::V9,
            R::V10,
            R::V11,
        ];
        for reg in regs {
            a.push_reg(reg);
        }
        super::load_runtime(a, runtime);
        let next = a.create_text_label();
        let stale = a.create_text_label();
        let empty = a.create_text_label();
        let done = a.create_text_label();
        a.load_mutator_word(R::V8, R::V3, 0, TH_REMEMBERED_TOP);
        a.test_reg_reg(R::V8, R::V8);
        a.jcc_label(C::Equal, done);
        a.load_mutator_word(R::V7, R::V3, 0, TH_REMEMBERED_EPOCH);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
        a.cmp_reg_reg(R::V7, R::V1);
        a.jcc_label(C::NotEqual, stale);
        a.load_mutator_word(R::V10, R::V3, 0, TH_SELF);
        a.add_reg_imm32(R::V10, TH_REMEMBERED_SLOTS);
        a.bind_text_label(next);
        a.load_ptr_disp32(R::V7, R::V10, 0);
        remember(a, l, R::V7, R::V1, R::V2);
        a.add_reg_imm32(R::V10, 8);
        a.sub_reg_imm8(R::V8, 1);
        a.test_reg_reg(R::V8, R::V8);
        a.jcc_label(C::NotEqual, next);
        a.jmp_label(empty);
        a.bind_text_label(stale);
        super::remset_lease::rerecord(a, l);
        a.bind_text_label(empty);
        a.store_mutator_word(R::V3, 0, TH_REMEMBERED_TOP, R::V8);
        a.bind_text_label(done);
        for reg in regs.into_iter().rev() {
            a.pop_reg(reg);
        }
    }
    a.ret();
}

/// Address of the slot-bit word of `slot` in `word` and its mask in `mask`
/// (V3 = runtime). Clobbers V0 and V1 (the shift count).
pub(super) fn slot_bit<E: PortableAsm>(a: &mut E, g: &HeapGeometry, slot: R, word: R, mask: R) {
    a.mov_reg_reg(word, slot);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(word, R::V0);
    a.mov_reg_reg(R::V1, word);
    a.shr_reg_imm8(R::V1, 3);
    a.and_reg_imm32(R::V1, 63);
    a.mov_imm64(mask, 1);
    a.shl_reg_count(mask);
    a.shr_reg_imm8(word, 9);
    a.shl_reg_imm8(word, 3);
    a.add_reg_reg(word, R::V3);
    a.add_reg_imm32(word, g.layout.rbits as i32);
}

/// Forget that `slot` (preserved) is in a set: clear its slot bit, by a
/// CAS because mutators set bits of the same word while the scan runs.
/// Clobbers V0, V1, V2, V8, V9.
fn forget<E: PortableAsm>(a: &mut E, g: &HeapGeometry, slot: R) {
    let retry = a.create_text_label();
    slot_bit(a, g, slot, R::V8, R::V9);
    a.mov_imm64(R::V0, u64::MAX);
    a.xor_reg_reg(R::V9, R::V0);
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V0, R::V8, 0);
    a.mov_reg_reg(R::V2, R::V0);
    a.mov_reg_reg(R::V1, R::V0);
    a.and_reg_reg(R::V1, R::V9);
    a.atomic_compare_exchange(R::V8, R::V1);
    a.cmp_reg_reg(R::V0, R::V2);
    a.jcc_label(C::NotEqual, retry);
}

/// Append the field address in `field` to the current set (V3 = runtime),
/// unless the slot is already in a set: a slot bit (set atomically by
/// whichever thread gets there first) makes every slot appear at most once,
/// so a loop that keeps storing Young values into Old slots cannot grow the
/// set. `scratch` must be V1; clobbers V0 and `scratch`/`index`; preserves
/// the rest. With a worker both threads append, so the entry is reserved by
/// a CAS on the length. More distinct slots than `remset_entries` is the
/// honest metadata out-of-memory exit (`l.remset_full`).
pub(super) fn remember<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    field: R,
    scratch: R,
    index: R,
) {
    let g = &l.geo;
    assert_eq!(scratch, R::V1, "the slot bit shifts by CL");
    let skip = a.create_text_label();
    for reg in [R::V8, R::V9, R::V10, R::V11] {
        a.push_reg(reg);
    }
    slot_bit(a, g, field, R::V11, R::V10);
    a.atomic_fetch_or(R::V11, R::V10);
    a.test_reg_reg(R::V0, R::V10);
    a.jcc_label(C::NotEqual, skip);
    if l.worker.is_none() {
        a.load_ptr_disp32(index, R::V3, d(RT_REMSET_LEN));
        a.cmp_reg_imm32(index, g.remset_entries as i32);
        a.jcc_label(C::AboveOrEqual, l.remset_full);
        a.mov_reg_reg(scratch, index);
        a.add_reg_imm32(scratch, 1);
        a.store_ptr_disp32(R::V3, d(RT_REMSET_LEN), scratch);
    } else {
        let retry = a.create_text_label();
        a.mov_reg_reg(scratch, R::V3);
        a.add_reg_imm32(scratch, d(RT_REMSET_LEN));
        a.bind_text_label(retry);
        a.load_ptr_disp32(R::V0, scratch, 0);
        a.cmp_reg_imm32(R::V0, g.remset_entries as i32);
        a.jcc_label(C::AboveOrEqual, l.remset_full);
        a.mov_reg_reg(index, R::V0);
        a.add_reg_imm32(index, 1);
        a.atomic_compare_exchange(scratch, index);
        a.sub_reg_imm8(index, 1);
        a.cmp_reg_reg(R::V0, index);
        a.jcc_label(C::NotEqual, retry);
    }
    a.shl_reg_imm8(index, 3);
    a.add_reg_reg(index, R::V3);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_BASE));
    a.add_reg_reg(index, R::V0);
    a.mov_reg_reg(R::V10, field);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V10, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_EPOCH));
    a.shl_reg_imm8(R::V0, ENTRY_OFFSET_BITS);
    a.or_reg_reg(R::V10, R::V0);
    a.store_ptr_disp32(index, 0, R::V10);
    a.bind_text_label(skip);
    for reg in [R::V11, R::V10, R::V9, R::V8] {
        a.pop_reg(reg);
    }
}

/// Decode an entry in V0 into an absolute slot address. V3 is the runtime;
/// V1 is scratch. A flip advances the epoch only after publishing all slots.
pub(super) fn decode_entry<E: PortableAsm>(a: &mut E) {
    a.shl_reg_imm8(R::V0, ENTRY_OFFSET_BITS);
    a.shr_reg_imm8(R::V0, ENTRY_OFFSET_BITS);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V1);
}

/// Validate the current or previous set's stamp before dereferencing its
/// slot. Only these two epochs can have entries with outstanding work.
pub(super) fn checked_entry<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, previous: bool) {
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_EPOCH));
    if previous {
        a.sub_reg_imm8(R::V1, 1);
    }
    a.shl_reg_imm8(R::V1, ENTRY_OFFSET_BITS);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, ENTRY_OFFSET_BITS);
    a.shl_reg_imm8(R::V2, ENTRY_OFFSET_BITS);
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::NotEqual, l.fail);
    decode_entry(a);
}

/// Advance the full epoch used by leases. A set entry's stamp may be
/// zero: entry counts bound both sets and only adjacent epochs are live.
pub(super) fn advance_epoch<E: PortableAsm>(a: &mut E) {
    let done = a.create_text_label();
    bump(a, RT_REMSET_EPOCH, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_EPOCH));
    a.shl_reg_imm8(R::V0, ENTRY_OFFSET_BITS);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    bump(a, super::epoch_wrap::WRAPS, R::V0);
    a.bind_text_label(done);
}

/// In `collect`, for a Young-only collection (V3 = runtime; clobbers V0,
/// V1): previous := current, current := empty.
pub(super) fn emit_flip<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_LEN));
    a.store_ptr_disp32(R::V3, d(RT_REMSET_PREV_LEN), R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_FLIPPED));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_REMSET_FLIPPED), R::V1);
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RT_REMSET_LEN), R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_BASE));
    a.mov_imm64(R::V1, sum(g));
    a.sub_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_REMSET_BASE), R::V1);
    bump(a, RT_REMSET_FLIPS, R::V0);
}

pub(super) fn open_scan<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(RT_REMSET_PREV_LEN));
    a.store_ptr_disp32(R::V3, d(SCAN_END), R::V0);
}

/// The remembered-set part of a relocation scan pass (V3 = runtime, the
/// scanner holds the collector lock or is the only thread): every entry of
/// the previous set from `rs_index` on. The slot of an entry leaves the set
/// (its bit is cleared first); a referent still in from-space is relocated
/// and the slot healed by a CAS, and the slot is registered afresh in the
/// current set while it holds a Young address. Mutator stores race freely:
/// a store first writes the slot and then registers it, so whichever of the
/// two threads runs second sees the effect of the other. Jumps to `paused`
/// when the budget runs out.
pub(super) fn scan_entries<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    paused: E::TextLabel,
) {
    let entry = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(entry);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RS_INDEX));
    a.load_ptr_disp32(R::V1, R::V3, d(SCAN_END));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    super::scan::spend(a, paused);
    scan_entry(a, l, fwd, &PRIMARY, next);
    a.bind_text_label(next);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_RS_INDEX));
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(RT_RS_INDEX), R::V0);
    a.jmp_label(entry);
    a.bind_text_label(done);
}

/// Process the claimed previous-set index in V0. Each index is owned
/// by one scanner, with scratch slots private to that scanner.
fn scan_entry<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    fwd: E::TextLabel,
    scan: &EntryScan,
    next: E::TextLabel,
) {
    let g = &l.geo;
    let keep = a.create_text_label();
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_REMSET_BASE));
    a.mov_imm64(R::V7, sum(g));
    a.sub_reg_reg(R::V7, R::V1);
    a.add_reg_reg(R::V0, R::V7);
    a.load_ptr_disp32(R::V0, R::V0, 0);
    checked_entry(a, l, true);
    a.mov_reg_reg(R::V7, R::V0);
    a.store_ptr_disp32(R::V3, d(scan.slot), R::V7);
    // The entry leaves the set; a kept one is appended afresh below.
    forget(a, g, R::V7);
    let active_holder = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, active_holder);
    // A slot in the moving page is rewritten to the holder's copy first
    // (`remset_remap.rs`); a slot of a dead holder is dropped.
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.load_ptr_disp32(R::V2, R::V3, d(scan.slot));
    a.sub_reg_reg(R::V2, R::V1);
    a.mov_reg_reg(R::V1, R::V2);
    super::reloc_set::member(a, g, R::V1, R::V7, active_holder);
    super::remset_remap::remap(a, g, fwd, scan.slot, scan.observed, active_holder, next);
    a.bind_text_label(active_holder);
    a.load_ptr_disp32(R::V2, R::V3, d(scan.slot));
    a.atomic_load_acquire(R::V0, R::V2);
    a.store_ptr_disp32(R::V3, d(scan.observed), R::V0);
    young_field_offset(a, g, R::V0, R::V1, R::V6, next);
    // Only a from-space referent predates the pause; anything else was
    // stored since (a copy or a new object) and is simply kept.
    a.mov_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(super::RT_RY_LO));
    a.sub_reg_reg(R::V0, R::V2);
    a.load_ptr_disp32(R::V6, R::V3, d(super::RT_RY_HI));
    a.sub_reg_reg(R::V6, R::V2);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::AboveOrEqual, keep);
    if l.worker.is_some() {
        // After a valid Young cut (`young_lane.rs`), an unmarked from-space
        // referent was unreachable at the flip, and so is every Old holder
        // of it: the cut's roots include every remembered slot, and SATB
        // kept every referent overwritten since. Drop the entry instead of
        // copying the referent.
        let live = a.create_text_label();
        a.load_ptr_disp32(R::V2, R::V3, d(super::lane::YOUNG.valid));
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, live);
        a.mov_reg_reg(R::V2, R::V1);
        super::mark::test_mark(a, g, R::V2, R::V6, R::V8);
        a.mov_reg_reg(R::V1, R::V2);
        a.jcc_label(C::NotEqual, live);
        bump(a, scan.dropped, R::V2);
        a.jmp_label(next);
        a.bind_text_label(live);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(scan.observed));
    forward_field(a, fwd);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(scan.slot));
    let lost = a.create_text_label();
    super::worker::heal_saved(a, l, scan.observed, lost);
    a.shr_reg_imm8(R::V1, 16);
    super::scan::page_generation(a, g, R::V1, R::V0);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, keep);
    a.call_label(l.record_old_edge);
    a.jmp_label(next);
    a.bind_text_label(keep);
    bump(a, scan.kept, R::V0);
    a.load_ptr_disp32(R::V7, R::V3, d(scan.slot));
    remember(a, l, R::V7, R::V1, R::V2);
    a.jmp_label(next);
    // The mutator changed the slot since the read. A store registers the
    // slot itself, but the load barrier's heal does not, and this entry's
    // bit is already clear: decide again from what the slot holds now.
    a.bind_text_label(lost);
    a.load_ptr_disp32(R::V2, R::V3, d(scan.slot));
    a.load_ptr_disp32(R::V0, R::V2, 0);
    young_field_offset(a, g, R::V0, R::V1, R::V6, next);
    a.jmp_label(keep);
}

/// Claim a slot from the back of the previous set with the collector
/// lock, then process it outside the lock. The closing scan checks the
/// lease before the previous set or either from-space range can retire.
pub(super) fn emit_helper<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    let Some(w) = &l.worker else {
        return;
    };
    let idle = a.create_text_label();
    let unlock_idle = a.create_text_label();
    let release = a.create_text_label();
    a.bind_text_label(w.young_help);
    check_work(a, idle);
    a.call_label(w.gc_lock);
    check_work(a, unlock_idle);
    claim_helper(a);
    a.call_label(w.unlock);
    a.bind_text_label(w.young_help_copy);
    scan_entry(a, l, w.young_help_forward, &HELPER, release);
    a.bind_text_label(release);
    lea_rt(a, R::V1, HELPER_INFLIGHT);
    a.mov_imm64(R::V0, 0);
    a.atomic_store_release(R::V1, R::V0);
    a.mov_imm64(R::V0, 1);
    a.ret();
    a.bind_text_label(unlock_idle);
    a.call_label(w.unlock);
    a.bind_text_label(idle);
    a.mov_imm64(R::V0, 0);
    a.ret();
}

/// Claim from the upper bound in V0 while holding the collector lock.
pub(super) fn claim_helper<E: PortableAsm>(a: &mut E) {
    a.sub_reg_imm8(R::V0, 1);
    a.store_ptr_disp32(R::V3, d(SCAN_END), R::V0);
    a.mov_imm64(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(HELPER_DIRTY), R::V1);
    lea_rt(a, R::V2, HELPER_INFLIGHT);
    a.atomic_store_release(R::V2, R::V1);
}

/// If there is work, V0 contains the exclusive upper bound.
fn check_work<E: PortableAsm>(a: &mut E, idle: E::TextLabel) {
    for flag in [RT_PHASE_OPEN, RT_RY_HI] {
        a.load_ptr_disp32(R::V0, R::V3, d(flag));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
    }
    a.load_ptr_disp32(R::V0, R::V3, d(SCAN_END));
    a.load_ptr_disp32(R::V1, R::V3, d(RT_RS_INDEX));
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::AboveOrEqual, idle);
}

/// The front and back of the set have met. Rescan destinations once
/// after the last lease, since an earlier page may have had a late copy.
pub(super) fn join_helper<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    paused: E::TextLabel,
    rescan: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let done = a.create_text_label();
    lea_rt(a, R::V1, HELPER_INFLIGHT);
    a.atomic_load_acquire(R::V0, R::V1);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, paused);
    a.load_ptr_disp32(R::V0, R::V3, d(HELPER_DIRTY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    store_rt_imm(a, HELPER_DIRTY, 0);
    a.jmp_label(rescan);
    a.bind_text_label(done);
}
