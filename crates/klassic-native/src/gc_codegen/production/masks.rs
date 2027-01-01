//! Per-thread bad masks (completion plan step 2.2).
//!
//! Every thread record carries two words a barrier fast path can test a
//! loaded field word against with one AND (`word & mask == 0`: good):
//!
//! - `TH_LOAD_BAD = (REMAP_MASK & !good_remap) | 1`. A managed word with
//!   the current remap color passes. Bit 0 sends every external tagged
//!   word (address shifted left by one, bit 0 set) to the slow path, which
//!   decodes it. Null is zero and passes; it needs no decoding. Mark bits
//!   are not tested: a load only needs a remap-good word (ZGC semantics).
//! - `TH_STORE_BAD = TH_LOAD_BAD | whole mark field of each marking lane |
//!   uncertified remembered bit`. While the Young lane is marking it adds
//!   all of `YOUNG_MARK_MASK`, while the Old lane is marking all of
//!   `OLD_MARK_MASK`. Every managed word has one bit set in each mark field,
//!   so no managed word passes while a lane marks. It always adds the
//!   remembered bit of the other remembered-set epoch parity, so only a
//!   word certified in the current epoch (`emit_field_store`) passes; a
//!   word stored with both remembered bits (the published `field_color`)
//!   does not.
//!
//! What a zero `word & TH_STORE_BAD` guarantees: the word is null, or no
//! lane is marking and the word is a managed word with the current remap
//! color, certified for the current remembered-set parity. One parity bit
//! cannot tell the current cycle from the one two lane starts earlier, so
//! a parity-precise store mask would let a slot an Old holder kept since
//! two Old mark starts ago (Old->Old words are never rewritten by a Young
//! flip, and an Old-only relocation keeps the remap color) pass as if it
//! had been written by this mark, and the store fast path (completion
//! plan step 2.4, `store_fast.rs`) would skip its SATB record. The whole
//! mark field of each marking lane is therefore in the store mask: no
//! store takes the fast path while a lane marks. A parity-precise fast
//! path would also need every slot reachable at a lane start recolored to
//! the current parity before the next start of that lane, which an
//! abandoned or unfinished trace does not provide. The remembered parity
//! repeats every two epochs too; `store_fast.rs` argues why a certified
//! word cannot survive into the epoch after next.
//! Null also passes, but null never certifies a remembered slot
//! (`gc_abi::PhaseSnapshot::is_good`): the store fast path routes a null
//! old word to the slow path.
//!
//! While a sparse Old page is evacuating (`sparse_old::LIMIT != 0`, from
//! the relocation open to its close in `finish`) the load mask is
//! `REMAP_MASK | 1`: every non-null managed load takes the slow path. An
//! Old-only relocation keeps the remap color, and a combined flip installs
//! the color of an earlier layout, so in both cases an Old->Old word into
//! the evacuating page can carry the good remap color (`fields.rs`, load
//! fast path). The store mask includes the load mask, so it widens too.
//!
//! The masks are a function of `field_color`, the two lanes' `active`
//! flags, `remset_epoch` and whether a sparse move is open. Every one of
//! those changes in a rendezvous with all other mutators parked: lane
//! starts (`mark.rs`, `young_lane.rs`), the Old mark finish, the Young
//! flip, the Old-only relocation open and the relocation close
//! (`collect.rs`, `finish`, always called between `threads::stop` and
//! `threads::start`). Each calls `publish`, which recomputes them into the
//! runtime block and writes every thread record `[0, high)`. A parked or
//! blocked mutator rereads its record only after the rendezvous releases
//! it, so the widening at a sparse open is seen before any mutator can
//! load a word into the page, and the narrowing at the close only after
//! every inbound slot has been healed. A record's
//! masks are read only by its own mutator and written only by the stopping
//! mutator while that one is parked (or blocked), or by its spawner before
//! it starts. The spawner holds the registry gate, which excludes a
//! rendezvous, and copies the runtime block's current masks
//! (`ThreadOffsets::runtime_load_bad`).
//!
//! `--gc-verify` recomputes the masks at every rendezvous release
//! (`threads::start`) and fails unless the runtime block, every live record
//! and the current thread's own record (through its TLS path) agree.
use super::{Labels, RT_FIELD_COLOR, RT_REMSET_EPOCH, RT_THREAD_HIGH, RT_THREADS, Runtime, d};
use super::{lane, sparse_old, threads};
use crate::gc_abi::{REMAP_MASK, REMEMBERED_MASK};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const RT_LOAD_BAD: usize = offset_of!(Runtime, load_bad);
pub(super) const RT_STORE_BAD: usize = offset_of!(Runtime, store_bad);
pub(super) const POISON: usize = offset_of!(Runtime, poison_barriers);

/// Which of the two masks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BadMask {
    Load,
    Store,
}

impl BadMask {
    fn word(self) -> threads::Word {
        match self {
            Self::Load => threads::LOAD_BAD,
            Self::Store => threads::STORE_BAD,
        }
    }
}

/// `dst = this thread's mask`: `fs:[TH_*_BAD]` on Linux x86-64, the TLS
/// record on Windows mutator builds, `[x28 + TH_*_BAD]` on Mach-O, and
/// thread record 0 through `V3` (the runtime) on single-mutator builds.
/// Clobbers only `dst`.
pub(crate) fn load_bad_mask<E: PortableAsm>(a: &mut E, dst: R, mask: BadMask) {
    mask.word().load(a, dst);
}

/// The masks from the global state: V0 = load, V1 = store. Clobbers V2.
fn compute<E: PortableAsm>(a: &mut E) {
    // A store certifies 0x10 << (epoch & 1); the other remembered bit is
    // bad: (2 - parity) << 4.
    a.load_ptr(R::V2, R::V3, d(RT_REMSET_EPOCH));
    a.and_reg_imm32(R::V2, 1);
    a.sub_reg_imm8(R::V2, 2);
    a.mov_imm64(R::V1, 0);
    a.sub_reg_reg(R::V1, R::V2);
    a.shl_reg_imm8(R::V1, REMEMBERED_MASK.trailing_zeros() as u8);
    for lane in [&lane::YOUNG, &lane::OLD] {
        let idle = a.create_text_label();
        a.load_ptr(R::V2, R::V3, d(lane.active));
        a.test_reg_reg(R::V2, R::V2);
        a.jcc_label(C::Equal, idle);
        // The whole field, both parities: no store fast path while this
        // lane marks (SATB must see every overwrite).
        a.mov_imm64(R::V2, u64::from(lane.mark_color));
        a.or_reg_reg(R::V1, R::V2);
        a.bind_text_label(idle);
    }
    a.load_ptr(R::V0, R::V3, d(RT_FIELD_COLOR));
    a.and_reg_imm32(R::V0, i32::from(REMAP_MASK));
    // The remap color is one of the REMAP_MASK bits, and bit 0 is clear.
    a.mov_imm64(R::V2, u64::from(REMAP_MASK) | 1);
    a.xor_reg_reg(R::V0, R::V2);
    // A sparse Old page is evacuating: a word into it can carry the good
    // remap color, so every remap color is bad until the phase closes.
    let settled = a.create_text_label();
    let widen = a.create_text_label();
    a.load_ptr(R::V2, R::V3, d(sparse_old::LIMIT));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::NotEqual, widen);
    // Encoded offsets are already invalid as raw pointers. Poison mode
    // also exercises the load and store slow paths on settled references.
    a.load_ptr(R::V2, R::V3, d(POISON));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, settled);
    a.bind_text_label(widen);
    a.mov_imm64(R::V0, u64::from(REMAP_MASK) | 1);
    a.bind_text_label(settled);
    a.or_reg_reg(R::V1, R::V0);
}

/// Recompute both masks and write them to the runtime block and to every
/// thread record ever used. The caller is in a rendezvous (or at startup,
/// or alone in a single-mutator build) with V3 = runtime. Clobbers V0, V1,
/// V2.
pub(super) fn publish<E: PortableAsm>(a: &mut E) {
    compute(a);
    a.store_ptr(R::V3, d(RT_LOAD_BAD), R::V0);
    a.store_ptr(R::V3, d(RT_STORE_BAD), R::V1);
    let each = a.create_text_label();
    let done = a.create_text_label();
    a.mov_reg_reg(R::V0, R::V3);
    a.add_reg_imm32(R::V0, d(RT_THREADS));
    a.load_ptr(R::V1, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(each);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    // Written while the record's mutator is parked, blocked, or not
    // started; the rendezvous release publishes them.
    a.load_ptr(R::V2, R::V3, d(super::RT_PHASE_OPEN));
    a.store_ptr(R::V0, threads::TH_PHASE_OPEN, R::V2);
    a.load_ptr(R::V2, R::V3, d(RT_LOAD_BAD));
    a.store_ptr(R::V0, threads::TH_LOAD_BAD, R::V2);
    a.load_ptr(R::V2, R::V3, d(RT_STORE_BAD));
    a.store_ptr(R::V0, threads::TH_STORE_BAD, R::V2);
    a.load_ptr(R::V2, R::V3, d(RT_FIELD_COLOR));
    a.store_ptr(R::V0, threads::TH_FIELD_COLOR, R::V2);
    a.add_reg_imm32(R::V0, 1 << threads::RECORD_SHIFT);
    a.sub_reg_imm8(R::V1, 1);
    a.jmp_label(each);
    a.bind_text_label(done);
}

/// `verify_masks` (`--gc-verify`, called by `threads::start` with V3 =
/// runtime): fail unless the runtime block's masks, every live record's and
/// this thread's own (through `load_bad_mask`) equal the recomputed values.
/// Preserves every register.
pub(super) fn emit_verify<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    a.bind_text_label(l.verify_masks);
    if !l.verify_heap {
        a.ret();
        return;
    }
    let saved = [R::V0, R::V1, R::V2, R::V6, R::V7];
    for reg in saved {
        a.push_reg(reg);
    }
    compute(a);
    a.mov_reg_reg(R::V6, R::V0);
    a.mov_reg_reg(R::V7, R::V1);
    for (field, expected) in [(RT_LOAD_BAD, R::V6), (RT_STORE_BAD, R::V7)] {
        a.load_ptr(R::V0, R::V3, d(field));
        a.cmp_reg_reg(R::V0, expected);
        a.jcc_label(C::NotEqual, l.fail);
    }
    for (mask, expected) in [(BadMask::Load, R::V6), (BadMask::Store, R::V7)] {
        load_bad_mask(a, R::V0, mask);
        a.cmp_reg_reg(R::V0, expected);
        a.jcc_label(C::NotEqual, l.fail);
    }
    let each = a.create_text_label();
    let next = a.create_text_label();
    let done = a.create_text_label();
    a.mov_reg_reg(R::V0, R::V3);
    a.add_reg_imm32(R::V0, d(RT_THREADS));
    a.load_ptr(R::V1, R::V3, d(RT_THREAD_HIGH));
    a.bind_text_label(each);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, done);
    a.load_ptr(R::V2, R::V0, threads::TH_STATE);
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, next);
    for (field, expected) in [
        (threads::TH_LOAD_BAD, R::V6),
        (threads::TH_STORE_BAD, R::V7),
    ] {
        a.load_ptr(R::V2, R::V0, field);
        a.cmp_reg_reg(R::V2, expected);
        a.jcc_label(C::NotEqual, l.fail);
    }
    for (field, current) in [
        (threads::TH_FIELD_COLOR, RT_FIELD_COLOR),
        (threads::TH_PHASE_OPEN, super::RT_PHASE_OPEN),
    ] {
        a.load_ptr(R::V2, R::V0, field);
        a.push_reg(R::V1);
        a.load_ptr(R::V1, R::V3, d(current));
        a.cmp_reg_reg(R::V2, R::V1);
        a.pop_reg(R::V1);
        a.jcc_label(C::NotEqual, l.fail);
    }
    a.bind_text_label(next);
    a.add_reg_imm32(R::V0, 1 << threads::RECORD_SHIFT);
    a.sub_reg_imm8(R::V1, 1);
    a.jmp_label(each);
    a.bind_text_label(done);
    for reg in saved.into_iter().rev() {
        a.pop_reg(reg);
    }
    a.ret();
}

/// The masks `compute` emits, as plain arithmetic.
#[cfg(test)]
pub(crate) fn expected(color: u64, young: bool, old: bool, epoch: u64, sparse: bool) -> (u64, u64) {
    use crate::gc_abi::{OLD_MARK_MASK, YOUNG_MARK_MASK};
    let remap = if sparse {
        u64::from(REMAP_MASK)
    } else {
        u64::from(REMAP_MASK) & !color
    };
    let load = remap | 1;
    let mut store = load;
    for (active, mask) in [(young, YOUNG_MARK_MASK), (old, OLD_MARK_MASK)] {
        if active {
            store |= u64::from(mask);
        }
    }
    let certified = 1u64 << (u64::from(REMEMBERED_MASK.trailing_zeros()) + (epoch & 1));
    store |= u64::from(REMEMBERED_MASK) & !certified;
    (load, store)
}

#[cfg(test)]
mod tests {
    use super::expected;

    #[test]
    fn masks_pass_good_words_and_reject_stale_ones() {
        let color = 0x2000 | 0x200 | 0x400 | 0x30;
        let (load, store) = expected(color, true, false, 1, false);
        assert_eq!(load, 0xd001);
        assert_eq!(store, 0xd001 | 0x300 | 0x10);
        let offset = 0x4_0000u64 << 16;
        let certified = offset | 0x2000 | 0x200 | 0x800 | 0x20;
        assert_eq!(certified & load, 0);
        // While the Young lane marks no managed word passes the store mask,
        // whatever its Young parity.
        assert_ne!(certified & store, 0, "the Young lane is marking");
        let (_, idle) = expected(color, false, false, 1, false);
        assert_eq!(idle, 0xd001 | 0x10);
        assert_eq!(certified & idle, 0, "no lane is marking");
        // A stale remap color, a stale Young parity, an uncertified word.
        assert_ne!((offset | 0x1000 | 0x200 | 0x400 | 0x20) & load, 0);
        assert_ne!((offset | 0x2000 | 0x100 | 0x400 | 0x20) & store, 0);
        assert_ne!((offset | 0x2000 | 0x200 | 0x400 | 0x30) & idle, 0);
        assert_ne!(((0x1234u64 << 1) | 1) & load, 0, "external words fail");
        // While a sparse Old page moves, every managed word is slow; null
        // still passes.
        let (sparse_load, sparse_store) = expected(color, true, false, 1, true);
        assert_eq!(sparse_load, u64::from(crate::gc_abi::REMAP_MASK) | 1);
        assert_eq!(sparse_store, store | sparse_load);
        assert_ne!(certified & sparse_load, 0);
    }
}
