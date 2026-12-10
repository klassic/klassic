//! Admission control (G12 step 5.4, completion plan Step 8c).
//!
//! The pause and stall bounds of the generational collector hold only
//! under assumptions about the program: a live set of at most L bytes and
//! an allocation rate of at most R bytes per second. A direct build states
//! them with `--gc-live-bound=<bytes>` and
//! `--gc-alloc-rate-bound=<bytes per second>`, and the collector reports
//! every measurement beyond them instead of degrading silently:
//! - Live set: each completed Old page walk sums the marked bytes the
//!   validated mark charged to the Old pages (each object counts once, on
//!   its header page). A sum above L is a violation.
//!   A full collection checks the occupied size of the Old half it copied
//!   into instead (`full_collected`).
//! - Allocation rate: the relocation director measures the time from a
//!   Young phase's opening to the next collection request, and the
//!   mutators' Young pages closed since the flip that opened it say how
//!   many bytes they allocated in that time. More than R bytes per second
//!   is a violation. (The mutators get the whole semispace less the
//!   survivors, not a fixed half, so a room fixed at build time would
//!   under-report a rate up to twice R.)
//!
//! L must leave half of an Old semispace free (heap headroom H): a larger
//! L is rejected at build time, since a live set beyond that half stalls
//! the mutators whatever the rate (Step 8c measurements).
//!
//! `--gc-log` reports `assumption_violations`, the largest live set over L
//! (`assumption_live_bytes`) and the shortest interval under R's
//! (`assumption_exhaustion_ns`); the JSON log adds an
//! `assumption_violation` event when any was seen.
use super::{HeapGeometry, Runtime, copy::bump, d};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// The assumptions a build was given; zero means unset.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Assumptions {
    /// The live-set bound L in bytes.
    pub(crate) live_bytes: u64,
    /// The allocation-rate bound R in bytes per second.
    pub(crate) alloc_rate: u64,
}

impl HeapGeometry {
    /// The largest live-set bound L this heap admits: half the usable
    /// bytes of an Old semispace, the rest being the headroom H.
    pub(crate) fn max_live_bound(&self) -> u64 {
        self.old_capacity / 2
    }

    /// Record the live-set and allocation-rate bounds (zero: unset), or
    /// explain why they are invalid.
    pub(crate) fn with_assumptions(
        mut self,
        live_bytes: u64,
        alloc_rate: u64,
    ) -> Result<Self, String> {
        if live_bytes > self.heap_bytes {
            return Err(format!(
                "--gc-live-bound={live_bytes} exceeds the heap ({} bytes)",
                self.heap_bytes
            ));
        }
        // Heap headroom H (Step 8c): the bounds hold only while an Old
        // cycle has room to finish beside the live set. With more than
        // half of an Old semispace live, marking and copying cannot keep
        // up with promotion and full collections stall the mutators, so
        // such an L states assumptions this heap cannot meet.
        let headroom_limit = self.max_live_bound();
        if live_bytes > headroom_limit {
            return Err(format!(
                "--gc-live-bound={live_bytes} leaves too little headroom: the bounds hold for a \
                 live set of at most half an Old semispace ({headroom_limit} bytes of this heap); \
                 raise --gc-hard-max"
            ));
        }
        self.assumptions = Assumptions {
            live_bytes,
            alloc_rate,
        };
        Ok(self)
    }
}

pub(super) const VIOLATIONS: usize = offset_of!(Runtime, assumption_violations);
pub(super) const LIVE: usize = offset_of!(Runtime, assumption_live_bytes);
pub(super) const EXHAUSTION: usize = offset_of!(Runtime, assumption_exhaustion_ns);
pub(super) const WALK_LIVE: usize = offset_of!(Runtime, assumption_walk_live);

/// The walk reached a page whose header summary is current: V1 holds the
/// summary entry, whose low half is the page's marked bytes. Preserves
/// every register but V0.
pub(super) fn count_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.assumptions.live_bytes == 0 {
        return;
    }
    a.push_reg(R::V1);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    a.load_ptr_disp32(R::V0, R::V3, d(WALK_LIVE));
    a.add_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(WALK_LIVE), R::V0);
    a.pop_reg(R::V1);
}

/// The walk completed: compare its live sum with L. Clobbers V0 and V1.
pub(super) fn close_walk<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.assumptions.live_bytes == 0 {
        return;
    }
    let done = a.create_text_label();
    let kept = a.create_text_label();
    a.load_ptr_disp32(R::V1, R::V3, d(WALK_LIVE));
    a.mov_imm64(R::V0, g.assumptions.live_bytes);
    a.cmp_reg_reg(R::V1, R::V0);
    a.jcc_label(C::Below, done);
    a.jcc_label(C::Equal, done);
    bump(a, VIOLATIONS, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(LIVE));
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, kept);
    a.store_ptr_disp32(R::V3, d(LIVE), R::V1);
    a.bind_text_label(kept);
    a.bind_text_label(done);
}

/// A full collection finished (V3 = runtime, phase finish): everything in
/// the new Old half was copied there because it was reachable, so its
/// occupied size is the live set this collection measured. Full
/// collections never run the Old page walk, so without this a program
/// that collects fully on every flip, the case the bound exists for,
/// would never be checked. Clobbers V0 and V1.
pub(super) fn full_collected<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.assumptions.live_bytes == 0 {
        return;
    }
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_OLD_TOP));
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_OLD_BASE));
    a.sub_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(WALK_LIVE), R::V0);
    close_walk(a, g);
    super::store_rt_imm(a, WALK_LIVE, 0);
}

/// A collection request measured V0, the time to exhaustion in ns: the
/// mutators allocated the Young bytes they closed since the flip in it.
/// More than R bytes per second is a violation: bytes * 10^9 > R * V0.
/// The requester closed its own page before requesting. Clobbers V0-V2.
pub(super) fn exhausted<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    if g.assumptions.alloc_rate == 0 {
        return;
    }
    let done = a.create_text_label();
    let record = a.create_text_label();
    let interval = R::V2;
    a.push_reg(R::V0);
    // At most a Young semispace of bytes: the product fits 64 bits.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_YOUNG_MUTATOR_CLOSED_BYTES));
    a.mov_imm64(R::V1, 1_000_000_000);
    a.mul_unsigned_wide(R::V1);
    a.mov_reg_reg(R::V1, R::V0);
    a.pop_reg(R::V0);
    a.push_reg(R::V0);
    a.push_reg(R::V1);
    a.mov_imm64(R::V1, g.assumptions.alloc_rate);
    a.mul_unsigned_wide(R::V1);
    a.pop_reg(R::V1);
    // R * interval beyond 64 bits exceeds any allocated bytes * 10^9.
    let fits = a.create_text_label();
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, fits);
    a.mov_imm64(R::V0, u64::MAX);
    a.bind_text_label(fits);
    a.pop_reg(interval);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::AboveOrEqual, done);
    bump(a, VIOLATIONS, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(EXHAUSTION));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, record);
    a.cmp_reg_reg(R::V1, interval);
    a.jcc_label(C::Below, done);
    a.bind_text_label(record);
    a.store_ptr_disp32(R::V3, d(EXHAUSTION), interval);
    a.bind_text_label(done);
}

/// The fields of the JSON `assumption_violation` event, after its start.
pub(crate) fn event_fields() -> impl Iterator<Item = (String, i32)> {
    [
        ("violations", VIOLATIONS),
        ("live_bytes", LIVE),
        ("exhaustion_ns", EXHAUSTION),
    ]
    .into_iter()
    .map(|(name, offset)| (format!(",\"{name}\":"), d(offset)))
}

/// The JSON event's delimiters and the offset of the count that gates it.
pub(crate) fn event_delimiters() -> (&'static [u8], &'static [u8], i32) {
    (
        br#"{"collector":"generational","event":"assumption_violation","version":1"#,
        b"}\n",
        d(VIOLATIONS),
    )
}
