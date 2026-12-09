//! Per-cycle JSON events (G15 step 7.1).
//!
//! The direct backends have no write path inside the collector, so each
//! completed cycle leaves a record here and the exit report prints the
//! records as versioned JSON events after the summary, as the pause
//! samples are printed:
//!
//! ```text
//! {"collector":"generational","event":"cycle","version":1,"cycle_id":3,
//!  "generation":"young","phase":"relocated","timestamp_ns":..,
//!  "duration_ns":..,"total_pause_ns":..,"total_stall_ns":..,
//!  "collections":..,"full_collections":..}
//! ```
//!
//! A Young or full relocation phase records at its close (`"relocated"`,
//! duration from its opening), and a validated Old mark at its finish
//! (`"marked"`, duration from its start). The totals are the cumulative
//! section 11 figures at that moment. Every direct JSON line (summary,
//! cycle, assumption violation, pause and park samples) carries
//! `"version":1` after its event name. The first `CAPACITY` cycles are kept;
//! later ones only count in `cycle_events_dropped`.
use super::{Runtime, copy::bump, d};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Cycles recorded at most.
pub(crate) const CAPACITY: usize = 1024;
/// Words per record.
pub(crate) const WORDS: usize = 8;

#[repr(C)]
#[derive(Clone, Copy)]
pub(super) struct State {
    len: u64,
    dropped: u64,
    next_id: u64,
    mark_started: u64,
    records: [u64; CAPACITY * WORDS],
}

const BASE: usize = offset_of!(Runtime, events);
pub(super) const LEN: usize = BASE + offset_of!(State, len);
pub(super) const DROPPED: usize = BASE + offset_of!(State, dropped);
const NEXT_ID: usize = BASE + offset_of!(State, next_id);
const MARK_STARTED: usize = BASE + offset_of!(State, mark_started);
const RECORDS: usize = BASE + offset_of!(State, records);

/// Generation codes; `GENERATIONS` gives their JSON text.
pub(crate) const YOUNG: u64 = 0;
pub(crate) const FULL: u64 = 1;
pub(crate) const OLD: u64 = 2;
pub(crate) const GENERATIONS: [&[u8]; 3] = [
    br#","generation":"young","phase":"relocated""#,
    br#","generation":"full","phase":"relocated""#,
    br#","generation":"old","phase":"marked""#,
];

/// The event's start, then each later word's label after its generation.
pub(crate) const START: &[u8] =
    br#"{"collector":"generational","event":"cycle","version":1,"cycle_id":"#;
pub(crate) const LABELS: [&[u8]; WORDS - 2] = [
    br#","timestamp_ns":"#,
    br#","duration_ns":"#,
    br#","total_pause_ns":"#,
    br#","total_stall_ns":"#,
    br#","collections":"#,
    br#","full_collections":"#,
];
pub(crate) const END: &[u8] = b"}\n";

/// The records' offset and the count's, in the runtime block.
pub(crate) fn offsets() -> (i32, i32) {
    (d(RECORDS), d(LEN))
}

/// The Old mark starts (mutators stopped). Clobbers V0.
pub(super) fn mark_started<E: PortableAsm>(a: &mut E) {
    super::pace::monotonic_ns(a);
    a.store_ptr_disp32(R::V3, d(MARK_STARTED), R::V0);
}

/// A relocation phase closes (mutators stopped, before `RT_FULL` is
/// cleared). Preserves every register but V0.
pub(super) fn relocated<E: PortableAsm>(a: &mut E) {
    let young = a.create_text_label();
    let chosen = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, young);
    a.mov_imm64(R::V0, FULL);
    a.jmp_label(chosen);
    a.bind_text_label(young);
    a.mov_imm64(R::V0, YOUNG);
    a.bind_text_label(chosen);
    record(a, super::director::LAST_OPEN);
}

/// An Old mark is validated at its finish (mutators stopped). Preserves
/// every register but V0.
pub(super) fn marked<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, OLD);
    record(a, MARK_STARTED);
}

/// Record a cycle of generation V0 whose duration runs from the time at
/// `started` (0: unknown). Preserves every register but V0.
fn record<E: PortableAsm>(a: &mut E, started: usize) {
    let full = a.create_text_label();
    let done = a.create_text_label();
    let timed = a.create_text_label();
    for reg in [R::V1, R::V2, R::V6] {
        a.push_reg(reg);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(NEXT_ID));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(NEXT_ID), R::V1);
    a.load_ptr_disp32(R::V2, R::V3, d(LEN));
    a.cmp_reg_imm32(R::V2, CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, full);
    a.mov_reg_reg(R::V6, R::V2);
    a.shl_reg_imm8(R::V6, (WORDS * 8).trailing_zeros() as u8);
    a.add_reg_reg(R::V6, R::V3);
    a.add_reg_imm32(R::V6, d(RECORDS));
    a.store_ptr_disp32(R::V6, 0, R::V1);
    a.store_ptr_disp32(R::V6, 8, R::V0);
    super::pace::monotonic_ns(a);
    a.store_ptr_disp32(R::V6, 16, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(started));
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, timed);
    a.sub_reg_reg(R::V0, R::V1);
    a.mov_reg_reg(R::V1, R::V0);
    a.bind_text_label(timed);
    a.store_ptr_disp32(R::V6, 24, R::V1);
    for (word, field) in [
        (4, super::RT_PAUSE_TOTAL),
        (5, super::RT_STALL_TOTAL),
        (6, super::RT_COLLECTIONS),
        (7, super::RT_FULL_COLLECTIONS),
    ] {
        a.load_ptr_disp32(R::V1, R::V3, d(field));
        a.store_ptr_disp32(R::V6, word * 8, R::V1);
    }
    a.add_reg_imm32(R::V2, 1);
    a.store_ptr_disp32(R::V3, d(LEN), R::V2);
    a.jmp_label(done);
    a.bind_text_label(full);
    bump(a, DROPPED, R::V1);
    a.bind_text_label(done);
    for reg in [R::V6, R::V2, R::V1] {
        a.pop_reg(reg);
    }
}
