//! Buffered relocation events. Native writes happen at program exit.
use super::{HeapGeometry, Labels, RT_FULL, Runtime, d, sparse_old};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

pub(super) const CAPACITY: u64 = 8192;
pub(super) const BYTES: u64 = 32;
const ID: usize = offset_of!(Runtime, cycle_event_id);
const SEALED: usize = offset_of!(Runtime, cycle_events_sealed);
pub(super) const LEN: usize = offset_of!(Runtime, cycle_events);
pub(super) const DROPPED: usize = offset_of!(Runtime, cycle_events_dropped);

pub(crate) const CYCLE_EVENT_FIELDS: [&[u8]; 4] = [
    br#"{"collector":"generational","event":"cycle","version":1,"cycle_id":"#,
    br#","generation":"#,
    br#","phase":"#,
    br#","timestamp_ns":"#,
];

pub(crate) fn cycle_event_offsets(g: &HeapGeometry) -> (i32, i32) {
    (d(g.layout.cycle_events as usize), d(LEN))
}

/// Freeze the log before the exit report reads its length and entries.
pub(super) fn emit_seal<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    a.bind_text_label(l.seal_cycle_events);
    if l.cycle_events {
        a.push_reg(R::V3);
        super::load_runtime(a, runtime);
        super::worker::lock(a, l);
        super::store_rt_imm(a, SEALED, 1);
        super::worker::unlock(a, l);
        a.pop_reg(R::V3);
    }
    a.ret();
}

/// Record one transition under the collector lock. Generation values
/// are 0 (Young), 1 (Old), and 2 (Full); phase is 0 (open) or 1 (close).
pub(super) fn record<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, close: bool) {
    if !l.cycle_events {
        return;
    }
    for reg in [R::V0, R::V1, R::V2] {
        a.push_reg(reg);
    }
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(SEALED));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    if !close {
        super::copy::bump(a, ID, R::V0);
    }
    let dropped = a.create_text_label();
    let not_old = a.create_text_label();
    let generation = a.create_text_label();
    let (events, len) = cycle_event_offsets(&l.geo);
    a.load_ptr_disp32(R::V1, R::V3, len);
    a.cmp_reg_imm32(R::V1, CAPACITY as i32);
    a.jcc_label(C::AboveOrEqual, dropped);
    a.mov_reg_reg(R::V2, R::V1);
    a.shl_reg_imm8(R::V2, BYTES.trailing_zeros() as u8);
    a.add_reg_reg(R::V2, R::V3);
    a.add_reg_imm32(R::V2, events);
    a.load_ptr_disp32(R::V0, R::V3, d(ID));
    a.store_ptr_disp32(R::V2, 0, R::V0);
    a.load_ptr_disp32(R::V0, R::V3, d(sparse_old::OLD_ONLY));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, not_old);
    a.mov_imm64(R::V0, 1);
    a.jmp_label(generation);
    a.bind_text_label(not_old);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL));
    a.shl_reg_imm8(R::V0, 1);
    a.bind_text_label(generation);
    a.store_ptr_disp32(R::V2, 8, R::V0);
    a.mov_imm64(R::V0, u64::from(close));
    a.store_ptr_disp32(R::V2, 16, R::V0);
    super::pace::monotonic_ns(a);
    a.store_ptr_disp32(R::V2, 24, R::V0);
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, len, R::V1);
    a.jmp_label(done);
    a.bind_text_label(dropped);
    super::copy::bump(a, DROPPED, R::V0);
    a.bind_text_label(done);
    for reg in [R::V2, R::V1, R::V0] {
        a.pop_reg(reg);
    }
}
