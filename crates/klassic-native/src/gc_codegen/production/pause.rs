//! `--gc-log` pause accounting for `--gc=generational`.
//!
//! A pause is an interval in which the mutator does collector work instead
//! of running the program: the mark-start snapshot, the relocation pause, a
//! phase finish, or (without a worker) one allocation quantum. Each is timed
//! from before the collector lock is requested until after it is released,
//! so lock wait is part of the sample. The clock is read only in `--gc-log`
//! builds; without the flag nothing is emitted.
use super::{
    Labels, RT_PAUSE_COUNT, RT_PAUSE_LE_1MS, RT_PAUSE_LE_1US, RT_PAUSE_LE_10US, RT_PAUSE_LE_100US,
    RT_PAUSE_MAX, RT_PAUSE_OVER_1MS, RT_PAUSE_START, RT_PAUSE_TOTAL, d,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Capture the pause start. V3 = runtime; clobbers the caller-saved
/// registers (the platform clock read).
pub(super) fn begin<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    if !l.timing {
        return;
    }
    a.plat_read_monotonic_ns();
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_START), R::V0);
}

/// Fold the pause that `begin` opened into the totals, the per-kind maximum
/// at `kind_max` and the decade histogram. V3 = runtime; clobbers the
/// caller-saved registers.
pub(super) fn end<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, kind_max: usize) {
    if !l.timing {
        return;
    }
    a.plat_read_monotonic_ns();
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_START));
    a.sub_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_TOTAL));
    a.add_reg_reg(R::V1, R::V0);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_TOTAL), R::V1);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_COUNT));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_COUNT), R::V1);
    for max in [RT_PAUSE_MAX, kind_max] {
        let keep = a.create_text_label();
        a.load_ptr_disp32(R::V1, R::V3, d(max));
        a.cmp_reg_reg(R::V1, R::V0);
        a.jcc_label(C::AboveOrEqual, keep);
        a.store_ptr_disp32(R::V3, d(max), R::V0);
        a.bind_text_label(keep);
    }
    // The minimum is kept inverted: the block starts zeroed.
    let longer = a.create_text_label();
    a.mov_imm64(R::V2, u64::MAX);
    a.sub_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_PAUSE_MIN_INVERSE));
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, longer);
    a.store_ptr_disp32(R::V3, d(super::RT_PAUSE_MIN_INVERSE), R::V2);
    a.bind_text_label(longer);
    let counted = a.create_text_label();
    for (limit, bucket) in [
        (1_000, RT_PAUSE_LE_1US),
        (10_000, RT_PAUSE_LE_10US),
        (100_000, RT_PAUSE_LE_100US),
        (1_000_000, RT_PAUSE_LE_1MS),
    ] {
        let above = a.create_text_label();
        a.cmp_reg_imm32(R::V0, limit);
        a.jcc_label(C::Above, above);
        a.load_ptr_disp32(R::V1, R::V3, d(bucket));
        a.add_reg_imm32(R::V1, 1);
        a.store_ptr_disp32(R::V3, d(bucket), R::V1);
        a.jmp_label(counted);
        a.bind_text_label(above);
    }
    a.load_ptr_disp32(R::V1, R::V3, d(RT_PAUSE_OVER_1MS));
    a.add_reg_imm32(R::V1, 1);
    a.store_ptr_disp32(R::V3, d(RT_PAUSE_OVER_1MS), R::V1);
    a.bind_text_label(counted);
}
