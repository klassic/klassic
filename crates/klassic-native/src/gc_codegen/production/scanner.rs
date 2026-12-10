//! The third collector thread: page claims beside the Cheney scan.
//!
//! Hosts with at least four CPUs (the process's affinity mask on Linux
//! and Windows, the online count on macOS) start a third collector
//! thread next to
//! the primary worker and the reclamation worker. It only claims ranges
//! of a relocation phase's scan (`page_help.rs`, its own slot), as the
//! other two do between their jobs: to-space pages of either chain and
//! the promoted Old range, forwarding through its own copier into its
//! own Young copy page and, in a full collection, its own Old buffer
//! (`old_lab.rs`). The claims, the finish and the primary's pass treat
//! its slot like the others, so a phase cannot close while one of its
//! claims is in flight. With nothing to claim it closes its Old buffer
//! and parks on the work sequence, like the primary worker.
use super::runtime::ScannerState;
use super::worker::WorkerLabels;
use super::{Labels, RT_WORK_SEQ, Runtime, d, lea_rt, load_runtime};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Scanner threads at most (G12 step 5.3). With the primary and the
/// reclamation worker they make up to `min(4, cpus)` collector threads;
/// the backend starts them on hosts with at least four CPUs.
pub(super) const MAX: usize = 2;

/// The runtime offset of scanner `i`'s field at `field` in its state.
pub(super) const fn at(i: usize, field: usize) -> usize {
    offset_of!(Runtime, scanners) + i * size_of::<ScannerState>() + field
}

/// Nonzero once scanner `i` runs (`worker::emit_spawn_call`).
pub(super) const fn alive(i: usize) -> usize {
    at(i, offset_of!(ScannerState, alive))
}

/// The thread's loop for scanner `i`. It never returns. A scanner past
/// the first claims only while the director keeps it engaged (two phases
/// in a row predicted late, `director.rs`); otherwise it parks.
pub(super) fn emit<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &WorkerLabels<E::TextLabel>,
    runtime: E::DataLabel,
    i: usize,
) {
    let top = a.create_text_label();
    let idle = a.create_text_label();
    a.bind_text_label(w.scanner_entry[i]);
    load_runtime(a, runtime);
    a.bind_text_label(top);
    // The sequence before the claim: work published after this read
    // makes the park below return at once.
    lea_rt(a, R::V7, RT_WORK_SEQ);
    a.atomic_load_acquire(R::V6, R::V7);
    if i > 0 {
        a.load_ptr_disp32(R::V0, R::V3, d(super::director::ENGAGED));
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, idle);
    }
    a.push_reg(R::V6);
    a.call_label(w.page_help_scanner[i]);
    a.pop_reg(R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
    a.bind_text_label(idle);
    a.push_reg(R::V6);
    super::old_lab::close(
        a,
        &l.geo,
        super::old_lab::scanner(i),
        l.discard_payload.is_some(),
    );
    a.pop_reg(R::V6);
    lea_rt(a, R::V7, RT_WORK_SEQ);
    a.call_label(w.hooks.park_scanners.map_or(w.hooks.park, |park| park[i]));
    load_runtime(a, runtime);
    a.jmp_label(top);
}
