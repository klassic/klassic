//! The third collector thread: page claims beside the Cheney scan.
//!
//! Hosts with at least four CPUs start a third collector thread next to
//! the primary worker and the reclamation worker. It claims ranges
//! of a relocation phase's scan (`page_help.rs`, its own slot), as the
//! other two do between their jobs: to-space pages of either chain and
//! the promoted Old range, forwarding through its own copier into its
//! own Young copy page and, in a full collection, its own Old buffer
//! (`old_lab.rs`). The claims, the finish and the primary's pass treat
//! its slot like the others, so a phase cannot close while one of its
//! claims is in flight. With nothing to claim it closes its Old buffer
//! and parks on the work sequence, like the primary worker. It can also
//! help the Old mark on sustained queue backlog.
use super::worker::WorkerLabels;
use super::{Labels, RT_WORK_SEQ, Runtime, lea_rt, load_runtime};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Nonzero once the thread runs (`worker::emit_spawn_call`).
pub(super) const ALIVE: usize = offset_of!(Runtime, scanner.alive);

/// The thread's loop. It never returns.
pub(super) fn emit<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &WorkerLabels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let top = a.create_text_label();
    let tried = a.create_text_label();
    a.bind_text_label(w.scanner_entry);
    load_runtime(a, runtime);
    a.bind_text_label(top);
    super::worker_cpu::poll(a, l, super::worker::Sleeper::Scanner);
    // The sequence before the claim: work published after this read
    // makes the park below return at once.
    lea_rt(a, R::V7, RT_WORK_SEQ);
    a.atomic_load_acquire(R::V6, R::V7);
    a.push_reg(R::V6);
    super::touch_ahead::step(a, l);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, tried);
    a.call_label(w.page_help_scanner);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, tried);
    a.call_label(w.mark_scanner);
    a.bind_text_label(tried);
    a.pop_reg(R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
    super::worker::linger(a, super::worker::Sleeper::Scanner, top);
    a.push_reg(R::V6);
    super::old_lab::close(
        a,
        &l.geo,
        super::old_lab::SCANNER,
        l.discard_payload.is_some(),
    );
    a.pop_reg(R::V6);
    lea_rt(a, R::V7, RT_WORK_SEQ);
    super::worker::rest(
        a,
        l,
        super::worker::Sleeper::Scanner,
        w.hooks.park_scanner,
        w.hooks.doze,
    );
    load_runtime(a, runtime);
    a.jmp_label(top);
}

/// The fourth worker owns a mark slot and has no relocation buffers.
pub(super) fn emit_extra_marker<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    w: &WorkerLabels<E::TextLabel>,
    runtime: E::DataLabel,
) {
    let top = a.create_text_label();
    a.bind_text_label(w.mark_extra_entry);
    load_runtime(a, runtime);
    a.bind_text_label(top);
    super::worker_cpu::poll(a, l, super::worker::Sleeper::MarkExtra);
    lea_rt(a, R::V7, super::mark_help::EXTRA_SEQUENCE);
    a.atomic_load_acquire(R::V6, R::V7);
    a.push_reg(R::V6);
    a.call_label(w.mark_extra);
    a.pop_reg(R::V6);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, top);
    lea_rt(a, R::V7, super::mark_help::EXTRA_SEQUENCE);
    super::worker::rest(
        a,
        l,
        super::worker::Sleeper::MarkExtra,
        w.hooks.park_mark_extra,
        w.hooks.doze,
    );
    load_runtime(a, runtime);
    a.jmp_label(top);
}
