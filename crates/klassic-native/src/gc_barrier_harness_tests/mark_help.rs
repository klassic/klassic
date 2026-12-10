//! G03: mark termination must not complete while the second GC worker
//! still holds a batch of fields outside the collector lock.
use super::{H, run};
use crate::NativeCodeGenerator;
use crate::gc_codegen::production::test_support::{
    Counter, emit_helper_batch, emit_mark_validation, emit_scan_budget,
};
use crate::portable_asm::{PortableAsm, Reg as R};

/// Run one unbounded mark quantum and report whether it finished.
fn finished(h: &mut H<'_>, name: &str) {
    h.g.call_label(h.l.flush_satb);
    h.report(name, |h| {
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.mark_loop);
        h.g.push_reg(R::V0);
        h.g.push_reg(R::V0);
        h.g.call_label(h.l.unlock);
        h.g.pop_reg(R::V0);
        h.g.pop_reg(R::V0);
    });
}

#[test]
fn termination_waits_for_the_helpers_inflight_batch() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.mark_start();
        h.g.call_label(h.l.lock);
        emit_helper_batch(h.g, 1, 8);
        h.g.call_label(h.l.unlock);
        finished(&mut h, "finished_while_inflight");
        h.report_counter("active_while_inflight", Counter::MarkActive);
        // The helper publishes its referents and closes its cursor.
        h.g.call_label(h.l.lock);
        emit_helper_batch(h.g, 0, 0);
        h.g.call_label(h.l.unlock);
        finished(&mut h, "finished_after_release");
        emit_mark_validation(h.g);
        h.report_counter("valid", Counter::MarkValid);
        h.report_counter("drains", Counter::MarkDrains);
    }
    let seen = run(probe, 0, false);
    assert_eq!(seen.get("finished_while_inflight"), 0, "{}", seen.text());
    assert_eq!(seen.get("active_while_inflight"), 1, "{}", seen.text());
    assert_eq!(seen.get("finished_after_release"), 1, "{}", seen.text());
    assert_eq!(seen.get("valid"), 1, "{}", seen.text());
    assert_eq!(seen.get("drains"), 0, "{}", seen.text());
}

/// An Old mark that is still tracing when the mutator goes to sleep is
/// helped and validated before it blocks (`alloc::emit_idle_assist`);
/// without that call it stays unvalidated until the next allocation.
#[test]
fn a_mutator_about_to_sleep_finishes_the_active_old_mark() {
    fn probe(g: &mut NativeCodeGenerator, idle: u64) {
        let mut h = H::begin(g);
        h.mark_start();
        h.report_counter("active_before", Counter::MarkActive);
        if idle != 0 {
            h.g.call_label(h.l.idle_assist);
        }
        h.report_counter("active_after", Counter::MarkActive);
        h.report_counter("cut", Counter::MarkCut);
        h.report_counter("drained", Counter::IdleOldDrained);
        h.report_counter("quanta", Counter::IdleOldQuanta);
    }
    let control = run(probe, 0, false);
    let text = control.text();
    assert_eq!(control.get("active_before"), 1, "{text}");
    assert_eq!(control.get("cut"), 0, "{text}");
    assert_eq!(control.get("drained"), 0, "{text}");
    assert_eq!(control.get("quanta"), 0, "{text}");
    let idle = run(probe, 1, false);
    let text = idle.text();
    assert_eq!(idle.get("active_before"), 1, "{text}");
    assert_eq!(idle.get("active_after"), 0, "{text}");
    assert!(idle.get("quanta") >= 1, "{text}");
    // Validated and its weak sweep done: `mark::CUT_SWEPT`.
    assert_eq!(idle.get("cut"), 2, "{text}");
}
