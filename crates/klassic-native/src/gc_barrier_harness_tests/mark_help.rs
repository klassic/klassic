//! G03: mark termination must not complete while the second GC worker
//! still holds a batch of fields outside the collector lock.
use super::{H, Src, run};
use crate::NativeCodeGenerator;
use crate::gc_codegen::production::test_support::{
    Counter, emit_mark_slot, emit_mark_validation, emit_scan_budget, emit_scanner_backlog,
    emit_scanner_batch,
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
    fn probe(g: &mut NativeCodeGenerator, slot: u64) {
        let mut h = H::begin(g);
        h.mark_start();
        h.g.call_label(h.l.lock);
        emit_mark_slot(h.g, slot as usize, 1, 8);
        h.g.call_label(h.l.unlock);
        finished(&mut h, "finished_while_inflight");
        h.report_counter("active_while_inflight", Counter::MarkActive);
        // The helper publishes its referents and closes its cursor.
        h.g.call_label(h.l.lock);
        emit_mark_slot(h.g, slot as usize, 0, 0);
        h.g.call_label(h.l.unlock);
        finished(&mut h, "finished_after_release");
        emit_mark_validation(h.g);
        h.report_counter("valid", Counter::MarkValid);
        h.report_counter("drains", Counter::MarkDrains);
    }
    for slot in 0..3 {
        let seen = run(probe, slot, false);
        assert_eq!(seen.get("finished_while_inflight"), 0, "{}", seen.text());
        assert_eq!(seen.get("active_while_inflight"), 1, "{}", seen.text());
        assert_eq!(seen.get("finished_after_release"), 1, "{}", seen.text());
        assert_eq!(seen.get("valid"), 1, "{}", seen.text());
        assert_eq!(seen.get("drains"), 0, "{}", seen.text());
    }
}

#[test]
fn scanner_joins_a_sustained_mark_backlog_and_parks_when_idle() {
    fn probe(g: &mut NativeCodeGenerator, depth: u64) {
        let mut h = H::begin(g);
        let extra = depth > 128;
        let runtime = h.g.gc_gen.take().unwrap();
        h.alloc(2, crate::gc_abi::HEAP_PAGE_BYTES, 0);
        h.root(0);
        h.mark_start();
        for (cycle, name) in [(1, "first"), (1, "same"), (2, "second")] {
            h.value(Src::Root(0));
            emit_scanner_backlog(h.g, &runtime.labels, cycle, depth);
            h.report(name, |h| emit_scanner_batch(h.g, &runtime.labels, extra));
        }
        let counter = if extra {
            Counter::MarkExtraFields
        } else {
            Counter::MarkScannerFields
        };
        h.report_counter("scanner_fields", counter);
        emit_scanner_backlog(h.g, &runtime.labels, 2, 0);
        h.repeat(256, |h| emit_scanner_batch(h.g, &runtime.labels, extra));
        h.report("idle", |h| emit_scanner_batch(h.g, &runtime.labels, extra));
        h.value(Src::Root(0));
        emit_scanner_backlog(h.g, &runtime.labels, 4, depth);
        h.report("after_quiet_cycle", |h| {
            emit_scanner_batch(h.g, &runtime.labels, extra)
        });
        h.g.gc_gen = Some(runtime);
    }
    for depth in [128, 192] {
        let output = run(probe, depth, false);
        assert_eq!(output.get("first"), 0, "{}", output.text());
        assert_eq!(output.get("same"), 0);
        assert_eq!(output.get("second"), 1);
        assert_eq!(output.get("scanner_fields"), 64);
        assert_eq!(output.get("idle"), 0);
        assert_eq!(output.get("after_quiet_cycle"), 0);
    }
}
