//! Completion plan step 3.6: a quantum's time budget (`production/pace.rs`),
//! observed on the real emitted runtime.
use super::H;
use crate::NativeCodeGenerator;
use crate::gc_codegen::production::test_support::{PaceProbe, emit_pace_probe};

const BUDGET_NS: i64 = 50_000;

fn probe(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    for (name, what) in [
        ("counter", PaceProbe::Counter),
        ("ticks", PaceProbe::BudgetTicks),
        ("spinning_units", PaceProbe::SpinningUnits),
        ("spinning_ns", PaceProbe::SpinningNs),
        ("blocked_units", PaceProbe::BlockedUnits),
        ("completed", PaceProbe::Completed),
    ] {
        h.report(name, |h| emit_pace_probe(h.g, what));
    }
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_quantum_ends_at_its_time_budget_its_work_or_a_wait() {
    let output = super::run(probe, 0, false);
    let text = output.text();
    // Linux x86-64 hosts this harness; an invariant TSC is calibrated, else
    // the budget is in monotonic nanoseconds.
    let ticks = output.get("ticks");
    if output.get("counter") == 1 {
        // Between 0.1 and 20 GHz.
        assert!((5_000..=1_000_000).contains(&ticks), "{text}");
    } else {
        assert_eq!(ticks, BUDGET_NS, "{text}");
    }
    // Work that never finishes runs until the deadline, far short of the
    // cap, and not much longer (a tripwire: the thread may be preempted).
    let units = output.get("spinning_units");
    assert!((2..1 << 40).contains(&units), "{text}");
    let ns = output.get("spinning_ns");
    // The calibration is good to well within a tenth.
    assert!(ns >= BUDGET_NS * 9 / 10, "{text}");
    assert!(ns < 2_000 * BUDGET_NS, "{text}");
    // Work that stops without spending its chunk ends the quantum at once.
    assert_eq!(output.get("blocked_units"), 0, "{text}");
    assert_eq!(output.get("completed"), 1, "{text}");
}
