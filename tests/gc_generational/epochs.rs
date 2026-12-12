//! Step 2.6: every 32-bit collector epoch survives its wrap, observed
//! through ordinary programs. `--gc-epoch-stress` starts each epoch just
//! below its wrap point (`production/epoch_wrap.rs`), so the 1/2/8
//! mutator acceptance fixture crosses every wrap that its collections
//! reach. The directed cases are the machine-code harness tests in
//! `gc_barrier_harness_tests/epochs.rs`.
use super::*;

/// `remset_epoch` starts at 2^32 - 3 under the stress flag.
const STRESS_REMSET_EPOCH: u64 = (1 << 32) - 3;

#[test]
fn colors_and_epochs_survive_wrap_under_stress() {
    let source = include_str!("../../docs/gc/repro/linux-mutator-acceptance.kl");
    let expected = "1048576000\n167772160\n3342337\n";
    let input = write_source("epoch_stress", source);
    let output = temp_path("epoch_stress", if cfg!(windows) { "exe" } else { "bin" });
    let result = build(
        &["--gc-log-format=json", "--gc-verify", "--gc-epoch-stress"],
        &input,
        &output,
    );
    let _ = fs::remove_file(input);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let runs = [1, 2, 8].map(|mutators| {
        run_built(
            &output,
            &vec!["worker"; mutators],
            Some(std::time::Duration::from_secs(60)),
        )
    });
    let _ = fs::remove_file(output);
    for (mutators, run) in [1, 2, 8].into_iter().zip(runs) {
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(run.status.success(), "{mutators} mutators: {stderr}");
        assert_eq!(String::from_utf8_lossy(&run.stdout), expected);
        let stats = json_gc_summary(stderr.lines().next().expect("summary record"));
        eprintln!("{mutators} mutators: {stats:?}");
        // Every flip advanced the epoch from its stressed start, and the
        // flip that wrapped its low 32 bits was a full collection.
        assert_eq!(
            stats["remset_epoch"] - STRESS_REMSET_EPOCH,
            stats["collections"] + stats["old_only_collections"],
            "{mutators} mutators: {stats:?}"
        );
        assert!(
            stats["remset_epoch"] > 1 << 32,
            "{mutators} mutators: {stats:?}"
        );
        assert!(
            stats["full_collections"] > 0,
            "{mutators} mutators: {stats:?}"
        );
        assert_eq!(
            stats["full_remset_wrap"], 1,
            "{mutators} mutators: {stats:?}"
        );
        assert!(stats["epoch_wraps"] > 0, "{mutators} mutators: {stats:?}");
        assert_eq!(
            stats["unmarked_copied"], 0,
            "{mutators} mutators: {stats:?}"
        );
    }
}

#[test]
fn the_epoch_stress_flag_needs_a_direct_generational_build() {
    let stderr = build_failure_stderr(
        "epoch_stress_c",
        &["--backend", "c", "--gc-epoch-stress"],
        "1",
    );
    assert!(
        stderr.contains("--gc-epoch-stress requires a direct --gc=generational build"),
        "{stderr}"
    );
}
