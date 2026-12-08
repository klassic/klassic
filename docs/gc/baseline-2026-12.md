# Baseline, 2026-12-08 (completion plan step 0.2)

Later steps of [the completion plan](completion-plan.md) compare against
these numbers. A regression of more than 10% in pause p99.9 or throughput
needs a written reason in the step's PR.

## Reference machine

The owner chose the development machine as the section 11 reference
machine (2026-12-08):

- AMD Ryzen 9 5900X, 12 cores / 24 threads.
- Linux figures: WSL2, kernel 6.18.58.1-microsoft-standard-WSL2.
- Windows figures: native Windows 11 on the same machine.
- macOS arm64 figures come from the hosted CI runner only.

## Code measured

The stack of open completion-plan PRs at `0d373da`:

- #705: module split;
- #707: collector-lock and registry-gate parking;
- #708: removal of the weak builtins.

## Gate

| Check | Result |
|---|---|
| `cargo fmt --check` | clean |
| `cargo clippy --all-targets --all-features -- -D warnings` | clean |
| `cargo test --workspace --no-fail-fast` | 1015 passed, 0 failed |

The count is 1015 after the weak-surface tests were removed. It was 1027
before (#705) and 1028 with #706.

## Pause report (Linux, `pause-report.sh 3`, release build)

| Workload | max pause (ns), runs 1-3 | total pause (ns), runs 1-3 |
|---|---|---|
| latency-churn | 402376, 218608, 196378 | 39.7M, 54.4M, 40.5M |
| latency-deep-stack | 86719, 86164, 109049 | 2.2M, 1.8M, 2.4M |
| latency-old-pressure | 477246, 655162, 541564 | 718.6M, 395.9M, 284.8M |
| latency-live-burst | 222098, 229777, 277782 | 554.5M, 552.6M, 566.8M |

Every workload has a max pause below 1 ms. These are single-run maxima,
not the section 11 percentiles; step 8 adds sampled p50/p99/p99.9.

## Contention (Linux, seven mutators)

Workload: `collections_see_the_roots_of_every_thread`, two CPUs shared
with six busy processes.

| Mode | Before #707 | After #707 |
|---|---|---|
| default | over 60 s | 1.1 s |
| `--gc-stress` | over 90 s | 13.8 s |
