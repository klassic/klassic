#!/usr/bin/env bash
# Build the pause-latency workloads for the host with --gc=generational
# --gc-log, run each a few times, check stdout against the expected output
# and print the collector line of every run. Unlike pause-bench.sh this
# needs nothing but bash and cmp, so it also runs on the macOS arm64 CI
# runner, the only arm64 hardware these numbers have been read on.
#
#   KLASSIC=target/release/klassic docs/gc/repro/pause-report.sh [runs]
set -euo pipefail
RUNS="${1:-3}"
KLASSIC="${KLASSIC:-target/release/klassic}"
HERE="$(cd "$(dirname "$0")" && pwd)"
T="$(mktemp -d)"
trap 'rm -rf "$T"' EXIT
uname -sm
WORKLOADS="latency-churn latency-deep-stack latency-old-pressure latency-live-burst"
if [ "$(uname -s)" = Darwin ]; then
  # The Mach-O port allocates more for the same program and runs out of
  # its fixed heap on this one (it did before the workload existed too).
  WORKLOADS="latency-churn latency-deep-stack latency-old-pressure"
  echo "latency-live-burst: skipped, out of memory on the Mach-O port"
fi
for w in $WORKLOADS; do
  "$KLASSIC" --gc=generational --gc-log build "$HERE/$w.kl" -o "$T/$w"
  for i in $(seq "$RUNS"); do
    "$T/$w" > "$T/out" 2> "$T/err"
    cmp "$T/out" "$HERE/$w.expected"
    line="$(grep -a 'gc\[generational\]' "$T/err")"
    echo "$w run $i: $line"
  done
done
