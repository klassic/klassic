#!/bin/bash
# Pause-latency measurement of --gc=generational (and the legacy collector).
# Usage: docs/gc/repro/pause-bench.sh [runs]        (default 5 runs each)
#   KLASSIC=path/to/klassic   compiler to use (default target/release/klassic)
# For every latency workload it builds with `--gc=generational --gc-log`, runs
# it `runs` times, checks stdout against the .expected file, and prints the
# pooled pause histogram plus the smallest and largest pause seen in any run.
# The last line of each block is the legacy collector's worst and total pause
# for the same program (one run).
set -u
K=${KLASSIC:-target/release/klassic}
D=$(dirname "$0")
RUNS=${1:-5}
T=$(mktemp -d)
field() { echo "$1" | tr ' ' '\n' | grep -a "^$2=" | cut -d= -f2; }
for b in latency-churn latency-deep-stack latency-old-pressure latency-live-burst promote-long-lived string-garbage-loop enum-equality-stress; do
  f=$D/$b.kl
  "$K" --gc=generational --gc-log build "$f" -o "$T/$b" >/dev/null 2>&1 || { echo "BUILD FAIL $b"; continue; }
  want=$( [ -f "${f%.kl}.expected" ] && cat "${f%.kl}.expected" || "$K" "$f" 2>/dev/null )
  pauses=0; b1=0; b2=0; b3=0; b4=0; b5=0; max=0; min=999999999999; total=0; coll=0; full=0; bad=0; wall=0
  for i in $(seq "$RUNS"); do
    s=$(date +%s.%N)
    got=$("$T/$b" 2>"$T/$b.err")
    e=$(date +%s.%N)
    [ "$got" == "$want" ] || bad=$((bad+1))
    line=$(grep -a 'gc\[generational\]' "$T/$b.err")
    [ "$(field "$line" objects)" == "$(field "$line" published)" ] || bad=$((bad+1))
    [ "$(field "$line" unmarked_copied)" == "0" ] || bad=$((bad+1))
    pauses=$((pauses + $(field "$line" pauses))); total=$((total + $(field "$line" total_pause_ns)))
    b1=$((b1 + $(field "$line" pause_le_1us))); b2=$((b2 + $(field "$line" pause_le_10us)))
    b3=$((b3 + $(field "$line" pause_le_100us))); b4=$((b4 + $(field "$line" pause_le_1ms)))
    b5=$((b5 + $(field "$line" pause_over_1ms)))
    m=$(field "$line" max_pause_ns); [ "$m" -gt "$max" ] && max=$m
    m=$(field "$line" min_pause_ns); [ "$m" -gt 0 ] && [ "$m" -lt "$min" ] && min=$m
    coll=$((coll + $(field "$line" collections))); full=$((full + $(field "$line" full_collections)))
    wall=$(echo "$wall + $e - $s" | bc)
  done
  mean=$([ "$pauses" -gt 0 ] && echo $((total / pauses)) || echo 0)
  echo "$b: runs=$RUNS wrong=$bad collections=$coll full=$full pauses=$pauses min_ns=$min mean_ns=$mean max_ns=$max"
  echo "  <=1us:$b1 <=10us:$b2 <=100us:$b3 <=1ms:$b4 >1ms:$b5 total_pause_ns=$total wall_s=$wall"
  "$K" --gc=legacy --gc-log build "$f" -o "$T/$b.legacy" >/dev/null 2>&1 && {
    s=$(date +%s.%N); "$T/$b.legacy" >/dev/null 2>"$T/$b.lerr"; e=$(date +%s.%N)
    echo "  legacy: $(grep -a '^gc: ' "$T/$b.lerr" | tr ' ' '\n' | grep -a 'collections=\|pause' | paste -sd' ') wall_s=$(echo "$e - $s" | bc)"
  }
done
rm -rf "$T"
