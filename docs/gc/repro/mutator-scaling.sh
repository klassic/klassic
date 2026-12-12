#!/usr/bin/env bash
# Measure Linux x86-64 mutator throughput with a fixed amount of managed work.
# Usage: KLASSIC=target/release/klassic bash docs/gc/repro/mutator-scaling.sh [rounds]
set -euo pipefail

klassic="${KLASSIC:-target/release/klassic}"
rounds="${1:-80000000}"
[[ "$rounds" =~ ^[0-9]{1,9}$ ]] && (( 10#$rounds >= 8 ))
rounds=$((10#$rounds))
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

{
    cat <<'KL'
def work(rounds: Int): Int = {
    mutable n = 0
    mutable total = 0
    while (n < rounds) {
        total += (n - (n / 97) * 97) + 1
        n += 1
    }
    total
}
val workers = size(CommandLine#args())
assert(workers == 1 || workers == 2 || workers == 8)
mutable start = false
KL
    echo "val each = $rounds / workers"
    for ((i = 1; i < 8; i++)); do
        echo "mutable result$i = 0"
        echo "if (workers > $i) { thread(() => { result$i = -1; while (!start) { sleep(1) }; result$i = work(each) }); () } else ()"
    done
    for ((i = 1; i < 8; i++)); do
        echo "while (workers > $i && result$i == 0) { sleep(1) }"
    done
    echo 'start = true'
    echo 'val main = work(each)'
    for ((i = 1; i < 8; i++)); do
        echo "while (result$i < 0) { sleep(1) }"
    done
    printf 'println(main'
    for ((i = 1; i < 8; i++)); do
        printf ' + result%s' "$i"
    done
    printf ')\n'
} > "$work/run.kl"

"$klassic" --gc-log-format=json build "$work/run.kl" -o "$work/run"
for count in 1 2 8; do
    each=$((rounds / count))
    rest=$((each % 97))
    expected=$((count * ((each / 97) * 4753 + rest * (rest + 1) / 2)))
    args=()
    for ((i = 0; i < count; i++)); do args+=(worker); done
    printf '%s mutators, %s total iterations\n' "$count" "$((each * count))"
    actual=$(LC_ALL=C /usr/bin/time -o "$work/time" -f '%e %U %S' "$work/run" "${args[@]}" 2>"$work/gc.json")
    [[ "$actual" == "$expected" ]]
    read -r wall user system < "$work/time"
    printf 'wall=%ss user=%ss sys=%ss\n' "$wall" "$user" "$system"
    python3 - "$work/gc.json" <<'PY'
import json
import sys

with open(sys.argv[1], encoding="utf-8") as log:
    stats = json.load(log)
assert stats["collections"] == 0 and stats["old_only_collections"] == 0, stats
PY
    if [[ "${KLASSIC_REQUIRE_PARALLEL:-0}" == 1 ]] && ((count > 1)); then
        # With no collections and sleeping coordination, user time in
        # excess of wall time witnesses simultaneous managed execution.
        awk -v user="$user" -v wall="$wall" 'BEGIN { exit !(user > wall * 1.10) }' ||
            { printf 'No parallel execution measured with %s mutators\n' "$count" >&2; exit 1; }
    fi
done
