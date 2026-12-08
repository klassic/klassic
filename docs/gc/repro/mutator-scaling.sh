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

for count in 1 2 8; do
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
mutable start = false
KL
        for ((i = 0; i < count; i++)); do
            echo "mutable result$i = 0"
            echo "thread(() => { while (!start) { () }; result$i = work($((rounds / count))) })"
        done
        echo 'start = true'
        for ((i = 0; i < count; i++)); do
            echo "while (result$i == 0) { sleep(1) }"
        done
        printf 'println(0'
        for ((i = 0; i < count; i++)); do
            printf ' + result%s' "$i"
        done
        printf ')\n'
    } > "$work/run.kl"

    each=$((rounds / count))
    rest=$((each % 97))
    expected=$((count * ((each / 97) * 4753 + rest * (rest + 1) / 2)))
    "$klassic" --gc=generational build "$work/run.kl" -o "$work/run"
    printf '%s workers, %s total iterations\n' "$count" "$((each * count))"
    actual=$(/usr/bin/time -f 'wall=%es user=%Us sys=%Ss cpu=%P' "$work/run")
    [[ "$actual" == "$expected" ]]
done
