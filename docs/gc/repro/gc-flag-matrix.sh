#!/usr/bin/env bash
# Section 10.2 debug-flag matrix (completion plan step 7.3). Every fixture is
# built with --gc-stress, --gc-verify and both together on the direct
# generational backend; fixtures under tests/gc-matrix/ also on the canonical
# C and LLVM backends, and the tests/cross-exec/ programs on the legacy
# collector with --gc-stress --gc-poison.
# Each run's stdout must equal the evaluator's. A build or run failure is a
# failure, never a skip, and the script fails when it checked nothing.
#
# usage: gc-flag-matrix.sh <klassic> [fixture.kl ...]
# Without fixtures it uses tests/gc-matrix/*.kl and tests/cross-exec/*.kl.
set -uo pipefail
bin="$(cd "$(dirname "$1")" && pwd)/$(basename "$1")"
shift
root="$(cd "$(dirname "$0")/../../.." && pwd)"
if [ "$#" -eq 0 ]; then
  set -- "$root"/tests/gc-matrix/*.kl "$root"/tests/cross-exec/*.kl
fi
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
passed=0
failed=0
check() {
  local label="$1" exe="$2" expected="$3"
  if ! (cd "$work/run" && timeout 120 "$exe" >"$work/actual" 2>"$work/stderr"); then
    echo "FAIL $label: exited non-zero"
    sed 's/^/    /' "$work/stderr" | tail -5
    failed=$((failed + 1))
  elif ! diff -u "$expected" "$work/actual" >"$work/diff"; then
    echo "FAIL $label: output differs from the evaluator"
    sed 's/^/    /' "$work/diff" | head -20
    failed=$((failed + 1))
  else
    echo "PASS $label"
    passed=$((passed + 1))
  fi
}
for src in "$@"; do
  src="$(cd "$(dirname "$src")" && pwd)/$(basename "$src")"
  name="$(basename "$src" .kl)"
  rm -rf "$work/run" && mkdir -p "$work/run"
  expected="$work/$name.expected"
  if ! (cd "$work/run" && "$bin" "$src" >"$expected" 2>"$work/eval.err"); then
    echo "FAIL $name: the evaluator failed"
    failed=$((failed + 1))
    continue
  fi
  # tests/gc-matrix/ is the canonical C/LLVM subset; the legacy collector's
  # poison check runs on the cross-exec programs the direct compiler covers.
  case "$src" in
    */tests/gc-matrix/*) backends=(direct c llvm) ;;
    *) backends=(direct legacy) ;;
  esac
  for backend in "${backends[@]}"; do
    case "$backend" in
      direct) prefix=(--gc=generational); combos=("--gc-stress" "--gc-verify" "--gc-stress --gc-verify") ;;
      legacy) prefix=(--gc=legacy); combos=("--gc-stress --gc-poison") ;;
      *) prefix=(--gc=generational --backend "$backend"); combos=("--gc-stress" "--gc-verify" "--gc-stress --gc-verify") ;;
    esac
    for combo in "${combos[@]}"; do
      label="$name [$backend $combo]"
      exe="$work/$name.$backend.bin"
      rm -rf "$work/run" && mkdir -p "$work/run"
      # shellcheck disable=SC2086
      if ! "$bin" "${prefix[@]}" $combo build "$src" -o "$exe" 2>"$work/build.err"; then
        echo "FAIL $label: build failed"
        sed 's/^/    /' "$work/build.err" | tail -5
        failed=$((failed + 1))
        continue
      fi
      check "$label" "$exe" "$expected"
    done
  done
done
echo "GC flag matrix: $passed passed, $failed failed"
[ "$failed" -eq 0 ] && [ "$passed" -gt 0 ]
