#!/usr/bin/env python3
"""Run independent direct-GC sweeps for heap, live set, stack, and mutators."""

import argparse
import json
import os
import platform
from pathlib import Path
from statistics import median
import subprocess
import sys
from time import perf_counter

MIB = 1024 * 1024
# (hard max in MiB, retained tree depth, stack depth, mutators).
# The 192 MiB, 8, 100 case is the shared control.
CELLS = [
    ("control", 192, 8, 100, 1),
    ("heap-32m", 32, 8, 100, 1),
    ("heap-256m", 256, 8, 100, 1),
    ("heap-2g", 2048, 8, 100, 1),
    ("live-medium", 192, 14, 100, 1),
    ("live-large", 192, 17, 100, 1),
    ("stack-5000", 192, 8, 5000, 1),
    ("mutators-2", 192, 8, 100, 2),
    ("mutators-8", 192, 8, 100, 8),
    ("shared", 192, None, None, 1),
    ("stall-burst", 192, None, None, 1),
]

SOURCE = """enum Tree { case Leaf(v: Int); case Branch(l: Tree, r: Tree) }
def build(n: Int): Tree = if (n <= 0) Leaf(1) else Branch(build(n - 1), build(n - 1))
def total(t: Tree): Int = t match { case Leaf(v) => v; case Branch(l, r) => total(l) + total(r) }
def describe(s: String, n: Int): String = if (n <= 0) s else describe(s + "x", n - 1)
def churn(rounds: Int): Int = {
  mutable i = 0
  mutable acc = 0
  while (i < rounds) {
    acc += length(describe("abcdefghij", i / rounds + 20))
    i += 1
  }
  acc
}
def deep(n: Int, tag: String): Int = if (n <= 0) churn(ROUNDS) else {
  val mine = tag + "y"
  val below = deep(n - 1, "t")
  below + length(mine)
}
val kept = build(LIVE_DEPTH)
"""


def workload(rounds, live, stack, mutators):
    source = SOURCE.replace("ROUNDS", str(rounds))
    source = source.replace("LIVE_DEPTH", str(live))
    call = f'deep({stack}, "t")'
    if mutators == 1:
        return source + f"println({call})\nprintln(total(kept))\n"

    results = [f"result{i}" for i in range(1, mutators)]
    lines = ["mutable start = false"]
    lines.extend(f"mutable {result} = 0" for result in results)
    for result in results:
        lines.append(
            f"thread(() => {{ {result} = -1; while (!start) {{ sleep(1) }}; "
            f"{result} = {call} }})"
        )
    waiting = " || ".join(f"{result} == 0" for result in results)
    running = " || ".join(f"{result} < 0" for result in results)
    lines.extend([
        f"while ({waiting}) {{ sleep(1) }}",
        "start = true",
        f"val main = {call}",
        f"while ({running}) {{ sleep(1) }}",
        f"println(main + {' + '.join(results)})",
        "println(total(kept))",
    ])
    return source + "\n".join(lines) + "\n"


def run_cell(args, cell):
    name, heap, live, stack, mutators = cell
    directory = args.output / name
    directory.mkdir()
    source = directory / "workload.kl"
    rounds = args.rounds // mutators
    if live is None:
        fixture = Path(__file__).with_name(f"latency-{name}.kl")
        source.write_bytes(fixture.read_bytes())
        expected = fixture.with_suffix(".expected").read_text(encoding="ascii").encode("ascii")
    else:
        source.write_text(workload(rounds, live, stack, mutators), encoding="ascii")
        expected = f"{mutators * (30 * rounds + 2 * stack)}\n{1 << live}\n".encode("ascii")
    binary = directory / ("workload.exe" if os.name == "nt" else "workload")
    subprocess.run(
        [
            args.klassic,
            "--gc=generational",
            "--gc-log-format=json",
            "--gc-pause-samples",
            "--gc-soft-max=16777216",
            f"--gc-hard-max={heap * MIB}",
            "build",
            str(source),
            "-o",
            str(binary),
        ],
        check=True,
    )
    samples = 0
    logs = []
    allocation_stalls = max_stall_ns = mark_young_overlaps = 0
    wall_seconds = 0.0
    counters = {key: 0 for key in (
        "collections", "old_marks_completed", "old_reused_bytes", "remset_flipped",
        "promoted_bytes", "full_collections",
    )}
    for trial in range(args.max_runs):
        log = directory / f"run-{trial + 1:03}.jsonl"
        start = perf_counter()
        with log.open("wb") as stderr:
            run = subprocess.run([binary], stdout=subprocess.PIPE, stderr=stderr, timeout=120)
        wall_seconds += perf_counter() - start
        if run.returncode or run.stdout != expected:
            raise RuntimeError(f"{name}: native output or exit mismatch, see {log}")
        with log.open(encoding="utf-8") as stream:
            summary = json.loads(next(stream))
        dropped_stops = summary["pause_samples_dropped"]
        dropped_parks = summary.get("park_samples_dropped", 0)
        dropped_stalls = summary.get("stall_samples_dropped", 0)
        if dropped_stops or dropped_parks or dropped_stalls:
            raise RuntimeError(
                f"{name}: {log} dropped {dropped_stops} of "
                f"{summary['global_stops']} stops, {dropped_parks} parks and {dropped_stalls} stalls"
            )
        if summary["unmarked_copied"] or not summary["global_stops"]:
            raise RuntimeError(f"{name}: invalid collection counters, see {log}")
        allocation_stalls += summary["stalls"]
        max_stall_ns = max(max_stall_ns, summary["max_stall_ns"])
        mark_young_overlaps += summary["mark_young_overlaps"]
        for key in counters:
            counters[key] += summary[key]
        logs.append(log)
        samples += max(0, summary["global_stops"] - args.warmup_samples)
        if samples >= args.min_samples:
            break
    if name == "shared":
        for key in ["old_reused_bytes", "remset_flipped", "collections", "old_marks_completed"]:
            if not counters[key]:
                raise RuntimeError(f"{name}: workload did not exercise {key}")
    analyzer = Path(__file__).with_name("global-pause-samples.py")
    result = subprocess.run(
        [
            sys.executable,
            analyzer,
            "--min-samples",
            str(args.min_samples),
            "--warmup-samples",
            str(args.warmup_samples),
            *logs,
        ],
        capture_output=True,
        text=True,
    )
    if not result.stdout:
        raise RuntimeError(result.stderr)
    report = json.loads(result.stdout)
    report.update(
        heap_mib=heap, tree_depth=live, stack_depth=stack,
        mutators=mutators, rounds=rounds * mutators if live is not None else None, trials=len(logs),
        platform=platform.platform(), logical_cpus=os.cpu_count(), counters=counters,
        allocation_stalls=allocation_stalls, max_stall_ns=max_stall_ns,
        mark_young_overlaps=mark_young_overlaps, wall_seconds=wall_seconds,
    )
    (directory / "summary.json").write_text(json.dumps(report, indent=2) + "\n", encoding="ascii")
    print(name, json.dumps(report), flush=True)
    return result.returncode == 0


def throughput(compiler, output, rounds):
    # The legacy scheduler queues thread bodies until main returns. Only the
    # one-mutator control has the same semantics under both collectors.
    directory = output / "throughput"
    directory.mkdir()
    source = directory / "control.kl"
    source.write_text(workload(rounds, 8, 100, 1), encoding="ascii")
    expected = f"{rounds * 30 + 200}\n256\n".encode("ascii")
    times = {}
    binaries = {}
    for mode in ["generational", "legacy"]:
        binary = directory / (mode + (".exe" if os.name == "nt" else ""))
        subprocess.run([compiler, f"--gc={mode}", "build", source, "-o", binary], check=True)
        binaries[mode] = binary
        times[mode] = []
    for trial in range(4):
        for mode in (binaries if trial % 2 == 0 else reversed(binaries)):
            start = perf_counter()
            run = subprocess.run([binaries[mode]], stdout=subprocess.PIPE, check=True, timeout=180)
            elapsed = perf_counter() - start
            if run.stdout != expected:
                raise RuntimeError(f"{mode}: wrong control output")
            if trial:
                times[mode].append(elapsed)
    report = {
        "platform": platform.platform(), "logical_cpus": os.cpu_count(),
        "rounds": rounds, "seconds": times,
        "iterations_per_second": {k: rounds / median(v) for k, v in times.items()},
    }
    data = json.dumps(report, indent=2)
    print(data, flush=True)
    (directory / "summary.json").write_text(data + "\n", encoding="ascii")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--klassic", default="target/release/klassic")
    parser.add_argument("--output", required=True, type=lambda path: Path(path).resolve())
    parser.add_argument("--cell", choices=[cell[0] for cell in CELLS], action="append")
    parser.add_argument("--compare-legacy", action="store_true",
                        help="also time the uninstrumented single-thread control with each collector")
    parser.add_argument("--rounds", type=int, default=500_000)
    # A large heap can yield fewer than 30 stops per trial after warmup.
    parser.add_argument("--max-runs", type=int, default=720)
    parser.add_argument("--min-samples", type=int, default=10_000)
    parser.add_argument("--warmup-samples", type=int, default=8)
    args = parser.parse_args()
    if min(args.rounds, args.max_runs, args.min_samples) < 1 or args.warmup_samples < 0:
        parser.error("run, round and sample counts must be positive and warmup nonnegative")
    args.output.mkdir(exist_ok=True, parents=True)
    cells = [cell for cell in CELLS if not args.cell or cell[0] in args.cell]
    if args.rounds < max(cell[4] for cell in cells):
        parser.error("rounds must be at least the largest selected mutator count")
    results = [run_cell(args, cell) for cell in cells]
    if args.compare_legacy:
        throughput(args.klassic, args.output, args.rounds)
    return 0 if all(results) else 1


if __name__ == "__main__":
    raise SystemExit(main())
