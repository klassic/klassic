#!/usr/bin/env python3
"""Measure the direct collector on a standard GitHub-hosted runner."""

import argparse
import json
import os
import platform
import subprocess
import sys
from pathlib import Path
from time import perf_counter


def execute(binary, log):
    with log.open("wb") as stderr:
        with subprocess.Popen([binary], stdout=subprocess.PIPE, stderr=stderr) as process:
            try:
                stdout, _ = process.communicate(timeout=180)
            except subprocess.TimeoutExpired:
                if sys.platform == "darwin":
                    with log.with_suffix(".sample.txt").open("wb") as sample:
                        try:
                            subprocess.run(
                                ["/usr/bin/sample", str(process.pid), "3", "1"],
                                stdout=sample, stderr=subprocess.STDOUT, timeout=15,
                                check=False,
                            )
                        except subprocess.TimeoutExpired:
                            sample.write(b"Process sampler timed out.\n")
                process.kill()
                process.communicate()
                raise
        if process.returncode:
            raise subprocess.CalledProcessError(process.returncode, [binary], stdout)
        return stdout


WARMUP = 200
REQUIRED_PAUSES = 10_000


def compile_workload(compiler, source, output):
    output.mkdir(parents=True, exist_ok=True)
    binary = output / ("parallel-load.exe" if os.name == "nt" else "parallel-load")
    subprocess.run([compiler, "build", "--gc-log-format=json", "--gc-pause-samples",
                    source, "-o", binary], check=True)
    return binary


def measure_run(binary, log, position):
    start = perf_counter()
    stdout = execute(binary, log)
    elapsed = perf_counter() - start
    if stdout.splitlines() != [b"47185920000", b"3342336", b"42"]:
        raise RuntimeError(f"{log}: unexpected workload output: {stdout!r}")
    with log.open(encoding="utf-8") as stderr:
        summary = json.loads(next(stderr))
    young = summary["collections"] - summary["full_collections"]
    if (
        young == 0
        or summary["mark_young_overlaps"] == 0
        or summary["unmarked_copied"] != 0
    ):
        raise RuntimeError(f"{log}: unexpected collector counters: {summary}")
    return {
        "position": position,
        "wall_seconds": elapsed,
        "pause_samples": max(0, summary["global_stops"] - WARMUP),
        "young_collections": young,
        "full_collections": summary["full_collections"],
        "old_only_collections": summary.get("old_only_collections", 0),
        "old_pressure_mark_starts": summary["old_pressure_mark_starts"],
        "mark_helper_marked": summary["mark_helper_marked"],
        "young_helper_survivors": summary.get("young_helper_survivors", 0),
        "mark_cycles": summary["mark_cycles"],
        "old_marks_finished_independently": summary["old_marks_finished_independently"],
        "mark_young_overlaps": summary["mark_young_overlaps"],
        "mark_max_young_overlaps": summary.get("mark_max_young_overlaps"),
        "mark_flip_assists": summary.get("mark_flip_assists", 0),
        "old_fields_traced_during_young": summary.get("old_fields_traced_during_young", 0),
        "reclaim_worker_started": summary["reclaim_worker_started"],
        "reclaim_worker_pages": summary["reclaim_worker_pages"],
        "allocation_stalls": summary["stalls"],
        "max_stall_ns": summary["max_stall_ns"],
        "max_mark_finish_ns": summary["max_mark_finish_ns"],
        "assist_max_ns": summary.get("assist_max_ns"),
        "retire_latency_ns": summary.get("retire_latency_ns"),
    }


def write_report(here, output, runs):
    logs = [output / f"run-{run}.jsonl" for run in range(1, len(runs) + 1)]
    analysis = subprocess.run(
        [sys.executable, here / "global-pause-samples.py", "--warmup-samples", str(WARMUP),
         "--warmup-parks", str(WARMUP), "--min-samples", str(REQUIRED_PAUSES), *logs],
        stdout=subprocess.PIPE, check=False, text=True,
    )
    if analysis.returncode not in (0, 1):
        analysis.check_returncode()
    report = {
        "environment": os.environ.get("RUNNER_ENVIRONMENT", "local"),
        "platform": platform.platform(),
        "logical_cpus": os.cpu_count(),
        "mutators": 5,
        "runs": runs,
        "timing": json.loads(analysis.stdout),
    }
    data = json.dumps(report, indent=2) + "\n"
    (output / "report.json").write_text(data, encoding="utf-8")
    print(data, end="")


# ---------------------------------------------------------------------------
# Section 11 matrix (completion plan Step 8). `--matrix` varies one factor at
# a time from a base cell: heap size, live size (occupancy), mutator count,
# stack depth, the live graph's shape, the allocation kind, and whether a
# writer thread keeps Old->Young stores (and so mark/Young overlap) going.
# Each cell repeats runs until it has REQUIRED_PAUSES global stops after
# warmup, then reports stop, safepoint, park and stall figures, wall and CPU
# time, peak RSS and, where asked, the same program under --gc=legacy.

MATRIX_BASE = {
    "heap": 256 << 20,
    "live_depth": 14,
    "mutators": 2,
    "stack": 100,
    "graph": "tree",
    "alloc": "string",
    "writer": False,
}
MATRIX_AXES = [
    ("heap", [32 << 20, 256 << 20, 2048 << 20]),
    ("live_depth", [10, 14, 18]),
    # Occupancy: the 32 MiB heap with a growing live tree.
    ("occupancy", [(32 << 20, 12), (32 << 20, 15), (32 << 20, 16)]),
    ("mutators", [1, 2, 8]),
    ("stack", [100, 1000, 5000]),
    ("graph", ["tree", "chain"]),
    ("alloc", ["string", "enum"]),
    ("writer", [False, True]),
]
INPUT_BYTES = 1024


def tree_total(depth, seed):
    # total(build(depth, seed)) without building it: every leaf adds seed
    # plus one or two per level, so the sum is 2^d * seed + d * 2^(d-1) * 3.
    return (1 << depth) * seed + depth * (1 << max(depth - 1, 0)) * 3 if depth else seed


def matrix_program(cell, rounds):
    """Klassic source for one cell and the stdout it must print."""
    m = cell["mutators"]
    live_nodes = (1 << cell["live_depth"]) * 2
    if cell["alloc"] == "string":
        unit = f"length(input + input)"
        per_round = 2 * INPUT_BYTES
    else:
        unit = "total(build(4, i - (i / 7) * 7))"
        per_round = None
    lines = [
        "enum Tree { case Leaf(value: Int); case Branch(left: Tree, right: Tree) }",
        "enum Chain { case End; case Link(value: Int, next: Chain) }",
        "def total(tree: Tree): Int = tree match {",
        "  case Leaf(value) => value",
        "  case Branch(left, right) => total(left) + total(right)",
        "}",
        "def build(depth: Int, seed: Int): Tree =",
        "  if (depth <= 0) Leaf(seed) else Branch(build(depth - 1, seed + 1), build(depth - 1, seed + 2))",
        "def chain(n: Int): Chain = {",
        "  mutable c = End",
        "  mutable i = 0",
        "  while (i < n) { c = Link(i, c); i += 1 }",
        "  c",
        "}",
        "def chainSum(start: Chain): Int = {",
        "  mutable c = start",
        "  mutable s = 0",
        "  mutable going = true",
        "  while (going) {",
        "    c match {",
        "      case End => going = false",
        "      case Link(v, next) => { s += v; c = next }",
        "    }",
        "  }",
        "  s",
        "}",
        "def churn(input: String, rounds: Int): Int = {",
        "  mutable i = 0",
        "  mutable acc = 0",
        "  while (i < rounds) {",
        f"    acc += {unit}",
        "    i += 1",
        "  }",
        "  acc",
        "}",
        "def work(input: String, rounds: Int, depth: Int): Int =",
        "  if (depth <= 0) churn(input, rounds) else {",
        "    val mine = input + \"y\"",
        "    val below = work(input, rounds, depth - 1)",
        "    below + length(mine)",
        "  }",
        "mutable seed = \"x\"",
        "mutable n = 0",
        f"while (n < {INPUT_BYTES.bit_length() - 1}) {{ seed = seed + seed; n += 1 }}",
        "val input = seed",
    ]
    if cell["graph"] == "tree":
        lines.append(f"val held = build({cell['live_depth']}, 0)")
        live_line = "println(total(held))"
        live_value = tree_total(cell["live_depth"], 0)
    else:
        lines.append(f"val held = chain({live_nodes})")
        live_line = "println(chainSum(held))"
        live_value = live_nodes * (live_nodes - 1) // 2
    if cell["writer"]:
        lines += [
            "mutable latest = Leaf(0)",
            "mutable churning = true",
            "mutable written = false",
            "thread(() => {",
            "  mutable k = 0",
            "  while (churning) { latest = Branch(Leaf(k), Leaf(k + 1)); k += 1 }",
            "  latest = Branch(Leaf(20), Leaf(22))",
            "  written = true",
            "})",
        ]
    for slot in range(1, m):
        lines.append(f"mutable r{slot} = 0")
        lines.append(f"thread(() => {{ r{slot} = work(input, {rounds}, {cell['stack']}) }})")
    lines.append(f"val r0 = work(input, {rounds}, {cell['stack']})")
    if m > 1:
        waits = " || ".join(f"r{slot} == 0" for slot in range(1, m))
        lines.append(f"while ({waits}) {{ sleep(1) }}")
    total_name = " + ".join(f"r{slot}" for slot in range(m))
    lines.append(f"println({total_name})")
    lines.append(live_line)
    expected = []
    if per_round is None:
        per_mutator = sum(tree_total(4, i % 7) for i in range(rounds))
    else:
        per_mutator = rounds * per_round
    per_mutator += cell["stack"] * (INPUT_BYTES + 1)
    expected.append(str(per_mutator * m))
    expected.append(str(live_value))
    if cell["writer"]:
        lines += ["churning = false", "while (!written) { sleep(1) }", "println(total(latest))"]
        expected.append("42")
    return "\n".join(lines) + "\n", "\n".join(expected) + "\n"


def matrix_cells():
    seen = set()
    for axis, values in MATRIX_AXES:
        for value in values:
            if axis == "occupancy":
                cell = dict(MATRIX_BASE, heap=value[0], live_depth=value[1])
            else:
                cell = dict(MATRIX_BASE, **{axis: value})
            key = tuple(sorted(cell.items()))
            if key in seen:
                continue
            seen.add(key)
            yield axis, cell


def cell_name(cell):
    return "h{}M-l{}-m{}-s{}-{}-{}{}".format(
        cell["heap"] >> 20, cell["live_depth"], cell["mutators"], cell["stack"],
        cell["graph"], cell["alloc"], "-w" if cell["writer"] else "")


def timed_run(binary, stdout_path, stderr_path, timeout):
    """Run one binary; return wall seconds, CPU seconds and peak RSS in KiB."""
    start = perf_counter()
    with open(stdout_path, "wb") as out, open(stderr_path, "wb") as err:
        process = subprocess.Popen([binary], stdout=out, stderr=err)
        deadline = start + timeout
        while True:
            pid, status, usage = os.wait4(process.pid, os.WNOHANG)
            if pid:
                break
            if perf_counter() > deadline:
                process.kill()
                os.wait4(process.pid, 0)
                raise subprocess.TimeoutExpired([binary], timeout)
            import time
            time.sleep(0.02)
    wall = perf_counter() - start
    code = os.waitstatus_to_exitcode(status)
    if code:
        raise subprocess.CalledProcessError(code, [binary])
    return wall, usage.ru_utime + usage.ru_stime, usage.ru_maxrss


def run_cell(compiler, legacy, here, directory, axis, cell, rounds, max_runs, timeout,
             arguments_budget=float("inf")):
    directory.mkdir(parents=True, exist_ok=True)
    source, expected = matrix_program(cell, rounds)
    (directory / "cell.kl").write_text(source, encoding="utf-8")
    binary = directory / "cell"
    subprocess.run([compiler, "--gc=generational", "build", "--gc-log-format=json",
                    "--gc-pause-samples", f"--gc-hard-max={cell['heap']}",
                    directory / "cell.kl", "-o", binary], check=True)
    runs, logs = [], []
    for run in range(1, max_runs + 1):
        out, log = directory / f"run-{run}.out", directory / f"run-{run}.jsonl"
        wall, cpu, rss = timed_run(binary, out, log, timeout)
        if out.read_text(encoding="utf-8") != expected:
            raise RuntimeError(f"{directory}: unexpected output in run {run}")
        with log.open(encoding="utf-8") as stderr:
            summary = json.loads(next(stderr))
        if summary["unmarked_copied"] or summary["mark_drains"]:
            raise RuntimeError(f"{directory}: collector invariant counters: {summary}")
        runs.append({"wall_seconds": wall, "cpu_seconds": cpu, "max_rss_kib": rss,
                     "summary": summary})
        logs.append(log)
        if sum(max(0, r["summary"]["global_stops"] - WARMUP) for r in runs) >= REQUIRED_PAUSES:
            break
        if sum(r["wall_seconds"] for r in runs) > arguments_budget:
            break
    # A large heap collects rarely: never drop more than a tenth of the
    # smallest run's stops as warmup.
    warmup = min([WARMUP] + [r["summary"]["global_stops"] // 10 for r in runs])
    analysis = subprocess.run(
        [sys.executable, here / "global-pause-samples.py", "--warmup-samples", str(warmup),
         "--warmup-parks", str(warmup), "--min-samples", str(REQUIRED_PAUSES), *logs],
        stdout=subprocess.PIPE, check=False, text=True)
    if analysis.returncode not in (0, 1):
        analysis.check_returncode()
    timing = json.loads(analysis.stdout)
    parks = [slot["park_ns"] for slot in timing["parks_by_mutator_slot"].values()]
    result = {
        "axis": axis,
        "cell": cell,
        "name": cell_name(cell),
        "rounds": rounds,
        "runs": len(runs),
        "warmup_per_run": warmup,
        "samples": timing["samples"],
        "sample_target_met": timing["sample_target_met"],
        "stopped_ns": timing["stopped_ns"],
        "safepoint_ns": timing["safepoint_ns"],
        "park_p999_ns": max((p["p99.9"] for p in parks), default=0),
        "park_max_ns": max((p["max"] for p in parks), default=0),
        "stalls": sum(r["summary"]["stalls"] for r in runs),
        "max_stall_ns": max(r["summary"]["max_stall_ns"] for r in runs),
        "assist_max_ns": max(r["summary"]["assist_max_ns"] for r in runs),
        "max_barrier_wait_ns": max(r["summary"]["max_barrier_wait_ns"] for r in runs),
        "young_collections": sum(r["summary"]["collections"] - r["summary"]["full_collections"]
                                 for r in runs),
        "full_collections": sum(r["summary"]["full_collections"] for r in runs),
        "mark_cycles": sum(r["summary"]["mark_cycles"] for r in runs),
        "mark_young_overlaps": sum(r["summary"]["mark_young_overlaps"] for r in runs),
        "wall_seconds": sum(r["wall_seconds"] for r in runs) / len(runs),
        "cpu_seconds": sum(r["cpu_seconds"] for r in runs) / len(runs),
        "max_rss_kib": max(r["max_rss_kib"] for r in runs),
    }
    if legacy:
        legacy_binary = directory / "cell-legacy"
        subprocess.run([compiler, "--gc=legacy", "build", directory / "cell.kl", "-o",
                        legacy_binary], check=True)
        out = directory / "legacy.out"
        try:
            wall, cpu, rss = timed_run(legacy_binary, out, directory / "legacy.err", timeout)
            if out.read_text(encoding="utf-8") != expected:
                raise RuntimeError(f"{directory}: unexpected legacy output")
            result["legacy"] = {"wall_seconds": wall, "cpu_seconds": cpu, "max_rss_kib": rss}
        except (subprocess.TimeoutExpired, subprocess.CalledProcessError) as error:
            result["legacy"] = {"error": str(error)}
    return result


def run_matrix(arguments, here):
    output = arguments.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    results = []
    only = set(arguments.cells.split(",")) if arguments.cells else None
    for axis, cell in matrix_cells():
        name = cell_name(cell)
        if only and name not in only and axis not in only:
            continue
        rounds = arguments.rounds * (2 if cell["alloc"] == "string" else 1)
        rounds = max(1, rounds // cell["mutators"])
        print(f"cell {name} ({axis})", file=sys.stderr, flush=True)
        try:
            results.append(run_cell(arguments.compiler.resolve(), arguments.legacy, here,
                                    output / name, axis, cell, rounds, arguments.max_runs,
                                    arguments.timeout, arguments.cell_seconds))
        except (RuntimeError, subprocess.SubprocessError) as error:
            # A cell that cannot run (for example a live set that does not
            # fit the heap) is reported, not dropped.
            stdout = sorted((output / name).glob("run-*.out"))
            detail = stdout[-1].read_text(errors="replace").strip() if stdout else ""
            results.append({"axis": axis, "cell": cell, "name": name,
                            "error": f"{error} {detail}".strip()})
        (output / "matrix.json").write_text(json.dumps({
            "environment": os.environ.get("RUNNER_ENVIRONMENT", "local"),
            "platform": platform.platform(),
            "logical_cpus": os.cpu_count(),
            "cells": results,
        }, indent=2) + "\n", encoding="utf-8")
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--baseline", type=Path, help="compare another compiler on this runner")
    parser.add_argument("--matrix", action="store_true",
                        help="run the section 11 matrix instead of the hosted workload")
    parser.add_argument("--cells", help="comma-separated cell names or axes (matrix mode)")
    parser.add_argument("--rounds", type=int, default=400_000,
                        help="allocation rounds per cell, split across mutators (matrix mode)")
    parser.add_argument("--max-runs", type=int, default=8, help="runs per cell (matrix mode)")
    parser.add_argument("--timeout", type=float, default=600, help="seconds per run")
    parser.add_argument("--cell-seconds", type=float, default=float("inf"),
                        help="stop adding runs to a cell after this much wall time (matrix mode)")
    parser.add_argument("--legacy", action="store_true",
                        help="also time each cell under --gc=legacy (matrix mode)")
    arguments = parser.parse_args()
    here = Path(__file__).resolve().parent
    if arguments.matrix:
        run_matrix(arguments, here)
        return
    output = arguments.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    source = output / "parallel-load.kl"
    workload = (here / "mark-young-overlap.kl").read_text(encoding="utf-8")
    source.write_text(workload.replace("churn(input, 3000)", "churn(input, 180000)"),
                      encoding="utf-8")

    cases = [(arguments.compiler.resolve(), output)]
    if arguments.baseline:
        cases = [
            (arguments.baseline.resolve(), output / "baseline"),
            (arguments.compiler.resolve(), output / "candidate"),
        ]
    binaries = [compile_workload(compiler, source, directory) for compiler, directory in cases]
    runs = [[] for _ in cases]
    position = 0
    for trial in range(1, 7):
        order = range(len(cases)) if trial % 2 else reversed(range(len(cases)))
        for index in order:
            position += 1
            log = cases[index][1] / f"run-{trial}.jsonl"
            runs[index].append(measure_run(binaries[index], log, position))
        if all(sum(run["pause_samples"] for run in case) >= REQUIRED_PAUSES for case in runs):
            break

    for (_, directory), case in zip(cases, runs):
        write_report(here, directory, case)


if __name__ == "__main__":
    main()
