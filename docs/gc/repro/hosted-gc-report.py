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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--baseline", type=Path, help="compare another compiler on this runner")
    arguments = parser.parse_args()
    output = arguments.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    here = Path(__file__).resolve().parent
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
