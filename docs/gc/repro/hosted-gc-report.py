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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("output", type=Path)
    arguments = parser.parse_args()
    compiler = arguments.compiler.resolve()
    output = arguments.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    here = Path(__file__).resolve().parent
    source = output / "parallel-load.kl"
    workload = (here / "mark-young-overlap.kl").read_text(encoding="utf-8")
    source.write_text(workload.replace("churn(input, 3000)", "churn(input, 180000)"),
                      encoding="utf-8")
    binary = output / ("parallel-load.exe" if os.name == "nt" else "parallel-load")
    subprocess.run([compiler, "build", "--gc-log-format=json", "--gc-pause-samples",
                    source, "-o", binary], check=True)

    warmup = 200
    required = 10_000
    pauses = 0
    runs = []
    logs = []
    for run in range(1, 7):
        log = output / f"run-{run}.jsonl"
        start = perf_counter()
        stdout = execute(binary, log)
        elapsed = perf_counter() - start
        if stdout.splitlines() != [b"47185920000", b"3342336"]:
            raise RuntimeError(f"unexpected workload output in run {run}: {stdout!r}")
        with log.open(encoding="utf-8") as stderr:
            summary = json.loads(next(stderr))
        young = summary["collections"] - summary["full_collections"]
        if (
            young == 0
            or summary["mark_young_overlaps"] == 0
            or summary["unmarked_copied"] != 0
        ):
            raise RuntimeError(f"unexpected collector counters in run {run}: {summary}")
        logs.append(log)
        runs.append({
            "wall_seconds": elapsed,
            "young_collections": young,
            "full_collections": summary["full_collections"],
            "old_only_collections": summary.get("old_only_collections", 0),
            "old_pressure_mark_starts": summary["old_pressure_mark_starts"],
            "mark_helper_marked": summary["mark_helper_marked"],
            "young_helper_survivors": summary["young_helper_survivors"],
            "old_marks_finished_independently": summary["old_marks_finished_independently"],
            "mark_young_overlaps": summary["mark_young_overlaps"],
            "reclaim_worker_started": summary["reclaim_worker_started"],
            "reclaim_worker_pages": summary["reclaim_worker_pages"],
            "allocation_stalls": summary["stalls"],
            "max_stall_ns": summary["max_stall_ns"],
            "max_mark_finish_ns": summary["max_mark_finish_ns"],
        })
        pauses += max(0, summary["global_stops"] - warmup)
        if pauses >= required:
            break

    analysis = subprocess.run(
        [sys.executable, here / "global-pause-samples.py", "--warmup-samples", str(warmup),
         "--warmup-parks", str(warmup), "--min-samples", str(required), *logs],
        stdout=subprocess.PIPE, check=False, text=True,
    )
    if analysis.returncode not in (0, 1):
        analysis.check_returncode()
    report = {
        "environment": os.environ.get("RUNNER_ENVIRONMENT", "local"),
        "platform": platform.platform(),
        "logical_cpus": os.cpu_count(),
        "mutators": 4,
        "runs": runs,
        "timing": json.loads(analysis.stdout),
    }
    data = json.dumps(report, indent=2) + "\n"
    (output / "report.json").write_text(data, encoding="utf-8")
    print(data, end="")


if __name__ == "__main__":
    main()
