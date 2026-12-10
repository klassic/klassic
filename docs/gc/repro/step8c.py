#!/usr/bin/env python3
"""Step 8c evidence: MMU, stalls and admission control across L and R.

Builds matrix programs from `hosted-gc-report.py` with
`--gc-pause-samples`, a stated live-set bound L and allocation-rate bound
R, runs each a few times, and prints one JSON object per cell: the worst
per-mutator MMU over the windows (from `mmu.py`, stalls and assists
included), the stall and assist totals and maxima, and the admission
counters, so cells beyond L or R can be seen to report violations.
`--survival-bound S` also states the survival-rate bound S
(`--gc-survival-rate-bound`); with S = 1 each cell reports its largest
measured Young survival rate as `survival_mbs`.

    step8c.py path/to/klassic [--runs 3] [--rounds 300000] [--out DIR]
              [--survival-bound S]
"""

import argparse
import importlib.util
import json
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent


def load(name, file):
    spec = importlib.util.spec_from_file_location(name, HERE / file)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


report = load("hosted_gc_report", "hosted-gc-report.py")
mmu = load("mmu", "mmu.py")

MIB = 1 << 20
# (name, cell overrides, rounds factor). L and R are stated for every cell;
# the live-depth axis crosses L, the allocation axis crosses R.
CELLS = [
    ("base", {}, 1),
    ("l10", {"live_depth": 10}, 1),
    ("l16", {"live_depth": 16}, 1),
    ("l17", {"live_depth": 17}, 1),
    ("l18", {"live_depth": 18}, 1),
    # The Old semispace of a 32 MiB heap admits L of at most about 5.8 MiB.
    ("h32-l15", {"heap": 32 * MIB, "live_depth": 15, "live_bound": 4 * MIB}, 1),
    ("m1", {"mutators": 1}, 1),
    ("m8", {"mutators": 8}, 1),
    ("enum", {"alloc": "enum"}, 1),
]
LIVE_BOUND = 16 * MIB
RATE_BOUNDS = [1_000_000_000]
WINDOWS = [1, 2, 5, 10, 20, 50, 100, 200]


def run(compiler, cell, rounds, rate, directory, name, runs, survival=None):
    source, expected = report.matrix_program(cell, rounds)
    cell = dict(cell)
    src = directory / f"{name}.kl"
    src.write_text(source)
    binary = directory / f"{name}-{rate}"
    flags = ["--gc=generational", "--gc-log-format=json", "--gc-pause-samples",
             f"--gc-hard-max={cell['heap']}", f"--gc-live-bound={cell.get('live_bound', LIVE_BOUND)}",
             f"--gc-alloc-rate-bound={rate}"]
    if survival:
        flags.append(f"--gc-survival-rate-bound={survival}")
    subprocess.run([compiler, *flags, "build", str(src), "-o", str(binary)],
                   check=True, capture_output=True)
    rows = []
    for i in range(runs):
        log = directory / f"{name}-{rate}-{i}.jsonl"
        with log.open("w") as err:
            out = subprocess.run([str(binary)], stdout=subprocess.PIPE, stderr=err,
                                 timeout=600)
        if out.returncode or out.stdout.decode() != expected:
            rows.append({"error": out.returncode, "log": str(log)})
            continue
        summary, stops, parks = mmu.load(log)
        times = [t for iv in stops for t in iv]
        times += [t for slot in parks.values() for iv in slot for t in iv]
        first, last = min(times), max(times)
        worst = []
        for w in WINDOWS:
            values = [mmu.mmu(mmu.merge(stops + parks.get(s, [])), first, last, w * 1e6)
                      for s in (sorted(parks) or [0])]
            values = [v for v in values if v is not None]
            worst.append(round(min(values), 3) if values else None)
        rows.append({
            "mmu": worst,
            "stall_ms": round(summary["total_stall_ns"] / 1e6, 1),
            "stall_max_ms": round(summary["max_stall_ns"] / 1e6, 2),
            "assist_ms": round(summary["assist_total_ns"] / 1e6, 1),
            "assist_max_ms": round(summary["assist_max_ns"] / 1e6, 2),
            "stop_max_us": round(summary["stopped_max_ns"] / 1e3, 1),
            "violations": summary["assumption_violations"],
            "live_mib": round(summary["assumption_live_bytes"] / MIB, 1),
            "exhaustion_ms": round(summary["assumption_exhaustion_ns"] / 1e6, 2),
            "rate_mbs": round(summary["allocated_bytes"] / max(last - first, 1) * 1e3),
            "survival_mbs": round(summary.get("assumption_survival_rate", 0) / 1e6),
            "dropped": {k: v for k, v in summary.items()
                        if k.endswith("_samples_dropped") and v},
        })
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("compiler")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--rounds", type=int, default=300_000)
    parser.add_argument("--cells", help="comma-separated cell names")
    parser.add_argument("--out", type=Path)
    parser.add_argument("--survival-bound", type=int)
    args = parser.parse_args()
    wanted = set(args.cells.split(",")) if args.cells else None
    directory = args.out or Path(tempfile.mkdtemp(prefix="step8c-"))
    directory.mkdir(parents=True, exist_ok=True)
    print(json.dumps({"windows_ms": WINDOWS, "live_bound": LIVE_BOUND}), flush=True)
    for name, overrides, factor in CELLS:
        if wanted and name not in wanted:
            continue
        cell = dict(report.MATRIX_BASE, **overrides)
        for rate in RATE_BOUNDS:
            rows = run(args.compiler, cell, args.rounds * factor, rate, directory, name,
                       args.runs, args.survival_bound)
            print(json.dumps({"cell": name, "rate_bound": rate, "runs": rows}), flush=True)


if __name__ == "__main__":
    sys.exit(main())
