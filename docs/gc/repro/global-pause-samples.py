#!/usr/bin/env python3
"""Summarize global stops, mutator parks and allocation stalls."""

import argparse
import json
import math
from pathlib import Path


def read_samples(path, warmup, warmup_parks, warmup_stalls=0):
    with path.open(encoding="utf-8") as log:
        summary = json.loads(next(log))
        events = [json.loads(line) for line in log]
    if summary["collector"] != "generational" or summary["event"] != "summary":
        raise ValueError(f"{path}: expected a generational GC summary")
    kinds = {"pause", "park", "stall", "cycle", "assumption_violation"}
    if any(row["collector"] != "generational" or row["event"] not in kinds for row in events):
        raise ValueError(f"{path}: unexpected record in the generational GC log")
    pauses = [row for row in events if row["event"] == "pause"]
    parks = [row for row in events if row["event"] == "park"]
    stalls = [row for row in events if row["event"] == "stall"]
    if summary["pause_samples_dropped"] or summary["global_stops"] != len(pauses):
        raise ValueError(f"{path}: pause samples are incomplete")
    if summary.get("park_samples_dropped", 0) or summary.get("park_samples", 0) != len(parks):
        raise ValueError(f"{path}: park samples are incomplete")
    # A baseline predating stall samples can have aggregate stall counters.
    # Preserve those logs without treating missing observations as zero.
    if "stall_samples" in summary or stalls:
        if (summary["stall_samples_dropped"] or summary["stall_samples"] != len(stalls)
                or summary["stalls"] != len(stalls)):
            raise ValueError(f"{path}: allocation stall samples are incomplete")
        durations = [row["stall_ns"] for row in stalls]
        if (sum(durations) != summary["total_stall_ns"]
                or max(durations, default=0) != summary["max_stall_ns"]):
            raise ValueError(f"{path}: allocation stall durations disagree with the summary")
        stalls = stalls[warmup_stalls:]
    else:
        stalls = None
    for metric, counter in (
        ("safepoint_ns", "safepoint_total_ns"),
        ("stopped_ns", "stopped_total_ns"),
    ):
        if sum(row[metric] for row in pauses) != summary[counter]:
            raise ValueError(f"{path}: {metric} samples disagree with the summary")
    return pauses[warmup:], parks[warmup_parks:], stalls


def quantiles(samples):
    ordered = sorted(samples)
    return {
        "p50": ordered[math.ceil(len(ordered) * 0.50) - 1],
        "p99": ordered[math.ceil(len(ordered) * 0.99) - 1],
        "p99.9": ordered[math.ceil(len(ordered) * 0.999) - 1],
        "max": ordered[-1],
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("logs", type=Path, nargs="+")
    parser.add_argument("--warmup-samples", type=int, default=0, help="skip this many events per log")
    parser.add_argument("--warmup-parks", type=int, default=0, help="skip this many parks per log")
    parser.add_argument("--warmup-stalls", type=int, default=0, help="skip this many stalls per log")
    parser.add_argument("--min-samples", type=int, default=10_000)
    args = parser.parse_args()
    if min(args.warmup_samples, args.warmup_parks, args.warmup_stalls) < 0 or args.min_samples < 1:
        parser.error("warmup counts must be nonnegative and the minimum must be positive")
    rows = []
    parks_by_slot = {}
    stalls_by_slot = {}
    stall_logs = 0
    try:
        for path in args.logs:
            pauses, parks, stalls = read_samples(
                path, args.warmup_samples, args.warmup_parks, args.warmup_stalls
            )
            rows.extend(pauses)
            for park in parks:
                parks_by_slot.setdefault(park["mutator_slot"], []).append(park["park_ns"])
            if stalls is not None:
                stall_logs += 1
                for stall in stalls:
                    stalls_by_slot.setdefault(stall["mutator_slot"], []).append(stall["stall_ns"])
    except (OSError, ValueError, KeyError, StopIteration) as error:
        parser.error(str(error))
    if not rows:
        parser.error("no pause samples remain after warmup")
    target_met = len(rows) >= args.min_samples
    stall_times = [ns for values in stalls_by_slot.values() for ns in values]
    print(json.dumps({
        "samples": len(rows),
        "sample_target_met": target_met,
        "safepoint_ns": quantiles(row["safepoint_ns"] for row in rows),
        "stopped_ns": quantiles(row["stopped_ns"] for row in rows),
        "logs_with_stall_samples": stall_logs,
        "stall_samples": len(stall_times) if stall_logs else None,
        "stall_ns": quantiles(stall_times) if stall_times else None,
        "stalls_by_mutator_slot": {
            slot: {"samples": len(values), "stall_ns": quantiles(values)}
            for slot, values in sorted(stalls_by_slot.items())
        },
        "parks_by_mutator_slot": {
            slot: {"samples": len(values), "park_ns": quantiles(values)}
            for slot, values in sorted(parks_by_slot.items())
        },
    }, indent=2))
    return 0 if target_met else 1


if __name__ == "__main__":
    raise SystemExit(main())
