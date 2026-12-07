#!/usr/bin/env python3
"""Summarize the global stop events emitted by the direct collector."""

import argparse
import json
import math
from pathlib import Path


def read_samples(path, warmup):
    with path.open(encoding="utf-8") as log:
        summary = json.loads(next(log))
        events = [json.loads(line) for line in log]
    if summary["collector"] != "generational" or summary["event"] != "summary":
        raise ValueError(f"{path}: expected a generational GC summary")
    if summary["pause_samples_dropped"] or summary["global_stops"] != len(events):
        raise ValueError(f"{path}: pause samples are incomplete")
    if any(row["collector"] != "generational" or row["event"] != "pause" for row in events):
        raise ValueError(f"{path}: expected generational GC pause events")
    for metric, counter in (
        ("safepoint_ns", "safepoint_total_ns"),
        ("stopped_ns", "stopped_total_ns"),
    ):
        if sum(row[metric] for row in events) != summary[counter]:
            raise ValueError(f"{path}: {metric} samples disagree with the summary")
    return events[warmup:]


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
    parser.add_argument("--min-samples", type=int, default=10_000)
    args = parser.parse_args()
    if args.warmup_samples < 0 or args.min_samples < 1:
        parser.error("the warmup sample count must be nonnegative and the minimum must be positive")
    try:
        rows = [event for path in args.logs for event in read_samples(path, args.warmup_samples)]
    except (OSError, ValueError, KeyError, StopIteration) as error:
        parser.error(str(error))
    if not rows:
        parser.error("no pause samples remain after warmup")
    target_met = len(rows) >= args.min_samples
    print(json.dumps({
        "samples": len(rows),
        "sample_target_met": target_met,
        "safepoint_ns": quantiles(row["safepoint_ns"] for row in rows),
        "stopped_ns": quantiles(row["stopped_ns"] for row in rows),
    }, indent=2))
    return 0 if target_met else 1


if __name__ == "__main__":
    raise SystemExit(main())
