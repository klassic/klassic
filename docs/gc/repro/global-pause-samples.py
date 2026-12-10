#!/usr/bin/env python3
"""Summarize global stops and mutator parks emitted by the direct collector."""

import argparse
import json
import math
from pathlib import Path


def read_samples(path, warmup, warmup_parks):
    with path.open(encoding="utf-8") as log:
        summary = json.loads(next(log))
        # Per-cycle records (`"event":"cycle"`) follow the summary too.
        # Stall samples (allocation stalls and assists) are for `mmu.py`.
        events = [row for row in map(json.loads, log)
                  if row.get("event") not in ("cycle", "stall")]
    if summary["collector"] != "generational" or summary["event"] != "summary":
        raise ValueError(f"{path}: expected a generational GC summary")
    if any(row["collector"] != "generational" or row["event"] not in ("pause", "park")
           for row in events):
        raise ValueError(f"{path}: expected generational GC pause or park events")
    pauses = [row for row in events if row["event"] == "pause"]
    parks = [row for row in events if row["event"] == "park"]
    if summary["pause_samples_dropped"] or summary["global_stops"] != len(pauses):
        raise ValueError(
            f"{path}: pause samples are incomplete: global_stops="
            f"{summary['global_stops']}, pause events={len(pauses)}, "
            f"pause_samples={summary.get('pause_samples')}, "
            f"dropped={summary['pause_samples_dropped']}")
    if summary.get("park_samples_dropped", 0) or summary.get("park_samples", 0) != len(parks):
        raise ValueError(
            f"{path}: park samples are incomplete: park_samples="
            f"{summary.get('park_samples', 0)}, park events={len(parks)}, "
            f"dropped={summary.get('park_samples_dropped', 0)}")
    for metric, counter in (
        ("safepoint_ns", "safepoint_total_ns"),
        ("stopped_ns", "stopped_total_ns"),
    ):
        if sum(row[metric] for row in pauses) != summary[counter]:
            raise ValueError(f"{path}: {metric} samples disagree with the summary")
    return pauses[warmup:], parks[warmup_parks:]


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
    parser.add_argument("--min-samples", type=int, default=10_000)
    args = parser.parse_args()
    if min(args.warmup_samples, args.warmup_parks) < 0 or args.min_samples < 1:
        parser.error("warmup counts must be nonnegative and the minimum must be positive")
    rows = []
    parks_by_slot = {}
    try:
        for path in args.logs:
            pauses, parks = read_samples(path, args.warmup_samples, args.warmup_parks)
            rows.extend(pauses)
            for park in parks:
                parks_by_slot.setdefault(park["mutator_slot"], []).append(park["park_ns"])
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
        "parks_by_mutator_slot": {
            slot: {"samples": len(values), "park_ns": quantiles(values)}
            for slot, values in sorted(parks_by_slot.items())
        },
    }, indent=2))
    return 0 if target_met else 1


if __name__ == "__main__":
    raise SystemExit(main())
