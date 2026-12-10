#!/usr/bin/env python3
"""Minimum mutator utilization (MMU) from `--gc-pause-samples` logs.

Each pause, park and stall sample carries `end_ns`, the monotonic time it ended.
For each mutator slot this script takes the time it could not run for itself:

- every global stop, from its request to its release
  (`end_ns - safepoint_ns - stopped_ns` to `end_ns`), counted against
  every mutator, which is pessimistic for a mutator that was still running
  while the stop waited for others;
- the slot's own parks (`end_ns - park_ns` to `end_ns`);
- the slot's allocation stalls and pacing assists (`stall` samples,
  `end_ns - stall_ns` to `end_ns`): collector work done on the mutator.

For each window length w, MMU(w) is the smallest fraction of any window
[t, t + w) inside the run that is free of those intervals. A run whose
summary reports dropped samples (`dropped` in the result) gives an upper
bound.

    mmu.py run-1.jsonl [run-2.jsonl ...] [--windows 1,2,5,10,20,50,100]
"""

import argparse
import bisect
import json
from pathlib import Path


def merge(intervals):
    out = []
    for start, end in sorted(intervals):
        if out and start <= out[-1][1]:
            out[-1][1] = max(out[-1][1], end)
        else:
            out.append([start, end])
    return out


def mmu(intervals, first, last, window):
    """Smallest free fraction of any window of `window` ns in [first, last]."""
    if last - first < window:
        return None
    if not intervals:
        return 1.0
    starts = [s for s, _ in intervals]
    ends = [e for _, e in intervals]
    prefix = [0]
    for s, e in intervals:
        prefix.append(prefix[-1] + e - s)

    def busy(lo, hi):
        # Total of the intervals clipped to [lo, hi).
        i = bisect.bisect_right(ends, lo)
        j = bisect.bisect_left(starts, hi)
        if i >= j:
            return 0
        total = prefix[j] - prefix[i]
        total -= max(0, lo - intervals[i][0])
        total -= max(0, intervals[j - 1][1] - hi)
        return total

    # The worst window starts at an interval start or ends at an interval end.
    candidates = [s for s in starts] + [e - window for e in ends]
    worst = 0
    for lo in candidates:
        lo = min(max(lo, first), last - window)
        worst = max(worst, busy(lo, lo + window))
    return 1.0 - worst / window


def load(path):
    with path.open(encoding="utf-8") as log:
        summary = json.loads(next(log))
        rows = [json.loads(line) for line in log]
    stops = [(r["end_ns"] - r["safepoint_ns"] - r["stopped_ns"], r["end_ns"])
             for r in rows if r["event"] == "pause"]
    parks = {}
    for r in rows:
        if r["event"] == "park":
            parks.setdefault(r["mutator_slot"], []).append((r["end_ns"] - r["park_ns"], r["end_ns"]))
        elif r["event"] == "stall":
            parks.setdefault(r["mutator_slot"], []).append((r["end_ns"] - r["stall_ns"], r["end_ns"]))
    return summary, stops, parks


def main():
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("logs", type=Path, nargs="+")
    parser.add_argument("--windows", default="1,2,5,10,20,50,100,200",
                        help="window lengths in milliseconds")
    args = parser.parse_args()
    windows = [float(w) for w in args.windows.split(",")]
    result = {"windows_ms": windows, "runs": []}
    for path in args.logs:
        summary, stops, parks = load(path)
        times = [t for interval in stops for t in interval]
        times += [t for slot in parks.values() for interval in slot for t in interval]
        if not times:
            continue
        first, last = min(times), max(times)
        slots = sorted(parks) or [0]
        per_slot = {}
        for slot in slots:
            lost = merge(stops + parks.get(slot, []))
            per_slot[slot] = {
                "lost_ms": round(sum(e - s for s, e in lost) / 1e6, 3),
                "mmu": [None if (m := mmu(lost, first, last, w * 1e6)) is None else round(m, 4)
                        for w in windows],
            }
        result["runs"].append({
            "log": str(path),
            "span_ms": round((last - first) / 1e6, 3),
            "stalls": summary.get("stalls"),
            "stall_total_ms": round(summary.get("total_stall_ns", 0) / 1e6, 3),
            "assist_total_ms": round(summary.get("assist_total_ns", 0) / 1e6, 3),
            "dropped": {k: v for k, v in summary.items() if k.endswith("_samples_dropped") and v},
            "slots": per_slot,
            "worst_mmu": [min((s["mmu"][i] for s in per_slot.values()
                               if s["mmu"][i] is not None), default=None)
                          for i in range(len(windows))],
        })
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
