"""Regression tests for the hosted GC report and its JSONL reader."""

import json
from pathlib import Path
import os
import runpy
import subprocess
import sys
import tempfile
import unittest


HERE = Path(__file__).resolve().parent
ANALYZER = HERE / "global-pause-samples.py"
READ = runpy.run_path(ANALYZER)["read_samples"]


class Samples(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.path = Path(directory.name, "run.jsonl")
        self.summary = dict(event="summary", pause_samples_dropped=0, global_stops=1,
                            safepoint_total_ns=2, stopped_total_ns=3, stalls=3,
                            stall_samples=3, stall_samples_dropped=0,
                            total_stall_ns=16, max_stall_ns=11)
        self.events = [
            dict(event="pause", safepoint_ns=2, stopped_ns=3),
            dict(event="stall", mutator_slot=1, stall_ns=11),
            dict(event="stall", mutator_slot=0, stall_ns=0),
            dict(event="stall", mutator_slot=1, stall_ns=5),
        ]

    def write_log(self):
        with self.path.open("w", encoding="utf-8") as log:
            for event in [self.summary, *self.events]:
                print(json.dumps(dict(collector="generational", **event)), file=log)

    def analyze(self):
        self.write_log()
        return json.loads(subprocess.check_output(
            [sys.executable, ANALYZER, "--warmup-stalls", "1", "--min-samples", "1", self.path]
        ))

    def test_warmup_omits_only_the_first_stall_and_retains_zero_durations(self):
        report = self.analyze()
        self.assertEqual(2, report["stall_samples"])
        self.assertEqual(5, report["stall_ns"]["max"])
        self.assertEqual(0, report["stalls_by_mutator_slot"]["0"]["stall_ns"]["p50"])
        self.assertEqual(1, report["samples"])

    def test_previous_logs_with_only_aggregate_stalls_are_readable(self):
        del self.summary["stall_samples"], self.summary["stall_samples_dropped"]
        self.events = self.events[:1]
        report = self.analyze()
        self.assertEqual(0, report["logs_with_stall_samples"])
        self.assertIsNone(report["stall_samples"])
        self.assertIsNone(report["stall_ns"])
        self.assertEqual(3, report["stopped_ns"]["p99.9"])

    def test_incomplete_or_inconsistent_data_is_rejected_before_warmup(self):
        for key in ("stalls", "stall_samples", "stall_samples_dropped",
                    "total_stall_ns", "max_stall_ns"):
            with self.subTest(key=key):
                self.summary[key] += 1
                self.write_log()
                self.summary[key] -= 1
                with self.assertRaisesRegex(ValueError, "allocation stall"):
                    READ(self.path, 0, 0, 3)

    def test_process_measurements_come_from_the_workload(self):
        hosted = runpy.run_path(HERE / "hosted-gc-report.py")
        wait = hosted["wait_for_windows" if os.name == "nt" else "wait_for_unix"]
        with subprocess.Popen([sys.executable, "-c", "pass"]) as process:
            usage = wait(process, 10)
            self.assertEqual(0, process.returncode)
        self.assertGreater(usage["process_peak_resident_bytes"], 0)
        self.assertGreaterEqual(usage["process_page_faults"], 0)
        self.assertGreaterEqual(usage["process_user_seconds"], 0)
        self.assertGreaterEqual(usage["process_system_seconds"], 0)


if __name__ == "__main__":
    unittest.main()
