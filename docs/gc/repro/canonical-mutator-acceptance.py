#!/usr/bin/env python3
"""Build and verify the Linux C and LLVM generational GC acceptance matrix."""

import argparse
import json
import os
from pathlib import Path
import subprocess


EXPECTED = b"1048576000\n167772160\n3342337\n"


def verify(mode, stdout, stderr):
    if stdout.read_bytes() != EXPECTED:
        raise SystemExit(f"{mode}: stdout differs from the expected checksum")
    events = [json.loads(line) for line in stderr.read_text(encoding="utf-8").splitlines()]
    completed = [
        event for event in events if event["event"] == "cycle" and event["phase"] == 1
    ]
    young = sum(event["generation"] == 0 for event in completed)
    old = sum(event["generation"] == 1 for event in completed)
    overlap = sum(
        event["generation"] == 0 and event.get("old_marking") == 1 for event in completed
    )
    live_overlap = any(
        cycle["event"] == "cycle" and cycle["phase"] == 1 and cycle["generation"] == 0
        and cycle.get("old_marking") == 1 and verify_event["event"] == "verify"
        and verify_event["roots"] > 0
        for cycle, verify_event in zip(events, events[1:])
    )
    if not (young and old and live_overlap):
        raise SystemExit(f"{mode}: missing collection evidence in {stderr}")
    final = events[-1]
    if final["event"] != "verify" or any(final[key] for key in ("roots", "objects", "active")):
        raise SystemExit(f"{mode}: shutdown verification did not report an empty heap")
    print(f"{mode}: Young={young} Old={old} Young during Old marking={overlap}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="directory for executables and logs")
    parser.add_argument("--klassic", default=os.getenv("KLASSIC", "target/release/klassic"))
    parser.add_argument("--timeout", type=int, default=600, help="seconds per executable run")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    source = Path(__file__).with_name("linux-mutator-acceptance.kl")
    for backend in ("c", "llvm"):
        program = (args.output / backend).resolve()
        subprocess.run(
            [
                args.klassic, "--gc=generational", "--gc-hard-max=201326592",
                "--gc-verify", "--gc-log-format=json", "build",
                "--backend", backend, source, "-o", program,
            ],
            check=True,
        )
        for mutators in (1, 2, 8):
            mode = f"{backend}-{mutators}"
            stdout = args.output / f"{mode}.stdout"
            stderr = args.output / f"{mode}.stderr"
            with stdout.open("wb") as out, stderr.open("wb") as err:
                try:
                    subprocess.run(
                        [program, *["worker"] * mutators],
                        stdout=out, stderr=err, check=True, timeout=args.timeout,
                    )
                except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as error:
                    raise SystemExit(f"{mode}: {error}. See {stderr}") from error
            verify(mode, stdout, stderr)


if __name__ == "__main__":
    main()
