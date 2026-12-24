#!/usr/bin/env python3
"""Compares Klassic with Go and Rust on the programs in this directory.

    python3 benchmarks/run.py [--klassic PATH] [--runs N] [NAME...]

Each program exists in the three languages with the same algorithm. The
executables are built first and then take turns, so that a disturbance of the
machine meets all of them; the shortest time of each counts. Rust is compiled
with -O and overflow checks, since Klassic checks integer arithmetic too.
"""

import argparse
import os
import pathlib
import subprocess
import sys
import tempfile
import time

HERE = pathlib.Path(__file__).resolve().parent


def build(klassic, name, out):
    source = HERE / name / name
    commands = {
        "klassic": [klassic, "build", f"{source}.kl", "-o"],
        "go": ["go", "build", "-o"],
        "rust": ["rustc", "-O", "-C", "overflow-checks=on", f"{source}.rs", "-o"],
    }
    programs = {}
    for language, command in commands.items():
        program = out / f"{name}-{language}"
        command = [*command, str(program)]
        if language == "go":
            command.append(f"{source}.go")
        environment = {**os.environ, "KLASSIC_CACHE": "off"}
        subprocess.run(command, check=True, env=environment, stdout=subprocess.DEVNULL)
        programs[language] = program
    return programs


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--klassic", default=str(HERE.parent / "target/release/klassic"))
    parser.add_argument("--runs", type=int, default=5)
    parser.add_argument("names", nargs="*")
    options = parser.parse_args()
    names = options.names or sorted(p.parent.name for p in HERE.glob("*/*.kl"))
    print(f"{'':12}{'Klassic':>10}{'Go':>10}{'Rust':>10}{'/ Go':>8}{'/ Rust':>8}")
    failed = False
    with tempfile.TemporaryDirectory() as out:
        for name in names:
            programs = build(options.klassic, name, pathlib.Path(out))
            best = {}
            outputs = {}
            for _ in range(options.runs):
                for language, program in programs.items():
                    start = time.perf_counter()
                    result = subprocess.run([program], capture_output=True, check=True)
                    taken = time.perf_counter() - start
                    best[language] = min(taken, best.get(language, taken))
                    outputs[language] = result.stdout
            ours, go, rust = (best[l] * 1000 for l in ("klassic", "go", "rust"))
            print(
                f"{name:12}{ours:8.0f}ms{go:8.0f}ms{rust:8.0f}ms{ours / go:8.1f}{ours / rust:8.1f}",
                flush=True,
            )
            if len(set(outputs.values())) != 1:
                failed = True
                print(f"  the results differ: {outputs}")
    sys.exit(failed)


if __name__ == "__main__":
    main()
