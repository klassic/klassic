#!/usr/bin/env python3
"""Run one generated executable with 1, 2, and 8 managed mutators."""

import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile
import time

# A virtual machine whose processors are busy elsewhere for a moment runs even
# independent threads one after another. Threads that hold each other up do so
# every time, so one parallel run is the proof.
ATTEMPTS = 3


def workload(rounds):
    lines = ["""def work(rounds: Int): Long = {
    mutable n = 0
    mutable total = 0L
    while (n < rounds) {
        total += long(n - (n / 97) * 97 + 1)
        n += 1
    }
    total
}
val workers = size(CommandLine#args())
assert(workers == 1 || workers == 2 || workers == 8)
mutable start = false""", f"val each = {rounds} / workers"]
    for index in range(1, 8):
        result = f"result{index}"
        lines.extend([
            f"mutable {result} = 0L",
            f"if (workers > {index}) {{ thread(() => {{ {result} = -1; "
            f"while (!start) {{ sleep(1) }}; {result} = work(each) }}); () }} else ()",
        ])
    for index in range(1, 8):
        lines.append(f"while (workers > {index} && result{index} == 0) {{ sleep(1) }}")
    lines.extend(["start = true", "val main = work(each)"])
    for index in range(1, 8):
        lines.append(f"while (result{index} < 0) {{ sleep(1) }}")
    terms = ["main"] + [f"result{index}" for index in range(1, 8)]
    lines.append(f"println({' + '.join(terms)})")
    return "\n".join(lines)


def windows_measure(command):
    import ctypes as c
    from ctypes import wintypes as w

    kernel = c.WinDLL("kernel32", use_last_error=True)
    kernel.OpenProcess.argtypes = [w.DWORD, w.BOOL, w.DWORD]
    kernel.OpenProcess.restype = w.HANDLE
    kernel.GetProcessTimes.argtypes = [w.HANDLE] + [c.POINTER(w.FILETIME)] * 4
    kernel.GetProcessTimes.restype = w.BOOL
    kernel.CloseHandle.argtypes = [w.HANDLE]
    kernel.CloseHandle.restype = w.BOOL

    query_limited_information = 0x1000
    with subprocess.Popen(command, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as child:
        handle = kernel.OpenProcess(query_limited_information, False, child.pid)
        if not handle:
            raise c.WinError(c.get_last_error())
        try:
            stdout, stderr = child.communicate(timeout=30)
            times = [w.FILETIME() for _ in range(4)]
            if not kernel.GetProcessTimes(handle, *(c.byref(value) for value in times)):
                raise c.WinError(c.get_last_error())
        except subprocess.TimeoutExpired:
            child.kill()
            child.communicate()
            raise
        finally:
            kernel.CloseHandle(handle)
        if child.returncode != 0:
            raise subprocess.CalledProcessError(child.returncode, command, stdout, stderr)
    _, _, system, user = (
        ((value.dwHighDateTime << 32) | value.dwLowDateTime) / 10_000_000 for value in times
    )
    return stdout, stderr, user, system


def measure(command):
    start = time.perf_counter()
    if os.name == "nt":
        stdout, stderr, user, system = windows_measure(command)
    else:
        import resource

        before = resource.getrusage(resource.RUSAGE_CHILDREN)
        result = subprocess.run(command, capture_output=True, check=True, timeout=30)
        after = resource.getrusage(resource.RUSAGE_CHILDREN)
        stdout, stderr = result.stdout, result.stderr
        user = after.ru_utime - before.ru_utime
        system = after.ru_stime - before.ru_stime
    return stdout, stderr, time.perf_counter() - start, user, system


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    suffix = ".exe" if os.name == "nt" else ""
    parser.add_argument("--klassic", default=os.getenv("KLASSIC", f"target/release/klassic{suffix}"))
    parser.add_argument("rounds", type=int, default=80_000_000, nargs="?")
    args = parser.parse_args()
    if not 8 <= args.rounds <= 999_999_999:
        parser.error("rounds must be between 8 and 999999999")

    with tempfile.TemporaryDirectory() as directory:
        source = Path(directory, "run.kl")
        program = Path(directory, f"run{suffix}")
        source.write_text(workload(args.rounds), encoding="ascii")
        subprocess.run(
            [args.klassic, "--gc-log-format=json", "build", source, "-o", program],
            check=True,
        )
        for count in (1, 2, 8):
            each = args.rounds // count
            blocks, rest = divmod(each, 97)
            expected = count * (blocks * 4753 + rest * (rest + 1) // 2)
            for attempt in range(ATTEMPTS):
                stdout, stderr, wall, user, system = measure([program, *(["worker"] * count)])
                if int(stdout) != expected:
                    raise SystemExit(f"{count} mutators: expected {expected}, got {stdout!r}")
                stats = json.loads(stderr.splitlines()[0])
                if any(stats[name] for name in ("collections", "old_only_collections", "mark_cycles")):
                    raise SystemExit(f"{count} mutators: unexpected GC work: {stats}")
                print(f"{count} mutators, {each * count} iterations: "
                      f"wall={wall:.3f}s user={user:.3f}s sys={system:.3f}s", flush=True)
                # Windows workers spin briefly at startup before sleeping.
                # The longer Windows workload must clear that fixed overhead.
                minimum_excess = 0.25 if os.name == "nt" else 0
                if count == 1 or user > wall * 1.10 and user - wall > minimum_excess:
                    break
                if os.getenv("KLASSIC_REQUIRE_PARALLEL") != "1":
                    break
                if attempt == ATTEMPTS - 1:
                    raise SystemExit(f"No parallel execution measured with {count} mutators")
                time.sleep(2)


if __name__ == "__main__":
    main()
