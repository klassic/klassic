"""Measure complete Klassic builds in isolated projects, including final output."""
import argparse
import json
import math
import os
import re
from pathlib import Path
import platform
import shutil
import statistics
import subprocess
import tempfile
import time


def module(i, change):
    delta = 2 if change == "private" else 1
    signature = ", extra: Int = 0" if change == "api" else ""
    public = " + 2" if change == "body" else ""
    lines = [f"module part{i}", "def step(n: Int): Int = {", "  mutable x = n"]
    lines += [f"  x += {delta}"] + ["  x += 1"] * 93
    lines += ["  x", "}", f"export def value{i}(n: Int{signature}): Int = step(n){public}"]
    return "\n".join(lines) + "\n"


def generate(root, count):
    for i in range(count):
        (root / f"part{i}.kl").write_text(module(i, ""), encoding="utf8")
    lines = [f"import part{i}" for i in range(count)] + ["mutable total = 0"]
    lines += [f"total += value{i}({i})" for i in range(count)]
    (root / "main.kl").write_text("\n".join(lines + ["println(total)"]), encoding="utf8")


def sample(command, cwd, env):
    start = time.perf_counter_ns()
    result = subprocess.run(command, cwd=cwd, env=env, check=True, stdout=subprocess.PIPE)
    return (time.perf_counter_ns() - start) / 1e6, result.stdout


if os.name == "nt":
    import ctypes

    def query_counter(query):
        ticks = ctypes.c_int64()
        if not query(ctypes.byref(ticks)):
            raise ctypes.WinError()
        return ticks.value

    frequency = query_counter(ctypes.windll.kernel32.QueryPerformanceFrequency)

    def entry_clock():
        return query_counter(ctypes.windll.kernel32.QueryPerformanceCounter)

    entry_label = "driver entry (QPC ticks)"
else:
    frequency = 1_000_000_000
    entry_clock = time.time_ns
    entry_label = "driver entry (unix ns)"


def launch(command, cwd, env):
    """Keep parent pipe/argument preparation out of the Windows launch interval."""
    if os.name != "nt":
        before = entry_clock()
        result = subprocess.run(command, cwd=cwd, env=env, check=True, stderr=subprocess.PIPE)
        return result, before, 0.0

    # CPython's Windows Popen prepares the command and pipes before calling
    # CreateProcess. This benchmark is single-threaded. Restore the hook even
    # when creation fails. Use QPC for both endpoints of the launch interval.
    import _winapi
    original = _winapi.CreateProcess
    before = None

    def create(*args, **kwargs):
        nonlocal before
        before = entry_clock()
        return original(*args, **kwargs)

    _winapi.CreateProcess = create
    try:
        prepare = entry_clock()
        result = subprocess.run(command, cwd=cwd, env=env, check=True, stderr=subprocess.PIPE)
    finally:
        _winapi.CreateProcess = original
    if before is None:
        raise RuntimeError("unable to observe CreateProcess in this Python build")
    return result, before, (before - prepare) * 1000 / frequency


def timed_build(command, cwd, env, mode, times, session, phases):
    start = time.perf_counter_ns()
    if session is not None:
        if not session:
            session.append(subprocess.Popen(command + ["--session"], cwd=cwd, env=env,
                                            stdin=subprocess.PIPE, stdout=subprocess.PIPE))
        process = session[0]
        process.stdin.write(b"build\n")
        process.stdin.flush()
        if process.stdout.readline().strip() != b"ok":
            raise RuntimeError(f"session build failed in {mode}")
        elapsed = (time.perf_counter_ns() - start) / 1e6
    elif phases:
        # Read the same clock as the child immediately before launch.
        # Use monotonic timers for the full elapsed and driver intervals.
        result, before, preparation = launch(command + ["--timings"], cwd, env)
        elapsed = (time.perf_counter_ns() - start) / 1e6
        log = result.stderr.decode("utf8", "replace")

        def read(label):
            match = re.search("^" + re.escape(label) + r": ([0-9.]+)", log, re.MULTILINE)
            if not match:
                raise RuntimeError(log)
            return match.group(1)

        # Keep these inside the measured invocation. Older reference
        # compilers do not necessarily split the driver into these phases.
        for label, phase in [("module discovery", "discovery"),
                             ("compile, link and cache", "compile_link_cache"),
                             ("check and publish output", "publish")]:
            match = re.search("^" + re.escape(label) + r"(?: \(\d+\))?: ([0-9.]+)",
                              log, re.MULTILINE)
            if match:
                times.setdefault(mode + "_" + phase, []).append(float(match.group(1)))

        pre_main = (int(read(entry_label)) - before) * 1000 / frequency
        driver = float(read("driver through publication"))
        after = elapsed - preparation - pre_main - driver
        if min(pre_main, after) < -0.1:
            raise ValueError(f"inconsistent clocks in {mode}: {pre_main=}, {driver=}, {elapsed=}")
        for phase, value in [("before_main", pre_main), ("driver", driver),
                             ("preparation", preparation),
                             ("publication_without_launch", preparation + driver),
                             ("build", float(read("build including output"))),
                             ("driver_to_exit", elapsed - pre_main),
                             ("after_publish", after), ("through_publish", preparation + pre_main + driver)]:
            times.setdefault(mode + "_" + phase, []).append(value)
    else:
        elapsed, _ = sample(command, cwd, env)
    times.setdefault(mode, []).append(elapsed)


def measure(compiler, count, trials, use_session=False, phases=False):
    times = {}
    for trial in range(trials):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generate(root, count)
            output = root / ("prog.exe" if os.name == "nt" else "prog")
            source = root / "part0.kl"
            env = dict(os.environ, KLASSIC_CACHE=str(root / "cache"))
            command = [compiler, "build", "main.kl", "-o", output]
            session = [] if use_session else None
            try:
                trial_steps(command, root, env, source, times, output, count, session, phases)
            finally:
                if session:
                    session[0].communicate(timeout=30)
                    if session[0].returncode:
                        raise RuntimeError("build session failed")
    return summarize(times)


def trial_steps(command, root, env, source, times, output, count, session, phases):
    for mode in ("clean", "warm", "private", "body", "api"):
        if mode not in ("clean", "warm"):
            source.write_text(module(0, mode), encoding="utf8")
        timed_build(command, root, env, mode, times, session, phases)
        runner = shutil.copy2(output, root / ("run-" + mode + output.suffix))
        duration, answer = sample([runner], root, env)
        expected = count * 94 + count * (count - 1) // 2 + {"private": 1, "body": 2}.get(mode, 0)
        if int(answer) != expected:
            raise RuntimeError((mode, expected, answer))
        if mode == "clean":
            times.setdefault("execute", []).append(duration)
        if mode in ("private", "body"):
            source.write_text(module(0, ""), encoding="utf8")
            timed_build(command, root, env, "restore", {}, session, phases)


def application(compiler, path, trials):
    times = {}
    for _ in range(trials):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            output = root / ("app.exe" if os.name == "nt" else "app")
            env = dict(os.environ, KLASSIC_CACHE=str(root / "cache"))
            command = [compiler, "build", path.resolve(), "-o", output]
            for mode in ("clean", "warm"):
                ms, _ = sample(command, path.resolve().parent, env)
                times.setdefault(mode, []).append(ms)
                if mode == "clean":
                    reference = output.read_bytes()
                elif reference != output.read_bytes():
                    raise RuntimeError("warm build differs from clean build")
    return summarize(times)


def compare_builds(reference, compiler, count, trials):
    """Alternate cold builds using the same input path and independent empty caches."""
    compilers = {"baseline": reference, "current": compiler}
    samples = {label: [] for label in compilers}
    identical = True
    for trial in range(trials):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generate(root, count)
            first = None
            output = root / ("app.exe" if os.name == "nt" else "app")
            for label in (reversed(compilers) if trial % 2 else compilers):
                env = dict(os.environ, KLASSIC_CACHE=str(root / (label + "-cache")))
                elapsed, _ = sample([compilers[label], "build", "main.kl", "-o", output], root, env)
                samples[label].append(elapsed)
                # Verify the published file outside the timed interval.
                _, answer = sample([output], root, os.environ)
                if int(answer) != count * 94 + count * (count - 1) // 2:
                    raise AssertionError((label, count, answer))
                image = output.read_bytes()
                if first is not None:
                    identical &= first == image
                first = image
                output.unlink()
    return dict(platform=platform.platform(), modules=count, trials=trials, mode="clean",
                identical=identical, results=summarize(samples))


def compare_images(reference, compiler, count, trials, fresh=False):
    """Control the input path and alternate execution order across trials."""
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        generate(root, count)
        programs = {}
        for label, binary in (("baseline", reference), ("current", compiler)):
            output = root / (label + (".exe" if os.name == "nt" else ""))
            env = dict(os.environ, KLASSIC_CACHE=str(root / (label + "-cache")))
            sample([binary, "build", "main.kl", "-o", output], root, env)
            programs[label] = output
        identical = programs["baseline"].read_bytes() == programs["current"].read_bytes()
        samples = {key: [] for key in programs}
        for trial in range(trials):
            labels = list(programs)
            if trial % 2:
                labels.reverse()
            for label in labels:
                program = programs[label]
                if fresh:
                    program = shutil.copy2(program, root / f"run-{trial}-{label}{program.suffix}")
                elapsed, answer = sample([program], root, os.environ)
                if int(answer) != count * 94 + count * (count - 1) // 2:
                    raise AssertionError((label, count, answer))
                samples[label].append(elapsed)
        return dict(modules=count, identical=identical, fresh_copies=fresh, results=summarize(samples))


def verify_api(compiler, count, target, edit):
    """Audit changes in a fresh graph separately from the timed runs."""
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        generate(root, count)
        env = dict(os.environ, KLASSIC_CACHE=str(root / "cache"))
        output = root / ("app.exe" if os.name == "nt" else "app")
        command = [compiler, "build", "--explain-rebuild", "main.kl", "-o", output]
        if target != "native":
            command += ["--target", target]

        def build(*options):
            result = subprocess.run(command + list(options), cwd=root, env=env,
                                    check=True, capture_output=True, text=True)
            return set(result.stderr.splitlines())

        build()
        change = {"signature": "api", "layout": "", "signature+layout": "api"}.get(edit, edit)
        edited = module(0, change)
        if edit.endswith("layout"):
            edited += "export enum Added { case First; case Second(value: Int) }\n"
        (root / "part0.kl").write_text(edited, encoding="utf8")
        lines = build()
        patch = target == "native" and any("reuse linked layout" in line for line in lines)
        if patch and edit not in ("private", "body"):
            raise AssertionError((edit, "unexpected reuse of a changed interface"))
        required = set() if patch else {"parse part0"}
        for i in range(1, count) if not patch else ():
            prefix = f"__mod_part{i}__"
            required.add(f"reuse syntax part{i}")
            for name in ("step", f"value{i}"):
                required.add(f"reuse checked function {prefix}{name}")
                if target != "native":
                    required.add(f"reuse Wasm object {prefix}{name}")
                elif name == "step":
                    # The native optimizer inlines the exported forwarding call.
                    required.add(f"reuse native object {prefix}{name}")
        missing = required - lines
        if missing:
            raise AssertionError((target, count, sorted(missing)[:5]))
        for line in lines:
            if line.startswith(("plan native compile", "plan Wasm compile", "plan Wasm initializer", "emit native object", "compile native body", "emit Wasm object", "check function")):
                if "__mod_part" in line and "__mod_part0__" not in line:
                    raise AssertionError(line)
        linked = output.read_bytes()
        if not any("whole-program cache hit" in line for line in build()):
            raise AssertionError((target, count, edit, "repeated edit recompiled"))
        build("--no-cache")
        if linked != output.read_bytes():
            raise AssertionError((target, count, "API edit differs from clean output"))
        return dict(target=target, modules=count, edit=edit, reused_link=patch,
                    unrelated_recompiled=0,
                    verified_reuse_records=len(required - {"parse part0"}), identical=True)


def summarize(times):
    return {key: {"median_ms": statistics.median(xs),
                  "p95_ms": sorted(xs)[math.ceil(.95 * len(xs)) - 1], "samples_ms": xs}
            for key, xs in times.items()}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--sizes", nargs="+", type=int, default=[10, 100, 1000])
    parser.add_argument("--trials", type=int, default=5)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--session", action="store_true",
                      help="start a build session per project, including launch in the first build")
    mode.add_argument("--phases", action="store_true",
                      help="time new processes, measuring main entry and output publication separately")
    parser.add_argument("--app", type=Path, help="benchmark this application instead of synthetic projects")
    compare = parser.add_mutually_exclusive_group()
    compare.add_argument("--compare-builds", type=Path, metavar="BASELINE",
                         help="alternate clean builds of the same project with independent empty caches")
    compare.add_argument("--compare-images", type=Path, metavar="BASELINE",
                        help="compare entire clean images and alternate running them")
    parser.add_argument("--fresh-images", action="store_true",
                        help="run a new copy on every paired trial, as in the build benchmark")
    parser.add_argument("--startup", action="store_true",
                        help="measure the --version command separately, without adjusting any build samples")
    parser.add_argument("--verify-bodies", action="store_true",
                        help="check private implementation and public body edits")
    parser.add_argument("--verify-layout", action="store_true",
                        help="also add an exported enum and check independent objects")
    parser.add_argument("--verify-api", action="store_true",
                        help="check unaffected unit reuse and exact output instead of timing")
    args = parser.parse_args()
    if args.fresh_images and not args.compare_images:
        parser.error("--fresh-images requires --compare-images")
    if args.compare_builds:
        for count in args.sizes:
            print(json.dumps(compare_builds(args.compare_builds.resolve(), args.compiler.resolve(),
                                            count, args.trials)), flush=True)
        return
    if args.compare_images:
        for count in args.sizes:
            print(json.dumps(compare_images(args.compare_images.resolve(), args.compiler.resolve(),
                                            count, args.trials, args.fresh_images)), flush=True)
        return
    if args.startup:
        samples = [sample([args.compiler.resolve(), "--version"], Path.cwd(), os.environ)[0]
                   for _ in range(args.trials)]
        print(json.dumps(dict(platform=platform.platform(), results=summarize({"startup": samples}))))
        return
    edits = []
    if args.verify_api:
        edits.append("signature")
    if args.verify_layout:
        edits.extend(["layout", "signature+layout"])
    if args.verify_bodies:
        edits.extend(["private", "body"])
    if edits:
        for count in args.sizes:
            for target in ("native", "wasm32-wasip1", "wasm32-unknown-unknown"):
                for edit in edits:
                    print(json.dumps(verify_api(args.compiler.resolve(), count, target, edit)),
                          flush=True)
        return
    if args.app:
        print(json.dumps(dict(platform=platform.platform(), application=args.app.name,
                              results=application(args.compiler.resolve(), args.app, args.trials))))
        return
    for count in args.sizes:
        print(json.dumps(dict(platform=platform.platform(), modules=count,
                              mode="session" if args.session else "phases" if args.phases else "process",
                              results=measure(args.compiler.resolve(), count, args.trials,
                                              args.session, args.phases))), flush=True)


if __name__ == "__main__":
    main()
