"""Measure complete Klassic builds in isolated projects, including final output."""
import argparse
import json
import math
import os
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


def measure(compiler, count, trials):
    times = {}
    for trial in range(trials):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generate(root, count)
            output = root / ("prog.exe" if os.name == "nt" else "prog")
            source = root / "part0.kl"
            env = dict(os.environ, KLASSIC_CACHE=str(root / "cache"))
            command = [compiler, "build", "main.kl", "-o", output]
            for mode in ("clean", "warm", "private", "body", "api"):
                if mode not in ("clean", "warm"):
                    source.write_text(module(0, mode), encoding="utf8")
                ms, _ = sample(command, root, env)
                times.setdefault(mode, []).append(ms)
                runner = shutil.copy2(output, root / ("run-" + mode + output.suffix))
                duration, answer = sample([runner], root, env)
                expected = count * 94 + count * (count - 1) // 2 + {"private": 1, "body": 2}.get(mode, 0)
                if int(answer) != expected:
                    raise RuntimeError((mode, expected, answer))
                if mode == "clean":
                    times.setdefault("execute", []).append(duration)
                if mode in ("private", "body"):
                    source.write_text(module(0, ""), encoding="utf8")
                    sample(command, root, env)
    return summarize(times)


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


def compare_images(reference, compiler, count, trials):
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
                elapsed, answer = sample([programs[label]], root, os.environ)
                if int(answer) != count * 94 + count * (count - 1) // 2:
                    raise AssertionError((label, count, answer))
                samples[label].append(elapsed)
        return dict(modules=count, identical=identical, results=summarize(samples))


def verify_api(compiler, count, target):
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
        (root / "part0.kl").write_text(module(0, "api"), encoding="utf8")
        lines = build()
        required = {"parse part0"}
        for i in range(1, count):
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
            if line.startswith(("emit native object", "emit Wasm object", "check function")):
                if "__mod_part" in line and "__mod_part0__" not in line:
                    raise AssertionError(line)
        linked = output.read_bytes()
        build("--no-cache")
        if linked != output.read_bytes():
            raise AssertionError((target, count, "API edit differs from clean output"))
        return dict(target=target, modules=count, unrelated_recompiled=0,
                    verified_reuse_records=len(required) - 1, identical=True)


def summarize(times):
    return {key: {"median_ms": statistics.median(xs),
                  "p95_ms": sorted(xs)[math.ceil(.95 * len(xs)) - 1], "samples_ms": xs}
            for key, xs in times.items()}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--sizes", nargs="+", type=int, default=[10, 100, 1000])
    parser.add_argument("--trials", type=int, default=5)
    parser.add_argument("--app", type=Path, help="benchmark this application instead of synthetic projects")
    parser.add_argument("--compare-images", type=Path, metavar="BASELINE",
                        help="compare entire clean images and alternate running them")
    parser.add_argument("--startup", action="store_true",
                        help="measure the --version command separately, without adjusting any build samples")
    parser.add_argument("--verify-api", action="store_true",
                        help="check unaffected unit reuse and exact output instead of timing")
    args = parser.parse_args()
    if args.compare_images:
        for count in args.sizes:
            print(json.dumps(compare_images(args.compare_images.resolve(), args.compiler.resolve(),
                                            count, args.trials)), flush=True)
        return
    if args.startup:
        samples = [sample([args.compiler.resolve(), "--version"], Path.cwd(), os.environ)[0]
                   for _ in range(args.trials)]
        print(json.dumps(dict(platform=platform.platform(), results=summarize({"startup": samples}))))
        return
    if args.verify_api:
        for count in args.sizes:
            for target in ("native", "wasm32-wasip1", "wasm32-unknown-unknown"):
                print(json.dumps(verify_api(args.compiler.resolve(), count, target)), flush=True)
        return
    if args.app:
        print(json.dumps(dict(platform=platform.platform(), application=args.app.name,
                              results=application(args.compiler.resolve(), args.app, args.trials))))
        return
    for count in args.sizes:
        print(json.dumps(dict(platform=platform.platform(), modules=count,
                              results=measure(args.compiler.resolve(), count, args.trials))), flush=True)


if __name__ == "__main__":
    main()
