"""Compile each applicable language example as an imported module in three fresh processes."""
import argparse
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import shutil
import subprocess
import tempfile

PROGRAMS = Path(__file__).resolve().parents[1] / "tests/native-programs"


def verify(compiler, source, target):
    with tempfile.TemporaryDirectory() as directory:
        root = Path(directory)
        source_file = root / "corpus.kl"
        source_file.write_bytes(b"module corpus\n" + source.read_bytes() +
                                b"\nexport def smoke(): Int = 9\n")
        (root / "main.kl").write_text("import corpus\nprintln(smoke())\n", encoding="utf8")
        assets = root / "embedded"
        shutil.copytree(PROGRAMS / "embedded", assets)

        options = [] if target == "native" else ["--target", target]

        def build(*args):
            p = subprocess.run([compiler, "build", *options, "--no-cache", "--jobs", "1",
                                "--explain-rebuild", *args],
                               cwd=root, capture_output=True, timeout=360)
            log = p.stderr.decode("utf8", "replace")
            if p.returncode:
                raise AssertionError(f"{source.name} {args}\n{log[-1200:]}")
            return log

        app = ["main.kl", "-o", "program.exe"]
        build(*app)
        output = root / "program.exe"
        expected = output.read_bytes()
        output.unlink()
        build("--emit-module", source_file.name)
        source_file.unlink()
        shutil.rmtree(assets)
        log = build(*app)
        if "check function __mod_corpus__" in log:
            raise AssertionError(f"{source.name} rechecked a binary definition")
        if output.read_bytes() != expected:
            raise AssertionError(f"{source.name} produced different executable bytes")
        generated = [line.removeprefix("plan native compile ")
                     for line in log.splitlines() if line.startswith("plan native compile ")]
        imported = [line for line in generated if line.startswith("binary ")]
        if target != "native":
            # Include methods, generated record copies and initializers.
            imported = [line for line in log.splitlines()
                        if line.startswith("plan Wasm ") and
                        ("__mod_corpus__" in line or "__in_corpus_" in line)]
        if imported:
            raise AssertionError(
                f"{source.name} planned to compile imported functions: {imported[:5]}"
            )
        backend = "native" if target == "native" else "Wasm"
        return (log.count(f"reuse {backend} object "), imported,
                sum(line.startswith("source ") for line in generated),
                sum(line.startswith("runtime ") for line in generated))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--target", default="native",
                        choices=("native", "wasm32-wasip1", "wasm32-unknown-unknown"))
    parser.add_argument("--jobs", type=int, default=3)
    parser.add_argument("--trace-summary", action="store_true",
                        help="show compilation by input origin for each binary client")
    parser.add_argument("--representative", action="store_true",
                        help="link portable examples of captures, records and generic evidence")
    args = parser.parse_args()
    compiler = args.compiler.resolve(strict=True)
    sources = sorted(PROGRAMS.glob("*.kl"))
    if args.target != "native":
        from test_wasm import LANGUAGE
        sources = [PROGRAMS / f"{name}.kl" for name in LANGUAGE]
    if args.representative:
        selected = [PROGRAMS / f"{name}.kl" for name in
                    ("closures_with_state", "arrays_in_generic_records", "generic_evidence")]
        if not set(selected) <= set(sources):
            raise AssertionError("missing portable module example")
        sources = selected
    if not sources:
        raise AssertionError("missing native programs")
    with ThreadPoolExecutor(args.jobs) as pool:
        checks = [pool.submit(verify, compiler, source, args.target) for source in sources]
        errors = []
        for index, check in enumerate(checks, 1):
            error = check.exception()
            if error is not None:
                errors.append(str(error))
                print(f"{sources[index - 1].name} failed", flush=True)
            elif args.trace_summary:
                reused, imported, written, runtime = check.result()
                print(f"{sources[index - 1].name} reused={reused} binary={len(imported)} "
                      f"source={written} runtime={runtime}", flush=True)
                for symbol in sorted(set(imported)):
                    print(f"  {sources[index - 1].name} {symbol}", flush=True)
            if index % 20 == 0 or index == len(checks):
                print(f"{index}/{len(checks)} checked, {len(errors)} failed", flush=True)
    if errors:
        raise SystemExit("\n".join(errors))
    print(f"Matched {len(sources)} source and binary module builds for {args.target}")


if __name__ == "__main__":
    main()
