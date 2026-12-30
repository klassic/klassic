"""Run the same Klassic sources on the native, WASI and core engines."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parent.parent
# These existing fixtures require a writable host directory or threads.
# New cross-execution fixtures are included by default.
HOST_REQUIREMENTS = {
    "04-file-roundtrip.kl": "filesystem",
    "05-dir-ops.kl": "filesystem",
    "12-file-io-lines.kl": "filesystem",
    "13-time-and-stderr.kl": "threads",
    "27-numeric-strings.kl": "filesystem",
    "29-string-methods.kl": "filesystem",
    "36-stdlib-system-modules.kl": "filesystem",
    "53-directories.kl": "filesystem",
}
# Include new golden programs by default. The excluded files exercise a
# specific host capability or a separately scheduled mutator.
HOST_PROGRAMS = {
    "filesystem": {
        "archives", "bmp", "bytes", "directory_trees", "files", "image", "log",
        "names_in_unicode", "recover", "system", "watched_files", "zone_names",
    },
    "threads": {
        "caches", "captured_names", "computing_loops_threads", "concurrent",
        "many_variables", "parallel", "recover_threads", "redefined_names",
        "stack_overflow_threads", "thread_captures", "thread_mutables", "trace",
        "worker_threads",
    },
    "sockets": {"dns", "http", "http2", "net", "remote_calls", "tls", "udp", "web"},
    "terminal": {"terminal_output"},
}
LANGUAGE = sorted(
    {path.stem for path in (ROOT / "tests/native-programs").glob("*.kl")}
    - set().union(*HOST_PROGRAMS.values())
)

CASES = [
    path.relative_to(ROOT).as_posix()
    for path in sorted((ROOT / "tests/cross-exec").glob("*.kl"))
    if path.name not in HOST_REQUIREMENTS
] + [
    "tests/wasm/numbers.kl",
    "tests/wasm/channel.kl",
    "tests/wasm/resources.kl",
    *[f"tests/native-programs/{name}.kl" for name in LANGUAGE],
    "examples/everywhere/cli.kl",
    "tests/wasm/gc.kl",
]


def run(*command):
    result = subprocess.run(command, cwd=ROOT, check=True, timeout=90, stdout=subprocess.PIPE)
    return result.stdout.replace(b"\r\n", b"\n")


def compare(compiler, source, directory):
    print(source, flush=True)
    args = ["進捗 🚲", "8", "0", "3", "8", "bad"] if source == "examples/everywhere/cli.kl" else []
    expected = run(compiler, source, *args)
    if args:
        assert expected == "進捗 🚲\n0/8 = 0%\n3/8 = 37%\n8/8 = 100%\nInvalid count: bad\n".encode(), expected
    golden = Path(ROOT, source).with_suffix(".out")
    if golden.exists():
        assert expected == golden.read_bytes().replace(b"\r\n", b"\n"), source
    for target, runner in [
        ("wasm32-wasip1", "tools/run_wasi.mjs"),
        ("wasm32-unknown-unknown", "tools/run_core.mjs"),
    ]:
        output = directory / "program.wasm"
        run(compiler, "build", "--target", target, source, "-o", output)
        options = ["--check-gc"] if source == "tests/wasm/gc.kl" and runner.endswith("core.mjs") else []
        actual = run("node", "--no-warnings", runner, output, *options, *args)
        if actual != expected:
            raise AssertionError((source, target, expected[:500], actual[:500]))


def check_diagnostics(compiler, directory):
    """Report host requirements at the user call/import, even on cache hits."""
    source = directory / "unavailable.kl"
    output = directory / "rejected.wasm"

    def compile_for(target):
        return subprocess.run(
            [compiler, "build", "--target", target, source.name, "-o", output.name],
            cwd=directory, timeout=30, capture_output=True, text=True,
        )

    for target, program, message in [
        ("web", "def delay(): Unit = sleep(1)\ndelay()", "blocking sleep"),
        ("wasm32-wasip1", "import std.browser", "std.browser requires"),
        ("wasm32-wasip1", "import std.gui", "std.gui requires"),
        ("wasm32-wasip1", "thread(() => {println(1)})", "call to 'thread'"),
        ("wasm32-unknown-unknown", 'FileOutput#writeLines("host.txt", ["a"])',
         "call to 'FileOutput#writeLines'"),
    ]:
        source.write_text("// host requirements\n" + program + "\n", encoding="utf8")
        if target == "web":
            # Populate the same cache with a non-browser Core object first.
            compile_for("wasm32-unknown-unknown").check_returncode()
            output.unlink()
        result = compile_for(target)
        assert result.returncode == 1 and not output.exists(), (target, result)
        assert "unavailable.kl:2:" in result.stderr and message in result.stderr, result.stderr


def check_wasi_sleep(compiler, directory):
    source = directory / "delay.kl"
    source.write_text("sleep(3)\n", encoding="utf8")
    output = directory / "delay.wasm"
    run(compiler, "build", "--target", "wasm32-wasip1", source, "-o", output)
    run("node", "--no-warnings", "tools/test_wasi_sleep.mjs", output)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as temp:
        os.environ["KLASSIC_CACHE"] = str(Path(temp) / "cache")
        check_diagnostics(Path(sys.argv[1]).resolve(), Path(temp))
        check_wasi_sleep(Path(sys.argv[1]).resolve(), Path(temp))
        cases = sys.argv[2:] or CASES
        for case in cases:
            compare(Path(sys.argv[1]).resolve(), case, Path(temp))
        print(f"{len(cases)} programs matched across native, WASI and Core Wasm")
