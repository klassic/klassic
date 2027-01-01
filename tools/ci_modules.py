"""Select the source-free link and incremental build checks for one CI scope."""
from pathlib import Path
import subprocess
import sys

from ci_verification import validate_suite

NATIVE = "linux-x86_64"
WASI = "wasm32-wasip1"
CORE = "wasm32-unknown-unknown"
DESKTOP = [NATIVE, "aarch64-unknown-linux-gnu", "aarch64-apple-darwin", "x86_64-pc-windows-msvc"]
STDLIB = [*DESKTOP, CORE, WASI, "web"]
GUI = [*DESKTOP, CORE, "web"]


def checks(suite):
    areas = validate_suite(suite).split("-")
    full = suite == "full"
    link = full or "link" in areas
    wasm = link or "wasm" in areas
    for target in ["native", WASI, CORE]:
        exhaustive = link if target == "native" else wasm
        args = [] if exhaustive else ["--representative"]
        yield "test_module_programs.py", ["--target", target, *args]
    yield "test_stdlib_modules.py", STDLIB if wasm or "stdlib" in areas else [NATIVE, WASI, "web"]
    yield "test_gui_incremental.py", GUI if wasm or "gui" in areas else [NATIVE, "web"]
    sizes = ["100", "1000"] if link else ["10"]
    yield "benchmark_modules.py", ["--verify-api", "--verify-layout", "--verify-bodies", "--sizes", *sizes]
    yield "benchmark_modules.py", ["--sizes", "10", "--trials", "1"]


if __name__ == "__main__":
    compiler, scope = sys.argv[1:]
    for script, args in checks(scope):
        print("::group::", script, *args, flush=True)
        subprocess.run([sys.executable, Path(__file__).with_name(script), compiler, *args], check=True)
        print("::endgroup::", flush=True)
