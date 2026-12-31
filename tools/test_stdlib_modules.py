"""Publish every bundled library independently and link source-free applications."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]


def inventory():
    text = (ROOT / "crates/klassic-runtime/src/stdlib_bundle.rs").read_text(encoding="utf8")
    table = text.split("pub const STDLIB_MODULES:")[1].split("];")[0]
    names = re.findall(r'path:\s*"(std\.[^"]+)"', table)
    if not names or len(names) != table.count("EmbeddedModule {") or len(set(names)) != len(names):
        raise AssertionError("incomplete or duplicate standard module inventory")
    return sorted(names)


def verify(compiler, target, jobs):
    browser = target in ("web", "wasm32-unknown-unknown")
    unavailable = {} if browser else {"std.browser": "requires a browser target"}
    if target == "wasm32-wasip1":
        unavailable["std.gui"] = "requires a browser or native window system"
    with tempfile.TemporaryDirectory() as td:
        project = Path(td)
        libs = project / "binary"

        def build(*args, error=None, cache=None):
            flags = ["--no-cache"] if cache is None else []
            env = None if cache is None else dict(os.environ, KLASSIC_CACHE=str(cache))
            p = subprocess.run([compiler, "build", "--target", target, *flags,
                                "--explain-rebuild", "--jobs", "1", *args],
                               cwd=project, env=env, capture_output=True, timeout=360)
            log = p.stderr.decode("utf8", "replace")
            if (error and (not p.returncode or error not in log)) or (not error and p.returncode):
                raise AssertionError(f"{target} {args}\n{log[-1500:]}")
            return log

        def publish(name):
            path = libs.joinpath(*name.split(".")).with_suffix(".klo")
            path.parent.mkdir(parents=True, exist_ok=True)
            log = build("--emit-module", name, "-o", path, error=unavailable.get(name))
            if name in unavailable:
                assert not path.exists()
                return 0
            missing = [line for line in log.splitlines() if line.startswith("compile native body ")]
            if missing:
                raise AssertionError(f"{target} {name} could not publish code: {missing[:5]}")
            # Publication checks the bijection between declarations and
            # checked definitions. The disposable function cache cannot
            # establish whether the binary is usable.
            size = path.stat().st_size
            assert size > 0
            return size

        with ThreadPoolExecutor(max_workers=jobs) as pool:
            sizes = list(pool.map(publish, inventory()))

        def verify_import(name):
            # Always load the complete graph in a fresh process. Put each
            # root in its own directory so web sidecars cannot collide.
            if name in unavailable:
                return
            folder = project / name
            folder.mkdir()
            entry = folder / "main.kl"
            entry.write_text(f"import {name}\n()\n", encoding="utf8")
            output = folder / "program.wasm"
            log = build("--module-dir", libs, entry, "-o", output)
            if f"load module {name}\n" not in log.replace("\r\n", "\n"):
                raise AssertionError(f"{target} failed to import {name}")
            rechecked = [line for line in log.splitlines() if line.startswith("check function __mod_std_")]
            if rechecked:
                raise AssertionError(f"{target} {name} rechecked binary functions: {rechecked[:10]}")
            assert output.stat().st_size > 0

        with ThreadPoolExecutor(max_workers=jobs) as pool:
            list(pool.map(verify_import, inventory()))

        def verify_relink(entry, artifact, clean, symbol):
            # Prove that the client can link individual objects even when
            # its runtime and hidden arguments differ from the publisher's.
            cache = project / (entry + ".cache")
            args = ["--module-dir", libs, entry, "-o", artifact.name]
            artifact.unlink()
            build(*args, cache=cache)
            assert artifact.read_bytes() == clean
            artifact.unlink()
            # Cache::keep can decline a large entry (its key includes all
            # imported libraries). Remove every stored image and require an
            # explicit image miss even when the cache declined to store it.
            for path in cache.rglob("*"):
                if path.is_file() and path.stat().st_size >= len(clean):
                    with path.open("rb") as stream:
                        stream.seek(-len(clean), os.SEEK_END)
                        cached = stream.read() == clean
                    if cached:
                        path.unlink()
            log = build(*args, cache=cache)
            backend = "Wasm" if browser or target == "wasm32-wasip1" else "native"
            if "whole-program cache miss" not in log or f"reuse {backend} object {symbol}" not in log:
                raise AssertionError(f"{target} {entry} did not relink {symbol} objects")
            repeated = [line for line in log.splitlines()
                        if line.startswith(("plan native compile binary ", "check function __mod_std_"))
                        or (line.startswith("plan Wasm ") and "__mod_std_" in line)]
            if repeated:
                raise AssertionError(f"{target} {entry} repeated library work: {repeated[:5]}")
            if artifact.read_bytes() != clean:
                raise AssertionError(f"{target} {entry} differs after relinking")

        def client(entry, required, *, expect_gui_code=False):
            args = [entry, "-o", "app.wasm"]
            build(*args)
            artifact = project / "app.wasm"
            clean = artifact.read_bytes()
            artifact.unlink()
            log = build("--module-dir", libs, *args)
            for name in required:
                if f"load module {name}\n" not in log.replace("\r\n", "\n"):
                    raise AssertionError(f"{target} did not use {name}")
            if expect_gui_code and "check function __mod_std_gui__" in log:
                raise AssertionError(f"{target} {entry} rechecked a precompiled GUI function")
            if expect_gui_code and "reuse native object __mod_std_gui__" not in log:
                raise AssertionError(f"{target} {entry} recompiled every GUI function")
            if clean != artifact.read_bytes():
                raise AssertionError(f"{target} {entry} differs after library substitution")
            if "std.gui" in required:
                verify_relink(entry, artifact, clean, "__mod_std_gui__")
            elif "std.bytes" in required:
                verify_relink(entry, artifact, clean, "__mod_std_bytes__")

        (project / "test.kl").write_text(
            'import std.bytes\nimport std.math\nprintln(bytesOf("Klassic").toList())\n'
            'println(sign(43))\n', encoding="utf8")
        client("test.kl", ["std.bytes", "std.math"])
        (project / "lists.kl").write_text(
            'import std.list\nprintln([1,2].sumBy((x) => x + 1))\n'
            'println([1.5,2.5].sumBy((x) => x * 2.0))\n', encoding="utf8")
        client("lists.kl", ["std.list"])
        (project / "document.kl").write_text(
            'import std.json\nval parsed = parse("[1.25,true]")\n'
            'println(parsed match { case Ok(j) => stringify(j) case Err(msg) => msg })\n',
            encoding="utf8")
        client("document.kl", ["std.json", "std.result"])
        if "std.gui" not in unavailable:
            widgets = ROOT / "examples/everywhere/widgets.kl"
            (project / "widgets.kl").write_bytes(widgets.read_bytes())
            client("widgets.kl", ["std.gui"], expect_gui_code=not browser)
            if not browser:
                threaded = widgets.read_text(encoding="utf8").replace(
                    "val win =", "thread(() => println(12))\nval win =")
                assert "thread(" in threaded
                (project / "threaded.kl").write_text(threaded, encoding="utf8")
                client("threaded.kl", ["std.gui"], expect_gui_code=True)
        print(json.dumps(dict(target=target, published=sum(bool(size) for size in sizes),
                              rejected=sorted(unavailable), bytes=sum(sizes))), flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("targets", nargs="+")
    parser.add_argument("--jobs", type=int, choices=range(1, 65), default=min(4, os.cpu_count() or 1))
    options = parser.parse_args()
    for target in options.targets:
        verify(options.compiler.resolve(), target, options.jobs)
