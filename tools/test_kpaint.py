"""Render a KPaint document with the actual project modules on three hosts."""
import argparse
import ast
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import zlib

ROOT = Path(__file__).resolve().parents[1]
RENDER = """import composite
import std.hash.{crc32}

val base = emptyImage(64, 48)
val top = emptyImage(64, 48)
mutable i = 0
while(i < 64 * 48) {
  val offset = i * 4
  base.pixels[offset] = uint8(i % 256)
  base.pixels[offset + 3] = 255B
  top.pixels[offset + 2] = uint8((i / 64) * 5)
  top.pixels[offset + 3] = uint8((i % 64) * 4)
  i += 1
}
val translated = warpImage(top, 64, 48, shiftBy(3.5, -1.25))
val doc = insertLayer(fromBitmap(base), rasterLayer("overlay", translated))
val out = compositeImage(doc)
println(crc32(out.pixels))
i = 0
while(i < 48) {
  println(out.pixels.slice(i * 256, (i + 1) * 256).toList())
  i += 1
}
"""


def render(compiler, source, temp):
    folder = temp / "src"
    shutil.copytree(source, folder, ignore=shutil.ignore_patterns(".git", "build", "target"))
    entry = folder / "render_portability.kl"
    entry.write_text(RENDER, encoding="utf8")
    env = dict(os.environ, KLASSIC_CACHE=str(temp / "cache"))

    def run(*args, cwd=folder):
        return subprocess.run(args, cwd=cwd, env=env, check=True, stdout=subprocess.PIPE,
                              timeout=180).stdout.splitlines()

    expected = run(compiler, entry)
    pixels = b"".join(bytes(ast.literal_eval(row.decode("ascii"))) for row in expected[1:])
    if len(pixels) != 64 * 48 * 4 or zlib.crc32(pixels) != int(expected[0]):
        raise AssertionError("unexpected image dimensions or CRC")
    for target, host in [("wasm32-wasip1", "run_wasi.mjs"),
                         ("wasm32-unknown-unknown", "run_core.mjs")]:
        output = temp / "render.wasm"
        run(compiler, "build", "--target", target, entry, "-o", output)
        actual = run("node", "--no-warnings", ROOT / "tools" / host, output)
        if actual != expected:
            raise AssertionError(f"{target} pixels differ from native")
    # Compile each library in its own process, remove its source before
    # compiling its client, then link from a directory containing no other
    # project sources. Check code and pixels independently on each host.
    for target, host in [(None, None), ("wasm32-wasip1", "run_wasi.mjs"),
                         ("wasm32-unknown-unknown", "run_core.mjs")]:
        project = temp / (target or "native")
        project.mkdir()
        sources = ["paintbase.kl", "kvpath.kl", "composite.kl"]
        for name in [*sources, entry.name]:
            shutil.copyfile(folder / name, project / name)
        build = [compiler, "build", "--no-cache"]
        if target:
            build.extend(["--target", target])
        app = project / ("render.wasm" if target else "render.exe")
        args = [*build, project / entry.name, "-o", app]
        run(*args, cwd=project)
        clean = app.read_bytes()
        app.unlink()
        for name in sources:
            module = project / name
            run(*build, "--emit-module", module, cwd=project)
            module.unlink()
        run(*args, cwd=project)
        if clean != app.read_bytes():
            raise AssertionError(f"{target} binary dependency link differs from clean build")
        actual = run("node", "--no-warnings", ROOT / "tools" / host, app) if host else run(app)
        if actual != expected:
            raise AssertionError(f"{target} precompiled pixels differ from native")
    print(json.dumps(dict(width=64, height=48, bytes=len(pixels), crc32=zlib.crc32(pixels),
                          native_wasi_core_equal=True, compiled_modules_equal=True)))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("source", type=Path, help="KPaint src/ with explicit exports")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as directory:
        render(args.compiler.resolve(), args.source.resolve(), Path(directory))
