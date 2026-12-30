"""Check unrelated edits against a multi-module GUI application."""
import argparse
from collections import Counter
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]


def verify(compiler, target, paint=None):
    with tempfile.TemporaryDirectory() as tmp:
        project = Path(tmp)
        app = project / "app.wasm"
        if paint:
            from test_kpaint import RENDER
            modules = ("paintbase", "kvpath", "composite")
            for name in modules:
                shutil.copyfile(paint / f"{name}.kl", project / f"{name}.kl")
            source, title = RENDER, '"overlay"'
        else:
            modules = ("std_gui",)
            source = (ROOT / "examples/everywhere/widgets.kl").read_text(encoding="utf8")
            title = '"Notes"'
        if title not in source:
            raise AssertionError("example no longer has a literal caption")
        (project / "main.kl").write_text(
            "import labels\n" + source.replace(title, "notesCaption(3)"), encoding="utf8")

        def build(*options):
            result = subprocess.run(
                [compiler, "build", "--target", target, "--explain-rebuild",
                 *options, "main.kl", "-o", app],
                cwd=project, env=dict(os.environ, KLASSIC_CACHE=str(project / "cache")),
                capture_output=True, timeout=360)
            log = result.stderr.decode("utf8", "replace").splitlines()
            if result.returncode:
                raise AssertionError((target, log[-12:]))
            return log, app.read_bytes()

        for edit, body, extra in [
            ("initial", '"Note"', ""),
            ("private", f'if(n == 1) "Note" else {title}', ""),
            ("signature", title, ", plural: Boolean = false"),
        ]:
            (project / "labels.kl").write_text(
                f"module labels\ndef frameCaption(n: Int): String = {body}\n"
                f"export def notesCaption(n: Int{extra}): String = frameCaption(n)\n",
                encoding="utf8")
            log, image = build()
            if edit == "initial":
                continue
            app.unlink()
            if image != build("--no-cache")[1]:
                raise AssertionError(f"{target} {edit} changed the linked image")
            events = [line for line in log
                      if any(f"__mod_{name}__" in line for name in modules)]
            misses = [line for line in events if line.startswith(
                ("plan native compile ", "plan Wasm compile ", "check ", "emit ", "compile "))]
            counts = Counter(line.split()[0] for line in events)
            print(json.dumps(dict(target=target, modules=modules, edit=edit, events=counts,
                                  misses=len(misses), examples=misses[:10])), flush=True)
            if not any(line.startswith(("reuse native object ", "reuse Wasm object "))
                       for line in events):
                raise AssertionError(f"{target} {edit} did not reuse any application code")
            if misses:
                raise AssertionError(f"{target} {edit} rebuilt unrelated application definitions")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("targets", nargs="+")
    parser.add_argument("--kpaint", type=Path, help="Use the KPaint src directory instead of Notes")
    args = parser.parse_args()
    for target in args.targets:
        verify(args.compiler.resolve(), target, args.kpaint)
