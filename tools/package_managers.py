#!/usr/bin/env python3
"""Write Formula/klassic.rb (Homebrew) and bucket/klassic.json (Scoop) for a release.

    python3 tools/package_managers.py v0.11.0 SHA256SUMS

SHA256SUMS is the file of that name among the assets of the release.
"""

import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
REPOSITORY = "https://github.com/klassic/klassic"
DESCRIPTION = "Statically typed language that writes native executables itself"
WINDOWS = "x86_64-pc-windows-msvc.zip"
# What Homebrew calls a computer, and the release asset for it.
BREW = {
    "macos": [("arm", "aarch64-apple-darwin.tar.gz"), ("intel", "x86_64-apple-darwin.tar.gz")],
    "linux": [
        ("arm", "aarch64-unknown-linux-musl.tar.gz"),
        ("intel", "x86_64-unknown-linux-musl.tar.gz"),
    ],
}


def formula(tag, sums):
    lines = [
        "# Written by tools/package_managers.py.",
        "class Klassic < Formula",
        f'  desc "{DESCRIPTION}"',
        '  homepage "https://klassic.github.io/klassic/"',
        f'  version "{tag[1:]}"',
        '  license "MIT"',
        "",
    ]
    for system, computers in BREW.items():
        lines.append(f"  on_{system} do")
        for computer, ending in computers:
            asset = f"klassic-{tag}-{ending}"
            if asset not in sums:
                continue
            lines += [
                f"    on_{computer} do",
                f'      url "{REPOSITORY}/releases/download/{tag}/{asset}"',
                f'      sha256 "{sums[asset]}"',
                "    end",
            ]
        lines += ["  end", ""]
    lines += [
        "  def install",
        '    bin.install "klassic"',
        "  end",
        "",
        "  test do",
        '    assert_match version.to_s, shell_output("#{bin}/klassic --version")',
        "  end",
        "end",
    ]
    return "\n".join(lines) + "\n"


def manifest(tag, sums):
    asset = f"klassic-{tag}-{WINDOWS}"
    return json.dumps(
        {
            "version": tag[1:],
            "description": DESCRIPTION,
            "homepage": "https://klassic.github.io/klassic/",
            "license": "MIT",
            "architecture": {
                "64bit": {
                    "url": f"{REPOSITORY}/releases/download/{tag}/{asset}",
                    "hash": sums[asset],
                }
            },
            "bin": "klassic.exe",
        },
        indent=4,
    ) + "\n"


def main():
    if len(sys.argv) != 3 or not re.fullmatch(r"v\d+\.\d+\.\d+", sys.argv[1]):
        sys.exit(__doc__)
    tag, sums_file = sys.argv[1:]
    sums = {}
    for line in Path(sums_file).read_text().splitlines():
        digest, name = line.split()
        if not re.fullmatch(r"[0-9a-f]{64}", digest):
            sys.exit(f"{sums_file}: {digest} is no SHA-256")
        sums[name] = digest
    for path, text in [
        ("Formula/klassic.rb", formula(tag, sums)),
        ("bucket/klassic.json", manifest(tag, sums)),
    ]:
        path = ROOT / path
        path.parent.mkdir(exist_ok=True)
        path.write_text(text, newline="\n")
        print(path)


main()
