#!/usr/bin/env python3
"""Write stdlib/std/zone_data.kl from the time zone database.

    pip download tzdata --no-deps && unzip tzdata-*.whl -d tzdata
    python3 -I tools/time_zones.py tzdata/tzdata

The argument is a directory with `zoneinfo` in it, and with the file `zones` and
`zoneinfo/tzdata.zi` that the package has. Run it when a new version of the database
is out.
"""

import base64
import pathlib
import struct
import sys
import zlib

LINE = 100


def read(data):
    """The changes and the rule of a time zone file."""

    def header(at):
        return struct.unpack(">6I", data[at + 20 : at + 44])

    def size(at, width):
        isut, isstd, leap, times, types, chars = header(at)
        return 44 + times * (width + 1) + types * 6 + chars + leap * (width + 4) + isstd + isut

    part = size(0, 4)
    _, _, _, times, types, _ = header(part)
    at = part + 44
    starts = struct.unpack(f">{times}q", data[at : at + 8 * times])
    at += 8 * times
    kinds = data[at : at + times]
    at += times
    offsets = [struct.unpack(">i", data[at + 6 * i : at + 6 * i + 4])[0] for i in range(types)]
    rule = data[part + size(part, 8) :].decode().strip("\n")
    changes = []
    last = offsets[0]
    for i, (start, kind) in enumerate(zip(starts, kinds)):
        # What only changes the name of the time is no change here, except for the last
        # one: the rule holds behind that.
        if (offsets[kind] != last or i == times - 1) and start > -(2**40):
            last = offsets[kind]
            changes.append((start, last))
    return offsets[0], changes, rule


def number(n):
    """`n` in base 36."""
    digits = "0123456789abcdefghijklmnopqrstuvwxyz"
    if n < 0:
        return "-" + number(-n)
    return (number(n // 36) if n >= 36 else "") + digits[n % 36]


def write(zone):
    first, changes, rule = zone
    words = [rule, number(first)]
    before = 0
    for start, offset in changes:
        words += [number(start - before), number(offset)]
        before = start
    return " ".join(words)


def main():
    package = pathlib.Path(sys.argv[1])
    names = (package / "zones").read_text().split()
    version = (package / "zoneinfo" / "tzdata.zi").read_text().split("\n")[0].split()[-1]
    same = {}
    for name in sorted(names):
        zone = write(read((package / "zoneinfo" / name).read_bytes()))
        same.setdefault(zone, []).append(name)
    # `name name name|zone`, one after another.
    text = "\n".join("\n" + " ".join(names) + "|" + zone for zone, names in same.items()).replace("\n\n", "\n")
    packed = zlib.compressobj(9, zlib.DEFLATED, -15)
    data = base64.b64encode(packed.compress(text.encode()) + packed.flush()).decode()
    lines = "\n".join(data[i : i + LINE] for i in range(0, len(data), LINE))
    target = pathlib.Path(__file__).resolve().parent.parent / "stdlib/std/zone_data.kl"
    target.write_text(
        f"""module std.zone_data

// Written by tools/time_zones.py, not by hand: version {version} of the time zone database
// of IANA, which is in the public domain. Compressed by deflate, in base 64: a line
// for each zone with its names, a `|`, the rule for the future, the first offset, and
// pairs of when it changed, counted from the change before, and to what. Numbers are
// in base 36.
export def zoneDataVersion(): String = "{version}"

export def zoneData(): String = \"\"\"{lines}\"\"\"
"""
    )
    print(f"{len(names)} names, {len(same)} zones, {len(text)} bytes, {len(data)} in the file")


main()
