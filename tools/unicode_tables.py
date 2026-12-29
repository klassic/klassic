#!/usr/bin/env python3
"""Write stdlib/std/unicode_data.kl, the tables of std.unicode.

    pip install unicodedata2 regex
    npm pack @unicode/unicode-18.0.0 && tar xzf unicode-unicode-*.tgz
    python3 tools/unicode_tables.py package

The three packages have to be of the same version of Unicode. `node` reads the
last one. The format is described in stdlib/std/unicode.kl, where it is read.
"""

import base64
import json
import pathlib
import subprocess
import sys
import textwrap
import zlib

import regex
import unicodedata2 as unicode

ALL = range(0x110000)
EVERYTHING = "".join(map(chr, ALL))
BREAKS = [
    "Other", "CR", "LF", "Control", "Extend", "ZWJ", "Regional_Indicator",
    "Prepend", "SpacingMark", "L", "V", "T", "LV", "LVT",
]
CONJUNCT = ["None", "Consonant", "Extend", "Linker"]
CASE_MAPS = """
const root = process.argv[1], maps = {};
for (const name of ["Case_Folding/C", "Case_Folding/F", "Special_Casing/Uppercase",
    "Special_Casing/Lowercase", "Special_Casing/Titlecase",
    "Simple_Case_Mapping/Uppercase", "Simple_Case_Mapping/Lowercase",
    "Simple_Case_Mapping/Titlecase"])
  maps[name] = [...(await import(`${root}/${name}/code-points.mjs`)).default.entries()];
console.log(JSON.stringify(maps));
"""


def base36(n):
    sign, n, digits = "-" if n < 0 else "", abs(n), ""
    while True:
        n, digit = divmod(n, 36)
        digits = "0123456789abcdefghijklmnopqrstuvwxyz"[digit] + digits
        if n == 0:
            return sign + digits


def members(pattern):
    """The code points that match a character class."""
    return {ord(found.group()) for found in regex.finditer(pattern, EVERYTHING)}


def width(c, zero):
    if c in zero or unicode.category(chr(c)) in ("Cc", "Mn", "Me", "Zl", "Zp"):
        return 0
    if unicode.east_asian_width(chr(c)) in ("W", "F"):
        return 2
    return 1


def properties():
    """A number for each code point; what its bits are stands in unicode.kl."""
    flags = [0] * len(ALL)

    def add(found, bits):
        for c in found:
            flags[c] |= bits

    for i, name in enumerate(BREAKS[1:], 1):
        add(members(rf"\p{{Grapheme_Cluster_Break={name}}}"), i)
    for i, name in enumerate(CONJUNCT[1:], 1):
        add(members(rf"\p{{InCB={name}}}"), i << 4)
    add(members(r"\p{Extended_Pictographic}"), 1 << 6)
    # What is ignored and has no width; the soft hyphen is shown as a hyphen.
    # Signs that are written before others, such as Arabic ones for numbers, are seen.
    zero = members(r"\p{Default_Ignorable_Code_Point}") | members(r"\p{Cf}")
    zero -= members(r"\p{Grapheme_Cluster_Break=Prepend}") | {0xAD, 0x115F}
    zero |= members(r"\p{Hangul_Syllable_Type=V}") | members(r"\p{Hangul_Syllable_Type=T}")
    for c in ALL:
        flags[c] |= width(c, zero) << 7 | unicode.combining(chr(c)) << 9
    for bit, name in enumerate(
        ["Cased", "Case_Ignorable", "L", "Nd", "White_Space", "M"], 17
    ):
        add(members(rf"\p{{{name}}}"), 1 << bit)
    return flags


def runs(numbers):
    """`number` or `number*count`, for equal ones behind each other."""
    out, i = [], 0
    while i < len(numbers):
        j = i
        while j < len(numbers) and numbers[j] == numbers[i]:
            j += 1
        out.append(base36(numbers[i]) + (f"*{base36(j - i)}" if j - i > 1 else ""))
        i = j
    return " ".join(out)


def pages(flags):
    """The pages of 256 code points that differ, and which one each place has."""
    known, places, numbers = {}, [], []
    for start in range(0, len(flags), 256):
        page = tuple(flags[start : start + 256])
        if page not in known:
            known[page] = len(known)
            numbers.extend(page)
        places.append(known[page])
    return [runs(places), runs(numbers)]


def mapping(table):
    """How far each key is from the one before, and its values from the key."""
    out, last = [], 0
    for key in sorted(table):
        values = ",".join(base36(value - key) for value in table[key])
        out.append(f"{base36(key - last)} {values}")
        last = key
    return " ".join(out)


def changed(function):
    """What `function` makes of single characters, without the Hangul syllables."""
    table = {}
    for c in ALL:
        if 0xD800 <= c < 0xE000 or 0xAC00 <= c < 0xD7A4:
            continue
        result = [ord(x) for x in function(chr(c))]
        if result != [c]:
            table[c] = result
    return table


def composed():
    """Pairs that become one character: the second, then the third is the key."""
    table = {}
    for c in ALL:
        parts = unicode.decomposition(chr(c)).split()
        if len(parts) == 2 and not parts[0].startswith("<"):
            pair = "".join(chr(int(part, 16)) for part in parts)
            if unicode.normalize("NFC", pair) == chr(c):
                table[c] = [ord(x) for x in pair]
    return table


def cases(package):
    command = ["node", "--input-type=module", "-e", CASE_MAPS, str(package.resolve())]
    maps = json.loads(subprocess.run(command, check=True, capture_output=True).stdout)

    def join(*names):
        table = {}
        for name in names:
            for key, value in maps[name]:
                table[key] = value if isinstance(value, list) else [value]
        return {key: value for key, value in table.items() if value != [key]}

    upper = join("Simple_Case_Mapping/Uppercase", "Special_Casing/Uppercase")
    lower = join("Simple_Case_Mapping/Lowercase", "Special_Casing/Lowercase")
    title = join("Simple_Case_Mapping/Titlecase", "Special_Casing/Titlecase")
    # Only where it is not the capital letter.
    keys = set(title) | set(upper)
    title = {k: title.get(k, [k]) for k in keys if title.get(k) != upper.get(k)}
    return [upper, lower, title, join("Case_Folding/C", "Case_Folding/F")]


def main():
    canonical = changed(lambda text: unicode.normalize("NFD", text))
    compatible = changed(lambda text: unicode.normalize("NFKD", text))
    compatible = {k: v for k, v in compatible.items() if v != canonical.get(k)}
    tables = [canonical, compatible, composed(), *cases(pathlib.Path(sys.argv[1]))]
    text = "\n".join(pages(properties()) + [mapping(table) for table in tables])
    packer = zlib.compressobj(9, zlib.DEFLATED, -15, 9)
    packed = base64.b64encode(packer.compress(text.encode()) + packer.flush()).decode()
    target = pathlib.Path(__file__).parent.parent / "stdlib/std/unicode_data.kl"
    target.write_text(
        f'''module std.unicode_data

// Written by tools/unicode_tables.py, not by hand, from version {unicode.unidata_version} of the
// Unicode Character Database, which its license allows to pass on
// (https://www.unicode.org/license.txt). Compressed by deflate, in base 64.
export def unicodeVersion(): String = "{unicode.unidata_version}"

export def unicodeData(): String = """{chr(10).join(textwrap.wrap(packed, 100))}"""
'''
    )
    print(len(text), len(packed))


main()
