"""Reads `ppucd.txt`, and writes tables of it: what unicode_tables.py and font_tables.py share.

`ppucd.txt` is Unicode's own data in one file, from ICU's sources (icu4c/source/data/unidata). A table is a record
for each run of characters that are alike: the first's number in three bytes, and what they are in one.
"""
import sys

from literal import literal

chars, default = [None] * 0x110000, {}
def props(fields, base):
    out = dict(base)
    for field in fields:
        if field.startswith("-"): out.pop(field[1:], None)
        elif "=" in field:
            k, v = field.split("=", 1); out[k] = v
        else: out[field] = True
    return out
def span(text):
    ends = text.split(".."); return int(ends[0], 16), int(ends[-1], 16)
blocks, version = [], ""
for line in open(sys.argv[1], encoding="utf-8"):
    f = line.rstrip("\n").split(";")
    if f[0] == "ucd": version = f[1]
    elif f[0] == "defaults": default = props(f[2:], {})
    elif f[0] in ("block", "unassigned", "cp", "algnamesrange"):
        a, b = span(f[1])
        if f[0] == "algnamesrange": continue
        if f[0] == "block":
            block = (a, b, props(f[2:], default))
            for c in range(a, b + 1): chars[c] = None
            blocks.append(block)
            continue
        base = default
        if blocks and blocks[-1][0] <= a <= blocks[-1][1]: base = blocks[-1][2]
        if f[0] == "unassigned": base = dict(base, gc="Cn")
        p = props(f[2:], base)
        for c in range(a, b + 1): chars[c] = p
for c in range(0x110000):
    if chars[c] is None: chars[c] = default
at = lambda c, k, other=None: chars[c].get(k, other)

out = []
def table(name, value, comment):
    data, last = bytearray(), None
    for c in range(0x110000):
        v = value(c)
        if v != last: data += c.to_bytes(3, "big") + bytes([v]); last = v
    out.append("// %s\npub let %s = %s" % (comment, name, literal(data)))
    print(name, len(data) // 4, "runs", file=sys.stderr)
def names(prefix, all):
    out.append("\n".join("pub let %s%s = %d" % (prefix, n, i) for i, n in enumerate(all)))
    return {n: i for i, n in enumerate(all)}
def printed(by):
    print("// Unicode %s's properties of characters. Made by %s from Unicode's data\n// (Copyright Unicode, Inc., https://www.unicode.org/terms_of_use.html). Don't change it by hand.\n" % (version, by))
    print("\n\n".join(out))
