"""Makes unicode_tables.ds, the properties of characters that `unicode` and `font` go by.

  python3 crates/std/ds/unicode_tables.py ppucd.txt > crates/std/ds/unicode_tables.ds

`ppucd.txt` is Unicode's own data in one file, from ICU's sources (icu4c/source/data/unidata). A table is a record
for each run of characters that are alike: the first's number in three bytes, and what they are in one.
"""
import sys

aliases, chars, default = {}, [None] * 0x110000, {}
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
def literal(data):
    text = "".join(chr(b) if 32 <= b < 127 and chr(b) not in '"\\' else "\\x%02x" % b for b in data)
    return 'b"' + text + '"'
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

G = names("__G_", "OTHER CR LF CONTROL EXTEND ZWJ REGIONAL PREPEND SPACING L V T LV LVT PICTURE".split())
short = dict(XX="OTHER", CR="CR", LF="LF", CN="CONTROL", EX="EXTEND", ZWJ="ZWJ", RI="REGIONAL", PP="PREPEND", SM="SPACING", L="L", V="V", T="T", LV="LV", LVT="LVT")
def grapheme(c):
    k = short[at(c, "GCB", "XX")]
    if at(c, "ExtPict"): assert k == "OTHER", hex(c); k = "PICTURE"
    return G[k] + 32 * "None Consonant Linker Extend".split().index(at(c, "InCB", "None"))
table("__GRAPHEME", grapheme, "What a character is in finding what's one to a person (UAX 29), and 32 more for\n// a consonant that's joined to the next by a sign between them, 64 for such a sign, and 96 for what can be beside it.")

W = names("__W_", "OTHER CR LF NEWLINE EXTEND ZWJ FORMAT KATAKANA HEBREW LETTER QUOTE QUOTES MIDDLE MIDDLE_LETTER MIDDLE_NUMBER NUMBER JOINER REGIONAL SPACE".split())
short = dict(XX="OTHER", CR="CR", LF="LF", NL="NEWLINE", Extend="EXTEND", ZWJ="ZWJ", FO="FORMAT", KA="KATAKANA", HL="HEBREW", LE="LETTER", SQ="QUOTE", DQ="QUOTES", MB="MIDDLE", ML="MIDDLE_LETTER", MN="MIDDLE_NUMBER", NU="NUMBER", EX="JOINER", RI="REGIONAL", WSegSpace="SPACE")
W_LONG = lambda k: W[short[k]] if k in short else 0
table("__WORD", lambda c: W_LONG(at(c, "WB", "XX")) + (32 if at(c, "ExtPict") else 0), "What it is in finding words, and 32 more for a picture.")

L = names("__L_", "AL BK CR LF NL SP ZW WJ GL ZWJ CM BA HH HY BB B2 CB CL CP EX IN NS OP QU PI PF IS NU PO PR SY AK AP AS CIRCLE VF VI EB EM HL ID H2 H3 JL JV JT RI".split())
def line(c):
    k, gc = at(c, "lb", "XX"), at(c, "gc", "Cn")
    if k in ("AI", "SG", "XX"): k = "AL"
    elif k == "SA": k = "CM" if gc in ("Mn", "Mc") else "AL"
    elif k == "CJ": k = "NS"
    elif k == "QU" and gc in ("Pi", "Pf"): k = gc.upper()
    if c == 0x25CC: k = "CIRCLE"
    return L[k] + (64 if at(c, "ea", "N") in ("F", "W", "H") else 0) + (128 if at(c, "ExtPict") and gc == "Cn" else 0)
table("__LINE", line, "What it is in breaking lines (UAX 14), and 64 more for one that's East Asian, and 128 for a picture yet to be.")

B = names("__B_", "L R AL EN ES ET AN CS NSM BN B S WS ON LRE LRO RLE RLO PDF LRI RLI FSI PDI".split())
table("__BIDI", lambda c: B[at(c, "bc", "L")], "Which way it's written (UAX 9).")

pairs = bytearray()
same = {0x2329: 0x3008, 0x232A: 0x3009}
for c in range(0x110000):
    if at(c, "bpt", "n") != "n":
        other = int(at(c, "bpb"), 16)
        pairs += c.to_bytes(3, "big") + same.get(other, other).to_bytes(3, "big") + bytes([1 if at(c, "bpt") == "o" else 2])
out.append("// Brackets: each one's number, the other's in three bytes, and 1 for an opening one or 2 for a closing one.\npub let __BRACKETS = " + literal(pairs))
mirrors = bytearray()
for c in range(0x110000):
    m = at(c, "bmg")
    if m and int(m, 16) != c: mirrors += c.to_bytes(3, "big") + int(m, 16).to_bytes(3, "big")
out.append("// What's drawn in place of a character from right to left: its number, and the other's.\npub let __MIRRORS = " + literal(mirrors))

table("__CLASS", lambda c: int(at(c, "ccc", "0")), "How a mark is put in order with others: its combining class.")
splits, joins = bytearray(), []
for c in range(0x110000):
    if at(c, "dt", "None") == "Can" and at(c, "dm")[0] != "<" and not 0xAC00 <= c <= 0xD7A3:
        parts = [int(x, 16) for x in at(c, "dm").split()]
        assert len(parts) <= 2
        splits += c.to_bytes(3, "big") + parts[0].to_bytes(3, "big") + (parts[1] if len(parts) > 1 else 0).to_bytes(3, "big")
        if len(parts) == 2 and not at(c, "Comp_Ex"): joins.append((parts[0], parts[1], c))
out.append("// What a character is made of: its number, and the one or two it's the same as.\npub let __SPLITS = " + literal(splits))
out.append("// And the other way: the two, and what they make.\npub let __JOINS = " + literal(b"".join(x.to_bytes(3, "big") for j in sorted(joins) for x in j)))

J = names("__J_", "U D R L C T".split())
table("__JOINING", lambda c: J[at(c, "jt", "U")], "How a letter joins those beside it.")
scripts = ["Zyyy", "Zinh"] + sorted({at(c, "sc", "Zzzz") for c in range(0x110000)} - {"Zyyy", "Zinh"})
out.append("// The scripts, by the numbers in the next.\npub let __SCRIPTS = " + '"%s"' % "".join(scripts))
table("__SCRIPT", lambda c: scripts.index(at(c, "sc", "Zzzz")), "Which script it's in.")
print("// Unicode %s's properties of characters. Made by unicode_tables.py from Unicode's data\n// (Copyright Unicode, Inc., https://www.unicode.org/terms_of_use.html). Don't change it by hand.\n" % version)
print("\n\n".join(out))
