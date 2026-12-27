"""Makes the fonts in tests/programs/font.ds, font_scripts.ds and web_fonts.ds, as hex. They're drawn
here, for the tests only.

Needs fontTools: `pip install fonttools brotli`, then `python3 tests/fonts/tiny.py`.

- `tiny` has kerning in `GPOS`, and a character past U+FFFF.
- `old` has kerning in a `kern` table, and offsets to its glyphs in 4 bytes, not 2.
- `joined` has letters that change by what's beside them, and marks that go on them.
- `post` has PostScript outlines.
- `signs` has letters of scripts that are reordered.
- `woff`, `woff2`, `plain2`, `boxes2` and `collection2` are some of those, and some more, packed for the web.
"""

import io
import struct

import brotli
from fontTools.cffLib import SubrsIndex
from fontTools.feaLib.builder import addOpenTypeFeaturesFromString
from fontTools.fontBuilder import FontBuilder
from fontTools.misc.psCharStrings import T2CharString
from fontTools.pens.ttGlyphPen import TTGlyphPen
from fontTools.ttLib import TTFont, newTable, woff2
from fontTools.ttLib.tables._k_e_r_n import KernTable_format_0
from fontTools.ttLib.tables.ttProgram import Program


def drawn(glyphs, *contours):
    pen = TTGlyphPen(glyphs)
    for points in contours:
        pen.moveTo(points[0])
        for p in points[1:]:
            pen.lineTo(p)
        pen.closePath()
    return pen.glyph()


def made(old):
    glyphs = {}
    glyphs[".notdef"] = drawn(None, [(100, 0), (100, 700), (500, 700), (500, 0)], [(200, 100), (400, 100), (400, 600), (200, 600)])
    glyphs["space"] = drawn(None)
    glyphs["A"] = drawn(None, [(0, 0), (250, 700), (350, 700), (600, 0), (500, 0), (300, 560), (100, 0)])
    glyphs["V"] = drawn(None, [(0, 700), (100, 700), (300, 140), (500, 700), (600, 700), (350, 0), (250, 0)])
    # Every point is one it only bends towards, so it starts between two.
    pen = TTGlyphPen(None)
    pen.qCurveTo((50, 0), (50, 500), (550, 500), (550, 0), None)
    pen.closePath()
    pen.qCurveTo((150, 100), (450, 100), (450, 400), (150, 400), None)
    pen.closePath()
    glyphs["o"] = pen.glyph()
    glyphs["acute"] = drawn(None, [(0, 550), (100, 700), (200, 700), (80, 550)])
    # Made of others: moved, made smaller, and turned upside down.
    for name, parts in {
        "oacute": [("o", (1, 0, 0, 1, 0, 0)), ("acute", (1, 0, 0, 1, 230, 0))],
        "degree": [("o", (0.5, 0, 0, 0.5, 0, 400))],
        "Lambda": [("V", (-1, 0, 0, -1, 600, 700))],
        "smile": [("oacute", (1, 0, 0, 0.75, 300, -20)), ("degree", (0.5, 0, 0, 1, 0, 0))],
    }.items():
        pen = TTGlyphPen(glyphs)
        for part, how in parts:
            pen.addComponent(part, how)
        glyphs[name] = pen.glyph()

    font = FontBuilder(1000, isTTF=True)
    # The last two are as wide, so the font has one width for both.
    font.setupGlyphOrder(sorted(glyphs, key=lambda n: n in ("Lambda", "degree")))
    font.setupHead(unitsPerEm=1000, created=3000000000, modified=3000000000)
    font.font.recalcTimestamp = False
    chars = {" ": "space", "A": "A", "V": "V", "o": "o", "ó": "oacute", "°": "degree", "Λ": "Lambda"}
    if not old:
        chars["😀"] = "smile"
    font.setupCharacterMap({ord(c): name for c, name in chars.items()})
    font.setupGlyf(glyphs)
    widths = {name: 600 for name in glyphs} | {"space": 250, "acute": 200, "smile": 900}
    # `V` is drawn from 0, and the font says there's 50 to its left.
    font.setupHorizontalMetrics({n: (w, 50 if n == "V" else getattr(glyphs[n], "xMin", 0)) for n, w in widths.items()})
    font.setupHorizontalHeader(ascent=800, descent=-200, lineGap=100)
    # The heights in `OS/2` are the ones to use only where bit 7 says so.
    font.setupOS2(sTypoAscender=750, sTypoDescender=-250, sTypoLineGap=0, fsSelection=0 if old else 1 << 7, version=4)
    if old:
        font.font["glyf"].padding = 1  # An offset that isn't even can't be in 2 bytes.
        font.font["kern"] = kern = newTable("kern")
        kern.version = 0
        table = KernTable_format_0()
        table.coverage = 1
        table.kernTable = {("A", "V"): -80, ("o", "A"): -40}
        kern.kernTables = [table]
    else:
        addOpenTypeFeaturesFromString(font.font, """
            languagesystem DFLT dflt; languagesystem latn dflt; languagesystem grek dflt;
            feature kern {
                pos A V -100;
                pos [V Lambda] [o oacute] -50;
                script grek; pos Lambda V -200;
            } kern;
            feature test { pos o V -300; } test;
        """)

    return saved(font)


def saved(font):
    out = io.BytesIO()
    font.save(out)
    return out.getvalue()


def joined():
    # Each glyph is a box as wide as it is, a number of its own: the test shows where they're put.
    widths = {
        ".notdef": 500, "space": 250, "f": 300, "i": 200, "f_i": 450, "x": 400, "x.after": 420, "ff": 600,
        "beh": 700, "beh.init": 310, "beh.medi": 320, "beh.fina": 730, "lam": 500, "lam.init": 210, "lam.medi": 220,
        "alef": 240, "alef.fina": 250, "lam_alef": 560, "fatha": 0, "shadda": 0, "kasra": 0, "acute": 0,
        "paren": 330, "unparen": 335, "one": 510, "slash": 280, "fraction": 100, "one.numr": 305, "one.dnom": 306,
    }
    glyphs = {n: drawn(None, [(0, 0), (0, 100 + k), (max(w, 50), 100 + k), (max(w, 50), 0)]) if n != "space" else drawn(None)
              for k, (n, w) in enumerate(widths.items())}
    font = FontBuilder(1000, isTTF=True)
    font.setupGlyphOrder(list(glyphs))
    font.setupHead(unitsPerEm=1000, created=3000000000, modified=3000000000)
    font.font.recalcTimestamp = False
    font.setupCharacterMap({
        0x20: "space", ord("f"): "f", ord("i"): "i", ord("x"): "x", 0xFB00: "ff", 0x628: "beh", 0x644: "lam", 0x627: "alef",
        0x64E: "fatha", 0x651: "shadda", 0x650: "kasra", 0x301: "acute", ord("("): "paren", ord(")"): "unparen",
        ord("1"): "one", ord("/"): "slash", 0x2044: "fraction",
    })
    font.setupGlyf(glyphs)
    font.setupHorizontalMetrics({n: (w, 0) for n, w in widths.items()})
    font.setupHorizontalHeader(ascent=800, descent=-200)
    font.setupOS2(sTypoAscender=800, sTypoDescender=-200, version=4)
    addOpenTypeFeaturesFromString(font.font, """
        languagesystem DFLT dflt; languagesystem latn dflt; languagesystem arab dflt;
        table GDEF {
            GlyphClassDef [f i x x.after beh beh.init beh.medi beh.fina lam lam.init lam.medi alef alef.fina one],
                [f_i lam_alef], [fatha shadda kasra acute], ;
        } GDEF;
        markClass [fatha shadda] <anchor 0 500> @ABOVE;
        markClass kasra <anchor 0 0> @BELOW;
        markClass acute <anchor 10 480> @ACCENT;
        feature ccmp { sub ff by f f; } ccmp;
        feature liga { lookupflag IgnoreMarks; sub f i by f_i; } liga;
        feature calt { sub x x' by x.after; } calt;
        feature frac { sub [slash fraction] by fraction; } frac;
        feature numr { sub one by one.numr; } numr;
        feature dnom { sub one by one.dnom; } dnom;
        feature init { sub beh by beh.init; sub lam by lam.init; } init;
        feature medi { sub beh by beh.medi; sub lam by lam.medi; } medi;
        feature fina { sub beh by beh.fina; sub alef by alef.fina; } fina;
        feature rlig { lookupflag IgnoreMarks; sub lam.init alef.fina by lam_alef; } rlig;
        feature kern { pos f x -30; pos x f <0 0 -40 0>; } kern;
        feature curs {
            lookupflag RightToLeft IgnoreMarks;
            pos cursive beh.init <anchor NULL> <anchor 0 60>;
            pos cursive beh.medi <anchor 320 20> <anchor 0 40>;
            pos cursive beh.fina <anchor 730 0> <anchor NULL>;
        } curs;
        feature mark {
            pos base [beh beh.init beh.medi beh.fina lam lam.init alef] <anchor 150 700> mark @ABOVE <anchor 140 -50> mark @BELOW;
            pos base [f x] <anchor 120 650> mark @ACCENT;
            pos ligature f_i <anchor 110 640> mark @ACCENT ligComponent <anchor 330 645> mark @ACCENT;
            pos ligature lam_alef <anchor 400 710> mark @ABOVE <anchor 400 -60> mark @BELOW
                ligComponent <anchor 90 720> mark @ABOVE <anchor 90 -70> mark @BELOW;
        } mark;
        feature mkmk { pos mark shadda <anchor 5 620> mark @ABOVE; } mkmk;
    """)
    return saved(font)


def post():
    # Programs with what's rare in them: hints, parts shared, and every kind of curve.
    programs = {
        ".notdef": "100 0 rmoveto 400 700 -400 hlineto endchar",
        "space": "endchar",
        "A": "50 10 20 hstemhm 30 40 hintmask 11000000 0 100 rmoveto -107 callsubr 100 vlineto -300 hlineto endchar",
        "B": "20 30 rmoveto 100 hmoveto 10 20 30 40 50 60 rrcurveto 10 20 30 40 50 60 70 80 rcurveline"
             " 10 20 30 40 50 60 70 80 rlinecurve endchar",
        "C": "100 vmoveto 5 10 20 30 40 vvcurveto 5 10 20 30 40 hhcurveto 10 20 30 40 50 60 70 80 90 vhcurveto"
             " 10 20 30 40 hvcurveto endchar",
        "D": "0 0 rmoveto 10 20 30 40 50 60 70 hflex 1 2 3 4 5 6 7 8 9 10 11 12 50 flex 1 2 3 4 5 6 7 8 9 hflex1"
             " 1 2 3 4 5 6 7 8 9 10 11 flex1 endchar",
        "E": "-106 callsubr endchar",
    }
    shared = ["300 hlineto return", "200 0.5 rmoveto -107 callsubr 300 vlineto return"]

    def program(text):
        out = []
        for word in text.split():
            if out and out[-1] == "hintmask":
                out.append(bytes([int(word, 2)]))
            else:
                out.append(float(word) if "." in word else int(word) if word.lstrip("-").isdigit() else word)
        return out

    font = FontBuilder(1000, isTTF=False)
    font.setupGlyphOrder(list(programs))
    font.setupHead(unitsPerEm=1000, created=3000000000, modified=3000000000)
    font.font.recalcTimestamp = False
    font.setupCharacterMap({0x20: "space"} | {ord(n): n for n in "ABCDE"})
    made = {n: T2CharString(program=program(p)) for n, p in programs.items()}
    font.setupCFF("Post", {}, made, {"defaultWidthX": 0, "nominalWidthX": 0})
    private = font.font["CFF "].cff.topDictIndex[0].Private
    private.Subrs = SubrsIndex()
    for p in shared:
        private.Subrs.append(T2CharString(program=program(p), private=private))
    font.setupHorizontalMetrics({n: (600, 0) for n in programs})
    font.setupHorizontalHeader(ascent=800, descent=-200)
    font.setupOS2(sTypoAscender=800, sTypoDescender=-200, version=4)
    return saved(font)


def signs():
    # The letters are named by their codes, and each is as wide as no other.
    codes = [0x20, 0x25CC, 0x915, 0x930, 0x937, 0x93C, 0x93E, 0x93F, 0x94D, 0x902,  # Devanagari
             0x995, 0x9B0, 0x9C7, 0x9BE, 0x9CD,  # Bengali, by the older rules
             0x1780, 0x179A, 0x17B6, 0x17C1, 0x17BE, 0x17C6, 0x17D2,  # Khmer
             0x1000, 0x1004, 0x101B, 0x1031, 0x102D, 0x1039, 0x103A, 0x103C,  # Burmese
             0xA98F, 0xA9A0, 0xA9BA, 0xA9B6, 0xA9BF, 0xA9C0]  # Javanese
    more = ["ka.half", "ssa.half", "reph", "kssa", "kra", "i.long", "ka.reph", "bra.reph", "ka.beng.half",
            "ro.under", "ka.under", "kinzi", "ka.stacked", "ta.under"]
    marks = {"u093C", "u094D", "u0902", "u09CD", "u17C6", "u17D2", "u102D", "u1039", "u103A", "uA9B6", "uA9C0",
             "reph", "bra.reph", "ka.under", "kinzi", "ka.stacked", "ta.under"}
    names = [".notdef"] + [f"u{c:04X}" for c in codes] + more
    widths = {n: 0 if n in marks else 300 + 10 * k for k, n in enumerate(names)}
    glyphs = {n: drawn(None, [(0, 0), (0, 100 + k), (max(w, 50), 100 + k), (max(w, 50), 0)]) if n != "u0020" else drawn(None)
              for k, (n, w) in enumerate(widths.items())}
    font = FontBuilder(1000, isTTF=True)
    font.setupGlyphOrder(names)
    font.setupHead(unitsPerEm=1000, created=3000000000, modified=3000000000)
    font.font.recalcTimestamp = False
    font.setupCharacterMap({c: f"u{c:04X}" for c in codes})
    font.setupGlyf(glyphs)
    font.setupHorizontalMetrics({n: (w, 0) for n, w in widths.items()})
    font.setupHorizontalHeader(ascent=800, descent=-200)
    font.setupOS2(sTypoAscender=800, sTypoDescender=-200, version=4)
    letters = " ".join(n for n in names if n not in marks)
    addOpenTypeFeaturesFromString(font.font, f"""
        languagesystem DFLT dflt;
        table GDEF {{ GlyphClassDef [{letters}], , [{" ".join(sorted(marks))}], ; }} GDEF;
        markClass [reph u0902 bra.reph u17C6 kinzi u102D u103A uA9B6] <anchor 0 500> @ABOVE;
        markClass [u094D u09CD u17D2 ka.under ka.stacked ta.under uA9C0] <anchor 0 0> @BELOW;
        feature akhn {{ script dev2; sub u0915 u094D u0937 by kssa; }} akhn;
        feature rphf {{
            script dev2; sub u0930 u094D by reph;
            script beng; sub u09B0 u09CD by bra.reph;
            script mym2; sub u1004 u103A u1039 by kinzi;
        }} rphf;
        feature rkrf {{ script dev2; sub u0915 u094D u0930 by kra; }} rkrf;
        feature half {{
            script dev2; sub u0915 u094D by ka.half; sub u0937 u094D by ssa.half;
            script beng; sub u0995 u09CD by ka.beng.half;
        }} half;
        feature pref {{ script khmr; sub u17D2 u179A by ro.under; }} pref;
        feature blwf {{
            script khmr; sub u17D2 u1780 by ka.under;
            script mym2; sub u1039 u1000 by ka.stacked;
            script java; sub uA9C0 uA9A0 by ta.under;
        }} blwf;
        feature pres {{ script dev2; sub u093F' [kssa ka.half] by i.long; }} pres;
        feature abvs {{ script dev2; sub [u0915 u0937] reph by ka.reph; }} abvs;
        feature abvm {{
            pos base [{letters}] <anchor 150 700> mark @ABOVE;
        }} abvm;
        feature blwm {{
            pos base [{letters}] <anchor 140 -50> mark @BELOW;
        }} blwm;
    """)
    return saved(font)


def web(data, flavor, changed=("glyf", "loca"), quality=11):
    """`data` packed for the web, with the tables in `changed` in WOFF2's own form."""
    font = TTFont(io.BytesIO(data), recalcBBoxes=False, recalcTimestamp=False)
    font.flavor = flavor
    if flavor == "woff2":
        font.flavorData = woff2.WOFF2FlavorData(transformedTables=changed)
    return saved(font)


def boxes():
    """A font whose glyphs have what the others don't: long moves, points off the grid of bytes, a program, parts that
    overlap, and more points in a ring than one byte says."""
    far = drawn(None, [(-3000, -2500), (-3000, 9000), (12000, 9000), (12000, -2500)], [(0, 0), (300, 1), (301, 300), (1, 299)])
    far.program.fromBytecode(bytes([0xB0, 1, 0x2D]))
    ring = drawn(None, [(k * 3, (k * k) % 700) for k in range(300)])
    lapped = drawn(None, [(0, 0), (0, 500), (500, 500), (500, 0)], [(100, 100), (100, 900), (400, 900), (400, 100)])
    lapped.flags[0] |= 0x40
    pen = TTGlyphPen({"a": far, "b": ring})
    pen.addComponent("a", (0.5, 0.25, -0.25, 0.5, 700, -400))
    pen.addComponent("b", (1, 0, 0, 1, 5, 6))
    both = pen.glyph()
    both.program = Program()
    both.program.fromBytecode(bytes([0xB0, 2, 0x2D]))
    glyphs = {".notdef": drawn(None), "a": far, "b": ring, "c": lapped, "d": both}
    font = FontBuilder(1000, isTTF=True)
    font.setupGlyphOrder(list(glyphs))
    font.setupHead(unitsPerEm=1000, created=3000000000, modified=3000000000)
    font.font.recalcTimestamp = False
    font.setupCharacterMap({ord(n): n for n in "abcd"})
    font.setupGlyf(glyphs)
    font.setupHorizontalMetrics({n: (600, getattr(g, "xMin", 0) if n != "c" else 7) for n, g in glyphs.items()})
    font.setupHorizontalHeader(ascent=800, descent=-200)
    font.setupOS2(sTypoAscender=800, sTypoDescender=-200, version=4)
    return saved(font)


def collection(*fonts):
    """Fonts in one WOFF2 file, which fontTools doesn't write. What's the same in several is in it once."""
    tables, indexes = [], []

    def short(n):
        return bytes([n]) if n < 253 else bytes([253]) + struct.pack(">H", n)

    def long(n):
        out = [n & 127]
        while n := n >> 7:
            out.insert(0, n & 127 | 128)
        return bytes(out)

    def add(entry):
        # (The table of where glyphs are goes with the one of the glyphs just before it.)
        if entry in tables and entry[0] not in (b"glyf", b"loca"):
            return tables.index(entry)
        tables.append(entry)
        return len(tables) - 1

    for data in fonts:
        font = TTFont(io.BytesIO(data))
        index = []
        for tag in sorted(font.reader.keys()):
            raw = font.reader[tag]
            if tag == "glyf":
                table = woff2.WOFF2GlyfTable("glyf")
                table.__dict__.update(font["glyf"].__dict__)
                index.append(add((b"glyf", table.transform(font), len(raw))))
                index.append(add((b"loca", b"", len(font.reader["loca"]))))
            elif tag != "loca":
                index.append(add((tag.encode(), raw, len(raw))))
        indexes.append(index)
    out = b""
    for tag, data, length in tables:
        out += b"\x3f" + tag + long(length) + (long(len(data)) if tag in (b"glyf", b"loca") else b"")
    out += struct.pack(">I", 0x00010000) + short(len(fonts))
    for index in indexes:
        out += short(len(index)) + b"\0\1\0\0" + b"".join(short(i) for i in index)
    packed = brotli.compress(b"".join(t[1] for t in tables))
    size = 48 + len(out) + len(packed)
    return b"wOF2ttcf" + struct.pack(">IHHIIHH", size, len(tables), 0, 0, len(packed), 1, 0) + bytes(20) + out + packed


def show(program, **fonts):
    print(f"// ---- {program}")
    for name, data in fonts.items():
        print(f'let {name} = "{data.hex()}"')


tiny = made(False)
show("font.ds", tiny=tiny, old=made(True), joined=joined(), post=post())
show("font_scripts.ds", signs=signs())
show("web_fonts.ds", tiny=tiny, woff=web(tiny, "woff"), woff2=web(tiny, "woff2", ("glyf", "loca", "hmtx")),
     plain2=web(tiny, "woff2", ()), boxes=boxes(), boxes2=web(boxes(), "woff2"), collection2=collection(tiny, made(True)))
