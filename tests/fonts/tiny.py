"""Makes the fonts in tests/programs/font.ds, as hex. They're drawn here, for the test only.

Needs fontTools: `pip install fonttools`, then `python3 tests/fonts/tiny.py`.

- `tiny` has kerning in `GPOS`, and a character past U+FFFF.
- `old` has kerning in a `kern` table, and offsets to its glyphs in 4 bytes, not 2.
- `joined` has letters that change by what's beside them, and marks that go on them.
- `post` has PostScript outlines.
"""

import io

from fontTools.cffLib import SubrsIndex
from fontTools.feaLib.builder import addOpenTypeFeaturesFromString
from fontTools.fontBuilder import FontBuilder
from fontTools.misc.psCharStrings import T2CharString
from fontTools.pens.ttGlyphPen import TTGlyphPen
from fontTools.ttLib import newTable
from fontTools.ttLib.tables._k_e_r_n import KernTable_format_0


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


for name, data in (("tiny", made(False)), ("old", made(True)), ("joined", joined()), ("post", post())):
    print(f'let {name} = "{data.hex()}"')
