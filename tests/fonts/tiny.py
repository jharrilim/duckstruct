"""Makes the fonts in tests/programs/font.ds, as hex. They're drawn here, for the test only.

Needs fontTools: `pip install fonttools`, then `python3 tests/fonts/tiny.py`.

- `tiny` has kerning in `GPOS`, and a character past U+FFFF.
- `old` has kerning in a `kern` table, and offsets to its glyphs in 4 bytes, not 2.
"""

import io

from fontTools.feaLib.builder import addOpenTypeFeaturesFromString
from fontTools.fontBuilder import FontBuilder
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

    out = io.BytesIO()
    font.save(out)
    return out.getvalue()


for name, old in (("tiny", False), ("old", True)):
    print(f'let {name} = "{made(old).hex()}"')
