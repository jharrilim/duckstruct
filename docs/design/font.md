# The `font` module

Status: the first part of [#41](https://github.com/jharrilim/duckstruct/issues/41) is built: TrueType
outlines, and Latin text. The user docs are `site/src/content/docs/docs/reference/font.md`.

## Decisions

1. **Duckstruct, with no leaves, on both backends.** The other way was FreeType and HarfBuzz
   through the FFI: two more libraries for every program with text to ship, and nothing in a page.
   Reading a font is offsets and sums, and `gfx` already fills curves.
2. **Text becomes a `gfx` path,** not an alpha mask of its own. It's filled, stroked, clipped,
   scaled and turned as any other shape is, at any size, and `gfx` knows nothing of fonts. So
   `fill_mask`, which `gfx`'s notes had planned for this, isn't needed.
3. **Fonts are given as bytes.** Finding the system's is different on each, and a page can't.
4. **A `Font` is the file's bytes and where its tables are.** `parse` only looks for the tables, and
   each glyph is read when it's drawn. Nothing is kept from one call to the next, as a value can't
   change: a program that draws the same text each frame can keep its path.
5. **What's outside the file reads as 0** (`__u8` and the rest). A font is often someone else's
   file, and its offsets can point anywhere. Checking them all first would read the whole
   file each time. `parse` checks what everything needs: the tables are there, and in the file.
6. **Kerning is `GPOS`'s `kern` feature,** for the scripts `latn`, `grek` and `cyrl` together (or
   `DFLT` for one that's missing), rather than for the script of each stretch of text. Lookups go
   by glyph, and those for one script's pairs have nothing to say of another's. The older `kern`
   table is used only when there's no such feature, as HarfBuzz does.
7. **Widths are added up in the font's units,** whole numbers, and scaled at the end. So `wrap` and
   `width` agree on whether a line fits, to the last bit.
8. **Heights are `hhea`'s, or `OS/2`'s where the font says to use those** (`USE_TYPO_METRICS`), as
   browsers do.

## Checked against HarfBuzz

On the 61 TrueType fonts of a Linux machine (DejaVu, Liberation, FreeFont, Carlito, JetBrains Mono,
Noto and others; December 2026), compared with HarfBuzz with only kerning on:

- the widths of every pair of 107 characters (Latin, Greek and Cyrillic) are the same, in all 61;
- the outlines of about 1,000 characters are the same in 59. In the other two, one letter (`ΐ`)
  is 1/1000 of the size to the side: its table says to take its spacing from one of its parts;
- so are the heights.

Another 1,200 copies of a font with bytes changed at random, or cut in half, were each refused or drawn.
`tests/programs/font` does this in little, with fonts that `tests/fonts/tiny.py` makes.

## Speed

Milliseconds at size 16, best of 8:

| | LLVM | JavaScript |
| --- | --- | --- |
| `parse` | 0.003 | 0.14 |
| the width of 1,000 characters | 0.08 | 10 |
| wrapping them | 0.09 | 10 |
| their path | 0.9 | 33 |
| filling it, and the pixels (640 by 480) | 14 | 231 |
| the path of a label of 10 | 0.009 | 0.3 |

Most of the time goes to filling. That was 3 seconds on JavaScript, until a push in a branch of an
`if` that gives a field could be done in place (`crates/codegen/src/js/owned.rs`).

## Later

- Shaping: `ccmp` and `mark` for accents written apart, then ligatures, and joined scripts.
- Where a caret goes, by what's one character to a person ([#46](https://github.com/jharrilim/duckstruct/issues/46)
  needs it), and breaking lines anywhere but at a space.
- PostScript outlines (`CFF`), which most `.otf` files have. `gfx` has cubic curves already.
- WOFF2, for which there's no Brotli yet.
- Variable fonts' axes (`fvar`, `gvar`), and Apple's own version of the `kern` table.
