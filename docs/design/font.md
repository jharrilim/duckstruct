# The `font` and `unicode` modules

Status: built, for [#41](https://github.com/jharrilim/duckstruct/issues/41): TrueType and PostScript outlines, shaping,
text in both directions, and breaking lines. The user docs are `site/src/content/docs/docs/reference/font.md` and
`unicode.md` beside it.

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
6. **Shaping does what HarfBuzz does,** which is what fonts are made to be shown by. A run of text in one script and
   direction becomes glyphs in steps: letters and accents are put in the form that the font has (`__normal`), each
   gets a mask of the features that are for it (which form of an Arabic letter, say), the lookups of `GSUB` are gone
   through in order, and then those of `GPOS`. The older `kern` table is used only when `GPOS` has no kerning, and marks are put by eye only
   in a font with no `GPOS`.
7. **Widths are added up in the font's units,** and scaled at the end. So `wrap` and
   `width` agree on whether a line fits, to the last bit.
8. **Heights are `hhea`'s, or `OS/2`'s where the font says to use those** (`USE_TYPO_METRICS`), as
   browsers do.

9. **`Font.line` is what a caret goes by.** It has the glyphs and where each character is, so a click, a caret and a
   selection agree with what's drawn. The parts of a ligature have an even share of it: fonts can say where to
   divide one (`GDEF`), and few do.
10. **`unicode` is a module of its own.** Programs that compare names or cut a text to 20 characters need it without a font.
    Its tables are bytes in the source, made from Unicode's data by `unicode_tables.py`: 60 KB of them in a program that uses all.
    A lookup is a binary search in ranges.
11. **A context is data, not a function.** The rules of a lookup are "these glyphs", "these classes" or "these lists", and
    could each be a closure given to one search. But a call is checked with what it's given, so each was compiled for itself, and one
    text input took the checker past what it does for a statement. `Wanted` says which instead.
12. **Damage can't cost more than some.** A list in a font can say that it has 65,535 parts, each such a list. So reading the
    lookups, the lookups that name others, glyphs made of glyphs, the commands of an outline and how much one glyph can become
    are each counted, with room for far more than any real font has.

## Checked

`unicode` gets all of Unicode 18's tests right, on both backends: 853 of characters, 1,944 of words, 19,346 of lines,
91,670 of directions and 20,171 of normal forms. `tests/programs/unicode_samples` has some of each, and
`tests/unicode/sample.py` makes it, or a program with them all.

Shaping was compared with HarfBuzz 15 (December 2026), glyph by glyph and to 1/1000 of the size, on random strings of each
script's letters and marks, and sentences, in 109 fonts (DejaVu, Liberation, FreeFont, Inter, JetBrains Mono, Source Serif,
Amiri, Scheherazade, and Noto's Naskh, Nastaliq, Hebrew and Thai among them), twice:

| | Strings | Different |
| --- | --- | --- |
| Latin, Greek, Cyrillic, Armenian, Georgian | 96,700 | 0, but for one font |
| Hebrew | 23,200 | 0 |
| Arabic | 21,500 | 2 |
| Syriac, Thaana, N'Ko | 11,500 | 10 |
| Thai, Lao | 3,400 | 0 |
| Ethiopic, Korean, Japanese, Chinese | 1,800 | 1 |

The two in Arabic are letters of several languages in one word, in Nastaliq. Those in N'Ko start with punctuation. The one in Korean has a tone mark, which
old texts have, in a font without it. The one font is IPA Gothic, which has no `GPOS`: marks are put by eye in it, and in 109 of 912 strings some are a little to the side.

The PostScript outlines of all 7,300 glyphs of two weights of Inter, and four of Loma, are those that fontTools draws. The TrueType ones were compared
with HarfBuzz's: about 1,000 characters in 61 fonts are the same in 59, and in two one letter (`ΐ`) is 1/1000 of the size to the side.

1,000 copies of seven fonts with bytes changed at random, mostly in the tables for shaping, or cut short, were each refused or drawn, none in more than a second.
`tests/programs/font` does this in little, with fonts that `tests/fonts/tiny.py` makes.

## Speed

Milliseconds at size 16 with DejaVu Sans, best of 8 (December 2026):

| | LLVM | JavaScript |
| --- | --- | --- |
| `parse` | 0.04 | 0.6 |
| the width of 1,000 characters | 0.7 | 48 |
| wrapping them | 0.9 | 83 |
| their path | 1.8 | 92 |
| filling it, and the pixels (640 by 480) | 19 | 640 |
| the path of a label of 10 | 0.02 | 0.9 |

With kerning alone the width took 0.08 ms. A font with more rules takes longer: 1,000 characters in Inter 2 to 3 ms, in Noto's
Naskh 2 to 4, and in its Nastaliq, which moves every letter by those after it, 18.

Most of the time goes to filling. That was 3 seconds on JavaScript, until a push in a branch of an
`if` that gives a field could be done in place (`crates/codegen/src/js/owned.rs`).

## Later

- The scripts whose letters are put in another order than they're written: Devanagari and the others of India, Khmer, Burmese,
  Tibetan and the like. HarfBuzz has a shaper for each kind. What `font` does now is right for them only where nothing moves.
- Forms for one language (`locl`), and features asked for by name.
- WOFF2, for which there's no Brotli yet.
- Variable fonts' axes (`fvar`, `gvar`, CFF2), and Apple's own version of the `kern` table.
- Another font for what one doesn't have.
- Keeping the shapes of words: each call shapes its text again.
