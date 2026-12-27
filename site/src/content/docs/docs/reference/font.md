---
title: font
description: Fonts - text shaped into glyphs, measured, wrapped into lines, and made into paths to draw.
tableOfContents:
  maxHeadingLevel: 4
---

Reading fonts, and measuring text, wrapping it into lines, and making it into a
[`Path`](../gfx/#path) for [`gfx`](../gfx/) to draw. Letters join and change by what's beside them as the font says, and text
can go either way.

```duckstruct nocheck
use font
use font::{ parse, Font, Line, FontError }
```

**Backends:** both, and both place and draw text the same. `font` is a builtin module:
`use font::...` means this one, not a `font.ds` of your own. It has no fonts of its own and
doesn't look for the system's: give it the bytes of a `.ttf` or `.otf` file, or of a web font that
[`woff`](../woff/) unpacked. A native program can read one
with [`file::read_bytes`](../file/#read_bytes), and a page can fetch one.

Sizes and distances are in `gfx`'s units, which are pixels when nothing is
[transformed](../gfx/#transform). A line of text sits on its *baseline*, which letters like `p` go
below.

```duckstruct nocheck
use font
use file::{ read_bytes, write_bytes }
use gfx::{ Surface, Color }

let sans = font::parse(read_bytes("DejaVuSans.ttf").await?)?
let ink = Color::hex("#1f2430")
let about = sans.wrap("Text is wrapped to fit, kerned as the font says, and filled as any other path is.", 14, 270)
let card = Surface::of(320, 160, background=Color::hex("#f6f5f2"))
  .fill_path(sans.path("Type, Wavy", 40, 24, 58), Color::hex("#2a78d6"))
  .fill_path(sans.path(about.join("\n"), 14, 24, 90), ink)
write_bytes("card.png", card.to_png()).await?
```

![The words "Type, Wavy" in large blue letters, and under them three lines of small dark text: "Text is wrapped to fit, kerned as the font says, and filled as any other path is."](/duckstruct/font/card.png)

## Index

### Functions

| Name | Description |
| --- | --- |
| [`parse`](#parse) | Reads a font from the bytes of its file. |

### Types

| Name | Description |
| --- | --- |
| [`Font`](#font) | A font, as [`parse`](#parse) read it. |
| [`FontError`](#fonterror) | Says why a file couldn't be read as a font. |
| [`Line`](#line) | A line of text, as [`Font.line`](#fontline) set it. |

## Functions

### `parse`

```duckstruct nocheck
f parse(data: bytes, index: i32 = 0): Result<Font, FontError>
```

Reads a font from the bytes of its file. That's a TrueType or OpenType file, `.ttf` or `.otf`, or a collection of them,
`.ttc`, where `index` is which of its fonts to read, counted from 0.

**Errors:**

- The file isn't a TrueType or OpenType font, or it's cut short.
- Its outlines are variable PostScript ones (CFF2), which are rare.
- It's compressed for the web (`.woff`, `.woff2`): [`woff::unpack`](../woff/#unpack) makes it one that can be read.
- It has no font `index`.
- It has no table of Unicode characters.

A font that's damaged further in is still read: a glyph that can't be drawn is blank or misshapen,
and never stops the program.

```duckstruct
use font

match font::parse("not a font".to_bytes()) {
  Result::Ok { value } => print("a font"),
  Result::Err { error } => print(error.message()),   // not a TrueType or OpenType font
}
```

## Types

### `Font`

```duckstruct nocheck
pub opaque struct Font
```

A font, as [`parse`](#parse) read it. It has no size: each method takes one, which is how tall
the font's letters are designed to be, from about the top of the tallest to the bottom of the lowest.

#### `Font.ascent`

```duckstruct nocheck
f ascent(self, size: number): f64
```

Returns how far above the baseline the font's letters go at `size`. Text whose top is at `y` has
its baseline at `y + font.ascent(size)`.

#### `Font.descent`

```duckstruct nocheck
f descent(self, size: number): f64
```

Returns how far below the baseline the font's letters go at `size`, as a number above 0.

#### `Font.has`

```duckstruct nocheck
f has(self, char: string): boolean
```

Returns whether the font has a glyph for `char`, one character. It's `false` for `""` and for
anything longer.

#### `Font.line`

```duckstruct nocheck
f line(self, text: string, size: number, direction: Direction = Direction::Auto): Line
```

Returns `text` as one line at `size`: its glyphs, and where each character is. Use it over [`path`](#fontpath) and
[`width`](#fontwidth) for what a person can click or select in. `direction` is a [`unicode::Direction`](../unicode/#direction-type), and
`Auto` goes by the first letter. Give it for a line that's part of a paragraph, whose first letter may be one of the other
direction. A `"\n"` in it is neither drawn nor given any room.

#### `Font.line_height`

```duckstruct nocheck
f line_height(self, size: number): f64
```

Returns how far apart the baselines of two lines are at `size`, as the font's maker chose.

#### `Font.path`

```duckstruct nocheck
f path(self, text: string, size: number, x: number, y: number): Path
```

Returns the outlines of `text` as one path, with the baseline of its first line starting at `x`, `y`.
Fill it with [`Surface.fill_path`](../gfx/#surfacefill_path). Each line of `text` (after a `"\n"`)
is [`line_height`](#fontline_height) below the last, and starts at `x` too, whichever way it goes.

To put text in the middle or on the right, take away half or all of its [`width`](#fontwidth):

```duckstruct nocheck
let centred = sans.path(title, 24, (640.0 - sans.width(title, 24)) / 2.0, 40)
```

A character that the font doesn't have is drawn as the font's own sign for that, most often an empty
box.

#### `Font.width`

```duckstruct nocheck
f width(self, text: string, size: number): f64
```

Returns how wide `text` is at `size`, or its widest line. It's where the next character would
start, so it counts the space around the letters, and the spaces at the end.

#### `Font.wrap`

```duckstruct nocheck
f wrap(self, text: string, size: number, width: number): [string]
```

Returns `text` cut into lines at most `width` wide at `size`. Join them with `"\n"` to
[draw](#fontpath) them. Lines are broken at each `"\n"`, and [where Unicode says](../unicode/#line_breaks) one may be: after
spaces, which are left out there, after hyphens, and between characters of Chinese and Japanese. A
word that's too wide for a line of its own is broken where it has to be, with at least one
character on each line.

### `FontError`

```duckstruct nocheck
pub struct FontError { reason: string }
```

Says why a file couldn't be read as a font. `message()` is its `reason`.

### `Line`

```duckstruct nocheck
pub opaque struct Line
```

A line of text, as [`Font.line`](#fontline) set it. Distances are from its left end, and characters are counted as
[`slice`](../strings/#slice) counts them.

```duckstruct nocheck
let line = sans.line("Hello, שלום", 24)
let card = surface
  .fill_path(line.path(20, 40), ink)
  .fill_rect(20.0 + line.caret(5), 20, 1, 28, ink)   // a caret after "Hello"
```

#### `Line.at`

```duckstruct nocheck
f at(self, x: number): i32
```

Returns the place between characters that's nearest to `x`. It's where a click puts the caret: from 0, before the
first, to how many there are. It's never between a letter and its accents.

#### `Line.caret`

```duckstruct nocheck
f caret(self, at: i32): f64
```

Returns how far from the left a caret before character `at` is. For the number of characters, it's after the last. In
text from right to left, before a character is on its right. The letters of a ligature have an even share of it each.

#### `Line.path`

```duckstruct nocheck
f path(self, x: number, y: number): Path
```

Returns the outlines of the line, with its baseline starting at `x`, `y`. That's its left end, whichever way it goes.

#### `Line.spans`

```duckstruct nocheck
f spans(self, from: i32, to: i32): [(f64, f64)]
```

Returns the left and right of each stretch that the characters from `from` up to `to` are in. It's for
showing what's selected. There's more than one when the line goes both ways, as what's side by side in the text isn't always
on the line.

#### `Line.width`

```duckstruct nocheck
f width(self): f64
```

Returns how wide the line is, spaces at its end included.

## Notes

### How text is placed

Text is *shaped*: which glyph a character is depends on what's beside it, by the font's own tables.

<img src="/duckstruct/font/scripts.png" width="640" alt="Text in many scripts: English with a ligature, a fraction and accents, code with arrows as one glyph, Arabic with its vowels, Urdu in slanting letters, Hebrew with its points, Thai, Hindi, Tamil, Bengali, Malayalam, Khmer and Burmese." />

- **Ligatures and forms:** `fi` as one glyph, `->` as an arrow in fonts for code, and `1⁄2` (with U+2044) as a fraction.
- **Joined letters:** Arabic, Persian, Urdu, Syriac, N'Ko and others that are written the same way.
- **Letters in another order than they're written:** Hindi's `कि` is written `क` and then `ि`, which is drawn first. Letters also become one
  (`क्ष`), stack, or go over the next as a mark. That's done for the scripts of India, Sinhala, Khmer, Burmese, Tibetan, Javanese,
  Balinese and the others that need it. A sign with no letter to go on is drawn on a dotted circle.
- **Accents and vowel signs:** put where the font says for each letter, one on another too. A font that doesn't say has them
  above or below the letter's middle. An accent written apart (`e` and U+0301) looks as the letter with it does.
- **Kerning:** pairs such as `AV` are moved together, by the font's `GPOS` table or its older `kern` one.
- **Both directions:** Hebrew and Arabic from right to left, with English and numbers in them from left to right, and
  brackets turned round.

Control characters, tabs too, are neither drawn nor given any room.

### What it doesn't do yet

- Forms that a font has for one language only, or that are asked for by name, such as small capitals.
- Colour emoji, and the axes of variable fonts, which are drawn at their default weight.
- Taking what a font doesn't have from another font.
- Hinting: small letters aren't moved to fit the pixels.

## See also

- [`gfx`](../gfx/), to draw the paths.
- [`window`](../window/), to show them.
- [`ui`](../ui/), for buttons and text to type into.
- [`unicode`](../unicode/), for the characters and words in a text.
- [`woff`](../woff/), for web fonts.
- [`file`](../file/), to read a font.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/font.md).
