---
title: font
description: TrueType fonts - text measured, wrapped into lines, and made into paths to draw.
tableOfContents:
  maxHeadingLevel: 4
---

Reading TrueType fonts, and measuring text, wrapping it into lines, and making it into a
[`Path`](../gfx/#path) for [`gfx`](../gfx/) to draw.

```duckstruct nocheck
use font
use font::{ parse, Font, FontError }
```

**Backends:** both, and both place and draw text the same. `font` is a builtin module:
`use font::...` means this one, not a `font.ds` of your own. It has no fonts of its own and
doesn't look for the system's: give it the bytes of a `.ttf` file. A native program can read one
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

## Functions

### `parse`

```duckstruct nocheck
f parse(data: bytes, index: i32 = 0): Result<Font, FontError>
```

Reads a font from the bytes of its file. That's a TrueType file, `.ttf`, or a collection of them,
`.ttc`, where `index` is which of its fonts to read, counted from 0.

**Errors:**

- The file isn't a TrueType font, or it's cut short.
- Its outlines are PostScript ones (CFF), as in most `.otf` files.
- It's compressed for the web (`.woff`, `.woff2`).
- It has no font `index`.
- It has no table of Unicode characters.

A font that's damaged further in is still read: a glyph that can't be drawn is blank or misshapen,
and never stops the program.

```duckstruct
use font

match font::parse("not a font".to_bytes()) {
  Result::Ok { value } => print("a font"),
  Result::Err { error } => print(error.message()),   // not a TrueType font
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
is [`line_height`](#fontline_height) below the last, and starts at `x` too.

To put text in the middle or on the right, take away half or all of its [`width`](#fontwidth):

```duckstruct nocheck
let centred = sans.path(title, 24, (640.0 - sans.width(title, 24)) / 2.0, 40)
```

A character that the font doesn't have is drawn as the font's own sign for that, most often an empty
box.

#### `Font.positions`

```duckstruct nocheck
f positions(self, text: string, size: number): [f64]
```

Returns how far from the start of `text`, one line, each of its characters starts at `size`, and then where the last ends.
So there's one more than there are characters. It's where a caret goes, or which character was clicked.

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
[draw](#fontpath) them. Lines are broken at spaces, which are left out there, and at each `"\n"`. A
word that's too wide for a line of its own is broken where it has to be, with at least one
character on each line.

### `FontError`

```duckstruct nocheck
pub struct FontError { reason: string }
```

Says why a file couldn't be read as a font. `message()` is its `reason`.

## Notes

### How text is placed

Each character is one glyph, side by side, left to right, with *kerning*: pairs like `AV` are moved
together as the font says, by its `GPOS` table or its older `kern` one. That's right for Latin, Greek
and Cyrillic. Control characters other than `"\n"`, tabs too, are neither drawn nor given any room.

### What it doesn't do yet

- Scripts whose letters join or change by what's beside them (Arabic, Devanagari), and text from
  right to left.
- Ligatures (`fi` as one glyph), and accents written as characters of their own (`e` and then
  U+0301), which are drawn where the font has them rather than fitted to the letter.
  `é` as one character is fine.
- PostScript outlines (`.otf`), web fonts (`.woff2`), colour emoji, and the axes of variable fonts,
  which are drawn at their default weight.
- Hinting: small letters aren't moved to fit the pixels.

## See also

- [`gfx`](../gfx/), to draw the paths.
- [`window`](../window/), to show them.
- [`ui`](../ui/), for buttons and text to type into.
- [`file`](../file/), to read a font.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/font.md).
