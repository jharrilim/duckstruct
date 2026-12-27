---
title: unicode
description: Text as people read it - characters, words, where lines may be broken, and which way it's written.
tableOfContents:
  maxHeadingLevel: 4
---

Text by what a person sees in it rather than by its code points: what's one character, where words are, where a line
may be broken, and which way text is written. Also the forms in which the same text can be written, for comparing it.

```duckstruct nocheck
use unicode
use unicode::{ graphemes, words, line_breaks, Direction }
```

**Backends:** both, with the same results. `unicode` is a builtin module: `use unicode::...` means this one, not a
`unicode.ds` of your own. Places in a text are counted in its code points, as
[`slice`](../strings/#slice) and [`length`](../strings/#length) count them.

```duckstruct
use unicode

let text = "Zoe\u{308} 👋🏽"
print(text.length())                      // 7
print(unicode::graphemes(text))           // ["Z", "o", "ë", " ", "👋🏽"]
print(unicode::words("It's 3.14, no?"))   // ["It's", " ", "3.14", ",", " ", "no", "?"]
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`direction`](#direction) | Returns which way `text` goes. |
| [`grapheme_breaks`](#grapheme_breaks) | Returns where each character of `text` starts, as a person counts them, and then where the last ends. |
| [`graphemes`](#graphemes) | Returns the characters of `text`, as a person counts them. |
| [`levels`](#levels) | Returns how deep each code point of a line is in text of the other direction. |
| [`line_breaks`](#line_breaks) | Returns the places where a line of `text` may end, and those where it must. |
| [`nfc`](#nfc) | Returns `text` with letters and their accents as one code point, where there is one. |
| [`nfd`](#nfd) | Returns `text` with letters and their accents apart. |
| [`script`](#script) | Returns which script a character is written in, by its four letters. |
| [`visual_order`](#visual_order) | Returns the places of a line's code points from left to right, from their `levels`. |
| [`word_breaks`](#word_breaks) | Returns where each word of `text` starts, and what's between words, and then where the last ends. |
| [`words`](#words) | Returns `text` cut into its words, and what's between them. |

### Types

| Name | Description |
| --- | --- |
| [`Direction`](#direction-type) | Says which way a line of text goes. |
| [`LineBreak`](#linebreak) | Is a place where a line may end. |

## Functions

### `direction`

```duckstruct nocheck
f direction(text: string): Direction
```

Returns which way `text` goes. That's as its first letter does, whatever comes before it, and `LeftToRight` when it has
no letters. It's never `Auto`.

```duckstruct
use unicode
use unicode::{ Direction }

print(unicode::direction("12 שלום abc") == Direction::RightToLeft)   // true
```

### `grapheme_breaks`

```duckstruct nocheck
f grapheme_breaks(text: string): [i32]
```

Returns where each character of `text` starts, as a person counts them, and then where the last ends. So there's one
more than there are [characters](#graphemes), and for `""` it's `[0]`. They're the places that a caret can be at.

```duckstruct
use unicode

print(unicode::grapheme_breaks("e\u{301}x"))   // [0, 2, 3]
```

### `graphemes`

```duckstruct nocheck
f graphemes(text: string): [string]
```

Returns the characters of `text`, as a person counts them. A letter with its accents is one, and so are a flag, an emoji
of several people or with a colour of skin, a syllable of Korean, and `"\r\n"`. Joined, they're `text` again.

```duckstruct
use unicode

print(unicode::graphemes("🇫🇷🇩🇪!"))   // ["🇫🇷", "🇩🇪", "!"]
```

### `levels`

```duckstruct nocheck
f levels(text: string, direction: Direction = Direction::Auto): [i32]
```

Returns how deep each code point of a line is in text of the other direction. An even level goes left to right, and an
odd one right to left. So a line of English is all 0, a word of Hebrew in it 1, and a number in that 2. `direction` is
that of the whole line. When `text` is several paragraphs, each has a direction of its own with `Auto`.

It's for drawing text, with [`visual_order`](#visual_order). [`font`](../font/#fontline) does that already.

```duckstruct
use unicode

let levels = unicode::levels("ab אב 12")
print(levels)                          // [0, 0, 0, 1, 1, 1, 2, 2]
print(unicode::visual_order(levels))   // [0, 1, 2, 6, 7, 5, 4, 3]
```

### `line_breaks`

```duckstruct nocheck
f line_breaks(text: string): [LineBreak]
```

Returns the places where a line of `text` may end, and those where it must. A line that must end does so after a
line break, and at the end of `text`, which is always the last. The others are after spaces and hyphens, and between most characters of
Chinese and Japanese, but not before a closing mark, inside a number, or beside a no-break space.

[`Font.wrap`](../font/#fontwrap) goes by these.

```duckstruct
use unicode

let text = "Well-known, at $3.50"
for b in unicode::line_breaks(text) { print(text.slice(0, b.at)) }
// Well-
// Well-known, 
// Well-known, at 
// Well-known, at $3.50
```

### `nfc`

```duckstruct nocheck
f nfc(text: string): string
```

Returns `text` with letters and their accents as one code point, where there is one. The same words can be written in more than one
way, which `==` tells apart. In this form (Unicode's NFC) they're equal, so use it on text before you compare it, sort it, or
use it as a key.

```duckstruct
use unicode

let typed = "cafe\u{301}"
print(typed == "café")                 // false
print(unicode::nfc(typed) == "café")   // true
```

### `nfd`

```duckstruct nocheck
f nfd(text: string): string
```

Returns `text` with letters and their accents apart. Accents are code points of their own after the letter, in an order that's
always the same (Unicode's NFD).

```duckstruct
use unicode

print(unicode::nfd("é").length())   // 2
```

### `script`

```duckstruct nocheck
f script(char: string): string
```

Returns which script a character is written in, by its four letters. That's `"Latn"`, `"Cyrl"`, `"Arab"`, `"Hani"` for Chinese, and so on, as in
[ISO 15924](https://www.unicode.org/iso15924/iso15924-codes.html). It's `"Zyyy"` for one that's used in many, such as
a digit, a space or an emoji, and `"Zinh"` for an accent, which is in its letter's. Of a longer text, it's the first character's.

```duckstruct
use unicode

print(unicode::script("я"))   // Cyrl
```

### `visual_order`

```duckstruct nocheck
f visual_order(levels: [i32]): [i32]
```

Returns the places of a line's code points from left to right, from their `levels`. The first is that of the one
furthest to the left. There's an example at [`levels`](#levels).

### `word_breaks`

```duckstruct nocheck
f word_breaks(text: string): [i32]
```

Returns where each word of `text` starts, and what's between words, and then where the last ends. For `""` it's `[0]`.

### `words`

```duckstruct nocheck
f words(text: string): [string]
```

Returns `text` cut into its words, and what's between them. Each run of spaces is one part, and each mark of
punctuation. Joined, they're `text` again. For only what's between spaces, there's [`string.words`](../strings/#words).

Chinese, Japanese and Thai are written without spaces, and telling their words apart takes a dictionary, which this
hasn't got: each character of Chinese and Thai is a part of its own.

```duckstruct
use unicode

let text = "Don't stop, 2.5 more"
print(for w in unicode::words(text) where w.trim() != "" && w != "," { w })   // ["Don't", "stop", "2.5", "more"]
```

## Types

### `Direction` (type)

```duckstruct nocheck
pub enum Direction { Auto, LeftToRight, RightToLeft }
```

Says which way a line of text goes. `Auto` is as [`direction`](#direction) says. A line of the other two can start with text of either.

### `LineBreak`

```duckstruct nocheck
pub struct LineBreak {
  at: i32,         // the line can end before the code point here
  must: boolean,   // whether it has to
}
```

Is a place where a line may end. [`line_breaks`](#line_breaks) returns them.

## Notes

### Where it's from

These are Unicode's own rules, with the characters of Unicode 18: text segmentation
([UAX #29](https://www.unicode.org/reports/tr29/)), line breaking ([#14](https://www.unicode.org/reports/tr14/)),
the bidirectional algorithm ([#9](https://www.unicode.org/reports/tr9/)) and normalization
([#15](https://www.unicode.org/reports/tr15/)). It gets all of Unicode's tests for them right. They're the rules for
text in any language, and don't change with the reader's.

## See also

- [`font`](../font/), which draws text by these rules.
- [Strings](../strings/), for what works on code points.
- [`regex`](../regex/), for finding text.
