---
title: image
description: What size an image file is, and its pixels, from PNG and JPEG files and back.
tableOfContents:
  maxHeadingLevel: 4
---

Reads PNG and JPEG files into pixels and writes them, and says what an image is, and how big,
from its first bytes.

```duckstruct nocheck
use image
use image::{ info, decode, to_png, to_jpeg, Info, ImageError }
```

**Backends:** both, and both give the same pixels and the same files. `image` is a builtin
module: `use image::...` means this one, not an `image.ds` of your own.

Pixels are an [`Image`](../gfx/#image) of [`gfx`](../gfx/), which makes them
[another size](../gfx/#imageresize), takes [a part](../gfx/#imagecrop) and
[draws them](../gfx/#surfacedraw_image).

```duckstruct nocheck
use image
use file::{ read_bytes, write_bytes }

// A small copy of a photo.
let photo = image::decode(read_bytes("photo.jpg").await?)?
let small = photo.resize(320, 320 * photo.height / photo.width)
write_bytes("small.jpg", image::to_jpeg(small)).await?
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decode`](#decode) | Returns the pixels of a PNG or JPEG file. |
| [`info`](#info) | Returns what format an image file is, and how big. |
| [`to_jpeg`](#to_jpeg) | Returns an image as a JPEG file. |
| [`to_png`](#to_png) | Returns an image as a PNG file. |

### Types

| Name | Description |
| --- | --- |
| [`ImageError`](#imageerror) | Why some bytes aren't an image that can be read. |
| [`Info`](#info-type) | What an image file says it is. |

## Functions

### `decode`

```duckstruct nocheck
f decode(data: bytes, limit: i32 = 100000000): Result<Image, ImageError>
```

Returns the pixels of a PNG or JPEG file.

- **PNG:** all kinds of it, interlaced ones too. Colours of 16 bits are cut to 8. Of an animated
  one, it's the first picture.
- **JPEG:** the kinds that are in use, which are baseline and progressive, in colour, gray or
  inks (CMYK), with their colours in as many pixels or fewer.

A file can say it's huge and be a few bytes. `limit` is the most pixels an image may have, and
takes 4 bytes of memory for each, and more for a JPEG while it's read. Give a lower one where
files come from other people. It can't be above 500 million.

Colour profiles, gamma, and which way up a camera was held (EXIF) aren't looked at.

**Errors:** when it isn't a PNG or JPEG, it's damaged or cut short, it's a kind that can't be
read (lossless JPEG, or with 12 bits for each colour or arithmetic coding), or it has more
pixels than `limit`.

```duckstruct
use image

let file = b"\x89PNG\r\n\x1a\n\x00\x00\x00\rIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x02\x00\x00\x00\x90wS\xde\x00\x00\x00\x0cIDATx\x9cc\xf8\xcf\xc0\x00\x00\x03\x01\x01\x00\xc9\xfe\x92\xef\x00\x00\x00\x00IEND\xaeB`\x82"
let red = image::decode(file)?
print("${red.width} by ${red.height}")   // 1 by 1
print(red.rgba.to_array())               // [255, 0, 0, 255]
```

### `info`

```duckstruct nocheck
f info(data: bytes): Result<Info, ImageError>
```

Returns what format an image file is, and how big. It knows PNG, JPEG, GIF and WebP.

It only looks at the start of the file, so it's quick, and `data` can be just that: 30 bytes are
enough, but for a JPEG, where the size comes after what a camera or program wrote of itself, which
can be 64 KB and more. It doesn't say that the rest is right, which only [`decode`](#decode) does.

**Errors:** when it isn't one of those formats, or its size isn't in `data`.

```duckstruct
use image::{ info }

let { format, width, height } = info(b"GIF89a\x40\x01\xf0\x00")?
print("${format}, ${width} by ${height}")   // gif, 320 by 240
```

### `to_jpeg`

```duckstruct nocheck
f to_jpeg(image: Image, quality: i32 = 85): bytes
```

Returns an image as a JPEG file. That's far smaller than a PNG for a photo, but not quite the
same as the image. For drawings, text and screenshots, use [`to_png`](#to_png).

`quality` is from 1 to 100, on the scale other programs use. Below 90, colours are kept in half
as many pixels each way, which is hard to see in photos. An image with only grays is written as a
gray one. JPEG has no alpha: what can be seen through is drawn over white.

**Stops the program** when `quality` isn't from 1 to 100, the image is wider or taller than 65535
pixels, or its `rgba` isn't `width * height * 4` bytes long.

### `to_png`

```duckstruct nocheck
f to_png(image: Image, level: i32 = 6): bytes
```

Returns an image as a PNG file. It has every pixel as it is.

`level` is how hard it's compressed: 0 not at all, 1 quickest, and 9 smallest. It has no alpha when
every pixel is opaque.

**Stops the program** when `level` isn't from 0 to 9, or the image's `rgba` isn't
`width * height * 4` bytes long.

```duckstruct
use image
use gfx::{ Surface, Color }

let card = Surface::of(200, 100, background=Color::hex("#2a78d6")).to_image()
let file = image::to_png(card)
print(image::info(file)?.width)         // 200
print(image::decode(file)? == card)     // true
```

## Types

### `ImageError`

```duckstruct nocheck
pub struct ImageError { reason: string }
```

Why some bytes aren't an image that can be read. `reason` is for people, such as "it ends too
soon" or "it isn't a PNG, JPEG, GIF or WebP image". It implements `Error`: its
`message()` is that after "can't read the image: ".

### `Info` (type)

```duckstruct nocheck
pub struct Info {
  format: string,   // "png", "jpeg", "gif" or "webp"
  width: i32,
  height: i32,
}
```

What an image file says it is. `width` and `height` are at least 1.

## Notes

### How long it takes

Milliseconds for a photo of 1000 by 667 pixels, about, in December 2026:

| | Native | JavaScript |
| --- | --- | --- |
| [`decode`](#decode) a JPEG | 40 | 1400 |
| `decode` a PNG | 33 | 510 |
| [`to_jpeg`](#to_jpeg) | 28 | 750 |
| [`to_png`](#to_png) | 250 | 1200 |
| [`Image.resize`](../gfx/#imageresize) to 400 by 266 | 18 | 290 |

In a page, an `<img>` or a canvas reads images much faster. This is for when a program wants the
pixels, or the same ones everywhere.

### What it doesn't do yet

- Read the pixels of GIF and WebP files, or write them.
- Turn a photo the way up its camera says (EXIF).
- Write progressive JPEGs, or PNGs with a palette.

## See also

- [`gfx`](../gfx/): drawing images, making them another size, and drawing new ones.
- [`file`](../file/): reading and writing files.
- [`window`](../window/): showing images on the screen.
- [`compress`](../compress/): zip archives, and compressing other data.
