---
title: gfx
description: Drawing into pixels - filled and stroked paths with smooth edges, transforms, clips, images, and PNG.
---

```duckstruct nocheck
use gfx::{ Surface, Path, Color, Transform, Image }
```

`gfx` is a builtin module, on both backends: `use gfx::...` means this one, not a `gfx.ds`
of your own. It draws shapes into pixels, with smooth (anti-aliased) edges, and gives
them as RGBA bytes or a PNG file. Both backends draw the same pixels.

A `Surface` is built up with methods, each giving a new surface, and the pixels are worked
out when they're asked for:

```duckstruct
use gfx::{ Surface, Path, Color, Transform }
use math::{ pi }

let wave = Path::start(20, 120).cubic_to(80, 60, 140, 180, 200, 120).cubic_to(240, 80, 270, 100, 300, 120)
let star = Path::start(0, -40).line_to(23, 32).line_to(-38, -12).line_to(38, -12).line_to(-23, 32).close()
let card = Surface::of(320, 200, background=Color::hex("#f6f5f2"))
  .fill_rounded_rect(16, 16, 288, 168, 16, Color::white())
  .push_clip(16, 16, 288, 168)
  .fill_circle(96, 184, 52, Color::hex("#2a78d6"))
  .pop_clip()
  .stroke_path(wave, 6, Color::hex("#1baf7a"))
  .transform(Transform::rotate(pi / 10).then(Transform::translate(236, 72)))
  .fill_path(star, Color::rgba(235, 104, 56, 0.85))
let png = card.to_png()
print(png.length())   // 256283
```

![A white card with rounded corners, a blue half circle cut off by its bottom edge, a green wave across it, and an orange star turned a little, partly over the wave](/duckstruct/gfx/card.png)

In a native program, write the PNG with [`file::write_bytes`](../file/). In a page,
`pixels()` are what a canvas's `ImageData` holds.

## Surfaces

| Method | Gives |
| --- | --- |
| `Surface::of(width, height, background=...)` | a surface `width` by `height` pixels, all `background` (clear by default) |
| `s.fill_path(path, color, even_odd=false)` | the surface with the path filled |
| `s.stroke_path(path, width, color)` | the surface with the path's lines drawn `width` wide, with round joins and ends |
| `s.fill_rect(x, y, w, h, color)` | the surface with a rectangle filled, from its top left corner |
| `s.fill_rounded_rect(x, y, w, h, radius, color)` | the same with its corners rounded |
| `s.fill_circle(cx, cy, r, color)` | the surface with a circle filled, from its centre |
| `s.blit(image, x, y, alpha=1.0)` | the surface with an `Image` drawn with its top left corner at (x, y), its alpha times `alpha` |
| `s.transform(t)`, `s.set_transform(t)` | the surface placing what's drawn next by `t` (see [Transforms](#transforms)) |
| `s.push_clip(x, y, w, h)`, `s.pop_clip()` | the surface drawing only inside a rectangle too, or no longer inside the last one pushed |
| `s.pixels()` | the pixels, as `bytes` |
| `s.to_image()` | the pixels as an `Image`, to draw on another surface |
| `s.to_png()` | the pixels as a PNG file, as `bytes` |

- **Positions are in pixels,** x to the right and y down, from the top left corner. They
  can be fractions: a pixel's corners are whole numbers, so a line along `x = 2` covers
  half of the pixels on each side, and `fill_rect(0.5, 0, 2, 1, ...)` covers two pixels
  half and one whole.
- **Each pixel is covered by the area of it inside the shape.** That makes edges smooth: a
  pixel half inside is drawn at half strength.
- **Inside a path** is where its lines wind around a point: a hole is a part drawn the
  other way round. With `even_odd=true`, inside is where an odd number of its lines are
  crossed on the way out, so any part inside another is a hole.
- **Pixels are 4 bytes each,** red, green, blue and alpha (0 to 255), row by row from the
  top. Colours aren't premultiplied by their alpha.
- **Shapes are drawn over what's below,** in order: a colour with alpha 0.5 lets half of
  what's below through.

```duckstruct
use gfx::{ Surface, Color }

let s = Surface::of(4, 1).fill_rect(0.5, 0, 2, 1, Color::rgb(255, 0, 0))
print(s.pixels().to_array())   // [255, 0, 0, 128, 255, 0, 0, 255, 255, 0, 0, 128, 0, 0, 0, 0]
```

## Paths

| Method | Gives |
| --- | --- |
| `Path::start(x, y)` | a path starting at (x, y) |
| `Path::empty()` | a path with nothing in it |
| `Path::rect(x, y, w, h)`, `Path::rounded_rect(x, y, w, h, radius)` | a rectangle, from its top left corner |
| `Path::circle(cx, cy, r)`, `Path::ellipse(cx, cy, rx, ry)` | a circle or ellipse, from its centre |
| `p.line_to(x, y)` | the path with a straight line to (x, y) |
| `p.quad_to(cx, cy, x, y)` | the path with a curve to (x, y), pulled toward (cx, cy) |
| `p.cubic_to(c1x, c1y, c2x, c2y, x, y)` | the path with a curve to (x, y), leaving toward the first point and arriving from the second |
| `p.close()` | the path with a line back to where this part started |
| `p.move_to(x, y)` | the path with a new part, starting at (x, y) |
| `p.append(other)` | this path's parts, then `other`'s |

A fill closes each part with a straight line, whether or not it was closed. A stroke only
draws what's there, with round ends on a part that isn't closed. A rounded rectangle's
radius is at most half its shorter side.

```duckstruct
use gfx::{ Surface, Path, Color }

// A square with a square hole: the inner square is inside an odd number of times.
let frame = Path::rect(0, 0, 4, 4).append(Path::rect(1, 1, 2, 2))
let s = Surface::of(4, 4).fill_path(frame, Color::black(), even_odd=true)
print(s.pixels()[(1 * 4 + 1) * 4 + 3])   // 0: the middle is a hole
print(s.pixels()[3])                     // 255
```

Curves are drawn as many short lines, at most a fiftieth of a pixel from the true curve,
with more lines for a curve that bends more sharply or is drawn bigger.

## Colours

| Function | Gives |
| --- | --- |
| `Color::rgb(r, g, b)` | an opaque colour, each channel from 0 to 255 |
| `Color::rgba(r, g, b, a)` | the same with alpha from 0 (clear) to 1 (opaque) |
| `Color::hex(text)` | a colour as CSS writes it: `#rgb`, `#rrggbb` or `#rrggbbaa`, the `#` optional |
| `Color::black()`, `Color::white()`, `Color::transparent()` | those |

A `Color` holds each channel from 0 to 1 (`r`, `g`, `b`, `a`). A channel out of range, or
a hex colour that isn't one, stops the program.

## Transforms

A `Transform` moves, scales and turns what's drawn after it is set:

| Function | Gives |
| --- | --- |
| `Transform::identity()` | one that leaves things where they are |
| `Transform::translate(x, y)` | one that moves things by (x, y) |
| `Transform::scale(sx, sy)` | one that makes things `sx` times as wide and `sy` times as tall, from (0, 0) |
| `Transform::rotate(radians)` | one that turns things around (0, 0), clockwise on the screen |
| `t.then(next)` | `t`, then `next` |

`s.transform(t)` puts `t` before the surface's transform so far, so the shape is placed by
`t` and then by what was set before. That builds a scene from the outside in:

```duckstruct
use gfx::{ Surface, Transform, Color }

// Move to (2, 0), then draw at twice the width: a 1 by 1 square becomes 2 by 1 at x = 2.
let s = Surface::of(4, 1)
  .transform(Transform::translate(2, 0))
  .transform(Transform::scale(2, 1))
  .fill_rect(0, 0, 1, 1, Color::black())
print(s.pixels()[3])    // 0
print(s.pixels()[11])   // 255
```

`s.set_transform(t)` replaces the transform. A clip is the box around its corners through
the transform, out to whole pixels. An image is moved by the transform, not scaled or
turned.

## Clips

`push_clip(x, y, w, h)` keeps what's drawn next inside that rectangle, and inside every
clip pushed before it. `pop_clip()` takes off the last one; with none pushed, it stops the
program.

## Images

An `Image` is a width, a height and its pixels, as `bytes` in the same layout as `pixels()`:

```duckstruct
use gfx::{ Surface, Image, Color }

let dot = Image { width: 2, height: 1, rgba: [255, 0, 0, 255, 0, 0, 255, 128].to_bytes() }
let s = Surface::of(4, 1, background=Color::white()).blit(dot, 1, 0, alpha=0.5)
print(s.pixels().slice(4, 8).to_array())   // [255, 128, 128, 255]
```

`to_image()` makes one from a surface. Its `rgba` must be `width * height * 4` bytes long,
or `blit` stops the program.

## PNG

`to_png()` writes an 8-bit RGBA PNG, uncompressed: about 4 bytes a pixel. Image tools and
browsers open it as it is; any PNG optimiser makes it smaller.

## What it doesn't do yet

- Gradients, dashed lines, and joins and ends other than round.
- Images scaled or turned by the transform.
- Text: see [#41](https://github.com/jharrilim/duckstruct/issues/41).
- Where two parts of one path overlap, the edges where they cross are drawn a little
  darker. Fill overlapping shapes separately instead.
