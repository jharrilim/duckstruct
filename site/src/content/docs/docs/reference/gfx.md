---
title: gfx
description: Drawing into pixels - filled and stroked paths with smooth edges, transforms, clips, images, and PNG.
tableOfContents:
  maxHeadingLevel: 4
---

Drawing shapes into pixels, with smooth (anti-aliased) edges, through transforms and inside
clips, and writing them out as RGBA bytes or a PNG file.

```duckstruct nocheck
use gfx::{ Surface, Path, Color, Transform, Image }
```

**Backends:** both, and both draw the same pixels. `gfx` is a builtin module: `use gfx::...`
means this one, not a `gfx.ds` of your own. A [`Surface`](#surface) is built up with methods,
each returning a new surface, and the pixels are worked out when they're asked for.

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
print(png.length())   // 7285
```

![A white card with rounded corners, a blue half circle cut off by its bottom edge, a green wave across it, and an orange star turned a little, partly over the wave](/duckstruct/gfx/card.png)

In a native program, write the PNG with [`file::write_bytes`](../file/), or show it in a
[window](../window/). In a page,
[`pixels()`](#surfacepixels) are what a canvas's `ImageData` holds.

## Index

### Types

| Name | Description |
| --- | --- |
| [`Color`](#color) | A colour, each channel from 0 to 1, not premultiplied by its alpha. |
| [`Image`](#image) | An image: `width` by `height` pixels, and their bytes. |
| [`Path`](#path) | Lines and curves, in one or more parts. |
| [`Segment`](#segment) | One step of a path. |
| [`Surface`](#surface) | What's drawn so far, and how what's drawn next is placed. |
| [`Transform`](#transform) | A move, scale and turn, applied to what's drawn after it's set. |

## Types

### `Color`

```duckstruct nocheck
pub struct Color { r: f64, g: f64, b: f64, a: f64 }
```

A colour, each channel from 0 to 1, not premultiplied by its alpha. Make one with the
functions below rather than by hand.

#### `Color::black`

```duckstruct nocheck
f black(): Color
```

Returns opaque black.

#### `Color::hex`

```duckstruct nocheck
f hex(text: string): Color
```

Reads a colour as CSS writes it: `#rgb`, `#rrggbb` or `#rrggbbaa`, the `#` optional.

**Stops the program** when `text` isn't one of those.

```duckstruct
use gfx::{ Color }

print(Color::hex("#ff000080").a)   // 0.5019607843137255
```

#### `Color::rgb`

```duckstruct nocheck
f rgb(r: number, g: number, b: number): Color
```

Returns an opaque colour, each channel from 0 to 255.

**Stops the program** when a channel is out of range.

#### `Color::rgba`

```duckstruct nocheck
f rgba(r: number, g: number, b: number, a: number): Color
```

Returns a colour with red, green and blue from 0 to 255, and alpha from 0 (clear) to 1
(opaque).

**Stops the program** when a channel is out of range.

#### `Color::transparent`

```duckstruct nocheck
f transparent(): Color
```

Returns a colour that's completely clear.

#### `Color::white`

```duckstruct nocheck
f white(): Color
```

Returns opaque white.

### `Image`

```duckstruct nocheck
pub struct Image { width: i32, height: i32, rgba: bytes }
```

An image: `width` by `height` pixels, and their bytes. `rgba` is in the same layout as
[`Surface.pixels`](#surfacepixels): 4 bytes a pixel, row by row from the top. It must be
`width * height * 4` bytes long, or what uses it stops the program.
[`Surface.to_image`](#surfaceto_image) makes one from a surface, and
[`image::decode`](../image/#decode) from a PNG or JPEG file.

```duckstruct
use gfx::{ Surface, Image, Color }

let dot = Image { width: 2, height: 1, rgba: [255, 0, 0, 255, 0, 0, 255, 128].to_bytes() }
let s = Surface::of(4, 1, background=Color::white()).blit(dot, 1, 0, alpha=0.5)
print(s.pixels().slice(4, 8).to_array())   // [255, 128, 128, 255]
```

#### `Image.crop`

```duckstruct nocheck
f crop(self, x: i32, y: i32, width: i32, height: i32): Image
```

Returns the part of it that's `width` by `height`, with its top left corner at (x, y).

**Stops the program** when that isn't all in the image, or has no pixels.

#### `Image.resize`

```duckstruct nocheck
f resize(self, width: i32, height: i32, smooth: boolean = true): Image
```

Returns the image made `width` by `height` pixels.

Smaller, each pixel is made of all of the image that it covers. Bigger, it's evenly between
the image's pixels. With `smooth=false` it's the nearest one: bigger, that's a square for
each pixel, as pixel art wants. It's as large as asked for, whatever that does to its
proportions.

**Stops the program** when `width` or `height` is below 1.

```duckstruct
use gfx::{ Image }

let two = Image { width: 2, height: 1, rgba: [0, 0, 0, 255, 200, 200, 200, 255].to_bytes() }
let reds = f(image: Image) = for x in 0..image.width { image.rgba[x * 4] }
print(reds(two.resize(4, 1)))                 // [0, 50, 150, 200]
print(reds(two.resize(4, 1, smooth=false)))   // [0, 0, 200, 200]
print(reds(two.resize(1, 1)))                 // [100]
```

### `Path`

```duckstruct nocheck
pub struct Path { segments: [Segment] }
```

Lines and curves, in one or more parts. Each part starts with a [`Path::start`](#pathstart)
or a [`move_to`](#pathmove_to). See [Inside a path](#inside-a-path) for what a fill covers.

#### `Path.append`

```duckstruct nocheck
f append(self, other: Path): Path
```

Returns this path's parts, then `other`'s.

```duckstruct
use gfx::{ Surface, Path, Color }

// A square with a square hole: the inner square is inside an odd number of times.
let frame = Path::rect(0, 0, 4, 4).append(Path::rect(1, 1, 2, 2))
let s = Surface::of(4, 4).fill_path(frame, Color::black(), even_odd=true)
print(s.pixels()[(1 * 4 + 1) * 4 + 3])   // 0: the middle is a hole
print(s.pixels()[3])                     // 255
```

#### `Path::circle`

```duckstruct nocheck
f circle(cx: number, cy: number, r: number): Path
```

Returns a circle, from its centre.

#### `Path.close`

```duckstruct nocheck
f close(self): Path
```

Returns the path with a line back to where this part started.

#### `Path.cubic_to`

```duckstruct nocheck
f cubic_to(self, c1x: number, c1y: number, c2x: number, c2y: number, x: number, y: number): Path
```

Returns the path with a curve to (x, y), leaving toward (c1x, c1y) and arriving from
(c2x, c2y). See [Curves](#curves).

#### `Path::ellipse`

```duckstruct nocheck
f ellipse(cx: number, cy: number, rx: number, ry: number): Path
```

Returns an ellipse, from its centre, `rx` across and `ry` down.

#### `Path::empty`

```duckstruct nocheck
f empty(): Path
```

Returns a path with nothing in it.

#### `Path.line_to`

```duckstruct nocheck
f line_to(self, x: number, y: number): Path
```

Returns the path with a straight line to (x, y).

#### `Path.move_to`

```duckstruct nocheck
f move_to(self, x: number, y: number): Path
```

Returns the path with a new part, starting at (x, y).

#### `Path.quad_to`

```duckstruct nocheck
f quad_to(self, cx: number, cy: number, x: number, y: number): Path
```

Returns the path with a curve to (x, y), pulled toward (cx, cy). See [Curves](#curves).

#### `Path::rect`

```duckstruct nocheck
f rect(x: number, y: number, w: number, h: number): Path
```

Returns a rectangle, from its top left corner.

#### `Path::rounded_rect`

```duckstruct nocheck
f rounded_rect(x: number, y: number, w: number, h: number, radius: number): Path
```

Returns a rectangle with its corners rounded, from its top left corner. The radius is at
most half the shorter side.

#### `Path::start`

```duckstruct nocheck
f start(x: number, y: number): Path
```

Returns a path starting at (x, y).

### `Segment`

```duckstruct nocheck
pub enum Segment {
  Move { x: f64, y: f64 },
  Line { x: f64, y: f64 },
  Quad { cx: f64, cy: f64, x: f64, y: f64 },
  Cubic { c1x: f64, c1y: f64, c2x: f64, c2y: f64, x: f64, y: f64 },
  Close,
}
```

One step of a path. [`Path`](#path)'s methods add them; a program rarely needs to write one.

### `Surface`

```duckstruct nocheck
pub struct Surface {
  width: i32,
  height: i32,
  background: Color,
  // and what's drawn so far, the transform and the clips, which a program doesn't read
}
```

What's drawn so far, and how what's drawn next is placed: its transform and clips. Each
method returns a new surface. See [Pixels](#pixels) for positions, coverage and blending.

#### `Surface.blit`

```duckstruct nocheck
f blit(self, image: Image, x: i32, y: i32, alpha: number = 1.0): Surface
```

Returns the surface with `image` drawn with its top left corner at pixel (x, y), its alpha
times `alpha`.

The image is moved by the transform, not scaled or turned; [`draw_image`](#surfacedraw_image)
is for that. `alpha` is kept from 0 to 1.

**Stops the program** when the image's `rgba` isn't `width * height * 4` bytes long.

#### `Surface.draw_image`

```duckstruct nocheck
f draw_image(self, image: Image, x: number, y: number, w: number, h: number, alpha: number = 1.0, smooth: boolean = true): Surface
```

Returns the surface with `image` drawn `w` by `h`, with its top left corner at (x, y).

It goes through the transform as a rectangle there does: moved, scaled, turned and mirrored,
with smooth sides. What's in it is made bigger or smaller as by
[`Image.resize`](#imageresize), with `smooth` as there. An image its own size at a whole
pixel is drawn as it is.

It's worked out each time it's drawn, from all of the image that's in the clip. For one that's
drawn over and over at the same size, such as in a window, make it that size once with
[`Image.resize`](#imageresize) and [`blit`](#surfaceblit) it.

**Stops the program** when the image's `rgba` isn't `width * height * 4` bytes long.

```duckstruct
use gfx::{ Surface, Image, Color, Transform }

let dots = Image { width: 2, height: 2, rgba: [0, 0, 0, 255, 255, 0, 0, 255, 255, 0, 0, 255, 0, 0, 0, 255].to_bytes() }
let s = Surface::of(100, 100, background=Color::white())
  .draw_image(dots, 10, 10, 30, 30)
  .transform(Transform::rotate(0.3).then(Transform::translate(60, 40)))
  .draw_image(dots, 0, 0, 30, 30, smooth=false)
print(s.pixels().slice((25 * 100 + 35) * 4, (25 * 100 + 35) * 4 + 4).to_array())   // [119, 0, 0, 255]
```

#### `Surface.fill_circle`

```duckstruct nocheck
f fill_circle(self, cx: number, cy: number, r: number, color: Color): Surface
```

Returns the surface with a circle filled, from its centre.

#### `Surface.fill_path`

```duckstruct nocheck
f fill_path(self, path: Path, color: Color, even_odd: boolean = false): Surface
```

Returns the surface with `path` filled.

A fill closes each part with a straight line, whether or not it was closed. With
`even_odd=true`, inside is where an odd number of the path's lines are crossed on the way
out; see [Inside a path](#inside-a-path).

#### `Surface.fill_rect`

```duckstruct nocheck
f fill_rect(self, x: number, y: number, w: number, h: number, color: Color): Surface
```

Returns the surface with a rectangle filled, from its top left corner.

```duckstruct
use gfx::{ Surface, Color }

let s = Surface::of(4, 1).fill_rect(0.5, 0, 2, 1, Color::rgb(255, 0, 0))
print(s.pixels().to_array())   // [255, 0, 0, 128, 255, 0, 0, 255, 255, 0, 0, 128, 0, 0, 0, 0]
```

#### `Surface.fill_rounded_rect`

```duckstruct nocheck
f fill_rounded_rect(self, x: number, y: number, w: number, h: number, radius: number, color: Color): Surface
```

Returns the surface with a rectangle filled, its corners rounded, from its top left corner.

#### `Surface::of`

```duckstruct nocheck
f of(width: i32, height: i32, background: Color = Color::transparent()): Surface
```

Returns a surface `width` by `height` pixels, all `background`.

#### `Surface.pixels`

```duckstruct nocheck
f pixels(self): bytes
```

Returns the pixels: 4 bytes each, red, green, blue and alpha (0 to 255), row by row from the
top, not premultiplied by their alpha.

#### `Surface.pop_clip`

```duckstruct nocheck
f pop_clip(self): Surface
```

Returns the surface with the last clip pushed taken off.

**Stops the program** when no clip is pushed.

#### `Surface.push_clip`

```duckstruct nocheck
f push_clip(self, x: number, y: number, w: number, h: number): Surface
```

Returns the surface keeping what's drawn next inside this rectangle too.

What's drawn stays inside every clip pushed before it as well. The clip is the box around
the rectangle's corners through the transform, out to whole pixels.

#### `Surface.set_transform`

```duckstruct nocheck
f set_transform(self, t: Transform): Surface
```

Returns the surface with its transform replaced by `t`.

#### `Surface.stroke_path`

```duckstruct nocheck
f stroke_path(self, path: Path, width: number, color: Color): Surface
```

Returns the surface with the path's lines drawn `width` wide, with round joins and ends.

A stroke only draws what's there: a part that isn't closed gets round ends, not a line back.

#### `Surface.to_image`

```duckstruct nocheck
f to_image(self): Image
```

Returns the pixels as an [`Image`](#image), to draw on another surface.

#### `Surface.to_png`

```duckstruct nocheck
f to_png(self): bytes
```

Returns the pixels as a PNG file.

It's compressed, and has no alpha when every pixel is opaque.
[`image::to_png`](../image/#to_png) does the same for an [`Image`](#image), and
[`image::to_jpeg`](../image/#to_jpeg) makes a JPEG.

#### `Surface.transform`

```duckstruct nocheck
f transform(self, t: Transform): Surface
```

Returns the surface placing what's drawn next by `t`, then by the transform set before.

`t` goes before the surface's transform so far, which builds a scene from the outside in:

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

### `Transform`

```duckstruct nocheck
pub struct Transform { a: f64, b: f64, c: f64, d: f64, tx: f64, ty: f64 }
```

A move, scale and turn, applied to what's drawn after it's set. Set it with
[`Surface.transform`](#surfacetransform) or [`Surface.set_transform`](#surfaceset_transform).
It maps (x, y) to (a·x + c·y + tx, b·x + d·y + ty).

#### `Transform::identity`

```duckstruct nocheck
f identity(): Transform
```

Returns a transform that leaves things where they are.

#### `Transform::rotate`

```duckstruct nocheck
f rotate(radians: number): Transform
```

Returns a transform that turns things around (0, 0), clockwise on the screen.

#### `Transform::scale`

```duckstruct nocheck
f scale(sx: number, sy: number): Transform
```

Returns a transform that makes things `sx` times as wide and `sy` times as tall, from
(0, 0).

#### `Transform.then`

```duckstruct nocheck
f then(self, next: Transform): Transform
```

Returns `self`, then `next`.

#### `Transform::translate`

```duckstruct nocheck
f translate(x: number, y: number): Transform
```

Returns a transform that moves things by (x, y).

## Notes

### Pixels

- **Positions are in pixels,** x to the right and y down, from the top left corner. They
  can be fractions: a pixel's corners are whole numbers, so a line along `x = 2` covers
  half of the pixels on each side, and `fill_rect(0.5, 0, 2, 1, ...)` covers two pixels
  half and one whole.
- **Each pixel is covered by the area of it inside the shape.** That makes edges smooth: a
  pixel half inside is drawn at half strength.
- **Pixels are 4 bytes each,** red, green, blue and alpha (0 to 255), row by row from the
  top. Colours aren't premultiplied by their alpha.
- **Shapes are drawn over what's below,** in order: a colour with alpha 0.5 lets half of
  what's below through.

### Inside a path

Inside a path is where its lines wind around a point: a hole is a part drawn the other way
round. With `even_odd=true`, inside is where an odd number of its lines are crossed on the
way out, so any part inside another is a hole.

### Curves

Curves are drawn as many short lines, at most a fiftieth of a pixel from the true curve,
with more lines for a curve that bends more sharply or is drawn bigger.

### What it doesn't do yet

- Gradients, dashed lines, and joins and ends other than round.
- Where two parts of one path overlap, the edges where they cross are drawn a little
  darker. Fill overlapping shapes separately instead.

## See also

- [`file`](../file/): `write_bytes`, to save a PNG.
- [`font`](../font/): text, as paths to fill.
- [`image`](../image/): reading PNG and JPEG files, and writing them.
- [`plot`](../plot/): charts as SVG.
- [`window`](../window/): showing what's drawn in a window on the screen.
- [`math`](../math/): `pi`, for `Transform::rotate`.
