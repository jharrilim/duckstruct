# The `gfx` module

Status: built. Asked for in [#42](https://github.com/jharrilim/duckstruct/issues/42).
The user docs are `site/src/content/docs/docs/reference/gfx.md`.

## Decisions

1. **Duckstruct, with no leaves, on both backends.** Drawing is arithmetic over pixels, so
   it's written in the module's own source and gives the same bytes on JavaScript and
   LLVM. `tests/programs/gfx` prints pixels and a whole PNG and compares them on both.
2. **A surface is a list of what's drawn, worked out row by row when the pixels are asked
   for.** Duckstruct's arrays are values: changing a pixel makes a new array. Measured at
   640 by 400 (ms):

   | | JavaScript | LLVM |
   | --- | --- | --- |
   | 1M bytes built by `push` | 136 | 18 |
   | 400 rows rebuilt for each of 50 shapes | 341 | 51 |
   | 20 copies of the whole image | 342 | 23 |

   Copying the image for each shape would cost a copy per shape. So `fill_path` and the rest
   only add an op to `Surface.ops` (with its cells worked out and its clip and colour
   fixed), and `pixels`, `to_image` and `to_png` build each row once:
   - first the row's *layers*: each op touching the row, with the pixels it covers;
   - then each pixel through those layers, bottom first.

   A 640 by 400 image with 200 circles and 50 curves, then a PNG, takes about 1s on
   JavaScript (Node) and 0.13s native.
3. **Coverage is exact area.** A shape's coverage of a pixel is the area of the pixel inside
   it, built up from the signed area each edge sweeps in each pixel (as font-rs does):
   - the cells of a row, added up from the left, give each pixel's coverage;
   - nonzero is `min(|sum|, 1)`, even-odd `|sum − 2·round(sum / 2)|`;
   - a shape's cells in a row add up to nothing, so only the pixels from its first cell to
     its last are covered at all.

   It's exact for straight edges. Curves are cut into lines at most a fiftieth of a pixel
   from the true curve (`__tolerance`), counted from how sharply they bend, so a circle of
   radius 10 covers 313.6 pixels against π·100 = 314.2. A tenth of a pixel lost 1%:
   lines inside a curve lose area all along it.
4. **The sum is an average winding, not an area of what's inside.** A pixel with part
   covered twice and part not at all counts as covered once. That's right for a filled
   shape's inside, but would darken any edge where two pieces of one shape overlap. So:
   - **A stroke is one outline,** not a box per line and a disc per point: each side moved
     out by half the width, round where it turns outward and at the ends, and meeting
     itself where it turns inward. Only lines too short to reach that meeting point turn
     through the line's own point.
   - **What's left:** a path that crosses itself, or two parts of one path that overlap,
     has slightly darker edges where they cross. Draw overlapping shapes as separate
     fills: each op's coverage is its own.
5. **Colours are drawn premultiplied** (`Rgba`), source over, and written out straight
   (not premultiplied) as RGBA bytes, as PNG and the browser's `ImageData` want.
6. **Transforms are affine** (`a b c d tx ty`). `transform(t)` puts `t` before the transform
   so far, as canvas's `transform` does, so a shape is turned and then moved. Curves are cut
   finely enough for the transform's scale. A clip is the box around its corners through
   the transform, in whole pixels; images are moved by the transform but not scaled or
   turned.
7. **PNG is written uncompressed:** deflate's stored blocks, with zlib's Adler-32 and each
   chunk's CRC-32. A PNG of a W by H image is about `4·W·H + H` bytes plus 60. Compressing
   would want a `deflate` of its own, for which a module of its own is better.
8. **Wrong use stops the program,** as `stats` does: `pop_clip` with no clip pushed, a
   colour channel out of range, a bad hex colour, a surface smaller than 1 by 1, or an
   `Image` whose bytes don't match its size.

## Later

- An alpha mask drawn in a colour (`fill_mask`), for text from a font rasteriser
  ([#41](https://github.com/jharrilim/duckstruct/issues/41)).
- Images scaled and turned by the transform, with filtering.
- Gradients, dashed lines, and miter or square joins and caps.
- Compressed PNG, once there's a `deflate`.
- Faster pixels on JavaScript: the time is now spread over building each pixel's colour,
  the cells' map lookups and sorting, with no one part standing out.
