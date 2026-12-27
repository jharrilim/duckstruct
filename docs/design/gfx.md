# The `gfx` module

Status: built. Asked for in [#42](https://github.com/jharrilim/duckstruct/issues/42).
The user docs are `site/src/content/docs/docs/reference/gfx.md`.

## Decisions

1. **Duckstruct, on both backends,** with no leaves natively but `compress`'s for PNGs. Drawing is arithmetic over
   pixels, so it's written in the module's own source and gives the same bytes on JavaScript and
   LLVM. `tests/programs/gfx` prints pixels and a whole PNG and compares them on both. JavaScript has
   [two steps of its own](#javascripts-own-steps).
2. **A surface is a list of what's drawn, worked out row by row when the pixels are asked
   for.** Duckstruct's arrays are values: changing a pixel makes a new array. Measured at
   640 by 400 (ms):

   | | JavaScript | LLVM |
   | --- | --- | --- |
   | 1M bytes built by `push` | 136 | 18 |
   | 400 rows rebuilt for each of 50 shapes | 341 | 51 |
   | 20 copies of the whole image | 342 | 23 |

   Copying the image for each shape would cost a copy per shape. So `fill_path` and the rest
   only add an op to `Surface.ops`, and `pixels`, `to_image` and `to_png` build each row once.
   - **A fill is worked out when it's drawn,** as *runs* for each row: pixels side by side that
     it covers as much of. The inside of a shape is one run, however wide. Each row also has
     whether its runs are the same as the row's above.
   - **A row starts as the background,** and each op that touches it is drawn over the pixels it
     covers, in place. A pixel becomes one `u32`, and a row's are made bytes at once. A colour
     that's the same as the last pixel's isn't worked out again.
   - **A row that looks as the one above does isn't drawn:** its bytes are used again. That's
     most rows of a picture of boxes, and all of an empty one.

   Milliseconds for a picture, best of 10 to 20, before this (December 2026) and after:

   | | LLVM | | JavaScript | |
   | --- | --- | --- | --- | --- |
   | | before | after | before | after |
   | 60 bricks, 320 by 240 | 4.7 | 0.4 | 85 | 20 |
   | the same, 640 by 480 | 23 | 0.9 | 264 | 38 |
   | the same, 1280 by 960 | 109 | 2.3 | 1080 | 135 |
   | nothing, 640 by 480 | 17 | 0.08 | 164 | 4 |
   | 200 circles and 50 curves, 640 by 400 | 109 | 15 | 1449 | 623 |
   | an image over all of 640 by 480 | 19 | 2.3 | 195 | 152 |
   | a PNG of nothing, 640 by 480 | 29 | 9 | 448 | 152 |

   (That PNG is now compressed, in 5 and 32.)

   (The bricks' are averages.) 400 pictures of random shapes, clips, transforms and images came
   out the same as before, but for the colour under pixels that are fully transparent.

   Rows are joined 32 at a time first, as adding to `bytes` can copy all that's there.
3. **Coverage is exact area.** A shape's coverage of a pixel is the area of the pixel inside
   it, built up from the signed area each edge sweeps in each pixel (as font-rs does):
   - the cells of a row, added up from the left, give each pixel's coverage;
   - nonzero is `min(|sum|, 1)`, even-odd `|sum − 2·round(sum / 2)|`;
   - a shape's cells in a row add up to nothing, so only the pixels from its first cell to
     its last are covered at all. Adding up can leave a little (`__DUST`), which is taken as nothing.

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
   the transform, in whole pixels. `blit` moves an image by the transform and doesn't scale or
   turn it; `draw_image` does all of it.
7. **A scaled image is an image made for where it goes.** `draw_image` makes one of the box it
   covers, with its alpha times how much of each pixel is covered, and adds it as `blit` does, so
   drawing the rows has nothing new to know. (`__placed`.)
   - **Upright, each pixel is made of the image's rows and columns apart** (`__weights`): a
     triangle as wide as what a pixel covers of the image, or as one of its pixels each way where
     it's bigger. That's what Pillow's `BILINEAR` does, and `Image.resize` is within 1 of 255 of it. The
     weights are for where the image is, which may be between pixels.
   - **Turned, it's first made as small as it's drawn,** and then each pixel is taken from between the
     four around where it falls. How much of it is covered is as for a filled path.
   - **Colours are premultiplied** while they're added up, so what's clear doesn't darken what's next to it.
   - It's worked out as it's drawn, so an image that's drawn often is better resized once. Keeping the
     last ones wouldn't work with a surface that's a value.
8. **PNGs are compressed** by the `compress` module's leaves, each row by the filter that leaves the
   least (the sum of its bytes as numbers with a sign), and as RGB where it's all opaque. The `image` module
   writes them with the same function.
9. **Wrong use stops the program,** as `stats` does: `pop_clip` with no clip pushed, a
   colour channel out of range, a bad hex colour, a surface smaller than 1 by 1, or an
   `Image` whose bytes don't match its size.

## JavaScript's own steps

A window in a page ([window.md](window.md)) needs a picture in a few milliseconds, and the brick breaker's took 80, as
each pixel was an object. So two steps are leaves there, in `js/gfx.js`: a shape's cells to runs, and the ops to pixels, a row
being one `Float64Array`. The rest, all that decides what's drawn, is shared. They do the same arithmetic in the same
order as `gfx.native.ds`, and `tests/programs/gfx_random.ds` holds them to the same bytes: 3,000 of its pictures were.

Best of 15 in Node, in milliseconds, of pictures like those above (December 2026):

| | LLVM | JavaScript |
| --- | --- | --- |
| 60 bricks, 640 by 480 | 0.4 | 2.3 |
| the same, 1280 by 960 | 1.0 | 4.4 |
| nothing, 640 by 480 | 0.1 | 0.6 |
| 200 circles, 640 by 400 | 7.1 | 57 |
| an image over all of 640 by 480 | 2.7 | 4.7 |

The same work made some of what every program uses faster in JavaScript: comparing structs, sorting by a number, numbers to bytes, and
adding to `bytes`, which leaves room after what it makes, so that building some in a loop no longer copies them all each time.

## Later

- Gradients, dashed lines, and miter or square joins and caps.
- Faster shapes with many edges: most of what's left is making and sorting their cells.
- Rows of an image that are alike, used again as a fill's are.
