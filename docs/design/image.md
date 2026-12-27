# The `image` module: PNG and JPEG

Status: built: `info`, `decode`, `to_png` and `to_jpeg` (`crates/std/src/image.rs`,
`crates/std/ds/image.ds`, and the reference page), with `Image.resize`, `Image.crop` and
`Surface.draw_image` in `gfx` ([gfx.md](gfx.md)). Issue #37.

## Goal

What Go's `image/png` and `image/jpeg` do: how big an image is without reading it, its pixels, and
files from pixels. On both backends, with the same results.

Not goals: what an image editor has (filters, colour profiles, palettes made to fit), other formats'
pixels, and metadata.

## Decisions

1. **`gfx`'s `Image` is the image.** 8 bits each of red, green, blue and alpha, not premultiplied. So
   what's decoded can be drawn, and what's drawn can be written. A PNG of 16 bits is cut to 8, as Go
   does when it's asked for 8.
2. **Duckstruct, over `compress`'s leaves.** Only DEFLATE and CRC-32 are C, or JavaScript by hand; filters,
   Huffman codes, cosine transforms and colours are in `image.ds`. It's a module apart from `gfx`, so a
   program that only draws has no decoder in it.
3. **The same numbers as libjpeg.** The cosine transform is its `islow`, colours are from the same
   whole-number sums, and channels with half as many pixels are spread by the same weights
   ("fancy upsampling"). So:
   - every JPEG tried decodes to the same pixels as with libjpeg-turbo (through Pillow): 173 of 174, of all the ways of having colours in fewer
     pixels, baseline and progressive. The other is cut off after some of its scans, which libjpeg smooths over;
   - `to_jpeg` writes the same bytes as Pillow does at that quality, with colours in half as many pixels
     each way below 90 and in all of them from 90.
4. **Strict.** Damaged and cut-off files are errors, as in Go, rather than as much as could be read. Nothing in a
   file stops the program: 6,000 damaged files, those of PNGs with their checksums put right, were read or
   refused, and 990 of them came out the same on JavaScript.
5. **A limit on pixels,** 100 million unless told, as a file of a few bytes can say it's 65535 by 65535. A PNG
   is decompressed only up to the size its pixels take.
6. **One loop for each scan of a JPEG,** a step for each number read, with the coefficients as its state. Loops
   in it for blocks would be clearer, but on JavaScript an array that's the state of a loop in another is copied for
   each (`js/owned.rs`).

## Speed

Milliseconds for a photo of 1000 by 667 pixels (best of 3):

| | Native | JavaScript |
| --- | --- | --- |
| `decode` a JPEG | 40 | 1400 |
| `decode` a PNG | 33 | 510 |
| `to_jpeg` | 28 | 750 |
| `to_png` | 250 | 1200 |
| `Image.resize` to 400 by 266 | 18 | 290 |

This is what these made faster in the compiler, for every program:

- **On JavaScript, `+`, `as`, `xs[i]` and shifts on small whole numbers** return at once when the result fits. `as` made a
  `BigInt` of each number before. Reading `bytes` has a function of its own, as one that's given many kinds of array is slow.
- **A loop that starts from `[]` and reads what it's made so far** (`out.push(row[i] + out[i - 4])`) now has a known type for what it
  reads. It didn't, so on JavaScript each step copied the array.

## Later

- GIF, all of its pictures; WebP, at least lossless.
- EXIF's orientation, as a field of `Info`.
- Progressive JPEGs written, and codes made to fit.
