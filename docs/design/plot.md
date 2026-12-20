# The `plot` module

Status: built (SVG). Asked for in [#71](https://github.com/jharrilim/duckstruct/issues/71).
The user docs are `site/src/content/docs/docs/reference/plot.md`.

## Decisions

1. **SVG text, in Duckstruct, with no leaves.** A chart is a `string`, so it works the same
   on both backends and needs nothing installed. Both backends must write the same bytes, so
   nothing goes through a platform function:
   - tick values are a whole number times a power of ten, and the powers are built by
     multiplying (`__pow10`), not with `pow` or `log10`;
   - coordinates are rounded to a hundredth of a pixel.

   `tests/programs/plot` prints whole SVGs and compares them on both backends.
2. **`Chart::of(width, height)` and chained methods,** each giving a new `Chart`, as the
   issue sketched. It's `of` rather than `new` because `new` is a keyword, and it matches
   `DateTime::of` and `Set::of`. The language has no struct update syntax, so each method
   rebuilds the chart through `__chart`.
3. **Series are an enum** (`Line`, `Scatter`, `Bar`, `Histogram`) in a chart's `series`
   array, drawn in layers: fills first, then lines, then dots on top.
4. **The look comes from a set of data-visualisation rules,** not taste:
   - **Colours:** 8 categorical colours in a fixed order, checked for colour-blind
     separation between neighbours, with dark-mode values of their own, so a series keeps
     its colour when others are added.
   - **Dark mode:** both colour sets go in a `<style>` with a `prefers-color-scheme` media
     query, so the SVG follows its viewer.
   - **Marks:** 2px lines; 8px dots with a 2px ring in the background colour; bars at most
     24px wide, with the end away from 0 rounded; 2px gaps between touching bars.
   - **Text and grid:** hairline grid and axis in greys, text in text colours rather than
     series colours, and a legend only for two or more series.
   - **One value axis,** never two.
   - **A 9th series stops the program** rather than repeat a colour.
   - **Tooltips:** `<title>` on each mark, the hover an SVG viewer gives for free.
5. **Ticks:** Heckbert's nice numbers (1, 2 or 5 × 10^k), about one per 50px vertically and
   80px horizontally. The value axis is widened to whole ticks and includes 0 when there are
   bars. Labels are compact (K, M, B, T) on an axis that reaches 10,000 (vertical) or a
   million (horizontal), with commas below that, one style per axis.
6. **Bars and numeric series don't mix:** the x axis is either bands of labels or numbers.
   Mixing them stops the program, with a message saying why.

## Later

- A time axis: ticks at round hours, days or months, labelled as dates, for
  `stats::resample`'s buckets, instead of hours since a start.
- A log scale, area and step lines, and value labels at line ends.
- PNG, once there's a rasteriser (#42) and text (#41).
- A terminal chart (braille or blocks), if it's cheap.
