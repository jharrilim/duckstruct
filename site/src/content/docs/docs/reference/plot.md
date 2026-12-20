---
title: plot
description: Charts as SVG - lines, dots, bars and histograms, with axes, ticks, a legend and a title.
---

```duckstruct nocheck
use plot::{ Chart }
```

`plot` is a builtin module, on both backends: `use plot::...` means this one, not a
`plot.ds` of your own. It makes a chart as an SVG document, a `string`. A browser shows
an SVG as it is, and so do most Markdown viewers and image tools. Write one to a file with
[`file::write`](../file/) in a native program, or put it in a page's HTML.

A `Chart` is built up with methods, each giving a new chart, and `to_svg()` writes it:

```duckstruct
use plot::{ Chart }

let days = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
let svg = Chart::of(640, 320)
  .title("Requests by day")
  .y_label("requests")
  .bar("last week", days, [12000, 15000, 14200, 16800, 18100, 9000, 7600])
  .bar("this week", days, [13100, 16400, 15800, 17200, 21000, 9900, 8800])
  .to_svg()
print(svg.starts_with("<svg"))   // true
```

![A bar chart of requests by day, last week and this week side by side](/duckstruct/charts/requests-by-day.svg)

| Method | Gives |
| --- | --- |
| `Chart::of(width, height)` | an empty chart, in pixels; 640 by 400 by default |
| `c.title(text)` | the chart with a title above it |
| `c.x_label(text)`, `c.y_label(text)` | the chart with what each axis measures written beside it |
| `c.line(name, xs, ys)` | the chart with a line through the points (`xs[i]`, `ys[i]`), in order |
| `c.scatter(name, xs, ys)` | the chart with a dot at each point |
| `c.bar(name, labels, values)` | the chart with a bar for each label |
| `c.histogram(name, values, bins)` | the chart with the values counted into `bins` bins of equal width, 20 by default |
| `c.to_svg()` | the chart as an SVG document |

## Series

- **Lines and dots** take numbers for both axes. A `nan` in a line leaves a gap there, as a
  missing reading should; a dot with a `nan` isn't drawn.
- **Bars** take a label for each value. Several bar series stand side by side under each
  label, which are the first bar series' labels.
- **A histogram** counts the values as [`stats::histogram`](../stats/#histograms) does, and
  draws each bin as a bar from its lower edge to its upper one.
- **Bars and the rest don't mix:** bars have labels along the x axis, and lines, dots and
  histograms numbers, so a chart with both stops the program, saying so. A line over a
  histogram is fine.
- **At most 8 series,** each in its own colour, in a fixed order, so a series keeps its colour
  when another is added after it. Past 8, colours start to look alike: put the smaller
  series in an "Other" one, or make more charts. Dots stay easy to tell apart up to 3 series.

## Time series

Lines take numbers, so a [time series](../stats/#time-series) goes on a chart as hours (or
days) from its start:

```duckstruct
use plot::{ Chart }
use stats::{ Period }
use stats

// Response times through a day, every 10 minutes, as (time, ms).
let start = 1710028800000.0   // midnight UTC, 10 March 2024
let times = for k in 0..144 { start + (k as f64) * 600000.0 }
let took = for k in 0..144 { 80 + (k % 24) * 3 + (if k > 60 && k < 90 { 60 } else { 0 }) }

let hourly = stats::resample(times, took, Period::Hour, utc=true)
let hours = for b in hourly { (b.start - start) / 3600000.0 }
let svg = Chart::of(640, 320)
  .title("Response time")
  .x_label("hour (UTC)")
  .y_label("ms")
  .line("mean", hours, for b in hourly { stats::mean(b.values) })
  .line("95th percentile", hours, for b in hourly { stats::quantile(b.values, 0.95) })
  .to_svg()
print(svg.length() > 0)   // true
```

![A line chart of mean and 95th-percentile response time through a day](/duckstruct/charts/response-time.svg)

## How a chart looks

- **The value axis starts and ends on a tick,** and takes in 0 wherever there are bars, so a
  bar's length is its value. Ticks are round numbers: 1, 2 or 5 times a power of ten, about
  one every 50 pixels. Past 9,999 they're written short (10K, 2.5M, 1B, 1T), all in one
  style, and under that in full, with commas (1,500).
- **The x axis** of lines, dots and histograms runs from the smallest value to the largest.
  Its ticks are written short from a million. A bar's label too wide for its space is cut
  short with `…`; where not even 4 characters fit, only every so many bars are labelled.
- **Marks:** lines are 2 pixels wide; dots are 8 across, ringed in the background colour so
  they show where they overlap; bars are at most 24 pixels wide, rounded at the end away from
  0; histogram bars sit 2 pixels apart.
- **A legend** names the series, above the chart, once there are two or more. One series
  needs none: the title says what it is.
- **Hovering** over a dot, a bar or a point of a line shows its values, through SVG's own
  `<title>`. A line of more than 200 points has none on its points.
- **Dark mode:** the SVG carries both colour sets, and a viewer in dark mode gets the dark
  one, chosen for the dark background rather than inverted.
- **Text is escaped:** a name or label with `<`, `&` or quotes shows as written.

The same chart gives the same text on both backends, to the byte: tick values are worked out
as whole numbers times powers of ten, and positions are rounded to a hundredth of a pixel.
