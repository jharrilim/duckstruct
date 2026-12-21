---
title: plot
description: Charts as SVG - lines, dots, bars and histograms, with axes, ticks, a legend and a title.
tableOfContents:
  maxHeadingLevel: 4
---

Charts as SVG documents: lines, dots, bars and histograms, with axes, ticks, a legend and a
title. A chart is a `string`. A browser shows an SVG as it is, and so do most Markdown viewers
and image tools. Write one to a file with [`file::write`](../file/#write) in a native
program, or put it in a page's HTML.

```duckstruct nocheck
use plot::{ Chart }
```

**Backends:** both. `plot` is a builtin module: `use plot::...` means this one, not a
`plot.ds` of your own. A [`Chart`](#chart) is built up with methods, each returning a new
chart, and [`to_svg()`](#chartto_svg) writes it. The same chart returns the same text on both
backends, to the byte.

```duckstruct
use plot::{ Chart }

let days = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
let svg = Chart::new(640, 320)
  .title("Requests by day")
  .y_label("requests")
  .bar("last week", days, [12000, 15000, 14200, 16800, 18100, 9000, 7600])
  .bar("this week", days, [13100, 16400, 15800, 17200, 21000, 9900, 8800])
  .to_svg()
print(svg.starts_with("<svg"))   // true
```

![A bar chart of requests by day, last week and this week side by side](/duckstruct/charts/requests-by-day.svg)

## Index

### Types

| Name | Description |
| --- | --- |
| [`Chart`](#chart) | A chart: its size, title, axis labels and series. |
| [`Series`](#series) | One series of a chart: what's drawn, its name for the legend, and its data. |

## Types

### `Chart`

```duckstruct nocheck
pub struct Chart {
  width: f64,          // in pixels
  height: f64,
  title: string,
  x_label: string,
  y_label: string,
  series: [Series],
}
```

A chart: its size, title, axis labels and series. Make one with [`Chart::new`](#chartnew), add
to it with the methods below, each returning a new chart, and write it with
[`to_svg`](#chartto_svg).

#### `Chart.bar`

```duckstruct nocheck
f bar(self, name: string, labels: [string], values: [number]): Chart
```

Returns the chart with a bar for each label, as tall as its value.

Several bar series stand side by side under each label, which are the first bar series'
labels. See [Series and colours](#series-and-colours) for what can share a chart.

**Stops the program** when `labels` and `values` aren't the same length, or as
[Series and colours](#series-and-colours) says.

#### `Chart.histogram`

```duckstruct nocheck
f histogram(self, name: string, values: [number], bins: i32 = 20): Chart
```

Returns the chart with the values counted into `bins` bins of equal width.

It counts the values as [`stats::histogram`](../stats/#histogram) does, and draws each bin as
a bar from its lower edge to its upper one. A line over a histogram is fine.

**Stops the program** as [Series and colours](#series-and-colours) says.

```duckstruct
use plot::{ Chart }

let svg = Chart::new().title("Response times").x_label("ms")
  .histogram("requests", [12, 15, 15, 18, 22, 25, 31, 40, 41, 90], bins = 8)
  .to_svg()
print(svg.length() > 0)   // true
```

#### `Chart.line`

```duckstruct nocheck
f line(self, name: string, xs: [number], ys: [number]): Chart
```

Returns the chart with a line through the points (`xs[i]`, `ys[i]`), in order.

A `nan` in a line leaves a gap there, as a missing reading should. For a time series, see
[Time series](#time-series).

**Stops the program** when `xs` and `ys` aren't the same length, or as
[Series and colours](#series-and-colours) says.

#### `Chart.new`

```duckstruct nocheck
f new(width: number = 640, height: number = 400): Chart
```

Returns an empty chart of this size, in pixels. It's a function of the type, called as
`Chart::new(width, height)`.

**Stops the program** when the chart is smaller than 120 by 100 pixels.

#### `Chart.scatter`

```duckstruct nocheck
f scatter(self, name: string, xs: [number], ys: [number]): Chart
```

Returns the chart with a dot at each point (`xs[i]`, `ys[i]`). A dot with a `nan` isn't
drawn. Dots stay easy to tell apart up to 3 series.

**Stops the program** when `xs` and `ys` aren't the same length, or as
[Series and colours](#series-and-colours) says.

#### `Chart.title`

```duckstruct nocheck
f title(self, text: string): Chart
```

Returns the chart with a title above it.

#### `Chart.to_svg`

```duckstruct nocheck
f to_svg(self): string
```

Returns the chart as an SVG document. See [How a chart looks](#how-a-chart-looks).

#### `Chart.x_label`

```duckstruct nocheck
f x_label(self, text: string): Chart
```

Returns the chart with what the x axis measures written under it.

#### `Chart.y_label`

```duckstruct nocheck
f y_label(self, text: string): Chart
```

Returns the chart with what the y axis measures written beside it.

### `Series`

```duckstruct nocheck
pub enum Series {
  Line { name: string, xs: [f64], ys: [f64] },
  Scatter { name: string, xs: [f64], ys: [f64] },
  Bar { name: string, labels: [string], values: [f64] },
  Histogram { name: string, edges: [f64], counts: [i32] },
}
```

One series of a chart: what's drawn, its name for the legend, and its data. A chart's
[`line`](#chartline), [`scatter`](#chartscatter), [`bar`](#chartbar) and
[`histogram`](#charthistogram) add them.

## Notes

### Series and colours

- **Bars and the rest don't mix:** bars have labels along the x axis, and lines, dots and
  histograms numbers, so a chart with both stops the program, saying so. A line over a
  histogram is fine.
- **At most 8 series,** each in its own colour, in a fixed order, so a series keeps its colour
  when another is added after it. A 9th stops the program. Past 8, colours start to look
  alike: put the smaller series in an "Other" one, or make more charts. Dots stay easy to
  tell apart up to 3 series.

### Time series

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
let svg = Chart::new(640, 320)
  .title("Response time")
  .x_label("hour (UTC)")
  .y_label("ms")
  .line("mean", hours, for b in hourly { stats::mean(b.values) })
  .line("95th percentile", hours, for b in hourly { stats::quantile(b.values, 0.95) })
  .to_svg()
print(svg.length() > 0)   // true
```

![A line chart of mean and 95th-percentile response time through a day](/duckstruct/charts/response-time.svg)

### How a chart looks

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

The same chart returns the same text on both backends, to the byte: tick values are worked
out as whole numbers times powers of ten, and positions are rounded to a hundredth of a
pixel.

## See also

- [`stats`](../stats/): histograms, resampling and the rest of what goes on a chart.
- [`file`](../file/#write): writing a chart to a file.
