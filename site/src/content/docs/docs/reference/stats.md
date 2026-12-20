---
title: stats
description: Descriptive statistics over arrays of numbers - means, medians, quantiles, spreads, correlations, ranks and histograms - the normal distribution, and time series.
tableOfContents:
  maxHeadingLevel: 4
---

Descriptive statistics over arrays of numbers (means, medians, quantiles, spreads,
correlations, ranks and histograms), the normal distribution, and time series.

```duckstruct nocheck
use stats
```

**Backends:** both. `stats` is a builtin module: `use stats` means this one, not a
`stats.ds` of your own. Its functions are called through the module's name,
`stats::mean(xs)`, since names like `min`, `max` and `sum` are wanted for other things.
Each takes an array of any [number type](../../core-types/#number-types) and works in `f64`s,
so `stats::mean([1, 2])` is `1.5`. What they return for an empty array, a `nan` or a bad
argument is in [The rules](#the-rules).

```duckstruct
use stats

let times = [12, 15, 11, 30, 14, 15, 13]

print(stats::mean(times))                       // 15.714285714285714
print(stats::median(times))                     // 14
print(stats::quantiles(times, [0.25, 0.75]))    // [12.5, 15]
print(stats::mode(times))                       // 15
print(stats::sample_stddev(times))              // 6.473388749701496
print(stats::rank([10, 20, 20, 30]))            // [1, 2.5, 2.5, 4]
print(stats::correlation([1, 2, 3], [2, 4, 7])) // 0.9933992677987828
print(stats::cumulative_sum([1, 2, 3]))         // [1, 3, 6]
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`correlation`](#correlation) | Returns Pearson's correlation coefficient of pairs `xs[i]`, `ys[i]`, from -1 to 1. |
| [`cumulative_sum`](#cumulative_sum) | Returns the running sum: element `i` is the sum up to and including `xs[i]`. |
| [`histogram`](#histogram) | Counts the values in `bins` bins of equal width over their range. |
| [`histogram_with`](#histogram_with) | Counts the values in the bins between the given `edges`. |
| [`max`](#max) | Returns the largest value. |
| [`mean`](#mean) | Returns the arithmetic mean. |
| [`median`](#median) | Returns the middle value, or the mean of the two middle ones. |
| [`min`](#min) | Returns the smallest value. |
| [`mode`](#mode) | Returns the most common value; of several as common, the smallest. |
| [`normal_cdf`](#normal_cdf) | Returns the chance that a value drawn from the normal distribution is at most `x`. |
| [`normal_pdf`](#normal_pdf) | Returns the normal distribution's density at `x`. |
| [`normal_quantile`](#normal_quantile) | Returns the `x` whose `normal_cdf` is `p`: its inverse. |
| [`period_start`](#period_start) | Returns the start of the period that the time `ms` is in. |
| [`periods`](#periods) | Returns the starts of the periods from the one `from` is in to the one `to` is in: a date range. |
| [`population_covariance`](#population_covariance) | Returns the covariance of the pairs `xs[i]`, `ys[i]` themselves, dividing by `n`. |
| [`population_stddev`](#population_stddev) | Returns the square root of `population_variance`. |
| [`population_variance`](#population_variance) | Returns the variance of the values themselves, dividing by `n`. |
| [`quantile`](#quantile) | Returns the value below which a fraction `q` of the values lie. |
| [`quantiles`](#quantiles) | Returns `quantile` for each of `qs`, as an array, sorting once. |
| [`rank`](#rank) | Returns each value's rank, 1 for the smallest. |
| [`rank_correlation`](#rank_correlation) | Returns Spearman's rank correlation: Pearson's correlation of the values' ranks. |
| [`resample`](#resample) | Groups the values by the period their time is in, as `Bucket`s. |
| [`rolling`](#rolling) | Returns, for each value, the values from the `ms` before its time. |
| [`sample_covariance`](#sample_covariance) | Returns the covariance of a sample of pairs `xs[i]`, `ys[i]`, dividing by `n - 1`. |
| [`sample_stddev`](#sample_stddev) | Returns the square root of `sample_variance`. |
| [`sample_variance`](#sample_variance) | Returns the variance of a sample, dividing by `n - 1`. |
| [`sum`](#sum) | Returns the sum of the values. |
| [`zscore`](#zscore) | Returns how many population standard deviations each value is from the mean. |

### Types

| Name | Description |
| --- | --- |
| [`Bucket`](#bucket) | The values in one period, from `start`, in the order of their times. |
| [`Histogram`](#histogram-type) | The edges of a histogram's bins, and how many values fell in each. |
| [`Period`](#period) | A length of calendar time to group by. |

## Functions

### `correlation`

```duckstruct nocheck
f correlation(xs: [number], ys: [number]): f64
```

Returns Pearson's correlation coefficient of pairs `xs[i]`, `ys[i]`, from -1 to 1: their
covariance over both standard deviations.

It's `nan` when either array's values are all the same.

**Stops the program** when `xs` and `ys` aren't the same length.

```duckstruct
use stats

print(stats::correlation([1, 2, 3], [2, 4, 7]))   // 0.9933992677987828
```

### `cumulative_sum`

```duckstruct nocheck
f cumulative_sum(xs: [number]): [f64]
```

Returns the running sum: element `i` is the sum up to and including `xs[i]`, compensated as
[`sum`](#sum) is. It's `nan` from a `nan` on.

```duckstruct
use stats

print(stats::cumulative_sum([1, 2, 3]))   // [1, 3, 6]
```

### `histogram`

```duckstruct nocheck
f histogram(xs: [number], bins: i32): Histogram
```

Counts the values in `bins` bins of equal width over their range, returned as a
[`Histogram`](#histogram-type).

The bins are spread evenly from the smallest value to the largest, as NumPy's `histogram`
does. Values that aren't finite (`nan` and the infinities) aren't counted. With no values the
range is 0 to 1, and when every value is the same `v`, from `v - 0.5` to `v + 0.5`.

**Stops the program** when `bins` is below 1.

```duckstruct
use stats

let h = stats::histogram([1, 2, 2, 3, 3, 3, 4], 3)
print(h.edges)    // [1, 2, 3, 4]
print(h.counts)   // [1, 2, 4]
```

### `histogram_with`

```duckstruct nocheck
f histogram_with(xs: [number], edges: [number]): Histogram
```

Counts the values in the bins between the given `edges`, returned as a
[`Histogram`](#histogram-type). Bin `k` is from `edges[k]` up to `edges[k + 1]`, the last bin
including its top edge. Values outside the edges, and `nan`s, aren't counted.

**Stops the program** when there are fewer than two edges, or they don't go up.

```duckstruct
use stats

let ages = stats::histogram_with([3, 17, 25, 40, 71], [0, 18, 65, 120])
print(ages.counts)   // [2, 2, 1]
```

### `max`

```duckstruct nocheck
f max(xs: [number]): f64
```

Returns the largest value.

### `mean`

```duckstruct nocheck
f mean(xs: [number]): f64
```

Returns the arithmetic mean. It builds on [`sum`](#sum), so it's compensated too.

### `median`

```duckstruct nocheck
f median(xs: [number]): f64
```

Returns the middle value, or the mean of the two middle ones. It's
[`quantile(xs, 0.5)`](#quantile).

### `min`

```duckstruct nocheck
f min(xs: [number]): f64
```

Returns the smallest value.

### `mode`

```duckstruct nocheck
f mode(xs: [number]): f64
```

Returns the most common value; of several as common, the smallest.

### `normal_cdf`

```duckstruct nocheck
f normal_cdf(x: number, mean: f64 = 0.0, sd: f64 = 1.0): f64
```

Returns the chance that a value drawn from the normal distribution is at most `x`: its
cumulative distribution. `mean` and `sd` (the standard deviation) are 0 and 1 by default: the
standard normal distribution.

It's `0.5 * erfc(-z / √2)`, with [`erfc`](../math/#methods) from `math`, so its lower tail
keeps its precision: `normal_cdf(-10)` is about `7.6e-24`, not `0`. Far out, the rounding of
`z / √2` grows: at ten standard deviations it's about `1e-14` of the answer. See
[Distributions](#distributions) for how its digits can differ between backends.

**Stops the program** when `sd` isn't above 0.

```duckstruct
use stats

print(stats::normal_cdf(1.96))                        // 0.9750021048517795
print(stats::normal_cdf(130, mean=100, sd=15))        // 0.9772498680518208: an IQ of 130 is in the top 2.3%
```

### `normal_pdf`

```duckstruct nocheck
f normal_pdf(x: number, mean: f64 = 0.0, sd: f64 = 1.0): f64
```

Returns the normal distribution's density at `x`: how likely values near `x` are. `mean` and
`sd` are 0 and 1 by default.

**Stops the program** when `sd` isn't above 0.

```duckstruct
use stats

print(stats::normal_pdf(0))   // 0.3989422804014327
```

### `normal_quantile`

```duckstruct nocheck
f normal_quantile(p: f64, mean: f64 = 0.0, sd: f64 = 1.0): f64
```

Returns the `x` whose `normal_cdf` is `p`: its inverse. `mean` and `sd` are 0 and 1 by
default.

It's Wichura's AS 241 algorithm, what R's `qnorm` uses, to within a couple of ulps. `p` of 0
returns `-infinity` and 1 `infinity`.

**Stops the program** when `p` is outside 0 to 1, or `sd` isn't above 0.

```duckstruct
use stats

print(stats::normal_quantile(0.975))                  // 1.9599639845400534
print(stats::normal_quantile(0.9, mean=100, sd=15))   // 119.22327348316901
```

### `period_start`

```duckstruct nocheck
f period_start(ms: number, period: Period, every: i32 = 1, utc: boolean = false): f64
```

Returns the start of the period that the time `ms` is in: the hour, day, week, month, or other
[`Period`](#period). `every` groups several periods at once; see
[Time series](#time-series).

**Stops the program** when `every` is below 1.

```duckstruct
use stats::{ Period }
use stats
use time::{ DateTime }

let start = stats::period_start(1710055800000, Period::Hour, utc=true)
print(DateTime::utc(start).to_iso())   // 2024-03-10T07:00:00.000Z
```

### `periods`

```duckstruct nocheck
f periods(from: number, to: number, period: Period, every: i32 = 1, utc: boolean = false): [f64]
```

Returns the starts of the periods from the one `from` is in to the one `to` is in: a date
range. Both are included; there are none when `to` is before `from`.

**Stops the program** when `every` is below 1.

```duckstruct
use stats::{ Period }
use stats
use time::{ DateTime }

for p in stats::periods(1710054000000, 1710064800000, Period::Hour, every=3, utc=true) {
  print(DateTime::utc(p).format("%H:%M"))   // 06:00, 09:00
}
```

### `population_covariance`

```duckstruct nocheck
f population_covariance(xs: [number], ys: [number]): f64
```

Returns the covariance of the pairs `xs[i]`, `ys[i]` themselves, dividing by `n`. See
[Sample or population](#how-theyre-worked-out).

**Stops the program** when `xs` and `ys` aren't the same length.

### `population_stddev`

```duckstruct nocheck
f population_stddev(xs: [number]): f64
```

Returns the square root of `population_variance`.

### `population_variance`

```duckstruct nocheck
f population_variance(xs: [number]): f64
```

Returns the variance of the values themselves, dividing by `n`, for when the values are all
there is. See [Sample or population](#how-theyre-worked-out).

```duckstruct
use stats

print(stats::population_variance([1, 2, 3, 4]))   // 1.25
print(stats::sample_variance([1, 2, 3, 4]))       // 1.6666666666666667
```

### `quantile`

```duckstruct nocheck
f quantile(xs: [number], q: f64): f64
```

Returns the value below which a fraction `q` of the values lie, `q` from 0 to 1. It
interpolates linearly between the two values on either side; see
[How they're worked out](#how-theyre-worked-out).

**Stops the program** when `q` is outside 0 to 1.

```duckstruct
use stats

print(stats::quantile([1, 2, 3, 4], 0.25))   // 1.75
```

### `quantiles`

```duckstruct nocheck
f quantiles(xs: [number], qs: [number]): [f64]
```

Returns `quantile` for each of `qs`, as an array, sorting once.

**Stops the program** when a `q` is outside 0 to 1.

### `rank`

```duckstruct nocheck
f rank(xs: [number]): [f64]
```

Returns each value's rank, 1 for the smallest. Equal values share the mean of the ranks they
span, as SciPy's `rankdata` does by default, which is what Spearman's correlation needs.

```duckstruct
use stats

print(stats::rank([10, 20, 20, 30]))   // [1, 2.5, 2.5, 4]
```

### `rank_correlation`

```duckstruct nocheck
f rank_correlation(xs: [number], ys: [number]): f64
```

Returns Spearman's rank correlation: Pearson's correlation of the values' ranks.

**Stops the program** when `xs` and `ys` aren't the same length.

```duckstruct
use stats

print(stats::rank_correlation([1, 2, 3, 4], [10, 20, 15, 40]))   // 0.8
```

### `resample`

```duckstruct nocheck
f resample(times: [number], values: [number], period: Period, every: i32 = 1, utc: boolean = false): [Bucket]
```

Groups the values by the period their time is in, as `Bucket`s: one
[`Bucket`](#bucket) for each period from the first time's to the last's, in order, empty
ones included, so a chart has no gaps.

Apply any statistic to each bucket's `values`; `stats::mean` of an empty one is `nan`. The
times don't need to be in order, and each bucket's values are in the order of their times.
How periods are counted is in [Time series](#time-series).

**Stops the program** when `times` and `values` aren't the same length, or `every` is below
1.

```duckstruct
use stats::{ Period }
use stats
use time::{ DateTime, Calendar }

// Requests: when each came (ms since 1970), and how long it took.
let times = [1710054000000, 1710055800000, 1710064800000, 1710140400000, 1710144000000]
let took = [120, 80, 95, 300, 140]

for b in stats::resample(times, took, Period::Day, utc=true) {
  print(DateTime::utc(b.start).format("%a %-d %b") + ": " + b.values.length() + " requests, median " + stats::median(b.values))
}
// Sun 10 Mar: 3 requests, median 95
// Mon 11 Mar: 2 requests, median 220
```

### `rolling`

```duckstruct nocheck
f rolling(times: [number], values: [number], ms: number): [[f64]]
```

Returns, for each value, the values from the `ms` before its time: those whose times are from
`time - ms` (left out) to its own time (included), as pandas' `rolling("3h")` does. The
windows are in the order of `times`, and the values in each in time order.

Apply a statistic to each for a moving average over time. For one over a number of values,
see [Moving averages](#moving-averages).

**Stops the program** when `ms` isn't above 0, or `times` and `values` aren't the same
length.

```duckstruct
use stats

let times = [1710054000000, 1710055800000, 1710064800000, 1710140400000, 1710144000000]
let took = [120, 80, 95, 300, 140]

for w in stats::rolling(times, took, 3600000 * 3) { print(stats::mean(w)) }   // 120, 100, 87.5, 300, 220
```

### `sample_covariance`

```duckstruct nocheck
f sample_covariance(xs: [number], ys: [number]): f64
```

Returns the covariance of a sample of pairs `xs[i]`, `ys[i]`, dividing by `n - 1`. It's `nan`
for one pair. See [Sample or population](#how-theyre-worked-out).

**Stops the program** when `xs` and `ys` aren't the same length.

```duckstruct
use stats

print(stats::sample_covariance([1, 2, 3], [1, 2, 4]))       // 1.5
print(stats::population_covariance([1, 2, 3], [1, 2, 4]))   // 1
```

### `sample_stddev`

```duckstruct nocheck
f sample_stddev(xs: [number]): f64
```

Returns the square root of `sample_variance`. It's `nan` for one value.

### `sample_variance`

```duckstruct nocheck
f sample_variance(xs: [number]): f64
```

Returns the variance of a sample, dividing by `n - 1` (Bessel's correction): an estimate of
the variance of what the values were drawn from. It's `nan` for one value. See
[Sample or population](#how-theyre-worked-out).

### `sum`

```duckstruct nocheck
f sum(xs: [number]): f64
```

Returns the sum of the values. The sum of none is `0`.

It's compensated (see [How they're worked out](#how-theyre-worked-out)), so
`stats::sum([0.1, 0.2, 0.3])` is `0.6` where adding in a loop returns
`0.6000000000000001`.

```duckstruct
use stats

print(stats::sum([0.1, 0.2, 0.3]))   // 0.6
```

### `zscore`

```duckstruct nocheck
f zscore(xs: [number]): [f64]
```

Returns how many population standard deviations each value is from the mean, as SciPy's
`zscore` does.

```duckstruct
use stats

print(stats::zscore([1, 2, 3]))   // [-1.224744871391589, 0, 1.224744871391589]
```

## Types

### `Bucket`

```duckstruct nocheck
pub struct Bucket { start: f64, values: [f64] }
```

The values in one period, from `start`, in the order of their times, as
[`resample`](#resample) returns them.

### `Histogram` (type)

```duckstruct nocheck
pub struct Histogram { edges: [f64], counts: [i32] }
```

The edges of a histogram's bins, and how many values fell in each: the pair a chart needs.
There's one more edge than count. `counts[k]` values fell from `edges[k]` up to, not
including, `edges[k + 1]`; the last bin includes its top edge, so the largest value is
counted.

### `Period`

```duckstruct nocheck
pub enum Period { Second, Minute, Hour, Day, Week, Month, Year }
```

A length of calendar time to group by, for [`period_start`](#period_start),
[`periods`](#periods) and [`resample`](#resample). A week starts on Monday.

## Notes

### The rules

- **An empty array** returns `nan`, or `[]` from the functions that return an array.
  [`sum`](#sum) of none is `0`.
- **A `nan` among the values** returns `nan`, or an array of `nan`s: a value that's
  missing makes an answer that would be wrong without it. Leave such values out first with
  `for x in xs where x == x { x }`. `cumulative_sum` returns `nan` from the `nan` on.
- **Too few values to say:** `sample_variance`, `sample_stddev` and `sample_covariance`
  of one value are `nan`, and so is `correlation` when either array's values are all
  the same.
- **A bad argument** stops the program, as an index out of range does: a `q` outside 0
  to 1, two arrays of different lengths, fewer than one bin, or edges that don't go up.

### How they're worked out

The functions are written in Duckstruct, so both backends return the same digits.

- **Sums are compensated** (Neumaier's way): each addition's rounding error is kept and
  added back, so `stats::sum([0.1, 0.2, 0.3])` is `0.6` where adding in a loop returns
  `0.6000000000000001`. `mean`, the variances, covariances and correlations build on it.
- **Variances take two passes:** the mean first, then the squared distances from it, with
  a correction for the mean's own rounding. This stays accurate where the one-pass formula
  (the mean of the squares less the square of the mean) loses every digit, as for values
  around a billion that differ by a little.
- **Sample or population:** a sample's variance divides by `n - 1` (Bessel's correction)
  to estimate the spread of what the values were drawn from; a population's divides by
  `n`, for when the values are all there is. Each has its own name, so a program says which
  it means: NumPy's `var` is the population's and Python's `statistics.variance` the
  sample's. `zscore` uses the population's, as SciPy's does.
- **Quantiles interpolate linearly:** the `q` quantile is at position `(n - 1) * q` of the
  sorted values, between the two values on either side. That's NumPy's and R's default
  (R's type 7), and Excel's `PERCENTILE.INC`. `median` is `quantile(xs, 0.5)`.
- **Ranks of equal values** are the mean of the positions they span, as SciPy's `rankdata`
  does by default, which is what Spearman's correlation needs.

### Distributions

[`normal_pdf`](#normal_pdf), [`normal_cdf`](#normal_cdf) and
[`normal_quantile`](#normal_quantile) are the normal (Gaussian) distribution's density,
cumulative distribution and its inverse. `mean` and `sd` (the standard deviation) are
optional, 0 and 1 by default: the standard normal distribution. A standard deviation must be
above 0, or the program stops.

- **Precision:** `normal_pdf`, and `normal_cdf` away from 0, use `exp`, so their last
  digit can differ between backends as `exp`'s does. `normal_quantile` is arithmetic only for
  `p` from 0.075 to 0.925, so the same on every platform there; outside, it uses `ln`.

To draw random values from a distribution, use [`random::normal` and
`random::exponential`](../random/).

### Time series

A time series is two arrays: the times, in milliseconds since 1970 as
[`time::now()`](../time/#now) returns them, and a value for each.
[`resample`](#resample), [`rolling`](#rolling), [`period_start`](#period_start) and
[`periods`](#periods) group them by calendar [periods](#period):

- **`every`** groups several periods at once: `every=15` minutes, `every=6` hours, or
  `every=3` months for quarters. Periods of less than a day count from midnight, so with
  `every=7` minutes the last one before midnight is 5 minutes long. Days count from 1 January
  1970, weeks from a Monday, and months and years from year 0, so quarters start in
  January, April, July and October, and `every=10` years in 2020.
- **Weeks start on Monday,** as ISO 8601 has them.
- **Periods are local** unless `utc=true`: see [Local time](#local-time).

### Local time

Periods are in the machine's local time unless `utc=true`, as a person reading the dates
would group them. Where the clocks change:

- **A day** starts at local midnight, so the day the clocks go forward is 23 hours long.
- **An hour the clocks skip** (2:00 to 3:00 when they go forward) has no period: it never
  happens.
- **An hour that happens twice** (1:00 to 2:00 when they go back) is two periods, one at each
  offset, so no period is two hours long.
- **Where the offset changes by less than an hour** (Lord Howe Island's half hour), periods
  stay on the clock's hours, and the one the change happens in starts at the change.

This was checked against pandas' `resample` for hours, 15 minutes, days, weeks, months and
quarters, over 1,000 times around the changes and through 2024, in New York, London,
Kolkata, Kathmandu and St John's: every bucket the same. In Lord Howe and Chatham, whose
offsets change by half an hour or 45 minutes, pandas keeps an hour an hour long across the
change, so its hours after it start at :30 or :15; here they start on the clock's hours.

Use `utc=true` for times that should group the same wherever the program runs, as on a
server.

### Moving averages

A moving average over a number of values, rather than [a time](#rolling), is a mean
over each window of the array, which arrays already have:

```duckstruct
use stats

let prices = [10, 11, 13, 12, 15]
print(for w in prices.windows(3) { stats::mean(w) })   // [11.333333333333334, 12, 13.333333333333334]
```

## See also

- [`random`](../random/): drawing values from the normal and exponential distributions.
- [`time`](../time/): `now()` and dates, for the times in a time series.
- [`plot`](../plot/): charts of histograms and time series.
- [`math`](../math/): `erf`, `erfc` and the other functions on numbers.
