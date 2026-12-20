---
title: stats
description: Descriptive statistics over arrays of numbers - means, medians, quantiles, spreads, correlations, ranks and histograms - and the normal distribution.
---

```duckstruct nocheck
use stats
```

`stats` is a builtin module, on both backends: `use stats` means this one, not a
`stats.ds` of your own. Its functions are called through the module's name,
`stats::mean(xs)`, since names like `min`, `max` and `sum` are wanted for other things.
Each takes an array of any [number type](../../core-types/#numbers) and works in `f64`s,
so `stats::mean([1, 2])` is `1.5`.

| Function | Gives |
| --- | --- |
| `sum(xs)` | the sum of the values |
| `mean(xs)` | the arithmetic mean |
| `min(xs)`, `max(xs)` | the smallest or largest value |
| `median(xs)` | the middle value, or the mean of the two middle ones |
| `quantile(xs, q)` | the value below which a fraction `q` (from 0 to 1) of the values lie |
| `quantiles(xs, qs)` | `quantile` for each of `qs`, as an array, sorting once |
| `mode(xs)` | the most common value; of several as common, the smallest |
| `sample_variance(xs)`, `sample_stddev(xs)` | the variance of a sample, dividing by `n - 1`, and its square root |
| `population_variance(xs)`, `population_stddev(xs)` | the variance of the values themselves, dividing by `n`, and its square root |
| `sample_covariance(xs, ys)`, `population_covariance(xs, ys)` | the covariance of pairs `xs[i]`, `ys[i]`, dividing by `n - 1` or by `n` |
| `correlation(xs, ys)` | Pearson's correlation coefficient, from -1 to 1 |
| `rank_correlation(xs, ys)` | Spearman's rank correlation: Pearson's of the values' ranks |
| `rank(xs)` | each value's rank, 1 for the smallest, ties sharing the mean of their ranks |
| `zscore(xs)` | how many population standard deviations each value is from the mean |
| `cumulative_sum(xs)` | the running sum: element `i` is the sum up to and including `xs[i]` |
| `histogram(xs, bins)` | a `Histogram` of `bins` bins of equal width over the values' range |
| `histogram_with(xs, edges)` | a `Histogram` over the bins between the given `edges` |
| `normal_pdf(x, mean, sd)` | the normal distribution's density at `x` |
| `normal_cdf(x, mean, sd)` | the chance that a normal value is at most `x` |
| `normal_quantile(p, mean, sd)` | the `x` whose `normal_cdf` is `p`: its inverse |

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

## The rules

- **An empty array** gives `nan`, or `[]` from the functions that give an array.
- **A `nan` among the values** gives `nan`, or an array of `nan`s: a value that's
  missing makes an answer that would be wrong without it. Leave such values out first with
  `for x in xs where x == x { x }`. `cumulative_sum` gives `nan` from the `nan` on.
- **Too few values to say:** `sample_variance`, `sample_stddev` and `sample_covariance`
  of one value are `nan`, and so is `correlation` when either array's values are all
  the same.
- **A bad argument** stops the program, as an index out of range does: a `q` outside 0
  to 1, two arrays of different lengths, fewer than one bin, or edges that don't go up.

## How they're worked out

The functions are written in Duckstruct, so both backends give the same digits.

- **Sums are compensated** (Neumaier's way): each addition's rounding error is kept and
  added back, so `stats::sum([0.1, 0.2, 0.3])` is `0.6` where adding in a loop gives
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

## Histograms

A `Histogram` is the pair a chart needs: `edges`, an array of `f64`s, and `counts`, an
array of `i32`s, one fewer. `counts[k]` values fell from `edges[k]` up to, not including,
`edges[k + 1]`; the last bin includes its top edge, so the largest value is counted.

```duckstruct
use stats

let h = stats::histogram([1, 2, 2, 3, 3, 3, 4], 3)
print(h.edges)    // [1, 2, 3, 4]
print(h.counts)   // [1, 2, 4]

let ages = stats::histogram_with([3, 17, 25, 40, 71], [0, 18, 65, 120])
print(ages.counts)   // [2, 2, 1]
```

`histogram(xs, bins)` spreads its bins evenly from the smallest value to the largest, as
NumPy's `histogram` does. Values that aren't finite (`nan` and the infinities) aren't
counted. With no values the range is 0 to 1, and when every value is the same `v`, from
`v - 0.5` to `v + 0.5`.

`histogram_with(xs, edges)` takes the edges, which must go up; values outside them, and
`nan`s, aren't counted.

## Distributions

`normal_pdf`, `normal_cdf` and `normal_quantile` are the normal (Gaussian) distribution's
density, cumulative distribution and its inverse. `mean` and `sd` (the standard deviation)
are optional, 0 and 1 by default: the standard normal distribution.

```duckstruct
use stats

print(stats::normal_cdf(1.96))                        // 0.9750021048517795
print(stats::normal_quantile(0.975))                  // 1.9599639845400534
print(stats::normal_pdf(0))                           // 0.3989422804014327
print(stats::normal_cdf(130, mean=100, sd=15))        // 0.9772498680518208: an IQ of 130 is in the top 2.3%
print(stats::normal_quantile(0.9, mean=100, sd=15))   // 119.22327348316901
```

- **`normal_cdf`** is `0.5 * erfc(-z / √2)`, with [`erfc`](../math/#methods) from `math`,
  so its lower tail keeps its precision: `normal_cdf(-10)` is about `7.6e-24`, not `0`.
  Far out, the rounding of `z / √2` grows: at ten standard deviations it's about `1e-14`
  of the answer.
- **`normal_quantile`** is Wichura's AS 241 algorithm, what R's `qnorm` uses, to within a
  couple of ulps. `p` of 0 gives `-infinity` and 1 `infinity`; a `p` outside 0 to 1 stops
  the program.
- **A standard deviation** must be above 0, or the program stops.
- **Precision:** `normal_pdf`, and `normal_cdf` away from 0, use `exp`, so their last
  digit can differ between backends as `exp`'s does. `normal_quantile` is arithmetic only for
  `p` from 0.075 to 0.925, so the same on every platform there; outside, it uses `ln`.

To draw random values from a distribution, use [`random::normal` and
`random::exponential`](../random/).

## Moving averages

A moving average is a mean over each window of the array, which arrays already have:

```duckstruct
use stats

let prices = [10, 11, 13, 12, 15]
print(for w in prices.windows(3) { stats::mean(w) })   // [11.333333333333334, 12, 13.333333333333334]
```
