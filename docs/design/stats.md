# The `stats` module

Status: built: descriptive statistics and histograms, distributions, and time series. Asked for in
[#70](https://github.com/jharrilim/duckstruct/issues/70).

## Decisions

1. **A module, called through its name:** `use stats`, then `stats::mean(xs)`. Names like
   `sum`, `min`, `max` and `mode` are too common to take as array methods or to import bare.
2. **Written in Duckstruct, with no leaves,** so the two backends can't disagree: a sum
   is the same additions in the same order on both.
3. **Any number type in, `f64` out.** Each function takes `[number]` and converts once.
4. **Exact where it's cheap:**
   - sums are compensated (Neumaier);
   - variances take two passes, with the correction for the mean's rounding;
   - correlations come from the deviations, not from sums of squares.

   On 300 random values spanning twelve orders of magnitude, each result was the exactly
   rounded one (checked with Python's `fractions`), where NumPy's correlation was an ulp off.
5. **Say which one:** `sample_variance` and `population_variance` (and stddev, covariance)
   rather than a `variance` whose divisor a reader has to look up. `zscore` uses the
   population's, as SciPy's does.
6. **Quantiles interpolate linearly** (NumPy's default, R's type 7), with NumPy's `lerp`, so
   each result lies between its neighbours and is exact at both ends.
7. **The rules:**
   - an empty array or a `nan` gives `nan`, not an `Option`: statistics chain, and `nan`
     is what NumPy and pandas give;
   - a bad argument that isn't data (a `q` outside 0 to 1, lengths that differ) stops the
     program, as `random::int`'s do;
   - a histogram leaves out values it can't place, as NumPy's does.
8. **Moving averages need no function:** `for w in xs.windows(n) { stats::mean(w) }`.

## Distributions (step 2)

- **`erf` and `erfc` are `Math` methods,** where [#64](https://github.com/jharrilim/duckstruct/issues/64)
  asks for them. JavaScript has neither, so they're fdlibm's rational approximations (Go's
  `math.Erf`) written in Duckstruct.
  - Measured against mpmath over 3000 values: within 0.76 ulp for `erf` and 2.9 for
    `erfc`. The worst `erfc` is near 0.84, where fdlibm's own `1 - (0.5 + ...)` cancels.
  - Below 1.25 they're arithmetic only, the same on each backend.
  - Above, they call `exp` twice, and 91 of the 3000 differed in the last digit between
    JavaScript's `exp` and the C library's.
- **`stats::normal_pdf`, `normal_cdf` and `normal_quantile`:**
  - `mean` and `sd` are optional parameters.
  - `normal_cdf` is `0.5 * erfc(-z / √2)`, accurate far into the lower tail. Rounding `z / √2` costs
    about 1e-14 relative at ten standard deviations, as SciPy's does.
  - `normal_quantile` is AS 241 in Go's `Erfinv` scaling, applied to `p` itself rather than
    `2p - 1` so small `p` keep their digits. It's within 2.5 ulps, and needs no `exp`, so
    it's the same on both backends from 0.075 to 0.925.
- **`random::normal` and `random::exponential`:** Box-Muller and the inverse CDF, over
  `float()`, as #64 asked. They have no seed, as the rest of `random`.

## Time series (step 3)

- **The series is two arrays,** times (ms since 1970) and values, as a program usually has
  them, rather than a new type. A DataFrame (#69) can give its columns.
- **`resample` gives buckets, not a statistic:** `Bucket { start, values }`, every period
  from the first to the last, empty ones included, and a program applies whatever it wants.
  That's one function in place of a `resample_mean`, `resample_sum`, ..., and it needs no
  function-typed parameter.
- **`rolling` gives each value's window** (time - ms, time], pandas' default, for the same
  reason.
- **A `Period` enum and `every`,** not a pandas-style `"15min"` string: a typo is a compile
  error. Days, weeks, months and years count in the calendar from fixed starts (1970-01-01,
  the Monday after, year 0), so `every=3` months gives quarters. Periods within a day count
  from midnight.
- **Local time by default, `utc=true` to opt out,** with `time`'s rules where clocks change:
  - Periods of a day or more are the calendar's, through `DateTime::of`, so a midnight the
    clocks skip is left out (two would start together).
  - Shorter ones cut the clock time within the instant's own offset and step on by their
    length. So the repeated hour when clocks go back is two periods, and a skipped one
    none.
  - Where the offset changes by less than the period (Lord Howe's half hour), the period
    the change falls in starts at the change, found by a binary search over minutes.
- **Checked against pandas** on 1,000 times through 2024 and around the changes. The two
  backends' output was the same in 7 zones, and pandas' was the same in 5. The other two
  are Lord Howe and Chatham, whose offsets change by 30 and 45 minutes. There pandas keeps
  hourly bins an hour long across the change, so they start at :30 and :15 after it; ours
  stay on the clock's hours.

## Later steps

- **DataFrame columns** ([#69](https://github.com/jharrilim/duckstruct/issues/69)):
  `describe` is these functions applied per column.
