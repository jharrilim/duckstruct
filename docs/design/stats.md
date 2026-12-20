# The `stats` module

Status: step 1 built (descriptive statistics and histograms). Asked for in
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

## Later steps

- **Distributions:**
  - `erf`, `normal_pdf`, `normal_cdf`, and the normal quantile (its inverse);
  - samplers with `random`, beside [#64](https://github.com/jharrilim/duckstruct/issues/64).
- **Time series** on `time`'s `DateTime`:
  - bucketing timestamps by hour, day, week or month, and resampling with a function;
  - rolling windows over time rather than count;
  - date ranges from one time to another by a step.
- **DataFrame columns** ([#69](https://github.com/jharrilim/duckstruct/issues/69)):
  `describe` is these functions applied per column.
