//! Standard library `stats` module (`use stats`, then `stats::mean`, `stats::quantile`,
//! `stats::histogram`, `stats::normal_cdf`, ...): descriptive statistics over arrays of
//! numbers, the normal distribution, and time series (`resample`, `rolling`, `periods`), on both
//! backends. Written in Duckstruct, with no leaves of its own, so both backends give the
//! same digits: sums are compensated (Neumaier), variances take the two-pass correction,
//! and quantiles interpolate as NumPy's default does. The rules for empty arrays, `nan`s
//! and bad arguments are at the top of `ds/stats.ds`.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/stats.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "stats",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
