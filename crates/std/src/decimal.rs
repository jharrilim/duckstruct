//! Standard library `decimal` module (`use decimal::{ Decimal, Rounding }`): exact numbers in base 10, for
//! money and anything else where `0.1 + 0.2` has to be `0.3`, on both backends. Written in Duckstruct over
//! `big`'s whole numbers, with no leaves of its own. See docs/design/decimal.md.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/decimal.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "decimal",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
