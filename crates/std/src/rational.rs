//! Standard library `rational` module (`use rational::{ Rational }`): exact fractions, on both backends.
//! Written in Duckstruct over `big`'s whole numbers, with no leaves of its own. See docs/design/rational.md.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/rational.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "rational",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
