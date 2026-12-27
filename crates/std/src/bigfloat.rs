//! Standard library `bigfloat` module (`use bigfloat::{ BigFloat }`): binary floats of any precision,
//! with the functions that `math` has for `f64`s, on both backends. Written in Duckstruct over `big`'s
//! whole numbers, with no leaves of its own. See docs/design/bigfloat.md.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/bigfloat.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "bigfloat",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
