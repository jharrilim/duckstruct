//! Standard library `csv` module (`use csv::{ parse, records, write, CsvError }`): rows of
//! comma-separated values, by RFC 4180 (see docs/design/data-formats.md). Written in
//! Duckstruct, with no leaves, so it's the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/csv.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "csv",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
