//! Standard library `dataframe` module (`use dataframe::{ DataFrame, Column }`): tables whose
//! columns are known by name as a program runs, on both backends. Written in Duckstruct, with no
//! leaves of its own. `T::to_table` and `T::from_table`, between a table and an array of a
//! program's struct, are written from the struct's declaration (`crates/hir/src/tables.rs`).

use crate::registry::{BackendSet, ModuleDescriptor};

/// JavaScript's: all but what's of `sqlite`, which is native only.
const JS_SOURCE: &str = include_str!("../ds/dataframe.ds");
const SOURCE: &str = concat!(
  include_str!("../ds/dataframe.ds"),
  include_str!("../ds/dataframe.native.ds")
);

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "dataframe",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[],
};
