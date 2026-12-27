//! Standard library `brotli` module (`use brotli::{ decompress, BrotliError }`): unpacks what
//! Brotli (RFC 7932) packed. Written in Duckstruct with no leaves, so it's the same on both
//! backends. `brotli_tables.ds` is made by `brotli_tables.py`, beside it: Brotli's dictionary is
//! most of it, which is why this is a module of its own that only `woff` uses.

use crate::registry::{BackendSet, ModuleDescriptor};

// The tables' names have to be there before what uses them.
const SOURCE: &str = concat!(
  "use math::{ Math }\n",
  include_str!("../ds/brotli_tables.ds"),
  "\n",
  include_str!("../ds/brotli.ds")
);

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "brotli",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
