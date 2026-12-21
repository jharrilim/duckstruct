//! Standard library `hex` module (`use hex::{ encode, decode, HexError }`): bytes as hex text
//! and back (see docs/design/data-formats.md). Written in Duckstruct, with no leaves, so it's
//! the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/hex.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "hex",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
