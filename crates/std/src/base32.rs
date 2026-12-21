//! Standard library `base32` module (`use base32::{ encode, decode, Base32Error }`): bytes as
//! base32 text and back, by RFC 4648 (see docs/design/data-formats.md). Written in Duckstruct,
//! with no leaves, so it's the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/base32.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "base32",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
