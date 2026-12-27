//! Standard library `woff` module (`use woff::{ unpack, WoffError }`): web fonts (WOFF and WOFF2)
//! made into the OpenType fonts they were packed from, for `font` to read (see
//! docs/design/font.md). Written in Duckstruct over `brotli`, with no leaves, so it's the same on
//! both backends. `font` doesn't use it, so programs without web fonts are no larger for it.

use crate::registry::{BackendSet, ModuleDescriptor};

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "woff",
  backends: BackendSet::ALL,
  source: include_str!("../ds/woff.ds"),
  js_source: None,
  globals: &[],
  externals: &[],
};
