//! Standard library `toml` module (`use toml::{ parse, stringify, TomlError }`): TOML 1.0
//! text read into a `Json` and written from one (see docs/design/data-formats.md). Written in
//! Duckstruct, with no leaves, so it's the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/toml.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "toml",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
