//! Standard library `yaml` module (`use yaml::{ parse, parse_all, stringify, YamlError }`):
//! YAML 1.2 text read into a `Json` and written from one (see docs/design/data-formats.md).
//! Written in Duckstruct, with no leaves, so it's the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/yaml.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "yaml",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
