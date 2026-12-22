//! Standard library `html` module (`use html::{ escape, unescape, Template, TemplateError }`):
//! text made safe for HTML and back, and templates that escape what they're given by where
//! it lands in the HTML (see docs/design/html-templates.md). Written in Duckstruct, with no
//! leaves, so it's the same on both backends.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/html.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "html",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
