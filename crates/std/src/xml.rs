//! Standard library `xml` module (`use xml::{ parse, stringify, Document, Element, Node, XmlError }`):
//! XML 1.0 with namespaces, read into a tree and written from one (see
//! docs/design/data-formats.md). Written in Duckstruct, with no leaves, so it's the same on
//! both backends. It never reads anything outside the text it's given.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/xml.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "xml",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
