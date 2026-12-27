//! Standard library `unicode` module (`use unicode::{ graphemes, words, line_breaks }`): what's one
//! character to a person, where words are and lines may be broken, which way text is written, and its
//! normal forms (see docs/design/font.md). Written in Duckstruct, with no leaves, so it's the same on
//! both backends. `unicode_tables.ds` is made from Unicode's data by `unicode_tables.py`, beside it.

use crate::registry::{BackendSet, ModuleDescriptor};

// The tables' names have to be there before what uses them.
const SOURCE: &str = concat!(
  "use math::{ Math }\n",
  include_str!("../ds/unicode_tables.ds"),
  "\n",
  include_str!("../ds/unicode.ds")
);

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "unicode",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
