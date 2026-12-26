//! Standard library `rows` module (`use rows::{ Rows }`): many rows of floats of one length, kept
//! together in blocks, and their dot products with another, on both backends. Written in Duckstruct,
//! with two hidden array methods: `__dot_at`, and `__fetch`, which asks for memory before it's read
//! (docs/design/rows.md).

use crate::registry::{BackendSet, ModuleDescriptor};

// `__ROOM`: a block has room for this many numbers at least, and for a power of 2 of rows. As `f32`s
// it's 4 MB, from where the system is asked for pages of 2 MB: a processor finds what's in those sooner.
const SOURCE: &str = concat!("let __ROOM = 1048576\n", include_str!("../ds/rows.ds"));

// (JavaScript copies the whole of an array to add to it, so each row is a block there.)
const JS_SOURCE: &str = concat!("let __ROOM = 1\n", include_str!("../ds/rows.ds"));

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "rows",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[],
};
