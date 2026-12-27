//! Standard library `font` module (`use font::{ parse, Font, FontError }`): OpenType fonts,
//! and text shaped into their glyphs, measured, wrapped and made into a path for `gfx` to fill (see
//! docs/design/font.md). Written in Duckstruct over `unicode`, with no leaves, so it's the same on
//! both backends. `font_tables.ds` is made by `font_tables.py`, beside it. It takes a font file's
//! bytes, and never looks for fonts itself.

use crate::registry::{BackendSet, ModuleDescriptor};

// The tables' names have to be there before what uses them.
const SOURCE: &str = concat!(
  "use gfx::{ Path, Segment }\nuse math::{ Math }\nuse unicode\nuse unicode::{ Direction }\n",
  include_str!("../ds/font_tables.ds"),
  "\n",
  include_str!("../ds/font.ds")
);

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "font",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
