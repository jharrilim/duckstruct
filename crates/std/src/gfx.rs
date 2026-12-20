//! Standard library `gfx` module (`use gfx::{ Surface, Path, Color, Transform }`): drawing
//! into pixels. Paths are filled and stroked with anti-aliased edges, through an affine
//! transform and inside clip rectangles, blended over what's below, and written out as RGBA
//! bytes or a PNG. Written in Duckstruct, with no leaves: a surface keeps what's drawn on it
//! as a list, and the pixels are worked out row by row when asked for. docs/design/gfx.md
//! says why.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/gfx.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "gfx",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
