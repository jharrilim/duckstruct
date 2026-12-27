//! Standard library `gfx` module (`use gfx::{ Surface, Path, Color, Transform }`): drawing
//! into pixels. Paths are filled and stroked with anti-aliased edges, through an affine
//! transform and inside clip rectangles, blended over what's below, and written out as RGBA
//! bytes or a PNG. Written in Duckstruct, but for compressing a PNG, which the `compress` module's leaves do: a surface keeps what's drawn on it
//! as a list, and the pixels are worked out row by row when asked for. docs/design/gfx.md
//! says why.

use crate::compress::{leaf, signature};
use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/gfx.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "gfx",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__compress_deflate", || signature("bnn", 'b')),
    leaf("__compress_crc32", || signature("b", 'n')),
  ],
};
