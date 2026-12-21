//! Standard library `plot` module (`use plot::{ Chart }`): charts as SVG text. A `Chart` is
//! built up with chained methods (`Chart::new(width, height)`, then `.title(..)`, `.line(..)`, `.bar(..)`, `.histogram(..)`),
//! each giving a new chart, and `to_svg()` writes it. Written in Duckstruct, with no leaves,
//! so both backends write the same text: tick values are whole numbers times powers of ten
//! built by multiplying, and coordinates are rounded to a hundredth of a pixel.
//! docs/design/plot.md says why it looks as it does.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/plot.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "plot",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
