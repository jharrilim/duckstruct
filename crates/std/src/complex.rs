//! Standard library `complex` module (`use complex::{ Complex, i }`): complex numbers of two `f64`s, with
//! the operators, and the functions that go beyond the real numbers (`sqrt`, `exp`, `ln`, `pow`, the
//! trigonometric and the hyperbolic ones), on both backends. Written in Duckstruct over `math`'s, with no
//! leaves of its own, so the last digits differ between platforms where `math`'s do. See
//! docs/design/complex.md.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/complex.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "complex",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
