//! Standard library `tensor` module (`use tensor::{ Tensor }`): numbers with a shape, on both
//! backends. Written in Duckstruct, with two hidden array methods besides those of `rows`:
//! `__matmul`, which multiplies matrices, and `__laid`, which copies to another shape
//! (docs/design/tensors.md).

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/tensor.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "tensor",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
