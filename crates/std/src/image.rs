//! Standard library `image` module (`use image::{ info, decode, to_png, to_jpeg }`): what an image
//! file is and how big, and its pixels as `gfx`'s `Image`, from PNG and JPEG and back (see
//! docs/design/image.md). Written in Duckstruct, but for a PNG's DEFLATE and checksums, which the
//! `compress` module's leaves do, so it's the same on both backends.

use crate::compress::{leaf, signature};
use crate::registry::{BackendSet, ModuleDescriptor};

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "image",
  backends: BackendSet::ALL,
  source: include_str!("../ds/image.ds"),
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__compress_inflate", || signature("bnn", 'b')),
    leaf("__compress_failure", || signature("", 's')),
    leaf("__compress_crc32", || signature("b", 'n')),
  ],
};
