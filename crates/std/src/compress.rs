//! Standard library `compress` module (`use compress::{ Gzip, Zlib, Deflate, CompressError,
//! Decompressed, crc32, adler32, Zip, ZipEntry, ZipFile, ZipError, Tar, TarEntry, TarFile, TarKind,
//! TarError }`): DEFLATE, the zlib and gzip formats around it, and zip and tar archives,
//! written in Duckstruct over those (see docs/design/compress.md).
//!
//! The LLVM backend implements the leaves by name in `compress.c`, over zlib, bundled, and on
//! JavaScript they're `js/compress.js`, which gives the same bytes. `deflate` and `inflate` take a format: 0 for raw
//! DEFLATE, 1 for zlib, 2 for gzip. `inflate` gives empty bytes when what it's given can't
//! be decompressed, and then `failure` says why; after one that worked, it gives "".
//! `inflate_at` takes where to start before the format, and leaves what comes after the stream;
//! `used` then gives how many bytes it took (or, after either failed, -1, or -2 when the data
//! ended too soon).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/compress.ds");

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
pub(crate) fn signature(params: &str, ret: char) -> Ty {
  let ty = |c| match c {
    's' => Ty::String(None),
    'b' => Ty::Bytes(None),
    _ => Ty::number(),
  };
  Ty::Function {
    params: params.chars().map(ty).collect(),
    ret: Some(Box::new(ty(ret))),
  }
}

pub(crate) const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::ALL,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "compress",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__compress_deflate", || signature("bnn", 'b')),
    leaf("__compress_inflate", || signature("bnn", 'b')),
    leaf("__compress_inflate_at", || signature("bnnn", 'b')),
    leaf("__compress_used", || signature("", 'n')),
    leaf("__compress_failure", || signature("", 's')),
    leaf("__compress_crc32", || signature("b", 'n')),
    leaf("__compress_adler32", || signature("b", 'n')),
  ],
};
