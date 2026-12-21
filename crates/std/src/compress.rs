//! Standard library `compress` module (`use compress::{ Gzip, Zlib, Deflate, CompressError,
//! crc32, adler32, Zip, ZipEntry, ZipFile, ZipError, Tar, TarEntry, TarFile, TarKind,
//! TarError }`): DEFLATE, the zlib and gzip formats around it, and zip and tar archives,
//! written in Duckstruct over those (see docs/design/compress.md).
//!
//! Native only (docs/design/targets.md): the LLVM backend implements the leaves by name in
//! `compress.c`, over zlib, bundled. `deflate` and `inflate` take a format: 0 for raw
//! DEFLATE, 1 for zlib, 2 for gzip. `inflate` gives empty bytes when what it's given can't
//! be decompressed, and then `failure` says why; after one that worked, it gives "".

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/compress.ds");

/// A leaf's signature, written with a letter for each type: `n`umber, `s`tring, `b`ytes.
fn signature(params: &str, ret: char) -> Ty {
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

const fn leaf(name: &'static str, signature: fn() -> Ty) -> ExternalDescriptor {
  ExternalDescriptor {
    name,
    backends: BackendSet::LLVM,
    signature,
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "compress",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    leaf("__compress_deflate", || signature("bnn", 'b')),
    leaf("__compress_inflate", || signature("bnn", 'b')),
    leaf("__compress_failure", || signature("", 's')),
    leaf("__compress_crc32", || signature("b", 'n')),
    leaf("__compress_adler32", || signature("b", 'n')),
  ],
};
