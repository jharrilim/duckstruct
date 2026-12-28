//! Standard library `gfx` module (`use gfx::{ Surface, Path, Color, Transform }`): drawing
//! into pixels. Paths are filled and stroked with anti-aliased edges, through an affine
//! transform and inside clip rectangles, blended over what's below, and written out as RGBA
//! bytes or a PNG. Written in Duckstruct, but for compressing a PNG, which the `compress` module's leaves do: a surface keeps what's drawn on it
//! as a list, and the pixels are worked out row by row when asked for. docs/design/gfx.md
//! says why.

use tycheck::typed_hir::Ty;

use crate::compress::{leaf, signature};
use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = concat!(
  include_str!("../ds/gfx.ds"),
  include_str!("../ds/gfx.native.ds")
);
/// JavaScript's works out what a shape covers, and the pixels, in `js/gfx.js`, several times faster than what Duckstruct
/// compiles to there.
const JS_SOURCE: &str = concat!(
  include_str!("../ds/gfx.ds"),
  include_str!("../ds/gfx.js.ds")
);

/// `__gfx_runs(cells, even_odd, dust)`: an object with a `Runs`' fields.
fn runs_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic, Ty::Boolean(None), Ty::number()],
    ret: Some(Box::new(Ty::Generic)),
  }
}

/// `__gfx_render(width, height, r, g, b, a, ops)`: the pixels, row by row, over a premultiplied
/// background.
fn render_ty() -> Ty {
  Ty::Function {
    params: [vec![Ty::number(); 6], vec![Ty::Generic]].concat(),
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "gfx",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: Some(JS_SOURCE),
  globals: &[],
  externals: &[
    leaf("__compress_deflate", || signature("bnn", 'b')),
    leaf("__compress_crc32", || signature("b", 'n')),
    ExternalDescriptor {
      name: "__gfx_runs",
      backends: BackendSet::JS,
      signature: runs_ty,
    },
    ExternalDescriptor {
      name: "__gfx_render",
      backends: BackendSet::JS,
      signature: render_ty,
    },
  ],
};
