//! Standard library `term` module (`use term::{ raw, keys, size, Key }`): the terminal, for
//! programs that draw on it (see docs/design/terminal.md). Native only.
//!
//! - `__term(what)`: `term.c`'s `ds_term`. 0 puts the terminal in raw mode (1, or 0 if stdin
//!   isn't a terminal), 1 puts it back (1, or 0 if it wasn't raw), and 2 and 3 are its rows and
//!   columns (0 if there's no terminal).
//!
//! Keys are read from `os::stdin` and decoded here, in Duckstruct; what draws on the screen is
//! text with escape codes, written as any other.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/term.ds");

/// `__term(what)`: a number.
fn term_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::number())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "term",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[ExternalDescriptor {
    name: "__term",
    backends: BackendSet::LLVM,
    signature: term_ty,
  }],
};
