//! Standard library `regex` module (`use regex::{ Regex, Match, RegexError }`): patterns
//! compiled once and matched against text, on both backends.
//!
//! Written in Duckstruct, with no recursion to overflow on a long pattern or text:
//!
//! - **Compiling** reads the pattern's characters in a `while` loop, with a stack of the
//!   groups still open, into a program of instructions (`Inst`). Jumps are relative, so a
//!   piece compiled once can be copied anywhere: `x{2,3}` is `x`'s instructions, three
//!   times over.
//! - **Matching** runs the program as a Pike VM: every thread of the program moves forward
//!   one character at a time, in order of priority, and a thread that reaches a state
//!   another already has at that position is dropped. So matching takes time in
//!   proportion to the text's length times the program's, whatever the pattern, and
//!   finds what a backtracking engine (Perl's, JavaScript's) would: the leftmost match,
//!   and among those the one the pattern prefers (greedy or lazy).
//!
//! Positions count characters (code points), as the string methods' do. Two leaves:
//! `__code_of(text)` and `__from_code(n)`, as the `json` module has them.
//!
//! `Regex::compile` is `__Regex__compile`: a path `Type::name` to a standard library type
//! names the module's item `__Type__name` (see `link.rs`). A `re"..."` literal calls
//! `__literal`, the pattern having been checked as the program was compiled (by
//! `hir::regex`, which reports the same errors at the same places as this parser).

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/regex.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "regex",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__code_of",
      backends: BackendSet::ALL,
      signature: string_to_code,
    },
    ExternalDescriptor {
      name: "__from_code",
      backends: BackendSet::ALL,
      signature: number_to_string,
    },
  ],
};

fn string_to_code() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::i32())),
  }
}

fn number_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}
