//! Standard library `flags` module (`use flags::{ Flags, FlagError }`): a program's flags,
//! read from its arguments, and the help that says what they are (see
//! docs/design/flags.md). Written in Duckstruct, with no leaves, so it's the same on both
//! backends.
//!
//! A program declares its flags (`switch`, `option`, `number`, `many`), what's left after
//! them (`positional`) and its commands, then `parse`s `os::args()`. It reads `--name value`,
//! `--name=value`, `-v`, `-vx`, `-m value`, `-mvalue` and `--`, and `-h` or `--help` is
//! `FlagError::Help` with the help.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/flags.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "flags",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
