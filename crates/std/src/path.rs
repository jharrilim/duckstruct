//! Standard library `path` module (`use path`, then `path::join`, `path::parent`,
//! `path::filename`, `path::stem`, `path::extension`, `path::is_absolute`, `path::normalize`,
//! `path::matches`): `/`-separated paths taken apart and put together as text, on both
//! backends (docs/design/paths-and-platform.md). Written in Duckstruct, with no leaves: nothing
//! here reads the disk, so `normalize` takes `a/../b` to `b` even when `a` is a link, and what
//! needs the system (`os::absolute`, `file::glob`) is in the modules that have it.
//!
//! Wildcards, for `matches`: `*` is any run of characters but `/`, `**` as a whole part is any
//! number of parts, `?` is one character but `/`, `[abc]`, `[a-z]` and `[!abc]` are one of (or
//! none of) a set, and `\` makes the character after it plain. A part of a name that starts with
//! `.` fits only a pattern part that starts with `.`, as shells have it.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/path.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "path",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
