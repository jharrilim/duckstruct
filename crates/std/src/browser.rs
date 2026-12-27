//! Standard library `browser` module (`use browser::{ document }`): what a page has
//! (docs/design/browser.md). JavaScript only: a native program has no page.
//!
//! All of it is declared in the module's `extern "js"` block, by hand for now: there's nothing
//! here to run, and what the declarations say is what's written in the output.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/browser.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "browser",
  backends: BackendSet::JS,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
