//! Standard library `ui` module (`use ui::{ Ui, Theme, Typed }`): labels, buttons, checkboxes,
//! sliders, text to type into and lists to scroll, in a window (see docs/design/ui.md). Immediate: the program goes
//! through its whole interface each frame, and each widget gives the next `Ui` and what was done
//! with it. Written in Duckstruct over `window`, `gfx`, `font` and `unicode`, with no leaves. Native only,
//! as `window` is.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/ui.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "ui",
  backends: BackendSet::LLVM,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
