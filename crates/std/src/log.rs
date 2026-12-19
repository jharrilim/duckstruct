//! Standard library `log` module (`use log::{ Logger, Level, Record, trace, debug, info,
//! warn, error, enabled }`): levels, structured fields, and lines on stderr (see
//! docs/design/logging.md).
//!
//! Written in Duckstruct, on both backends. Nothing changes once made: a `Logger` is a value
//! built by chained calls, and the process's settings come from `LOG` and `LOG_FORMAT`, read
//! once when the program starts (`__from_env`). Fields are any object, written through
//! `json::to_json`. Two leaves the backends implement by name:
//!
//! - `__log_env(name)`: an environment variable, `""` when it isn't set. `getenv` natively;
//!   `process.env` in JavaScript, `""` in a page.
//! - `__log_write(line)`: the line, and a line break, on stderr in one write. In
//!   JavaScript `console.error`, which in a page is the console.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = include_str!("../ds/log.ds");

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "log",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__log_env",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
    ExternalDescriptor {
      name: "__log_write",
      backends: BackendSet::ALL,
      signature: write_ty,
    },
  ],
};

/// `__log_env(name)`: the variable's value, or `""`.
fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__log_write(line)`: the line on stderr.
fn write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: None,
  }
}
