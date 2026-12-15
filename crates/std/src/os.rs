//! Standard library `os` module (`use os::{ env }`): what the program can learn from the
//! system it runs on. For now, its environment variables.
//!
//! - `__env_has(name)`: whether the variable is set (to anything, `""` included).
//! - `__env_get(name)`: its value, or `""` when it isn't set.
//!
//! Native only (docs/design/targets.md): `getenv`, on LLVM. Neither is worked out when
//! compiling: the environment is the one the program runs in. The module refuses an empty
//! name, and one with `=`, which no variable can have, before asking either leaf.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// The environment variable `name`'s value, or `None` when it isn't set. A name that's
// empty or holds `=` is never set.
pub f env(name: string): Option<string> =
  if name.length() == 0 || name.contains("=") { Option::None }
  else if __env_has(name) { Option::Some { value: __env_get(name) } }
  else { Option::None }
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "os",
  backends: BackendSet::LLVM,
  source: SOURCE,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__env_has",
      backends: BackendSet::ALL,
      signature: string_to_boolean,
    },
    ExternalDescriptor {
      name: "__env_get",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
  ],
};

fn string_to_boolean() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
