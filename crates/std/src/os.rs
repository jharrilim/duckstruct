//! Standard library `os` module (`use os::{ env, args, exit }`): the program and the system
//! it runs on: its environment variables, its arguments and its exit status (see
//! docs/design/process.md).
//!
//! - `__env_has(name)`: whether the variable is set (to anything, `""` included).
//! - `__env_get(name)`: its value, or `""` when it isn't set.
//! - `__os_arg_count()`, and `__os_arg(i)`: the arguments, from 0, without the program's name.
//! - `__os_exit(status)`: ends the program. `exit` has checked that it's a status.
//!
//! Native only (docs/design/targets.md). Nothing here is worked out when compiling: the
//! environment and the arguments are those the program runs with. The module refuses an empty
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

// The arguments the program was started with, without its own name. What isn't UTF-8 in one
// is replaced, as a string has to be.
pub f args(): [string] = for i in 0..__os_arg_count() { __os_arg(i).to_bytes().to_text_lossy() }

// Ends the program with `status`. The system keeps only its low 8 bits, so 256 would look
// like success: anything but a whole number from 0 to 255 is a mistake, and stops the program.
pub f exit(status: number) = {
  if !(status >= 0 && status <= 255 && status % 1 == 0) {
    __stop("an exit status is a whole number from 0 to 255, not " + status)
  }
  __os_exit(status)
}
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
    ExternalDescriptor {
      name: "__os_arg_count",
      backends: BackendSet::ALL,
      signature: arg_count_ty,
    },
    ExternalDescriptor {
      name: "__os_arg",
      backends: BackendSet::ALL,
      signature: arg_ty,
    },
    ExternalDescriptor {
      name: "__os_exit",
      backends: BackendSet::ALL,
      signature: exit_ty,
    },
  ],
};

fn string_to_boolean() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Boolean(None))),
  }
}

fn arg_count_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::Number(None))),
  }
}

fn arg_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn exit_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Number(None)],
    ret: Some(Box::new(Ty::Never)),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}
