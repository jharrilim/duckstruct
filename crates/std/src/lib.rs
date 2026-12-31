//! Duckstruct standard library. Provides a prelude (top-level globals + builtin
//! functions, no `use` required) and importable modules (e.g. `file`).
//!
//! Adding a new module is a two-step change:
//!   1. Create `crates/std/src/<name>.rs` with `pub const DESCRIPTOR: ModuleDescriptor = ...;`
//!   2. Add a single line to the `register_stdlib!` invocation below.
//!
//! Adding a prelude global or external is a single-line change to the same invocation.
//! Externals register a `fn() -> Ty` signature (must be [`Ty::Function`]); see `prelude_print_ty`.
//!
//! Built-in methods on primitives (e.g. array `length`, `push`) are listed in
//! `primitive_methods::PRIMITIVE_METHODS` and passed through `TyCheck::infer_with_modules`
//! by the compiler driver; see `tycheck::primitive_methods` for descriptor types and
//! `function_ty_for_receiver` when adding a new receiver kind or method.

mod globals;
mod primitive_methods;
mod registry;

pub use browser::{members as browser_members, shown as browser_shown, words};
pub use globals::{
  external_functions_for_backend, external_signatures_for_backend, globals_for_backend,
};
pub use primitive_methods::PRIMITIVE_METHODS;
pub use registry::Backend;

/// A JavaScript runtime file, bundled into a program that calls into it (by `id`).
#[derive(Debug, Clone, Copy)]
pub struct JsRuntimeAsset {
  pub id: &'static str,
  pub source: &'static str,
}

/// Every JavaScript runtime file, in the order they're bundled. The JavaScript generator
/// records the ids a program uses.
pub static JS_RUNTIMES: &[JsRuntimeAsset] = &[
  // What ends a program that can't go on (`Duckstruct.Lib.stop`). Before the others, which
  // bring it with them.
  JsRuntimeAsset {
    id: "stop",
    source: include_str!("js/stop.js"),
  },
  // Trait method calls dispatched on a value's type (`Duckstruct.Lib.Traits`).
  JsRuntimeAsset {
    id: "traits",
    source: include_str!("js/traits.js"),
  },
  // The browser's objects, for `extern "js"` blocks (`Duckstruct.Lib.Host`).
  JsRuntimeAsset {
    id: "host",
    source: include_str!("js/host.js"),
  },
  // What crosses to the browser as something else, and back (`Duckstruct.Lib.Cross`).
  JsRuntimeAsset {
    id: "cross",
    source: include_str!("js/cross.js"),
  },
  // The classes that the browser wants of a program's functions (`Duckstruct.Lib.Classes`).
  JsRuntimeAsset {
    id: "classes",
    source: include_str!("js/classes.js"),
  },
  // `==` and `+` on values that may be arrays or objects, `xs[i]` and ranges
  // (`Duckstruct.Lib.Values`).
  JsRuntimeAsset {
    id: "values",
    source: include_str!("js/values.js"),
  },
  // Array methods whose meaning differs from JavaScript's (`Duckstruct.Lib.Primitive.List`).
  JsRuntimeAsset {
    id: "primitive_list",
    source: include_str!("js/primitive/list.js"),
  },
  // String methods counting characters (`Duckstruct.Lib.Primitive.Str`).
  JsRuntimeAsset {
    id: "primitive_string",
    source: include_str!("js/primitive/string.js"),
  },
  // Bytes methods, and making bytes (`Duckstruct.Lib.Primitive.Bytes`).
  JsRuntimeAsset {
    id: "primitive_bytes",
    source: include_str!("js/primitive/bytes.js"),
  },
  // Maps (`Duckstruct.Lib.Primitive.Map`).
  JsRuntimeAsset {
    id: "primitive_map",
    source: include_str!("js/primitive/map.js"),
  },
  // Channels (`Duckstruct.Lib.Primitive.Channel`).
  JsRuntimeAsset {
    id: "primitive_channel",
    source: include_str!("js/primitive/channel.js"),
  },
  // The `json` module's `parse` through `JSON.parse` (`Duckstruct.Lib.Json`). After
  // `traits`, whose `tag` it uses.
  JsRuntimeAsset {
    id: "json",
    source: include_str!("js/json.js"),
  },
  // Tasks that can be cancelled (`Duckstruct.Lib.Tasks`). Before `time`, which looks for it.
  JsRuntimeAsset {
    id: "tasks",
    source: include_str!("js/tasks.js"),
  },
  // The `time` module's timer (`Duckstruct.Lib.Time`).
  JsRuntimeAsset {
    id: "time",
    source: include_str!("js/time.js"),
  },
  // The `gfx` module's pixels (`Duckstruct.Lib.Gfx`).
  JsRuntimeAsset {
    id: "gfx",
    source: include_str!("js/gfx.js"),
  },
  // The `window` module's leaves, over a canvas (`Duckstruct.Lib.Window`). After `tasks` too.
  JsRuntimeAsset {
    id: "window",
    source: include_str!("js/window.js"),
  },
  // The `audio` module's leaves, over Web Audio (`Duckstruct.Lib.Audio`).
  JsRuntimeAsset {
    id: "audio",
    source: include_str!("js/audio.js"),
  },
  // The `websocket` module's leaves (`Duckstruct.Lib.WebSocket`). After `tasks` too.
  JsRuntimeAsset {
    id: "websocket",
    source: include_str!("js/websocket.js"),
  },
  // The `base64` module's fast path, over the engine's own base64 (`Duckstruct.Lib.Base64`).
  JsRuntimeAsset {
    id: "base64",
    source: include_str!("js/base64.js"),
  },
  // The `compress` module's leaves, which natively are zlib's (`Duckstruct.Lib.Compress`).
  JsRuntimeAsset {
    id: "compress",
    source: include_str!("js/compress.js"),
  },
  // What the `math` module has and JavaScript's `Math` doesn't (`Duckstruct.Lib.Math`).
  JsRuntimeAsset {
    id: "math",
    source: include_str!("js/math.js"),
  },
  // The `random` module's leaf, over `crypto.getRandomValues` (`Duckstruct.Lib.Random`).
  JsRuntimeAsset {
    id: "random",
    source: include_str!("js/random.js"),
  },
  // The `big` module's arithmetic, over JavaScript's `BigInt` (`Duckstruct.Lib.Big`).
  JsRuntimeAsset {
    id: "big",
    source: include_str!("js/big.js"),
  },
  // The `crypto` module's hashes, in pure JavaScript (`Duckstruct.Lib.Crypto`).
  JsRuntimeAsset {
    id: "crypto",
    source: include_str!("js/crypto.js"),
  },
  // Looking for SHA-1's collision attacks, for that (`Duckstruct.Lib.Sha1dc`).
  JsRuntimeAsset {
    id: "sha1dc",
    source: include_str!("js/sha1dc.js"),
  },
  // Whose turn it is among a file's tests (`Duckstruct.Lib.Testing`).
  JsRuntimeAsset {
    id: "testing",
    source: include_str!("js/testing.js"),
  },
];

/// The runtime files with these ids, concatenated in bundling order, each once: with `stop`
/// if any of them calls it.
pub fn js_runtime_for_ids(ids: &std::collections::HashSet<&'static str>) -> String {
  let wanted = |rt: &&JsRuntimeAsset| ids.contains(rt.id);
  let stops = JS_RUNTIMES
    .iter()
    .filter(wanted)
    .any(|rt| rt.source.contains("Duckstruct.Lib.stop"));
  let mut out = String::new();
  for rt in JS_RUNTIMES
    .iter()
    .filter(|rt| wanted(rt) || (stops && rt.id == "stop"))
  {
    // What's a line of its own in a page's download is for whoever reads the source here.
    let is_comment = |line: &&str| line.trim_start().starts_with("//");
    for line in rt.source.lines().filter(|line| !is_comment(line)) {
      out.push_str(line);
      out.push('\n');
    }
  }
  out
}

use registry::build_module_tycheck;
use tycheck::typed_hir::Ty;

/// Result of loading a stdlib module: its name and syntax, for linking into a program.
/// The compile crate converts this into its LoadedModule when needed.
#[derive(Debug)]
pub struct StdlibModule {
  pub name: String,
  pub syntax: ast::Root,
  /// The stdlib modules its source `use`s, in the order written.
  pub uses: Vec<String>,
  /// The module's duckstruct source, for showing its lines in errors.
  pub source: std::borrow::Cow<'static, str>,
}

/// Declarative registry for the duckstruct stdlib. Expands to the per-module
/// `mod` declarations plus the static slices consumed by `is_stdlib_module`,
/// `load_stdlib_module`, `globals_for_backend`, `external_signatures_for_backend`, and
/// `external_functions_for_backend`.
///
/// Grammar:
/// ```ignore
/// register_stdlib! {
///   prelude {
///     globals { NAME = factory_fn, backends = (ALL|JS|LLVM|NONE); ... }
///     externals { NAME = fn() -> Ty, backends = (ALL|JS|LLVM|NONE); ... }
///   }
///   modules {
///     name => path::to::DESCRIPTOR;
///     ...
///   }
/// }
/// ```
macro_rules! register_stdlib {
  (
    prelude {
      globals {
        $( $g_name:ident = $g_factory:path , backends = $g_backends:ident ; )*
      }
      externals {
        $( $e_name:ident = $e_sig:path , backends = $e_backends:ident ; )*
      }
    }
    modules {
      $( $m_name:ident => $m_path:path ; )*
    }
  ) => {
    $( mod $m_name; )*

    pub(crate) static MODULES: &[&$crate::registry::ModuleDescriptor] = &[
      $( &$m_path ),*
    ];

    pub(crate) static PRELUDE_GLOBALS: &[$crate::registry::GlobalDescriptor] = &[
      $(
        $crate::registry::GlobalDescriptor {
          name: stringify!($g_name),
          factory: $g_factory,
          backends: $crate::registry::BackendSet::$g_backends,
        },
      )*
    ];

    pub(crate) static PRELUDE_EXTERNALS: &[$crate::registry::ExternalDescriptor] = &[
      $(
        $crate::registry::ExternalDescriptor {
          name: stringify!($e_name),
          backends: $crate::registry::BackendSet::$e_backends,
          signature: $e_sig,
        },
      )*
    ];
  };
}

/// Type of the prelude `print` builtin (`console.log` / LLVM stub).
fn prelude_print_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: None,
  }
}

/// `assert(condition)`. One with a message too is checked as what it does: see
/// `hir::asserts`, which is written with the three after it.
fn assert_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Boolean(None)],
    ret: None,
  }
}

/// `__written(value)`: any value as a string, as it's written in a program.
fn written_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__stop(message)`: the program ends with status 1, the message on stderr.
fn stop_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::Never)),
  }
}

/// `__code_of(text)`: the code point of its first character, `-1` for `""` (the prelude's
/// `code`, and `json`'s).
fn code_of_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::i32())),
  }
}

/// `__from_code(n)`: the character with code point `n`, which the prelude's `from_code` checks
/// is one.
fn from_code_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__fixed(x, places)`: `x` with `places` digits after the point (the prelude's `to_fixed`, which
/// writes `nan` and the infinities itself).
fn fixed_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// A function from one number type to another.
fn number_to(from: tycheck::typed_hir::NumTy, to: tycheck::typed_hir::NumTy) -> Ty {
  Ty::Function {
    params: vec![Ty::num(from)],
    ret: Some(Box::new(Ty::num(to))),
  }
}

/// `__artifact(b)`: `b`, without the checker knowing what's in it (the module that's what another
/// project builds to).
fn artifact_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::Bytes(None)],
    ret: Some(Box::new(Ty::Bytes(None))),
  }
}

/// `__f64_bits(x)`: the 64 bits of `x` (the prelude's `to_bits`), each NaN as the one
/// `0x7ff8000000000000`, since a NaN's other bits aren't the same on every machine.
fn f64_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::F64, NumTy::U64)
}

/// `__f32_bits(x)`: the 32 bits of `x`, each NaN as `0x7fc00000`.
fn f32_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::F32, NumTy::U32)
}

/// `__f64_of_bits(b)`: the `f64` whose bits are `b` (the prelude's `f64::from_bits`).
fn f64_of_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::U64, NumTy::F64)
}

/// `__f32_of_bits(b)`: the `f32` whose bits are `b`.
fn f32_of_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::U32, NumTy::F32)
}

/// `__f16_bits(x)` and `__bf16_bits(x)`: the 16 bits of `x`, each NaN as the one with only
/// its quiet bit set; `__f16_of_bits(b)` and `__bf16_of_bits(b)`, the float with these bits.
fn f16_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::F16, NumTy::U16)
}

fn bf16_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::BF16, NumTy::U16)
}

fn f16_of_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::U16, NumTy::F16)
}

fn bf16_of_bits_ty() -> Ty {
  use tycheck::typed_hir::NumTy;
  number_to(NumTy::U16, NumTy::BF16)
}

/// `__here()`: where it's called, which the checker works out.
fn here_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::String(None))),
  }
}

register_stdlib! {
  prelude {
    globals {
    }
    externals {
      print = prelude_print_ty, backends = ALL;
      assert = assert_ty, backends = ALL;
      __written = written_ty, backends = ALL;
      __stop = stop_ty, backends = ALL;
      __here = here_ty, backends = ALL;
      __code_of = code_of_ty, backends = ALL;
      __from_code = from_code_ty, backends = ALL;
      __fixed = fixed_ty, backends = ALL;
      __artifact = artifact_ty, backends = ALL;
      __f64_bits = f64_bits_ty, backends = ALL;
      __f32_bits = f32_bits_ty, backends = ALL;
      __f64_of_bits = f64_of_bits_ty, backends = ALL;
      __f32_of_bits = f32_of_bits_ty, backends = ALL;
      __f16_bits = f16_bits_ty, backends = ALL;
      __bf16_bits = bf16_bits_ty, backends = ALL;
      __f16_of_bits = f16_of_bits_ty, backends = ALL;
      __bf16_of_bits = bf16_of_bits_ty, backends = ALL;
    }
  }
  modules {
    audio => audio::DESCRIPTOR;
    base32 => base32::DESCRIPTOR;
    base64 => base64::DESCRIPTOR;
    bench => bench::DESCRIPTOR;
    big => big::DESCRIPTOR;
    bigfloat => bigfloat::DESCRIPTOR;
    brotli => brotli::DESCRIPTOR;
    complex => complex::DESCRIPTOR;
    compress => compress::DESCRIPTOR;
    crypto => crypto::DESCRIPTOR;
    decimal => decimal::DESCRIPTOR;
    csv => csv::DESCRIPTOR;
    dataframe => dataframe::DESCRIPTOR;
    file => file::DESCRIPTOR;
    flags => flags::DESCRIPTOR;
    hex => hex::DESCRIPTOR;
    hid => hid::DESCRIPTOR;
    html => html::DESCRIPTOR;
    http => http::DESCRIPTOR;
    json => json::DESCRIPTOR;
    log => log::DESCRIPTOR;
    math => math::DESCRIPTOR;
    mime => mime::DESCRIPTOR;
    random => random::DESCRIPTOR;
    rational => rational::DESCRIPTOR;
    regex => regex::DESCRIPTOR;
    simd => simd::DESCRIPTOR;
    task => task::DESCRIPTOR;
    tensor => tensor::DESCRIPTOR;
    term => term::DESCRIPTOR;
    thread => thread::DESCRIPTOR;
    time => time::DESCRIPTOR;
    toml => toml::DESCRIPTOR;
    websocket => websocket::DESCRIPTOR;
    window => window::DESCRIPTOR;
    browser => browser::DESCRIPTOR;
    xml => xml::DESCRIPTOR;
    yaml => yaml::DESCRIPTOR;
    net => net::DESCRIPTOR;
    os => os::DESCRIPTOR;
    rows => rows::DESCRIPTOR;
    sqlite => sqlite::DESCRIPTOR;
    testing => testing::DESCRIPTOR;
    url => url::DESCRIPTOR;
    usb => usb::DESCRIPTOR;
    path => path::DESCRIPTOR;
    stats => stats::DESCRIPTOR;
    plot => plot::DESCRIPTOR;
    unicode => unicode::DESCRIPTOR;
    font => font::DESCRIPTOR;
    woff => woff::DESCRIPTOR;
    ui => ui::DESCRIPTOR;
    gfx => gfx::DESCRIPTOR;
    image => image::DESCRIPTOR;
  }
}

/// Whether standard library module `name` can be compiled for `backend`: `None` if
/// there's no such module. `file`, `net`, `http`, `os`,
/// `sqlite` needs a native build, and `browser` a JavaScript one.
pub fn module_supports(name: &str, backend: Backend) -> Option<bool> {
  MODULES
    .iter()
    .find(|m| m.name == name)
    .map(|m| m.backends.contains(backend))
}

/// Returns true if the given module name is a standard library module
/// (e.g. `file`) that should be resolved from this crate, not the filesystem.
pub fn is_stdlib_module(name: &str) -> bool {
  MODULES.iter().any(|m| m.name == name)
}

/// The built-ins a standard library module's source calls (`file`'s `__io_read`), with
/// their signatures: what a program it's linked into is checked with.
pub fn module_external_signatures(name: &str) -> Vec<(String, Ty)> {
  MODULES
    .iter()
    .filter(|m| m.name == name)
    .flat_map(|m| m.externals.iter())
    .map(|e| (e.name.to_string(), (e.signature)()))
    .collect()
}

fn stdlib_module(name: &str) -> Result<&'static registry::ModuleDescriptor, String> {
  MODULES
    .iter()
    .copied()
    .find(|m| m.name == name)
    .ok_or_else(|| format!("unknown stdlib module: {}", name))
}

/// Load a standard library module by name, as it is for `backend`. Fails if the name is not a known stdlib
/// module, or if its source doesn't parse. It isn't checked on its own, as a program's
/// module is: it's the same in every program, so whether it has mistakes is for the tests
/// to say ([`check_stdlib_module`]).
pub fn load_stdlib_module(name: &str, backend: Backend) -> Result<StdlibModule, String> {
  let descriptor = stdlib_module(name)?;
  let syntax = registry::parsed(descriptor.name, descriptor.source_for(backend))?;
  Ok(StdlibModule {
    name: descriptor.name.to_string(),
    uses: registry::module_uses(&syntax),
    syntax,
    source: descriptor.source_for(backend).into(),
  })
}

/// The `browser` module as a program with these words needs it, which is a small part of what
/// there is (see `browser.rs`). All of it is [`load_stdlib_module`]'s.
pub fn load_browser_for(program: &std::collections::HashSet<&str>) -> Result<StdlibModule, String> {
  let source = browser::excerpt(program);
  Ok(StdlibModule {
    name: browser::DESCRIPTOR.name.to_string(),
    uses: Vec::new(),
    syntax: registry::parsed(browser::DESCRIPTOR.name, &source)?,
    source: source.into(),
  })
}

/// The standard library module `name` checked on its own, with its source, when it has
/// mistakes: a program using it isn't told of them (it's the same in every program), so a
/// compiler that finds one reached code generation asks here which module it was in. `None`
/// when it has none (or isn't one).
pub fn stdlib_module_mistakes(
  name: &str,
  backend: Backend,
) -> Option<(&'static str, tycheck::TyCheck)> {
  let descriptor = stdlib_module(name).ok()?;
  let tycheck = registry::checked_module(descriptor, backend, MODULES).ok()?;
  tycheck
    .diagnostics
    .has_errors()
    .then(|| (descriptor.source_for(backend), tycheck))
}

/// A standard library module type-checked on its own, linked with the modules it uses.
/// Fails if it has mistakes.
pub fn check_stdlib_module(name: &str, backend: Backend) -> Result<tycheck::TyCheck, String> {
  build_module_tycheck(stdlib_module(name)?, backend, MODULES)
}

/// The standard library module whose public items include `name` (`pi` → `math`), for
/// suggesting a `use`, never a `__` helper. Worked out once, from the modules' sources.
pub fn stdlib_module_exporting(name: &str) -> Option<&'static str> {
  static EXPORTS: std::sync::OnceLock<Vec<(String, &'static str)>> = std::sync::OnceLock::new();
  let exports = EXPORTS.get_or_init(|| {
    let mut out = Vec::new();
    // (`browser` has an index of its own, and is a lot to read.)
    for m in MODULES.iter().filter(|m| m.name != "browser") {
      let Ok(module) = registry::build_module_hir(m, Backend::Llvm, MODULES) else {
        continue;
      };
      for (def, stmt) in module.defs_iter() {
        let public = matches!(
          stmt,
          hir::Stmt::VariableDef { pub_vis: true, .. }
            | hir::Stmt::FunctionDef { pub_vis: true, .. }
            | hir::Stmt::StructDef { pub_vis: true, .. }
            | hir::Stmt::TraitDef { pub_vis: true, .. }
        );
        // `__` names are public only for other modules (`os` uses `file`'s `__file_error`).
        if public && !def.starts_with("__") {
          out.push((def.clone(), m.name));
        }
      }
    }
    out
  });
  exports
    .iter()
    .find(|(n, _)| n == name)
    .map(|(_, module)| *module)
    .or_else(|| browser::declares(name).then_some("browser"))
}

#[cfg(test)]
mod tests {
  use super::*;

  use ast::Root;
  use hir::lower;
  use parser::parse;
  use tycheck::typed_hir::Ty;
  use tycheck::TyCheck;

  #[test]
  fn array_length_evaluates_constant_receiver_to_concrete_number() {
    let code = "let xs = [1, 2, 3];\nxs.length()";
    let root = Root::cast(parse(code).syntax()).expect("parse");
    let hir = lower(root);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(None, None, None, Some(PRIMITIVE_METHODS));
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    let v = tycheck.ty_db.definition("").expect("final expr").value();
    assert_eq!(tycheck.ty_db.expr(v).ty(), Ty::i32_value(3));
  }

  /// Same evaluation works on non-constant elements: only the array's static element
  /// count matters, so `[a, 1, 2].length()` is still constant-folded.
  #[test]
  fn array_length_evaluates_when_elements_are_nonconst() {
    let code = "f stamp(a) { [a, 1, 2].length() }\nstamp(0)";
    let root = Root::cast(parse(code).syntax()).expect("parse");
    let hir = lower(root);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(None, None, None, Some(PRIMITIVE_METHODS));
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    let v = tycheck.ty_db.definition("").expect("final expr").value();
    assert_eq!(tycheck.ty_db.expr(v).ty(), Ty::i32_value(3));
  }

  /// Constant receiver + arg: the evaluator folds `[1,2].push(3)` to `[1,2,3]` so the
  /// call's `Ty` carries the full array (and codegen can emit a literal).
  #[test]
  fn array_push_evaluator_appends_element() {
    let code = "let xs = [1, 2];\nxs.push(3)";
    let root = Root::cast(parse(code).syntax()).expect("parse");
    let hir = lower(root);
    let mut tycheck = TyCheck::new(hir);
    tycheck.infer_with_modules(None, None, None, Some(PRIMITIVE_METHODS));
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    let v = tycheck.ty_db.definition("").expect("final expr").value();
    assert_eq!(
      tycheck.ty_db.expr(v).ty(),
      Ty::array_elements(vec![Ty::int(1), Ty::int(2), Ty::int(3),])
    );
  }

  /// Schematic signature: the function-pointer signature for `push` returns
  /// `Ty::any_array()`. Driving the descriptor directly proves the deferred path
  /// (used when the evaluator returns `None`) yields an array, not a number.
  #[test]
  fn array_push_signature_falls_back_to_array_none() {
    let push_desc = PRIMITIVE_METHODS
      .iter()
      .find(|d| d.name == "push")
      .expect("push descriptor");
    let recv = Ty::any_array();
    let sig = (push_desc.signature)(&recv).expect("signature");
    match sig {
      Ty::Function { ret: Some(ret), .. } => assert_eq!(*ret, Ty::any_array()),
      other => panic!("expected fn returning any array, got {:?}", other),
    }
  }

  #[test]
  fn registry_lists_file_module() {
    assert!(is_stdlib_module("file"));
    assert!(!is_stdlib_module("not_a_module"));
  }

  #[test]
  fn load_file_module_exposes_pub_read_write() {
    let checked = check_stdlib_module("file", Backend::Llvm).expect("file module checks");
    for name in &["read", "write", "read_bytes", "write_bytes"] {
      let def = checked
        .ty_db
        .definition(name)
        .unwrap_or_else(|| panic!("file module should define `{}`", name));
      let is_pub = matches!(
        def,
        tycheck::typed_hir::TypedStmt::FunctionDef { pub_vis: true, .. }
      );
      assert!(is_pub, "`{}` should be pub", name);
    }
  }

  /// A module's own helper called what a prelude item is (`__read`, `__width`) is the
  /// module's: checked with its other items, so its struct literals find their structs.
  /// The prelude's methods (`read_u8`, `to_le_bytes`) still call the prelude's.
  #[test]
  fn a_module_helper_named_as_a_prelude_item_is_the_modules() {
    const SOURCE: &str = r#"struct __Doc { at: i32 }
f __read(x: i32): i32 = {
  let d = __Doc { at: x }
  d.at
}
f __width(c: string): i32 = {
  let d = __Doc { at: c.length() }
  d.at
}
pub f read_all(b: bytes): i32 = __read(b.read_u8(0) as i32) + __width("ab") + 1.to_le_bytes().length()
"#;
    static MODULE: registry::ModuleDescriptor = registry::ModuleDescriptor {
      name: "clash",
      backends: registry::BackendSet::ALL,
      source: SOURCE,
      js_source: None,
      globals: &[],
      externals: &[],
    };
    static WITH_IT: [&registry::ModuleDescriptor; 1] = [&MODULE];
    for backend in [Backend::Js, Backend::Llvm] {
      if let Err(message) = build_module_tycheck(&MODULE, backend, &WITH_IT) {
        panic!("for {:?}: {}", backend, message);
      }
    }
  }

  /// A module isn't checked when a program uses it, so this is where its mistakes show.
  #[test]
  fn every_module_checks_without_errors() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    let checks: Vec<_> = MODULES
      .iter()
      .flat_map(|m| [(m.name, Backend::Js), (m.name, Backend::Llvm)])
      .collect();
    // As many at a time as there are cores.
    let next = AtomicUsize::new(0);
    let jobs = std::thread::available_parallelism().map_or(1, |n| n.get());
    std::thread::scope(|scope| {
      for _ in 0..jobs {
        scope.spawn(|| {
          while let Some(&(name, backend)) = checks.get(next.fetch_add(1, Ordering::Relaxed)) {
            if let Err(message) = check_stdlib_module(name, backend) {
              panic!("for {:?}: {}", backend, message);
            }
          }
        });
      }
    });
  }

  /// What a compiler asks when a mistake in a module reached code generation: nothing,
  /// for modules without any. (That none has one is `every_module_checks_without_errors`.)
  #[test]
  fn no_module_has_mistakes_to_show() {
    assert!(stdlib_module_mistakes("math", Backend::Js).is_none());
    assert!(stdlib_module_mistakes("http", Backend::Llvm).is_none());
    assert!(stdlib_module_mistakes("not_a_module", Backend::Js).is_none());
  }

  #[test]
  fn a_loaded_module_lists_the_modules_it_uses() {
    let m = load_stdlib_module("http", Backend::Llvm).expect("http module loads");
    assert_eq!(m.name, "http");
    assert!(m.uses.iter().any(|u| u == "net"), "{:?}", m.uses);
    assert!(load_stdlib_module("math", Backend::Js)
      .expect("math")
      .uses
      .is_empty());
    // A page has no `net`.
    let m = load_stdlib_module("websocket", Backend::Js).expect("websocket module loads");
    assert!(m.uses.is_empty(), "{:?}", m.uses);
  }

  #[test]
  fn load_unknown_module_errors() {
    let err = load_stdlib_module("nope", Backend::Js).unwrap_err();
    assert!(err.contains("unknown stdlib module"), "got: {}", err);
  }

  #[test]
  fn modules_exports_are_found_by_name() {
    assert_eq!(stdlib_module_exporting("pi"), Some("math"));
    assert_eq!(stdlib_module_exporting("read"), Some("file"));
    assert_eq!(stdlib_module_exporting("__file_error"), None);
    assert_eq!(stdlib_module_exporting("nope"), None);
  }

  #[test]
  fn pi_is_in_the_math_module_not_the_prelude() {
    for b in [Backend::Js, Backend::Llvm] {
      assert!(
        !globals_for_backend(b).iter().any(|(n, _)| n == "pi"),
        "pi should need `use math::{{ pi }}` on {:?}",
        b
      );
    }
    assert!(is_stdlib_module("math"));
  }

  /// What's there without a `use` is the same on each: a program's modules are each checked by
  /// themselves with JavaScript's, whatever the program is compiled for.
  #[test]
  fn each_backend_has_the_same_globals() {
    let names = |b| {
      let globals = globals_for_backend(b).into_iter().map(|(name, _)| name);
      let externals = external_signatures_for_backend(b).into_iter();
      globals
        .chain(externals.map(|(name, ty)| format!("{name}: {ty}")))
        .collect::<Vec<_>>()
    };
    assert_eq!(names(Backend::Js), names(Backend::Llvm));
  }

  #[test]
  fn prelude_externals_present_for_both_backends() {
    for b in [Backend::Js, Backend::Llvm] {
      let exts = external_signatures_for_backend(b);
      let print = exts
        .iter()
        .find(|(n, _)| n == "print")
        .unwrap_or_else(|| panic!("print should be present for {:?}", b));
      let ty_str = print.1.to_string();
      assert!(
        ty_str.contains("generic") && ty_str.contains("void"),
        "print should be (generic) => void for {:?}, got {ty_str}",
        b
      );
      let arities = external_functions_for_backend(b);
      let arity = arities.iter().find(|(n, _)| n == "print").map(|(_, a)| *a);
      assert_eq!(arity, Some(1), "print arity for {:?}", b);
    }
  }
}
