//! The compiler for the browser: `compile(source)` turns Duckstruct into JavaScript,
//! with the standard library, as `ds compile` does for one file. Built with wasm-pack
//! (`runt site wasm`) into `site/src/wasm` for the docs site's playground.

use compile::Compiler;
use diagnostics::HumanEmitConfig;
use wasm_bindgen::prelude::*;

/// What a compile gives back: the JS when it worked, and the rendered errors or warnings.
#[wasm_bindgen(getter_with_clone)]
pub struct CompileResult {
  pub ok: bool,
  /// The program, when `ok`.
  pub js: String,
  /// The errors when not `ok`, else any warnings (empty when there are none).
  pub diagnostics: String,
}

#[wasm_bindgen(start)]
pub fn start() {
  console_error_panic_hook::set_once();
}

/// Compile `source` to JavaScript. Errors and warnings are plain text, without colors.
#[wasm_bindgen]
pub fn compile(source: &str) -> CompileResult {
  let config = HumanEmitConfig {
    colors: false,
    file_label: "main.ds".to_string(),
    summary: true,
    files: Default::default(),
  };
  match Compiler::new().compile_js_source(source, &config) {
    Ok(build) => CompileResult {
      ok: true,
      js: build.js,
      diagnostics: build.warnings.unwrap_or_default(),
    },
    Err(diagnostics) => CompileResult {
      ok: false,
      js: String::new(),
      diagnostics,
    },
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn compiles_a_program() {
    let out = compile("print(\"hi\")");
    assert!(out.ok, "{}", out.diagnostics);
    assert!(out.js.contains("hi"));
  }

  #[test]
  fn reports_errors_without_colors() {
    let out = compile("let x = ;");
    assert!(!out.ok);
    assert!(out.diagnostics.contains("main.ds"), "{}", out.diagnostics);
    assert!(!out.diagnostics.contains('\x1b'));
  }
}
