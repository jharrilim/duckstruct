//! `check` command: parse, typecheck, and report diagnostics as JSON (for LSP/editors).

use std::io::Read;
use std::path::{Path, PathBuf};

use ast::Root;
use compile::manifest::{self, Backend as ManifestBackend};
use diagnostics::{bundle_from_parse_errors, bundle_to_lsp_json};
use diagnostics::{Diagnostic, TextRange};
use parser::parse;

fn path_from_lsp_document_uri() -> Option<PathBuf> {
  std::env::var("DUCKSTRUCT_LSP_DOCUMENT_URI")
    .ok()
    .and_then(|uri| {
      let rest = uri.strip_prefix("file://")?;
      let p = if cfg!(windows) {
        PathBuf::from(rest.trim_start_matches('/'))
      } else {
        PathBuf::from(rest)
      };
      Some(p)
    })
}

/// Manifest directory for prelude/backend selection: explicit `--file` path, or LSP document URI.
fn manifest_context_path(cli_path: Option<&PathBuf>) -> Option<PathBuf> {
  cli_path.cloned().or_else(path_from_lsp_document_uri)
}

fn std_backends_for_check(context: Option<&Path>) -> Vec<duckstruct_std::Backend> {
  let js = || vec![duckstruct_std::Backend::Js];
  let Some(from) = context else {
    return js();
  };
  let Ok(manifest_dir) = manifest::find_manifest_dir(from) else {
    return js();
  };
  let Ok(m) = manifest::load_manifest(&manifest_dir) else {
    return js();
  };
  let backends = m.backends().into_iter().map(|b| match b {
    ManifestBackend::Js => duckstruct_std::Backend::Js,
    ManifestBackend::Llvm => duckstruct_std::Backend::Llvm,
  });
  backends.collect()
}

/// Run the check command. Reads from path or stdin, parses, typechecks when parse succeeds,
/// and prints LSP-style diagnostics as JSON.
///
/// When reading from stdin, set env **`DUCKSTRUCT_LSP_DOCUMENT_URI`** to the editor's `file://`
/// URI so JSON `related_information` locations match the open document (used by the VS Code
/// language server). When unset, stdin mode uses `file://<stdin>`.
pub fn run(path: Option<PathBuf>, json: bool) {
  if !json {
    eprintln!("check requires --json");
    std::process::exit(1);
  }
  let source = match path.as_ref() {
    Some(p) => std::fs::read_to_string(p).unwrap_or_else(|e| {
      eprintln!("{}", e);
      std::process::exit(1);
    }),
    None => {
      let mut s = String::new();
      std::io::stdin().read_to_string(&mut s).unwrap();
      s
    }
  };

  let uri = std::env::var("DUCKSTRUCT_LSP_DOCUMENT_URI")
    .ok()
    .or_else(|| path.as_ref().map(|p| format!("file://{}", p.display())))
    .unwrap_or_else(|| "file://<stdin>".to_string());

  let parse_result = parse(&source);
  let mut bundle = bundle_from_parse_errors(&parse_result.errors);

  let mut files = diagnostics::SourceFiles::new();
  if parse_result.errors.is_empty() {
    if let Some(root) = Root::cast(parse_result.syntax()) {
      let ctx_path = manifest_context_path(path.as_ref());
      let std_backends = std_backends_for_check(ctx_path.as_deref());
      // Modules are found from the file's own path (and its project's root).
      let file_path = ctx_path.unwrap_or_else(|| PathBuf::from("<stdin>"));
      let project_root = manifest::find_manifest_dir(&file_path).ok();
      for std_backend in std_backends {
        let checked = compile::check_file(
          root.clone(),
          &file_path,
          project_root.as_deref(),
          std_backend,
        );
        let found = match checked {
          Ok((tycheck, modules)) => {
            let found = tycheck.diagnostics.bundle.items.clone();
            files = modules;
            // Left as it is, not taken apart piece by piece: the command ends once it has
            // printed what was found, and an editor waits for that after each change.
            std::mem::forget(tycheck);
            found
          }
          Err(e) => vec![load_error_diagnostic(&root, &e)],
        };
        // What's wrong for both backends is said once.
        for diagnostic in found {
          if !bundle.items.contains(&diagnostic) {
            bundle.push(diagnostic);
          }
        }
      }
    }
  }

  println!("{}", bundle_to_lsp_json(&source, &uri, &files, &bundle));
}

/// A module the file uses that can't be loaded, as an error on the `use` that names it.
fn load_error_diagnostic(root: &Root, e: &compile::LoadError) -> Diagnostic {
  let span = root
    .stmts()
    .find_map(|stmt| match stmt {
      ast::Stmt::Use(u)
        if u.path().map(|p| p.segments().join("::")).as_deref() == Some(&e.module) =>
      {
        Some(u.span())
      }
      _ => None,
    })
    .unwrap_or_else(|| TextRange::empty(0.into()));
  Diagnostic::error(
    "module::load",
    format!("`{}` can't be loaded", e.module),
    span,
  )
  .with_primary_label("this module")
  .with_note(without_colors(&e.message))
}

/// `text` without the terminal's color codes (`\x1b[...m`).
fn without_colors(text: &str) -> String {
  let mut out = String::with_capacity(text.len());
  let mut chars = text.chars();
  while let Some(c) = chars.next() {
    if c == '\x1b' {
      for c in chars.by_ref() {
        if c.is_ascii_alphabetic() {
          break;
        }
      }
    } else {
      out.push(c);
    }
  }
  out
}

#[cfg(test)]
mod tests {
  use super::without_colors;

  #[test]
  fn color_codes_are_removed() {
    assert_eq!(without_colors("\x1b[1m\x1b[91merror\x1b[0m: x"), "error: x");
  }
}
