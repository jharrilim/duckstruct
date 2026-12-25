//! `compile` command: compile a Duckstruct file or project to the target language.

use std::path::PathBuf;

use compile::manifest::Profile;
use compile::{Compiler, TargetLang};

/// Run the compile command. Compiles the file or project at the given path for `profile`,
/// printing any failure's diagnostics to stderr: in units that are kept if `incremental`, and with
/// debug info if `debug` (or the profile says so). Returns whether the compile succeeded.
pub fn run(path: PathBuf, profile: Profile, incremental: bool, debug: bool) -> bool {
  let result = match compile::resolve_entry_and_project_root(&path) {
    Ok((entry_path, project_root)) => {
      let target = match &project_root {
        Some(root) => compile::target_from_manifest_dir(root).unwrap_or(TargetLang::Javascript),
        None => TargetLang::Javascript,
      };
      // The process ends with the compile.
      Compiler::new()
        .exiting_after(true)
        .reusing_builds()
        .with_profile(profile)
        .with_incremental(incremental)
        .with_debug(debug)
        .compile_file(entry_path, project_root, target)
    }
    Err(err) => Err(err),
  };
  match result {
    Ok(()) => true,
    Err(err) => {
      report(&err);
      false
    }
  }
}

/// Prints why a compile failed.
pub(super) fn report(failure: &str) {
  let colors = std::env::var_os("NO_COLOR").is_none();
  eprintln!("{}", diagnostics::render_failure(failure, colors));
}
