//! `compile` command: compile a Duckstruct file or project to the target language.

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};

use compile::manifest::{self, Backend, Kind, Profile};
use compile::{Compiler, TargetLang};

/// Run the compile command. Compiles the file or project at the given path (the current project,
/// without one; every project of its workspace, with `workspace`) for `target`, or else what the
/// project says, and `profile`,
/// printing any failure's diagnostics to stderr: in units that are kept if `incremental`, and with
/// debug info if `debug` (or the profile says so). Returns whether the compile succeeded.
pub fn run(
  path: Option<PathBuf>,
  workspace: bool,
  target: Option<Backend>,
  profile: Profile,
  incremental: bool,
  debug: bool,
) -> bool {
  let paths = match (path, workspace) {
    (Some(path), _) => super::members_listed_in(&path).map(|all| all.unwrap_or(vec![path])),
    (None, false) => super::project_here().and_then(|root| {
      let all = super::members_listed_in(&root)?;
      Ok(all.unwrap_or(vec![root]))
    }),
    (None, true) => super::workspace_here(),
  };
  let paths = match paths {
    Ok(paths) => paths,
    Err(err) => {
      report(&err);
      return false;
    }
  };
  // The process ends with the compile.
  let compiler = Compiler::new()
    .exiting_after(true)
    .reusing_builds()
    .with_profile(profile)
    .with_incremental(incremental)
    .with_debug(debug);
  let mut ok = true;
  for path in paths {
    if let Err(err) = compile(&compiler, &path, target) {
      report(&err);
      ok = false;
    }
  }
  ok
}

fn compile(compiler: &Compiler, path: &Path, target: Option<Backend>) -> Result<(), String> {
  let (entry_path, project_root) = compile::resolve_entry_and_project_root(path)?;
  if let Some(root) = &project_root {
    if manifest::load_manifest(root)?.kind()? == Kind::Modules {
      return check(path, &entry_path, root, target);
    }
  }
  let target = match (target, &project_root) {
    (Some(backend), _) => TargetLang::from(backend),
    (None, Some(root)) => compile::target_from_manifest_dir(root).unwrap_or(TargetLang::Javascript),
    (None, None) => TargetLang::Javascript,
  };
  compiler.compile_file(entry_path, project_root, target)
}

/// Checks a project of modules, which has nothing to write: `path`, when it's one of its files, or
/// each of those beside its entry, for `target` or else each backend it's for. What's wrong for both of the backends it's for is said once.
fn check(path: &Path, entry: &Path, root: &Path, target: Option<Backend>) -> Result<(), String> {
  let mut files = Vec::new();
  match entry.parent().filter(|_| path.is_dir()) {
    Some(beside) => super::runner::files_in(beside, &mut files)?,
    None => files.push(entry.to_path_buf()),
  }
  let backends = match target {
    Some(backend) => vec![backend],
    None => manifest::load_manifest(root)?.backends(),
  };
  let (mut warnings, mut mistakes) = (BTreeSet::new(), Vec::new());
  for file in &files {
    for backend in &backends {
      match compile::check_module(file, root, *backend) {
        Ok(text) => {
          if warnings.insert(text.clone()) {
            eprint!("{}", text);
          }
        }
        Err(text) if !mistakes.contains(&text) => mistakes.push(text),
        Err(_) => {}
      }
    }
  }
  if !mistakes.is_empty() {
    return Err(mistakes.join("\n"));
  }
  let backends: Vec<&str> = backends.iter().map(|b| b.as_str()).collect();
  println!("{} is fine for {}", entry.display(), backends.join(" and "));
  Ok(())
}

/// Prints why a compile failed.
pub(super) fn report(failure: &str) {
  let colors = std::env::var_os("NO_COLOR").is_none();
  eprintln!("{}", diagnostics::render_failure(failure, colors));
}
