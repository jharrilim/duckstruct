//! `run` command: compile a program and run it.

use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::process::Command;

use compile::manifest::{self, Backend, Profile};
use compile::{Compiler, TargetLang};

/// Compiles the program at `path` (the current project, without one) for `profile` and runs
/// it (with debug info if `debug`), giving the status to exit with. The program gets `args` as its arguments. Where it can, this process becomes the program, so its input, its
/// signals and its status are its own, and this returns only if it didn't start.
pub fn run(
  path: Option<PathBuf>,
  target: Option<Backend>,
  profile: Profile,
  incremental: bool,
  debug: bool,
  args: &[OsString],
) -> i32 {
  let built = find(path.as_deref()).and_then(|program| {
    let backend = target.unwrap_or(program.backend);
    let purpose = purpose("run", profile, incremental);
    let dir = compile::run_dir(&program.entry, program.root.as_deref(), &purpose)?;
    let built = Compiler::new()
      .exiting_after(true)
      .reusing_builds()
      .with_profile(profile)
      .with_incremental(incremental)
      .with_debug(debug)
      .compile_to_run(program.entry, program.root, TargetLang::from(backend), &dir)?;
    let mut program = command(&built, backend);
    program.args(args);
    Ok(program)
  });
  match built {
    Ok(program) => start(program),
    Err(err) => {
      super::compile::report(&err);
      1
    }
  }
}

/// What a build is for (see `compile::run_dir`): each has a directory of its own.
pub(super) fn purpose(command: &str, profile: Profile, incremental: bool) -> String {
  let incremental = if incremental { "-incremental" } else { "" };
  format!("{}-{}{}", command, profile.as_str(), incremental)
}

/// A program to build: where it starts, its project if it has one, and what to build it for.
pub(super) struct Program {
  pub entry: PathBuf,
  pub root: Option<PathBuf>,
  pub backend: Backend,
}

/// What to build a file on its own for: a native program, if this `ds` can.
pub(super) const ON_ITS_OWN: Backend = if cfg!(feature = "llvm") {
  Backend::Llvm
} else {
  Backend::Js
};

pub(super) fn find(path: Option<&Path>) -> Result<Program, String> {
  let (entry, root) = match path {
    Some(path) if !path.exists() => return Err(format!("There's no {}", path.display())),
    Some(path) => {
      let (entry, root) = compile::resolve_entry_and_project_root(path)?;
      (entry, root.or_else(|| project_around(path)))
    }
    None => {
      let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
      let root = manifest::find_manifest_dir(&here).map_err(|e| {
        format!(
          "{}. Run a project from inside it, or name a file: ds run main.ds",
          e
        )
      })?;
      let entry = root.join(manifest::load_manifest(&root)?.entrypoint);
      (shown(&entry, &here), Some(root))
    }
  };
  let backend = backend_of(root.as_deref())?;
  Ok(Program {
    entry,
    root,
    backend,
  })
}

/// What the project in `root` is built for, or a file on its own.
pub(super) fn backend_of(root: Option<&Path>) -> Result<Backend, String> {
  match root {
    Some(root) => Ok(manifest::load_manifest(root)?.backend()),
    None => Ok(ON_ITS_OWN),
  }
}

/// The project `path` is in, looked for above the current directory too.
pub(super) fn project_around(path: &Path) -> Option<PathBuf> {
  let full = std::fs::canonicalize(path).ok()?;
  manifest::find_manifest_dir(&full).ok()
}

/// `path` as messages have it: from the current directory, when it's inside that.
pub(super) fn shown(path: &Path, here: &Path) -> PathBuf {
  path.strip_prefix(here).unwrap_or(path).to_path_buf()
}

/// How to run what was built: itself, or by Node if it's JavaScript.
pub(super) fn command(built: &Path, backend: Backend) -> Command {
  match backend {
    Backend::Llvm => Command::new(built),
    Backend::Js => {
      let mut node = Command::new("node");
      node.arg(built);
      node
    }
  }
}

/// Why `program` didn't start.
pub(super) fn not_started(program: &Command, error: &std::io::Error) -> String {
  let name = program.get_program().to_string_lossy();
  if name == "node" && error.kind() == std::io::ErrorKind::NotFound {
    return "This program is built for JavaScript, which Node runs here, and there's no `node` on the PATH. Install Node, or build a native program: set `backend = \"llvm\"` under `[target]` in duckstruct.toml".to_string();
  }
  format!("Couldn't run {}: {}", name, error)
}

pub(super) fn start(mut program: Command) -> i32 {
  #[cfg(unix)]
  let failed = std::os::unix::process::CommandExt::exec(&mut program);
  #[cfg(not(unix))]
  let failed = match program.status() {
    Ok(status) => return status.code().unwrap_or(1),
    Err(e) => e,
  };
  super::compile::report(&not_started(&program, &failed));
  1
}
