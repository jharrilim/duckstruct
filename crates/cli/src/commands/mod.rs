//! CLI subcommands.

pub mod bench;
pub mod check;
pub mod compile;
pub mod debug;
pub mod deps;
pub mod fmt;
pub mod ide;
pub mod init;
pub mod run;
mod runner;
pub mod skill;
pub mod test;

use std::path::{Path, PathBuf};

use ::compile::{manifest, workspace};

/// The project the current directory is in, as messages have it.
fn project_here() -> Result<PathBuf, String> {
  let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
  Ok(from_here(&manifest::find_manifest_dir(&here)?, &here))
}

/// The projects in the workspace the current directory is in, that at its top first.
fn workspace_here() -> Result<Vec<PathBuf>, String> {
  let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
  let project = manifest::find_manifest_dir(&here)?;
  let top = workspace::root_of(&project)?.ok_or_else(|| {
    format!(
      "{} isn't in a workspace: list the projects in its folder in one, `[workspace]` with `members = [\"web\"]`",
      project.join(manifest::MANIFEST_FILENAME).display()
    )
  })?;
  let projects = workspace::projects(&top)?;
  Ok(projects.iter().map(|p| from_here(p, &here)).collect())
}

/// The members of the workspace in `folder`, when that only lists projects: a command there is
/// about all of them.
fn members_listed_in(folder: &Path) -> Result<Option<Vec<PathBuf>>, String> {
  if !folder.join(manifest::MANIFEST_FILENAME).is_file()
    || !manifest::load_manifest(folder)?.lists_only()
  {
    return Ok(None);
  }
  let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
  let projects = workspace::projects(folder)?;
  Ok(Some(projects.iter().map(|p| from_here(p, &here)).collect()))
}

/// The folder `path` from the current directory, `here`, when it's in it.
fn from_here(path: &Path, here: &Path) -> PathBuf {
  let here = here.canonicalize().unwrap_or_else(|_| here.to_path_buf());
  match path.strip_prefix(&here) {
    Ok(inside) if inside.as_os_str().is_empty() => PathBuf::from("."),
    Ok(inside) => inside.to_path_buf(),
    Err(_) => path.to_path_buf(),
  }
}
