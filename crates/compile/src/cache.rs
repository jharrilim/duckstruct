//! Directories `ds` keeps what it builds in, outside a project's own output.

use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};

use crate::manifest;

/// Where `ds` keeps what it compiles once: `$DUCKSTRUCT_CACHE`, or `duckstruct` in the
/// user's cache directory. `None` with neither (and not a shared temporary directory, where
/// another user could leave an object for this one to link).
pub(crate) fn cache_dir() -> Option<PathBuf> {
  let var = |name: &str| {
    std::env::var_os(name)
      .filter(|v| !v.is_empty())
      .map(PathBuf::from)
  };
  if let Some(dir) = var("DUCKSTRUCT_CACHE") {
    return Some(dir);
  }
  if let Some(dir) = var("XDG_CACHE_HOME") {
    return Some(dir.join("duckstruct"));
  }
  var("HOME").map(|home| match cfg!(target_os = "macos") {
    true => home.join("Library/Caches/duckstruct"),
    false => home.join(".cache/duckstruct"),
  })
}

/// Where to build the program whose entry is `entry` to run it, `purpose` being `run` or
/// `test` and the profile (`run-dev`, `test-release`): in its project's output directory,
/// or in the cache for a file on its own. Each build replaces the one before for the same
/// purpose, so switching profiles keeps both builds.
pub fn run_dir(
  entry: &Path,
  project_root: Option<&Path>,
  purpose: &str,
) -> Result<PathBuf, String> {
  let base = match project_root {
    Some(root) => output_dir(root)?,
    None => cache_dir().ok_or("Set HOME, or DUCKSTRUCT_CACHE to a directory to build in")?,
  };
  Ok(base.join(purpose).join(named(entry)))
}

/// Where the project in `root` is built to.
pub(crate) fn output_dir(root: &Path) -> Result<PathBuf, String> {
  let m = manifest::load_manifest(root)?;
  Ok(root.join(m.output.as_deref().unwrap_or(manifest::DEFAULT_OUTPUT_DIR)))
}

/// A folder's name for what's at `path`: two of one name are told apart by where they are.
pub(crate) fn named(path: &Path) -> String {
  let stem = path.file_stem().unwrap_or(path.as_os_str());
  let full = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
  let mut hasher = DefaultHasher::new();
  full.hash(&mut hasher);
  format!("{}-{:016x}", stem.to_string_lossy(), hasher.finish())
}
