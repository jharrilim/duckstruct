//! A page's other files: what's in the folder a project's `public` names is copied beside its
//! JavaScript (docs/design/workspaces.md).

use std::path::{Component, Path, PathBuf};

use crate::manifest::{self, Manifest, MANIFEST_FILENAME};

/// The folder `manifest`, that of the project in `root`, says is `public`.
pub(crate) fn folder(manifest: &Manifest, root: &Path) -> Result<Option<PathBuf>, String> {
  let Some(name) = &manifest.public else {
    return Ok(None);
  };
  let wrong = |why: &str| {
    Err(format!(
      "{}: `public = {name:?}` {why}",
      root.join(MANIFEST_FILENAME).display()
    ))
  };
  let mut parts = Path::new(name).components();
  if name.is_empty() || !parts.all(|c| matches!(c, Component::Normal(_))) {
    return wrong("isn't a folder inside the project's, such as \"public\"");
  }
  let folder = root.join(name);
  if !folder.is_dir() {
    return wrong("isn't there, or isn't a folder");
  }
  let output = manifest.output.as_deref();
  let output = root.join(output.unwrap_or(manifest::DEFAULT_OUTPUT_DIR));
  if output.starts_with(&folder) {
    return wrong("has the project's output in it");
  }
  Ok(Some(folder))
}

/// The files in `folder`, by their paths from it, in order: all but hidden ones, those in hidden
/// folders, and those in folders that are links.
pub(crate) fn files(folder: &Path) -> std::io::Result<Vec<PathBuf>> {
  fn inside(folder: &Path, from: &Path, out: &mut Vec<PathBuf>) -> std::io::Result<()> {
    let mut entries = std::fs::read_dir(folder)?.collect::<std::io::Result<Vec<_>>>()?;
    entries.sort_by_key(|e| e.file_name());
    for entry in entries {
      let name = entry.file_name();
      if name.to_string_lossy().starts_with('.') {
        continue;
      }
      if entry.file_type()?.is_dir() {
        inside(&entry.path(), &from.join(&name), out)?;
      } else if entry.path().is_file() {
        out.push(from.join(&name));
      }
    }
    Ok(())
  }
  let mut out = Vec::new();
  inside(folder, Path::new(""), &mut out)?;
  Ok(out)
}
