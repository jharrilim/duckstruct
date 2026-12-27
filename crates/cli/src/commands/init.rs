//! `init` command: create a new Duckstruct project.

use std::fs::File;
use std::io::{ErrorKind, Write};
use std::path::{Path, PathBuf};

const MANIFEST_FILENAME: &str = "duckstruct.toml";

/// Run the init command. Creates manifest, src/, .gitignore, and src/main.ds in the given directory.
/// Fails if there's a manifest already, and never overwrites a file.
pub fn run(path: Option<PathBuf>) {
  let dir = path.unwrap_or_else(|| PathBuf::from("."));
  if let Err(e) = run_init(&dir) {
    eprintln!("init failed: {}", e);
    std::process::exit(1);
  }
}

fn run_init(dir: &Path) -> std::result::Result<(), String> {
  let manifest_path = dir.join(MANIFEST_FILENAME);
  // Not `exists`, which says no to a link whose target is missing.
  if manifest_path.symlink_metadata().is_ok() {
    return Err(format!(
      "{} already exists, so this is already a project; nothing was changed",
      manifest_path.display()
    ));
  }

  let src_dir = dir.join("src");
  std::fs::create_dir_all(&src_dir)
    .map_err(|e| format!("create directory {}: {}", src_dir.display(), e))?;

  write_if_missing(&dir.join(".gitignore"), "output/\n")?;
  write_if_missing(&src_dir.join("main.ds"), "")?;
  // Last, so that an init that failed partway can be run again.
  write_if_missing(&manifest_path, "entrypoint = \"src/main.ds\"\n")?;

  println!("Initialized Duckstruct project in {}", dir.display());
  Ok(())
}

/// Write a new file, leaving one that's already there as it is.
fn write_if_missing(path: &Path, content: &str) -> std::result::Result<(), String> {
  match File::create_new(path).and_then(|mut file| file.write_all(content.as_bytes())) {
    Err(e) if e.kind() != ErrorKind::AlreadyExists => {
      Err(format!("write {}: {}", path.display(), e))
    }
    _ => Ok(()),
  }
}
