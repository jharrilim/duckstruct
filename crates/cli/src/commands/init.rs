//! `init` command: create a new Duckstruct project.

use std::path::{Path, PathBuf};

use compile::{manifest, workspace};

const MANIFEST_FILENAME: &str = "duckstruct.toml";

/// Run the init command. Creates manifest, src/, .gitignore, and src/main.ds in the given directory.
pub fn run(path: Option<PathBuf>) {
  let dir = path.unwrap_or_else(|| PathBuf::from("."));
  if let Err(e) = run_init(&dir) {
    eprintln!("init failed: {}", e);
    std::process::exit(1);
  }
}

fn run_init(dir: &Path) -> std::result::Result<(), String> {
  std::fs::create_dir_all(dir).map_err(|e| format!("create directory {}: {}", dir.display(), e))?;

  let manifest_path = dir.join(MANIFEST_FILENAME);
  let manifest_content = r#"entrypoint = "src/main.ds"
"#;
  std::fs::write(&manifest_path, manifest_content)
    .map_err(|e| format!("write {}: {}", manifest_path.display(), e))?;

  let src_dir = dir.join("src");
  std::fs::create_dir_all(&src_dir).map_err(|e| format!("create src directory: {}", e))?;

  let gitignore_path = dir.join(".gitignore");
  std::fs::write(&gitignore_path, "output/\n").map_err(|e| format!("write .gitignore: {}", e))?;

  let main_ds = src_dir.join("main.ds");
  std::fs::write(&main_ds, "").map_err(|e| format!("write {}: {}", main_ds.display(), e))?;

  println!("Initialized Duckstruct project in {}", dir.display());
  if let Some(top) = join_workspace(dir)? {
    println!("Added it to the workspace in {}", top.display());
  }
  Ok(())
}

/// Lists the new project in `dir` among the members of the workspace it's in the folder of, if
/// there's one, giving where that is.
fn join_workspace(dir: &Path) -> Result<Option<PathBuf>, String> {
  let failed = |e: std::io::Error| format!("{}: {}", dir.display(), e);
  let dir = dir.canonicalize().map_err(failed)?;
  let around = dir
    .parent()
    .and_then(|p| manifest::find_manifest_dir(p).ok());
  let Some(top) = around.and_then(|p| workspace::root_of(&p).transpose()) else {
    return Ok(None);
  };
  let top = top?;
  if workspace::root_of(&dir)?.is_some() {
    return Ok(None);
  }
  let Ok(inside) = dir.strip_prefix(&top) else {
    return Ok(None);
  };
  let parts: Vec<_> = inside.iter().map(|part| part.to_string_lossy()).collect();
  let path = top.join(MANIFEST_FILENAME);
  let text = std::fs::read_to_string(&path).map_err(|e| format!("{}: {}", path.display(), e))?;
  let mut manifest: toml_edit::DocumentMut = text
    .parse()
    .map_err(|e| format!("{}: {}", path.display(), e))?;
  let members = manifest["workspace"]["members"]
    .as_array_mut()
    .ok_or_else(|| format!("{}: `members` isn't a list", path.display()))?;
  members.push(parts.join("/"));
  std::fs::write(&path, manifest.to_string())
    .map_err(|e| format!("write {}: {}", path.display(), e))?;
  Ok(Some(top))
}
