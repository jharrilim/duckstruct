//! `skill` command: an agent skill that teaches a coding agent the language, from `SKILL.md`.

use std::path::{Path, PathBuf};

const SKILL: &str = include_str!("skill/SKILL.md");

/// Where Claude Code, and the agents that follow it, look for skills.
const SKILLS_DIR: &str = ".claude/skills";

pub fn show() {
  print!("{}", SKILL);
}

/// Writes the skill to `<dir>/duckstruct/SKILL.md`. `dir` is the skills folder of the current
/// directory, or with `user` that of the home directory, unless given. Returns the exit status.
pub fn install(dir: Option<PathBuf>, user: bool, force: bool) -> i32 {
  match write(dir, user, force) {
    Ok(message) => {
      println!("{}", message);
      0
    }
    Err(e) => {
      eprintln!("skill install failed: {}", e);
      1
    }
  }
}

fn write(dir: Option<PathBuf>, user: bool, force: bool) -> Result<String, String> {
  let skills = match dir {
    Some(dir) => dir,
    None if user => home::home_dir()
      .ok_or("no home directory: say where with --dir")?
      .join(SKILLS_DIR),
    None => PathBuf::from(SKILLS_DIR),
  };
  let folder = skills.join("duckstruct");
  let path = folder.join("SKILL.md");
  let failed = |path: &Path, e: std::io::Error| format!("{}: {}", path.display(), e);
  let existing = match std::fs::read(&path) {
    Ok(bytes) => Some(bytes),
    Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
    Err(e) => return Err(failed(&path, e)),
  };
  match existing {
    Some(bytes) if bytes == SKILL.as_bytes() => {
      return Ok(format!("{} is already up to date", path.display()));
    }
    Some(_) if !force => {
      return Err(format!(
        "{} is different from this `ds`'s; nothing was changed (--force replaces it)",
        path.display()
      ));
    }
    _ => {}
  }
  std::fs::create_dir_all(&folder).map_err(|e| failed(&folder, e))?;
  std::fs::write(&path, SKILL).map_err(|e| failed(&path, e))?;
  Ok(format!(
    "Installed the duckstruct skill in {}",
    path.display()
  ))
}
