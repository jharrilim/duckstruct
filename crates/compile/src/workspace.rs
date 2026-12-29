//! Workspaces (docs/design/workspaces.md): a project whose `[workspace]` lists others in its folder.
//! They share a lockfile, and its `[fmt]` and `[profile]` are theirs too, where they don't say.

use std::path::{Component, Path, PathBuf};

use crate::deps::absolute;
use crate::manifest::{self, Manifest, MANIFEST_FILENAME};

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Section {
  members: Vec<String>,
}

/// The folders `manifest`, the one in `root`, lists as members, as it writes them; `None` when it
/// has no `[workspace]`. They needn't be there: see [`projects`].
fn listed(manifest: &Manifest, root: &Path) -> Result<Option<Vec<String>>, String> {
  let Some(section) = &manifest.workspace else {
    return Ok(None);
  };
  let wrong = |why: String| {
    format!(
      "{}: invalid [workspace] section: {}",
      root.join(MANIFEST_FILENAME).display(),
      why
    )
  };
  let section: Section = section.clone().try_into().map_err(|e: toml::de::Error| {
    wrong(format!(
      "{} (it lists folders: `members = [\"web\", \"shared\"]`)",
      e.message()
    ))
  })?;
  for member in &section.members {
    let mut parts = Path::new(member).components();
    let inside = parts.all(|c| matches!(c, Component::Normal(_) | Component::CurDir));
    if !inside
      || !Path::new(member)
        .components()
        .any(|c| c != Component::CurDir)
    {
      return Err(wrong(format!("`{member}` isn't a folder inside this one")));
    }
  }
  Ok(Some(section.members))
}

/// The folder of the project whose workspace the one in `project` is in: itself, or the first above
/// with a `[workspace]`, if that lists it.
pub fn root_of(project: &Path) -> Result<Option<PathBuf>, String> {
  let project = absolute(project);
  for above in project.ancestors() {
    let path = above.join(MANIFEST_FILENAME);
    let Ok(text) = std::fs::read_to_string(&path) else {
      continue;
    };
    let manifest: Manifest = match toml::from_str(&text) {
      Ok(manifest) => manifest,
      // Without knowing what it lists, a member could take itself for a project on its own, and
      // get a lockfile. One that never was a workspace has nothing to do with this project.
      Err(e) if above != project && text.contains("[workspace]") => {
        return Err(format!("{}: invalid manifest: {}", path.display(), e));
      }
      Err(_) => continue,
    };
    if let Some(members) = listed(&manifest, above)? {
      let is_it = above == project || members.iter().any(|m| absolute(&above.join(m)) == project);
      return Ok(is_it.then(|| above.to_path_buf()));
    }
  }
  Ok(None)
}

/// The folders of the projects in the workspace of the project in `root`: that one (unless it
/// only lists them), then its members in the order they're listed. Only itself, without a
/// `[workspace]`.
pub fn projects(root: &Path) -> Result<Vec<PathBuf>, String> {
  let root = absolute(root);
  let manifest = manifest::load_manifest(&root)?;
  let members = listed(&manifest, &root)?.unwrap_or_default();
  let mut projects = Vec::new();
  if !manifest.lists_only() {
    projects.push(root.clone());
  }
  for member in members {
    let at = root.join(&member);
    let wrong = |why: &str| {
      format!(
        "{}: the member `{member}` of [workspace] {why}",
        root.join(MANIFEST_FILENAME).display()
      )
    };
    if !at.is_dir() {
      return Err(wrong("isn't there"));
    }
    if !at.join(MANIFEST_FILENAME).is_file() {
      return Err(wrong(&format!("has no {MANIFEST_FILENAME}")));
    }
    let at = absolute(&at);
    // (One that can't be read says so when it's used.)
    if manifest::load_manifest(&at).is_ok_and(|m| m.workspace.is_some()) {
      return Err(wrong("has a [workspace] of its own"));
    }
    if !projects.contains(&at) {
      projects.push(at);
    }
  }
  Ok(projects)
}

/// What `read` finds in the settings of the project in `project`: its own, and for each key it
/// doesn't give, those of the project at the top of its workspace.
pub fn settings<T>(
  project: &Path,
  read: impl Fn(&Manifest) -> Result<T, String>,
) -> Result<T, String> {
  let mut manifest = manifest::load_manifest(project)?;
  let at = |root: &Path, e: String| format!("{}: {e}", root.join(MANIFEST_FILENAME).display());
  if let Some(top) = root_of(project)?.filter(|top| *top != absolute(project)) {
    let settings = manifest::load_manifest(&top).map_err(|e| at(&top, e))?;
    // Its mistakes are its own.
    read(&settings).map_err(|e| at(&top, e))?;
    manifest.fmt = over(settings.fmt, manifest.fmt);
    manifest.profile = over(settings.profile, manifest.profile);
  }
  read(&manifest)
}

/// `own`, with what it doesn't say from `shared`, table by table.
fn over(shared: Option<toml::Value>, own: Option<toml::Value>) -> Option<toml::Value> {
  match (shared, own) {
    (Some(toml::Value::Table(mut shared)), Some(toml::Value::Table(own))) => {
      for (key, value) in own {
        let value = over(shared.remove(&key), Some(value)).expect("a value");
        shared.insert(key, value);
      }
      Some(toml::Value::Table(shared))
    }
    (shared, own) => own.or(shared),
  }
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::manifest::{OptLevel, Profile};

  fn made(files: &[(&str, &str)]) -> (tempfile::TempDir, PathBuf) {
    let dir = tempfile::tempdir().expect("temp dir");
    for (folder, manifest) in files {
      let at = dir.path().join(folder);
      std::fs::create_dir_all(&at).expect("folder");
      let text = format!("entrypoint = \"main.ds\"\n{manifest}");
      std::fs::write(at.join(MANIFEST_FILENAME), text).expect("manifest");
    }
    let root = absolute(dir.path());
    (dir, root)
  }

  #[test]
  fn a_member_is_one_thats_listed() {
    let (_dir, root) = made(&[
      ("", "[workspace]\nmembers = [\"web\", \"./libs/shared\"]"),
      ("web", ""),
      ("libs/shared", ""),
      ("examples/a", ""),
    ]);
    assert_eq!(root_of(&root), Ok(Some(root.clone())));
    assert_eq!(root_of(&root.join("web")), Ok(Some(root.clone())));
    assert_eq!(root_of(&root.join("libs/shared")), Ok(Some(root.clone())));
    assert_eq!(root_of(&root.join("examples/a")), Ok(None));
    let all = ["", "web", "libs/shared"].map(|p| absolute(&root.join(p)));
    assert_eq!(projects(&root), Ok(all.to_vec()));
    let web = root.join("web");
    assert_eq!(projects(&web), Ok(vec![web]));
  }

  #[test]
  fn what_is_wrong_with_one_is_said() {
    for (section, says) in [
      (
        "[workspace]\nmembers = [\"gone\"]",
        "`gone` of [workspace] isn't there",
      ),
      (
        "[workspace]\nmembers = [\"empty\"]",
        "has no duckstruct.toml",
      ),
      (
        "[workspace]\nmembers = [\"nested\"]",
        "has a [workspace] of its own",
      ),
      (
        "[workspace]\nmembers = [\"../x\"]",
        "isn't a folder inside this one",
      ),
      (
        "[workspace]\nmembers = [\".\"]",
        "isn't a folder inside this one",
      ),
      ("[workspace]\nmember = [\"web\"]", "unknown field `member`"),
      ("[workspace]", "missing field `members`"),
    ] {
      let (_dir, root) = made(&[("", section), ("nested", "[workspace]\nmembers = []")]);
      std::fs::create_dir(root.join("empty")).expect("folder");
      let problem = projects(&root).expect_err(section);
      assert!(problem.contains(says), "{}: {}", section, problem);
    }
  }

  #[test]
  fn a_member_changes_the_tops_settings_key_by_key() {
    let (_dir, root) = made(&[
      (
        "",
        "[workspace]\nmembers = [\"web\"]\n[fmt]\nwidth = 80\nsemicolons = true\n[profile.dev]\noptimize = \"full\"",
      ),
      ("web", "[fmt]\nwidth = 60"),
      ("other", ""),
    ]);
    let fmt = |p: &str| settings(&root.join(p), Manifest::fmt_settings).expect("settings");
    assert_eq!(
      (fmt("web").width, fmt("web").semicolons),
      (Some(60), Some(true))
    );
    assert_eq!((fmt("other").width, fmt("other").semicolons), (None, None));
    let dev = |p: &str| settings(&root.join(p), |m| m.opt_level(Profile::Dev));
    assert_eq!(dev("web"), Ok(OptLevel::Full));
    assert_eq!(dev("other"), Ok(OptLevel::None));
  }

  #[test]
  fn a_mistake_at_the_top_is_said_to_be_there() {
    let (_dir, root) = made(&[
      ("", "[workspace]\nmembers = [\"web\"]\n[fmt]\nwidth = 5"),
      ("web", ""),
    ]);
    let problem = settings(&root.join("web"), Manifest::fmt_settings).expect_err("too narrow");
    let top = root.join(MANIFEST_FILENAME);
    assert!(
      problem.starts_with(&top.display().to_string()),
      "{}",
      problem
    );
  }
}
