//! `ds fetch`, `ds update` and `ds add`: a project's dependencies.

use std::path::{Path, PathBuf};

use compile::deps::{self, Unlock};
use compile::{manifest, workspace};

/// The project the current directory is in.
fn project() -> Result<PathBuf, String> {
  let here = std::env::current_dir().map_err(|e| e.to_string())?;
  manifest::find_manifest_dir(&here)
}

/// Fetches what the project's dependencies need, and writes `duckstruct.lock`: `unlock`'s
/// commits are asked for again (`ds update`).
fn fetch(root: &Path, unlock: &Unlock) -> Result<(), String> {
  let graph = deps::fetch(root, unlock)?;
  let n = graph.dependency_count();
  match n {
    0 => println!("No dependencies"),
    1 => println!("1 dependency ready"),
    n => println!("{n} dependencies ready"),
  }
  if let Some(top) = workspace::root_of(root)? {
    for member in workspace::projects(&top)?.iter().filter(|p| **p != top) {
      let own = member.join(deps::LOCK_FILENAME);
      if own.exists() {
        eprintln!(
          "{} isn't used, and can be deleted: a workspace has one, at its top",
          own.display()
        );
      }
    }
  }
  Ok(())
}

fn exit_on(result: Result<(), String>) -> i32 {
  match result {
    Ok(()) => 0,
    Err(e) => {
      eprintln!("{e}");
      1
    }
  }
}

/// `ds fetch`.
pub fn run_fetch() -> i32 {
  exit_on(project().and_then(|root| fetch(&root, &Unlock::None)))
}

/// `ds update`: all the git dependencies, or those of `names`.
pub fn run_update(names: Vec<String>) -> i32 {
  let unlock = if names.is_empty() {
    Unlock::All
  } else {
    Unlock::Names(names)
  };
  exit_on(project().and_then(|root| fetch(&root, &unlock)))
}

/// Where `ds add` finds a dependency.
pub struct Add {
  pub name: String,
  pub path: Option<String>,
  pub git: Option<String>,
  pub dir: Option<String>,
  pub version: Option<String>,
  pub tag: Option<String>,
  pub branch: Option<String>,
  pub rev: Option<String>,
}

/// `ds add`: the dependency in `[dependencies]`, then fetched. If fetching fails, the manifest
/// is as it was.
pub fn run_add(add: Add) -> i32 {
  exit_on(project().and_then(|root| {
    let path = root.join(manifest::MANIFEST_FILENAME);
    let before = std::fs::read_to_string(&path)
      .map_err(|e| format!("Failed to read {}: {}", path.display(), e))?;
    let after = with_dependency(&before, &add)?;
    std::fs::write(&path, &after)
      .map_err(|e| format!("Failed to write {}: {}", path.display(), e))?;
    if let Err(e) = fetch(&root, &Unlock::None) {
      let _ = std::fs::write(&path, &before);
      return Err(e);
    }
    Ok(())
  }))
}

/// Whether an entry of `[dependencies]` holds dependencies, rather than being one.
fn is_scope(item: &toml_edit::Item) -> bool {
  item
    .as_table_like()
    .is_some_and(|t| t.iter().any(|(_, value)| value.as_table_like().is_some()))
}

/// `manifest`'s text with `add` in its `[dependencies]`, replacing one of that name, and the
/// rest as it was written.
fn with_dependency(manifest: &str, add: &Add) -> Result<String, String> {
  let mut doc: toml_edit::DocumentMut = manifest
    .parse()
    .map_err(|e| format!("Invalid manifest: {e}"))?;
  let mut spec = toml_edit::InlineTable::new();
  match (&add.path, &add.git) {
    (Some(path), None) => {
      spec.insert("path", path.as_str().into());
    }
    (None, Some(git)) => {
      spec.insert("git", git.as_str().into());
      for (key, value) in [
        ("dir", &add.dir),
        ("version", &add.version),
        ("tag", &add.tag),
        ("branch", &add.branch),
        ("rev", &add.rev),
      ] {
        if let Some(v) = value {
          spec.insert(key, v.as_str().into());
        }
      }
    }
    _ => return Err("Give `--path <folder>` or `--git <url>`".to_string()),
  }
  let table = doc
    .entry("dependencies")
    .or_insert_with(|| toml_edit::Item::Table(toml_edit::Table::new()))
    .as_table_mut()
    .ok_or("The manifest's `dependencies` isn't a table")?;
  match add.name.split_once("::") {
    None => {
      if table.get(&add.name).is_some_and(is_scope) {
        return Err(format!(
          "`{0}` is a scope in [dependencies]: add to it, as `{0}::<name>`",
          add.name
        ));
      }
      table.insert(&add.name, toml_edit::value(spec));
    }
    Some((scope, name)) => {
      let in_it = table.entry(scope).or_insert_with(|| {
        let mut new = toml_edit::Table::new();
        new.set_dotted(true);
        toml_edit::Item::Table(new)
      });
      if !is_scope(in_it) && !in_it.as_table_like().is_some_and(|t| t.is_empty()) {
        return Err(format!(
          "`{scope}` is a dependency in [dependencies], so it can't be a scope too"
        ));
      }
      in_it
        .as_table_like_mut()
        .ok_or_else(|| format!("The manifest's `dependencies.{scope}` isn't a table"))?
        .insert(name, toml_edit::value(spec));
    }
  }
  let text = doc.to_string();
  // What `ds` would make of it, before it's written.
  let parsed: manifest::Manifest =
    toml::from_str(&text).map_err(|e| format!("Invalid manifest: {e}"))?;
  deps::dependencies(&parsed)?;
  Ok(text)
}

#[cfg(test)]
mod tests {
  use super::*;

  fn add(name: &str) -> Add {
    Add {
      name: name.to_string(),
      path: None,
      git: None,
      dir: None,
      version: None,
      tag: None,
      branch: None,
      rev: None,
    }
  }

  #[test]
  fn add_keeps_the_rest_of_the_manifest() {
    let before =
      "entrypoint = \"src/main.ds\"  # where it starts\n\n[target]\nbackend = \"llvm\"\n";
    let after = with_dependency(
      before,
      &Add {
        path: Some("../shapes".into()),
        ..add("shapes")
      },
    )
    .unwrap();
    assert_eq!(
      after,
      "entrypoint = \"src/main.ds\"  # where it starts\n\n[target]\nbackend = \"llvm\"\n\n[dependencies]\nshapes = { path = \"../shapes\" }\n"
    );
    let again = with_dependency(
      &after,
      &Add {
        git: Some("https://example.com/text.git".into()),
        tag: Some("v1.0.0".into()),
        ..add("text")
      },
    )
    .unwrap();
    assert!(again.ends_with(
      "shapes = { path = \"../shapes\" }\ntext = { git = \"https://example.com/text.git\", tag = \"v1.0.0\" }\n"
    ));
  }

  #[test]
  fn add_refuses_what_the_manifest_wouldnt_take() {
    let before = "entrypoint = \"main.ds\"\n";
    assert_eq!(
      with_dependency(before, &add("x")).unwrap_err(),
      "Give `--path <folder>` or `--git <url>`"
    );
    assert!(with_dependency(
      before,
      &Add {
        path: Some("x".into()),
        ..add("json")
      }
    )
    .unwrap_err()
    .contains("standard library"));
  }
}
