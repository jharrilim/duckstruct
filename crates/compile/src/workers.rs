//! A project's `[workers]` (docs/design/browser.md, step 6): the programs that its page starts, each
//! named with its file. One is built beside the page's own, to `<name>.js`, which `browser`'s
//! `beside` gives the address of.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use diagnostics::Diagnostic;

use crate::manifest::{self, Manifest};

/// What only a page has, and what only a worker of some kind does, in `browser`.
const A_PAGES: &[&str] = &["document", "window"];
const A_WORKERS: &[&str] = &["worker", "shared_worker", "service_worker", "audio_worklet"];

/// The file of each of the project's workers, by name.
pub(crate) fn workers(root: &Path) -> Result<BTreeMap<String, PathBuf>, String> {
  let manifest = manifest::load_manifest(root)?;
  parse(&manifest, root).map_err(|problem| {
    let path = root.join(manifest::MANIFEST_FILENAME);
    format!("{}: {}", path.display(), problem)
  })
}

fn parse(manifest: &Manifest, root: &Path) -> Result<BTreeMap<String, PathBuf>, String> {
  let Some(section) = &manifest.workers else {
    return Ok(BTreeMap::new());
  };
  let toml::Value::Table(section) = section else {
    return Err("`workers` is a table of workers, each `name = \"src/name.ds\"`".to_string());
  };
  let file = |(name, file): (&String, &toml::Value)| {
    let Some(file) = file.as_str().filter(|file| !file.is_empty()) else {
      return Err(format!(
        "[workers]: `{name}` is a worker's file, such as `{name} = \"src/{name}.ds\"`"
      ));
    };
    if name == "index" {
      return Err("[workers]: `index` is what the page's own program is built to".to_string());
    }
    if !name
      .chars()
      .all(|c| c.is_alphanumeric() || "-_".contains(c))
    {
      return Err(format!(
        "[workers]: `{name}` can't be a worker's name, which has letters, digits, `-` and `_`"
      ));
    }
    Ok((name.clone(), root.join(file)))
  };
  section.iter().map(file).collect()
}

/// An error for each `use` in `program` of what it hasn't got: in a worker, what's only in a page,
/// and in the program of a page that has workers, what's only in one.
pub(crate) fn elsewhere(program: &ast::Root, is_worker: bool) -> Vec<Diagnostic> {
  let has_not = if is_worker { A_PAGES } else { A_WORKERS };
  let uses = program.stmts().filter_map(|stmt| match stmt {
    ast::Stmt::Use(u) if u.path()?.segments() == ["browser"] => Some(u),
    _ => None,
  });
  let mut out = Vec::new();
  for u in uses {
    for name in u.items() {
      if !has_not.contains(&name.as_str()) {
        continue;
      }
      let (message, label, help) = match is_worker {
        true => (
          format!("a worker has no `{name}`"),
          "this file is one of the project's `[workers]`",
          "send the page a message, and have it do what needs the page",
        ),
        false => (
          format!("a page has no `{name}`"),
          "this program is a page's",
          "put this in a file of its own, and name it under `[workers]` in duckstruct.toml",
        ),
      };
      out.push(
        Diagnostic::error("js::elsewhere", message, u.span())
          .with_primary_label(label.to_string())
          .with_help(help.to_string()),
      );
    }
  }
  out
}

#[cfg(test)]
mod tests {
  use super::*;

  fn named(workers: &str) -> Result<BTreeMap<String, PathBuf>, String> {
    let text = format!("entrypoint = \"src/main.ds\"\n{}", workers);
    let manifest: Manifest = toml::from_str(&text).expect("a manifest");
    parse(&manifest, Path::new("/project"))
  }

  #[test]
  fn each_worker_has_a_file() {
    let got = named("[workers]\ncounter = \"src/counter.ds\"").expect("a worker");
    assert_eq!(got["counter"], PathBuf::from("/project/src/counter.ds"));
    assert!(named("").expect("none").is_empty());
  }

  #[test]
  fn what_is_wrong_with_one_is_said() {
    for (text, says) in [
      ("workers = 1", "is a table of workers"),
      ("[workers]\na = 1", "is a worker's file"),
      ("[workers]\nindex = \"a.ds\"", "the page's own"),
      ("[workers]\n\"a/b\" = \"a.ds\"", "can't be a worker's name"),
    ] {
      let problem = named(text).expect_err(text);
      assert!(problem.contains(says), "{}: {}", text, problem);
    }
  }
}
