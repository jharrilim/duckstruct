//! The page that says how much of each browser API works
//! (`site/src/content/docs/docs/reference/browser-apis.md`) is counted, and can't fall behind:
//!
//! - `tools/browser/tested.txt` is the members that the programs of `tests/browser/programs` use,
//!   as the checker sees them.
//! - The page is what `tools/browser/page.mjs` writes from that and the files beside it.
//!
//! `runt browser-apis` writes both again.

use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

fn root() -> &'static Path {
  Path::new(env!("CARGO_MANIFEST_DIR"))
}

/// Each program's first file.
fn programs() -> Vec<PathBuf> {
  let dir = root().join("tests/browser/programs");
  let entries = fs::read_dir(dir).expect("read the programs' directory");
  let mut paths: Vec<PathBuf> = entries
    .flatten()
    .map(|e| e.path())
    .map(|p| match p.is_dir() {
      true => p.join("main.ds"),
      false => p,
    })
    .filter(|p| p.extension().is_some_and(|x| x == "ds"))
    .collect();
  paths.sort();
  paths
}

/// The files of `tests/browser/projects`, each with its project's folder: a worker's isn't a module of
/// any other.
fn of_projects() -> Vec<(PathBuf, PathBuf)> {
  let inside = |dir: &Path| {
    let entries = fs::read_dir(dir).expect("read a folder of tests/browser/projects");
    entries.flatten().map(|e| e.path()).collect::<Vec<_>>()
  };
  let mut out = Vec::new();
  for project in inside(&root().join("tests/browser/projects")) {
    for file in inside(&project.join("src")) {
      out.push((file, project.clone()));
    }
  }
  out
}

fn used_by(path: &Path, project: Option<&Path>) -> BTreeSet<String> {
  let source = fs::read_to_string(path).expect("read program");
  let file = ast::Root::cast(parser::parse(&source).syntax()).expect("parses");
  let checked = compile::check_file(file, path, project, duckstruct_std::Backend::Js);
  let (tycheck, _) = checked.unwrap_or_else(|e| panic!("{}: {}", path.display(), e));
  tycheck.hosts_used()
}

#[test]
fn the_page_is_up_to_date() {
  let tested: BTreeSet<String> = programs()
    .iter()
    .flat_map(|p| used_by(p, None))
    .chain(
      of_projects()
        .iter()
        .flat_map(|(file, project)| used_by(file, Some(project))),
    )
    .collect();
  let mut text = String::from(
    "# Written by `cargo test`: the members of `browser` that the programs in tests/browser use.\n",
  );
  for member in &tested {
    text.push_str(member);
    text.push('\n');
  }
  let path = root().join("tools/browser/tested.txt");
  let update = std::env::var_os("DS_UPDATE").is_some();
  if update {
    fs::write(&path, &text).expect("write tested.txt");
  }
  assert!(
    fs::read_to_string(&path).is_ok_and(|now| now == text),
    "tools/browser/tested.txt isn't what the tests use: run `runt browser-apis`"
  );
  let mut page = Command::new("node");
  page.arg(root().join("tools/browser/page.mjs"));
  if !update {
    page.arg("--check");
  }
  match page.output() {
    Ok(out) => assert!(
      out.status.success(),
      "{}",
      String::from_utf8_lossy(&out.stderr)
    ),
    Err(_) => eprintln!("skipping the page: there's no `node`"),
  }
}
