//! Formats every `.ds` file in the repository, in memory. `format` itself checks that each
//! is still the same program; this also checks that formatting twice changes nothing more.

use std::fs;
use std::path::{Path, PathBuf};

use formatter::{format, FormatError, Options};

#[path = "../../../tests/support/parallel.rs"]
mod parallel;

fn sources_in(dir: &Path, found: &mut Vec<PathBuf>) {
  for entry in fs::read_dir(dir).expect("read directory").flatten() {
    let path = entry.path();
    let name = entry.file_name();
    let name = name.to_string_lossy();
    if path.is_dir() {
      if !name.starts_with('.') && !["target", "node_modules", "output"].contains(&&*name) {
        sources_in(&path, found);
      }
    } else if path.extension().is_some_and(|x| x == "ds") {
      found.push(path);
    }
  }
}

#[test]
fn every_program_stays_the_same_program() {
  let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
  let mut sources = Vec::new();
  sources_in(&root, &mut sources);

  // Each file's count of formattings and its failures, several files at once.
  let results = parallel::map(&sources, |path| {
    let source = fs::read_to_string(path).expect("read source");
    let mut formatted = 0;
    let mut failures = Vec::new();
    for (width, semicolons) in [
      (100, false),
      (100, true),
      (60, false),
      (60, true),
      (20, false),
    ] {
      let options = Options { width, semicolons };
      match format(&source, &options) {
        Ok(once) => {
          formatted += 1;
          if format(&once, &options).ok().as_ref() != Some(&once) {
            failures.push(format!("{}: changes when formatted again", path.display()));
          }
        }
        // Some are there to show errors.
        Err(FormatError::Syntax(_)) => {}
        Err(e) => failures.push(format!("{}: {e}", path.display())),
      }
    }
    (formatted, failures)
  });
  let formatted: usize = results.iter().map(|(n, _)| n).sum();
  let failures: Vec<&String> = results.iter().flat_map(|(_, f)| f).collect();
  assert!(
    failures.is_empty(),
    "{}",
    failures
      .iter()
      .map(|f| f.as_str())
      .collect::<Vec<_>>()
      .join("\n")
  );
  assert!(formatted > 600, "only {formatted} formatted");
}
