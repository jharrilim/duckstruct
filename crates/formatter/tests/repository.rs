//! Formats every `.ds` file in the repository, in memory. `format` itself checks that each
//! is still the same program; this also checks that formatting twice changes nothing more.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

use formatter::{format, FormatError, Options};

fn sources_in(dir: &Path, found: &mut Vec<PathBuf>) {
  for entry in fs::read_dir(dir).expect("read directory").flatten() {
    let path = entry.path();
    let name = entry.file_name();
    let name = name.to_string_lossy();
    if path.is_dir() {
      // (`std/browser` is written by tools/browser, a member to a line whatever its length.)
      if path.ends_with("std/browser") {
        continue;
      }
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

  // Each file on its own, as many at a time as there are cores.
  let jobs = std::thread::available_parallelism().map_or(1, |n| n.get());
  let next = AtomicUsize::new(0);
  let formatted = AtomicUsize::new(0);
  let failures: Vec<String> = std::thread::scope(|scope| {
    let workers: Vec<_> = (0..jobs)
      .map(|_| {
        scope.spawn(|| {
          let mut failures = Vec::new();
          while let Some(path) = sources.get(next.fetch_add(1, Ordering::Relaxed)) {
            let source = fs::read_to_string(path).expect("read source");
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
                  formatted.fetch_add(1, Ordering::Relaxed);
                  if format(&once, &options).ok().as_ref() != Some(&once) {
                    failures.push(format!("{}: changes when formatted again", path.display()));
                  }
                }
                // Some are there to show errors.
                Err(FormatError::Syntax(_)) => {}
                Err(e) => failures.push(format!("{}: {e}", path.display())),
              }
            }
          }
          failures
        })
      })
      .collect();
    workers
      .into_iter()
      .flat_map(|w| w.join().expect("worked on"))
      .collect()
  });
  let formatted = formatted.into_inner();
  assert!(failures.is_empty(), "{}", failures.join("\n"));
  assert!(formatted > 600, "only {formatted} formatted");
}
