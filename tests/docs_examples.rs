//! Every ```duckstruct example in the docs site, and in the agent skill, compiles (to JavaScript) and, when
//! `node` is installed, runs without throwing. Keeps the docs honest as the language
//! changes.
//!
//! An example that uses a module needing a native build (`file`, `net`, `http`, `os`,
//! `sqlite`) can't compile to JavaScript: it's checked for LLVM instead, and not run (LLVM
//! runs only in Docker). One that uses `browser` isn't run either, as it needs a page.
//!
//! Fence markers after the language:
//! - ```duckstruct fails: the example shows an error, so it must not compile.
//! - ```duckstruct nocheck: skipped (e.g. imports that need other files).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

use compile::{Compiler, TargetLang};

struct Example {
  location: String,
  marker: String,
  code: String,
}

/// Every Markdown page under `dir`, in its subfolders too (`guide/`, `docs/`).
fn pages_in(dir: &Path, pages: &mut Vec<PathBuf>) {
  for entry in fs::read_dir(dir).expect("read docs").flatten() {
    let path = entry.path();
    if path.is_dir() {
      pages_in(&path, pages);
    } else if path.extension().is_some_and(|x| x == "md" || x == "mdx") {
      pages.push(path);
    }
  }
}

fn examples() -> Vec<Example> {
  let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("site/src/content/docs");
  let mut pages = Vec::new();
  pages_in(&dir, &mut pages);
  // The skill `ds skill install` writes for coding agents.
  let skill = Path::new(env!("CARGO_MANIFEST_DIR")).join("crates/cli/src/commands/skill/SKILL.md");
  pages.push(skill);
  pages.sort();
  let mut examples = Vec::new();
  for page in pages {
    let text = fs::read_to_string(&page).expect("read page");
    let name = page
      .strip_prefix(&dir)
      .unwrap_or(&page)
      .to_string_lossy()
      .into_owned();
    let mut lines = text.lines().enumerate();
    while let Some((n, line)) = lines.next() {
      let Some(rest) = line.trim_start().strip_prefix("```duckstruct") else {
        continue;
      };
      let mut code = String::new();
      for (_, l) in lines.by_ref() {
        if l.trim_start().starts_with("```") {
          break;
        }
        code.push_str(l);
        code.push('\n');
      }
      examples.push(Example {
        location: format!("{}:{}", name, n + 1),
        marker: rest.trim().to_string(),
        code,
      });
    }
  }
  assert!(
    !examples.is_empty(),
    "no examples found in {}",
    dir.display()
  );
  examples
}

/// The errors checking the program at `entry` for LLVM gives, if any.
fn native_check_errors(entry: &Path) -> Option<String> {
  let source = fs::read_to_string(entry).expect("read example");
  let root = ast::Root::cast(parser::parse(&source).syntax()).expect("example parses");
  match compile::check_file(root, entry, None, duckstruct_std::Backend::Llvm) {
    Err(e) => Some(String::from(e)),
    Ok((tycheck, _)) if tycheck.diagnostics.has_errors() => {
      Some(format!("{:?}", tycheck.diagnostics.bundle.items))
    }
    Ok(_) => None,
  }
}

/// What's wrong with `example`, if anything.
fn check(example: &Example, has_node: bool) -> Option<String> {
  if example.marker == "nocheck" {
    return None;
  }
  let dir = tempfile::tempdir().expect("temp dir");
  let entry = dir.path().join("main.ds");
  fs::write(&entry, &example.code).expect("write example");
  let compiled = Compiler::new().compile_file(entry.clone(), None, TargetLang::Javascript);
  match (example.marker.as_str(), compiled) {
    ("fails", Ok(())) => Some(format!(
      "{}: marked `fails` but compiled:\n{}",
      example.location, example.code
    )),
    ("fails", Err(_)) => None,
    (_, Err(e)) if e.contains("module::native_only") || e.contains("ffi::native_only") => {
      native_check_errors(&entry).map(|e| {
        format!(
          "{}: doesn't check for LLVM:\n{}\n{}",
          example.location, example.code, e
        )
      })
    }
    (_, Err(e)) => Some(format!(
      "{}: doesn't compile:\n{}\n{}",
      example.location, example.code, e
    )),
    // Only a page can run it.
    (_, Ok(())) if example.code.contains("use browser::") => None,
    (_, Ok(())) if has_node => {
      // In the example's own directory, so ones that write files leave nothing behind.
      let out = Command::new("node")
        .arg(dir.path().join("main.js"))
        .current_dir(dir.path())
        .output()
        .expect("run node");
      (!out.status.success()).then(|| {
        format!(
          "{}: throws when run:\n{}\n{}",
          example.location,
          example.code,
          String::from_utf8_lossy(&out.stderr)
        )
      })
    }
    (_, Ok(())) => None,
  }
}

#[test]
fn docs_examples_compile_and_run() {
  let has_node = Command::new("node").arg("--version").output().is_ok();
  let examples = examples();
  // As many at a time as there are cores: each is compiled and run in a directory of its own.
  let jobs = std::thread::available_parallelism().map_or(1, |n| n.get());
  let next = AtomicUsize::new(0);
  let mut failures: Vec<(usize, String)> = std::thread::scope(|scope| {
    let workers: Vec<_> = (0..jobs)
      .map(|_| {
        scope.spawn(|| {
          let mut failures = Vec::new();
          loop {
            let i = next.fetch_add(1, Ordering::Relaxed);
            let Some(example) = examples.get(i) else {
              return failures;
            };
            failures.extend(check(example, has_node).map(|f| (i, f)));
          }
        })
      })
      .collect();
    workers
      .into_iter()
      .flat_map(|w| w.join().expect("worked on"))
      .collect()
  });
  failures.sort();
  let failures: Vec<String> = failures.into_iter().map(|(_, f)| f).collect();
  assert!(
    failures.is_empty(),
    "{} docs example(s) failed:\n\n{}",
    failures.len(),
    failures.join("\n\n")
  );
}
