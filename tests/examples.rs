//! The projects in `examples/`: each compiles, with no warning, and its tests pass. One for
//! LLVM needs a `ds` with it.

use std::path::Path;
use std::process::Command;

/// `ds` with `args` in `project`, copied so that its output isn't left in the repo.
fn ds(args: &[&str], project: &Path) -> (String, bool) {
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(project)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", project.join("cache"))
    .output()
    .expect("run ds");
  let text = String::from_utf8_lossy(&out.stderr) + String::from_utf8_lossy(&out.stdout);
  (text.into_owned(), out.status.success())
}

fn copy(from: &Path, to: &Path) {
  std::fs::create_dir_all(to).expect("make folder");
  for entry in std::fs::read_dir(from).expect("read example").flatten() {
    let to = to.join(entry.file_name());
    if entry.path().is_dir() {
      // (`target` is what Cargo built of a library in one.)
      if entry.file_name() != "output" && entry.file_name() != "target" {
        copy(&entry.path(), &to);
      }
    } else {
      std::fs::copy(entry.path(), &to).expect("copy file");
    }
  }
}

#[test]
fn examples_compile_and_pass_their_tests() {
  let examples = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples");
  let mut seen = 0;
  for entry in std::fs::read_dir(&examples)
    .expect("read examples")
    .flatten()
  {
    let manifest = entry.path().join("duckstruct.toml");
    let Ok(manifest) = std::fs::read_to_string(manifest) else {
      continue;
    };
    seen += 1;
    if manifest.contains("\"llvm\"") && !cfg!(feature = "llvm") {
      continue;
    }
    let name = entry.file_name().into_string().expect("a name");
    let dir = tempfile::tempdir().expect("temp dir");
    let project = dir.path().join(&name);
    copy(&entry.path(), &project);
    let (text, ok) = ds(&["compile", "--dev"], &project);
    assert!(
      ok && !text.contains("warning"),
      "{} doesn't compile:\n{}",
      name,
      text
    );
    // One with a page of its own is for either.
    if manifest.contains("\"llvm\"") && manifest.contains("public =") {
      let (text, ok) = ds(&["compile", "--target", "js"], &project);
      assert!(ok, "{} doesn't compile for a page:\n{}", name, text);
      let (text, ok) = ds(&["test", "--target", "js"], &project);
      assert!(ok, "{}'s tests fail in JavaScript:\n{}", name, text);
    }
    // With those of the projects in its folder, where it lists some.
    let test: &[&str] = match manifest.contains("[workspace]") {
      true => &["test", "--workspace"],
      false => &["test"],
    };
    let (text, ok) = ds(test, &project);
    assert!(ok, "{}'s tests fail:\n{}", name, text);
    // The largest one's are there to be run.
    assert!(name != "vector-db" || text.contains(" passed"), "{}", text);
  }
  assert!(seen >= 4, "found only {} examples", seen);
}
