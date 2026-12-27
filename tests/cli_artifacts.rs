//! What a project gets of one it depends on with `artifact = "js"`, and a page's `public` folder
//! (docs/design/workspaces.md). Run by Node here, and natively with LLVM.

use std::path::{Path, PathBuf};
use std::process::Command;

fn said(dir: &Path, args: &[&str]) -> (String, bool) {
  let out = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.parent().unwrap().join("cache"))
    .output()
    .unwrap();
  let text = String::from_utf8_lossy(&out.stderr) + String::from_utf8_lossy(&out.stdout);
  (text.into_owned(), out.status.success())
}

fn targets() -> Vec<&'static str> {
  let node = Command::new("node").arg("--version").output();
  let mut targets = Vec::new();
  if node.is_ok_and(|o| o.status.success()) {
    targets.push("js");
  }
  if cfg!(feature = "llvm") {
    targets.push("llvm");
  }
  targets
}

/// What the program in `dir` prints on each target, which is the same.
#[track_caller]
fn runs(dir: &Path) -> String {
  let mut all = targets().into_iter().map(|target| {
    let (text, ok) = said(dir, &["run", "--target", target]);
    assert!(ok, "{}: {}", target, text);
    text
  });
  let first = all.next().expect("Node, or LLVM");
  for other in all {
    assert_eq!(first, other);
  }
  first
}

fn write(dir: &Path, files: &[(&str, &str)]) {
  for (path, content) in files {
    let path = dir.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, content).unwrap();
  }
}

/// Says each file of `web`'s, and what's in it.
const MAIN: &str = r#"use web

for file in web::files() {
  print("${file.path}, ${file.kind}, ${file.body.to_hex()}")
}
print(match web::file("nothing.txt") {
  Option::Some { value } => value.path,
  Option::None => "there's no nothing.txt",
})
"#;

fn app() -> (tempfile::TempDir, PathBuf) {
  let dir = tempfile::tempdir().unwrap();
  let app = dir.path().join("app");
  write(
    &app,
    &[
      (
        "duckstruct.toml",
        "entrypoint = \"main.ds\"\n[dependencies]\nweb = { path = \"web\", artifact = \"js\" }\n",
      ),
      ("main.ds", MAIN),
      (
        "web/duckstruct.toml",
        "entrypoint = \"main.ds\"\npublic = \"public\"\n[workers]\ncounter = \"counter.ds\"\n[dependencies]\nshared = { path = \"../shared\" }\n",
      ),
      (
        "web/main.ds",
        "use browser::{ document }\nuse shared::{ name }\ndocument.title = name()\n",
      ),
      ("web/counter.ds", "print(\"counting\")\n"),
      ("web/list.ds", "pub f size() = 3\n"),
      ("web/public/index.html", "<title>$x \"é\"</title>\n"),
      ("web/public/css/page.css", "body {}\n"),
      ("web/public/.hidden", "no\n"),
      ("shared/duckstruct.toml", "entrypoint = \"lib.ds\"\n"),
      ("shared/lib.ds", "pub f name(): string = \"a page\"\n"),
    ],
  );
  let every: Vec<u8> = (0..=255u8).cycle().take(5000).collect();
  std::fs::write(app.join("web/public/every.bin"), every).unwrap();
  (dir, app)
}

fn hex(path: &Path) -> String {
  let bytes = std::fs::read(path).unwrap();
  bytes.iter().map(|b| format!("{b:02x}")).collect()
}

#[test]
fn a_program_has_what_a_page_builds_to() {
  let (_dir, app) = app();
  let text = runs(&app);
  // Just what building the page on its own writes.
  let (built, ok) = said(&app, &["compile", "web"]);
  assert!(ok, "{}", built);
  let files = [
    ("index.js", "text/javascript; charset=utf-8"),
    ("counter.js", "text/javascript; charset=utf-8"),
    ("css/page.css", "text/css; charset=utf-8"),
    ("every.bin", "application/octet-stream"),
    ("index.html", "text/html; charset=utf-8"),
  ];
  let mut expected = String::new();
  for (path, kind) in files {
    let body = hex(&app.join("web/output/js").join(path));
    expected.push_str(&format!("{path}, {kind}, {body}\n"));
  }
  expected.push_str("there's no nothing.txt\n");
  assert_eq!(text, expected);
}

#[test]
fn it_is_built_again_when_the_page_changes() {
  let (_dir, app) = app();
  let mut before = runs(&app);
  let mut changes = |what: &str, files: &[(&str, &str)]| {
    write(&app, files);
    let now = runs(&app);
    assert_ne!(before, now, "{}", what);
    assert_eq!(now, runs(&app), "{}", what);
    before = now;
  };
  changes(
    "a module only the page uses",
    &[("shared/lib.ds", "pub f name(): string = \"another\"\n")],
  );
  changes("a worker", &[("web/counter.ds", "print(\"two\")\n")]);
  changes("a public file", &[("web/public/css/page.css", "p {}\n")]);
  changes("a new public file", &[("web/public/new.txt", "")]);
  std::fs::remove_file(app.join("web/public/new.txt")).unwrap();
  let without = runs(&app);
  assert!(!without.contains("new.txt"), "{}", without);
}

#[test]
fn the_pages_modules_can_be_used_too() {
  let (_dir, app) = app();
  write(
    &app,
    &[(
      "main.ds",
      "use web\nuse web::list::{ size }\nprint(size())\nprint(web::files().length())\n",
    )],
  );
  assert_eq!(runs(&app), "3\n5\n");
}

/// What's in the files is nothing the checker knows, or whether a program is right would depend on
/// it; and checking builds nothing.
#[test]
fn a_program_is_checked_without_building_the_page() {
  let (_dir, app) = app();
  write(
    &app,
    &[
      (
        "main.ds",
        "use web\nprint(match web::file(\"index.js\") {\n  Option::Some { value } => value.body[0],\n  Option::None => 0,\n})\nif web::files().length() == 0 { print(\"none\") }\n",
      ),
      ("web/main.ds", "let x: string = 1\n"),
    ],
  );
  assert_eq!(
    said(&app, &["check", "--json", "main.ds"]),
    ("[]\n".to_string(), true)
  );
  assert!(!app.join("output").exists());
  // Building does, and says what's wrong with it.
  let target = targets()[0];
  let (text, ok) = said(&app, &["run", "--target", target]);
  assert!(!ok && text.contains("--> web/main.ds:1:17"), "{}", text);
  // No warnings with the page's files known.
  write(&app, &[("web/main.ds", "print(1)\n")]);
  let text = runs(&app);
  assert!(!text.contains("warning"), "{}", text);
}

#[test]
fn hovering_shows_what_it_declares() {
  let (_dir, app) = app();
  let mut query = Command::new(env!("CARGO_BIN_EXE_ds"))
    .args([
      "ide",
      "query",
      "--file",
      "main.ds",
      "--line",
      "2",
      "--character",
      "18",
    ])
    .args(["--project", "."])
    .current_dir(&app)
    .stdin(std::process::Stdio::piped())
    .stdout(std::process::Stdio::piped())
    .spawn()
    .unwrap();
  use std::io::Write;
  query
    .stdin
    .take()
    .unwrap()
    .write_all(MAIN.as_bytes())
    .unwrap();
  let out = query.wait_with_output().unwrap();
  let text = String::from_utf8_lossy(&out.stdout);
  assert!(text.contains("files(): [File]"), "{}", text);
}

#[test]
fn what_is_wrong_with_one_is_said() {
  let (_dir, app) = app();
  let target = targets()[0];
  let says = |files: &[(&str, &str)], says: &str| {
    write(&app, files);
    let (text, ok) = said(&app, &["run", "--target", target]);
    assert!(!ok && text.contains(says), "{}: {}", says, text);
  };
  let page = std::fs::read_to_string(app.join("web/duckstruct.toml")).unwrap();
  let web = "web/duckstruct.toml";
  says(
    &[(web, &format!("{page}\n[target]\nbackend = \"llvm\"\n"))],
    "isn't a program for JavaScript",
  );
  says(
    &[(web, &page.replace("\"public\"", "\"gone\""))],
    "isn't there",
  );
  says(
    &[(web, &page.replace("\"public\"", "\"../web\""))],
    "isn't a folder inside",
  );
  says(
    &[(web, &page), ("web/public/index.js", "")],
    "has the name of a file that the project is built to",
  );
  std::fs::remove_file(app.join("web/public/index.js")).unwrap();
  // Around in a circle.
  says(
    &[
      (
        web,
        &format!("{page}app = {{ path = \"..\", artifact = \"js\" }}\n"),
      ),
      ("web/main.ds", "use app\nprint(app::files().length())\n"),
    ],
    "can't be built with what it builds to in it",
  );
  says(
    &[(
      "duckstruct.toml",
      "entrypoint = \"main.ds\"\n[dependencies]\nweb = { path = \"web\", artifact = \"llvm\" }\n",
    )],
    "`artifact` is \"js\"",
  );
}

/// A dependency's folder may be a checkout that's shared: what it's built to is the project's.
#[test]
fn it_is_built_in_the_projects_own_output() {
  let (_dir, app) = app();
  runs(&app);
  assert!(app.join("output/artifacts").is_dir());
  assert!(!app.join("web/output").exists());
}

/// A page in a git repository, with a dependency of its own in another.
#[test]
fn a_page_from_git_leaves_its_checkout_alone() {
  let git = |dir: &Path, args: &[&str]| {
    let out = Command::new("git")
      .args(["-c", "user.name=t", "-c", "user.email=t@example.com"])
      .args(["-c", "commit.gpgsign=false"])
      .args(args)
      .current_dir(dir)
      .output()
      .unwrap();
    assert!(out.status.success(), "git {:?}", args);
  };
  let dir = tempfile::tempdir().unwrap();
  let repository = |name: &str, files: &[(&str, &str)]| {
    let at = dir.path().join(name);
    write(&at, files);
    git(&at, &["init", "-q", "-b", "main"]);
    git(&at, &["add", "-A"]);
    git(&at, &["commit", "-qm", "one"]);
    at.to_string_lossy().into_owned()
  };
  let names = repository(
    "names",
    &[
      ("duckstruct.toml", "entrypoint = \"lib.ds\"\n"),
      ("lib.ds", "pub f name() = \"Dot\"\n"),
    ],
  );
  let manifest = format!(
    "entrypoint = \"main.ds\"\npublic = \"public\"\n[dependencies]\nnames = {{ git = \"{names}\" }}\n"
  );
  let page = repository(
    "page",
    &[
      ("duckstruct.toml", &manifest),
      ("main.ds", "use names::{ name }\nprint(name())\n"),
      ("public/a.txt", "a\n"),
    ],
  );
  let app = dir.path().join("app");
  let manifest = format!(
    "entrypoint = \"main.ds\"\n[dependencies]\nweb = {{ git = \"{page}\", artifact = \"js\" }}\n"
  );
  let main = "use web\nfor file in web::files() { print(file.path) }\n";
  write(&app, &[("duckstruct.toml", &manifest), ("main.ds", main)]);
  let target = targets()[0];
  let (text, ok) = said(&app, &["run", "--target", target]);
  assert!(ok && text == "index.js\na.txt\n", "{}", text);
  let lock = std::fs::read_to_string(app.join("duckstruct.lock")).unwrap();
  assert_eq!(lock.matches("[[package]]").count(), 2, "{}", lock);
  let mut found = Vec::new();
  let mut folders = vec![dir.path().join("cache/git")];
  while let Some(folder) = folders.pop() {
    for entry in std::fs::read_dir(folder).unwrap().flatten() {
      found.push(entry.file_name().to_string_lossy().into_owned());
      if entry.path().is_dir() {
        folders.push(entry.path());
      }
    }
  }
  assert!(found.contains(&"a.txt".to_string()), "{:?}", found);
  assert!(
    !found
      .iter()
      .any(|name| name == "output" || name == "duckstruct.lock"),
    "{:?}",
    found
  );
}
