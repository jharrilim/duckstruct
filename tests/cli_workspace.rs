//! Workspaces (docs/design/workspaces.md): `[workspace]` in duckstruct.toml, with one lockfile,
//! shared settings, `--workspace`, and `kind = "modules"`. Run by Node here, and natively with LLVM.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn ds(dir: &Path, args: &[&str]) -> Output {
  let mut cache = dir;
  // One cache for a test, outside its projects.
  while !cache.join("cache").is_dir() {
    cache = cache.parent().expect("a cache above");
  }
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", cache.join("cache"))
    .output()
    .unwrap()
}

/// What a `ds` command says, stderr first, and whether it worked.
fn said(dir: &Path, args: &[&str]) -> (String, bool) {
  let out = ds(dir, args);
  let text = String::from_utf8_lossy(&out.stderr) + String::from_utf8_lossy(&out.stdout);
  (text.into_owned(), out.status.success())
}

#[track_caller]
fn works(dir: &Path, args: &[&str]) -> String {
  let (text, ok) = said(dir, args);
  assert!(ok, "ds {:?} failed: {}", args, text);
  text
}

#[track_caller]
fn fails(dir: &Path, args: &[&str]) -> String {
  let (text, ok) = said(dir, args);
  assert!(!ok, "ds {:?} worked: {}", args, text);
  text
}

fn write(dir: &Path, files: &[(&str, &str)]) {
  for (path, content) in files {
    let path = dir.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, content).unwrap();
  }
}

/// A folder with a cache, and `app` with `files` in it.
fn app(files: &[(&str, &str)]) -> (tempfile::TempDir, PathBuf) {
  let dir = tempfile::tempdir().unwrap();
  std::fs::create_dir(dir.path().join("cache")).unwrap();
  let app = dir.path().join("app");
  write(&app, files);
  (dir, app)
}

fn has_node() -> bool {
  let node = Command::new("node").arg("--version").output();
  node.is_ok_and(|o| o.status.success())
}

/// A git repository at `dir`, a package whose `hello` gives `says`: its URL.
fn repository(dir: &Path, says: &str) -> String {
  write(
    dir,
    &[
      ("duckstruct.toml", "entrypoint = \"lib.ds\"\n"),
      ("lib.ds", &format!("pub f hello(): string = \"{says}\"\n")),
    ],
  );
  for args in [
    &["init", "-q", "-b", "main"][..],
    &["add", "-A"],
    &["-c", "commit.gpgsign=false", "commit", "-qm", "one"],
  ] {
    let out = Command::new("git")
      .args(args)
      .current_dir(dir)
      .env("GIT_AUTHOR_NAME", "t")
      .env("GIT_AUTHOR_EMAIL", "t@example.com")
      .env("GIT_COMMITTER_NAME", "t")
      .env("GIT_COMMITTER_EMAIL", "t@example.com")
      .output()
      .unwrap();
    assert!(out.status.success(), "git {:?}", args);
  }
  dir.to_string_lossy().into_owned()
}

const TOP: &str = "entrypoint = \"main.ds\"\n[workspace]\nmembers = [\"web\", \"shared\"]\n";
const MEMBER: &str = "entrypoint = \"main.ds\"\n";

/// The top depends on one repository, and `web` on another.
fn with_repositories() -> (tempfile::TempDir, PathBuf) {
  let (dir, app) = app(&[
    ("main.ds", "use one::{ hello }\nprint(hello())\n"),
    ("web/main.ds", "use two::{ hello }\nprint(hello())\n"),
    ("shared/duckstruct.toml", MEMBER),
    ("shared/main.ds", ""),
  ]);
  let one = repository(&dir.path().join("one"), "one");
  let two = repository(&dir.path().join("two"), "two");
  let depends = |on: &str, url: &str| format!("[dependencies]\n{on} = {{ git = \"{url}\" }}\n");
  write(
    &app,
    &[
      ("duckstruct.toml", &format!("{TOP}{}", depends("one", &one))),
      (
        "web/duckstruct.toml",
        &format!("{MEMBER}{}", depends("two", &two)),
      ),
    ],
  );
  (dir, app)
}

#[test]
fn projects_share_a_lockfile() {
  let (_dir, app) = with_repositories();
  let web = app.join("web");
  // Whichever is built first, it has what they all depend on, and stays so.
  works(&web, &["compile"]);
  let lock = std::fs::read_to_string(app.join("duckstruct.lock")).expect("a lockfile at the top");
  assert_eq!(lock.matches("[[package]]").count(), 2, "{}", lock);
  assert!(!web.join("duckstruct.lock").exists());
  works(&app, &["compile"]);
  works(&web, &["compile"]);
  works(&app, &["compile", "--locked"]);
  works(&web, &["compile", "--locked"]);
  let after = std::fs::read_to_string(app.join("duckstruct.lock")).unwrap();
  assert_eq!(lock, after);
  assert!(works(&web, &["fetch"]).contains("2 dependencies ready"));
}

#[test]
fn a_project_is_built_whatever_is_wrong_with_another() {
  let (_dir, app) = with_repositories();
  works(&app, &["fetch"]);
  write(&app, &[("shared/duckstruct.toml", "entrypoint = ")]);
  works(&app, &["compile"]);
  works(&app.join("web"), &["compile"]);
  // What's all of theirs needs all of them.
  let text = fails(&app, &["fetch"]);
  assert!(text.contains("`shared`: Invalid manifest"), "{}", text);
}

#[test]
fn locked_is_about_all_of_them() {
  let (_dir, app) = with_repositories();
  works(&app, &["fetch"]);
  write(
    &app,
    &[("web/duckstruct.toml", MEMBER), ("web/main.ds", "")],
  );
  let text = fails(&app, &["compile", "--locked"]);
  assert!(text.contains("isn't up to date"), "{}", text);
  works(&app, &["fetch"]);
  works(&app, &["compile", "--locked"]);
}

#[test]
fn a_members_own_lockfile_is_said_not_to_be_used() {
  let (_dir, app) = with_repositories();
  write(&app, &[("web/duckstruct.lock", "version = 1\n")]);
  let text = works(&app, &["fetch"]);
  assert!(text.contains("duckstruct.lock isn't used"), "{}", text);
}

#[test]
fn a_project_that_isnt_listed_is_on_its_own() {
  let (_dir, app) = with_repositories();
  let manifest = std::fs::read_to_string(app.join("duckstruct.toml")).unwrap();
  let without = manifest.replace("\"web\", ", "");
  write(
    &app,
    &[("duckstruct.toml", &format!("{without}[fmt]\nwidth = 5\n"))],
  );
  let web = app.join("web");
  works(&web, &["compile"]);
  assert!(web.join("duckstruct.lock").exists());
  assert!(!app.join("duckstruct.lock").exists());
  // The top's settings aren't its either.
  works(&web, &["fmt", "--check"]);
}

#[test]
fn the_tops_settings_are_its_members() {
  let (_dir, app) = app(&[
    (
      "duckstruct.toml",
      &format!("{TOP}[fmt]\nsemicolons = true\n"),
    ),
    ("main.ds", ""),
    ("web/duckstruct.toml", MEMBER),
    ("web/main.ds", "print(1)\n"),
    (
      "shared/duckstruct.toml",
      &format!("{MEMBER}[fmt]\nsemicolons = false\n"),
    ),
    ("shared/main.ds", "print(1)\n"),
  ]);
  works(&app, &["fmt"]);
  let read = |path: &str| std::fs::read_to_string(app.join(path)).unwrap();
  assert_eq!(read("web/main.ds"), "print(1);\n");
  assert_eq!(read("shared/main.ds"), "print(1)\n");
}

#[test]
fn all_of_them_are_compiled_when_asked() {
  let (_dir, app) = app(&[
    ("duckstruct.toml", TOP),
    ("main.ds", "print(1)\n"),
    ("web/duckstruct.toml", MEMBER),
    ("web/main.ds", "let x: string = 1\n"),
    ("shared/duckstruct.toml", MEMBER),
    ("shared/main.ds", "print(3)\n"),
  ]);
  let built = |project: &str| app.join(project).join("output/js/index.js").exists();
  works(&app, &["compile"]);
  assert!(built("") && !built("web") && !built("shared"));
  // One that's wrong doesn't stop the others.
  let text = fails(&app.join("shared"), &["compile", "--workspace"]);
  assert!(text.contains("doesn't match its declared type"), "{}", text);
  assert!(built("shared") && !built("web"));
  let (_dir, alone) = self::app(&[("duckstruct.toml", MEMBER), ("main.ds", "")]);
  let text = fails(&alone, &["compile", "--workspace"]);
  assert!(text.contains("isn't in a workspace"), "{}", text);
}

#[test]
fn tests_are_the_projects_or_all_of_them() {
  if !has_node() {
    return;
  }
  let test = |name: &str, holds: bool| format!("test \"{name}\" {{ assert({holds}) }}\n");
  let (_dir, app) = app(&[
    ("duckstruct.toml", TOP),
    ("main.ds", &test("of the top", true)),
    ("web/duckstruct.toml", MEMBER),
    ("web/main.ds", &test("of web", false)),
    ("shared/duckstruct.toml", MEMBER),
    ("shared/main.ds", &test("of shared", true)),
    ("other/duckstruct.toml", MEMBER),
    ("other/main.ds", &test("of one not listed", true)),
  ]);
  let text = works(&app, &["test", "--target", "js"]);
  assert!(
    text.contains("of the top") && text.contains("of one not listed"),
    "{}",
    text
  );
  assert!(
    !text.contains("of web") && !text.contains("of shared"),
    "{}",
    text
  );
  let text = fails(&app, &["test", "--workspace", "--target", "js"]);
  assert!(
    text.contains("2 passed, 1 failed") || text.contains("3 passed, 1 failed"),
    "{}",
    text
  );
  assert!(
    text.contains("FAIL  of web") && text.contains("ok  of shared"),
    "{}",
    text
  );
  let text = works(&app, &["test", "shared", "--target", "js"]);
  assert!(text.contains("\n1 passed"), "{}", text);
}

#[test]
fn modules_are_checked_and_tested_for_both_backends() {
  let modules = "entrypoint = \"lib.ds\"\n[target]\nkind = \"modules\"\n";
  let (_dir, app) = app(&[
    ("duckstruct.toml", modules),
    (
      "lib.ds",
      "pub f one() = 1\ntest \"one\" { assert(one() == 1) }\n",
    ),
    ("other.ds", "pub f two() = 2\n"),
  ]);
  let text = works(&app, &["compile"]);
  assert!(text.contains("is fine for js and llvm"), "{}", text);
  assert!(!app.join("output").exists());
  let text = fails(&app, &["run"]);
  assert!(text.contains("modules for others to use"), "{}", text);
  if has_node() {
    let text = works(&app, &["test"]);
    assert!(text.contains("lib.ds (js)\n  ok  one"), "{}", text);
    match cfg!(feature = "llvm") {
      true => assert!(text.contains("lib.ds (llvm)\n  ok  one"), "{}", text),
      false => assert!(text.contains("built without LLVM"), "{}", text),
    }
  }

  // Wrong for one of them, in a file that the entry doesn't use.
  write(
    &app,
    &[(
      "other.ds",
      "use os::{ env }\npub f home() = env(\"HOME\")\n",
    )],
  );
  let text = fails(&app, &["compile"]);
  assert_eq!(
    text.matches("can't be compiled to JavaScript").count(),
    1,
    "{}",
    text
  );
  let text = works(&app, &["check", "--json", "other.ds"]);
  assert_eq!(
    text.matches("can't be compiled to JavaScript").count(),
    1,
    "{}",
    text
  );
  write(
    &app,
    &[(
      "other.ds",
      "use browser::{ document }\nprint(document.title)\n",
    )],
  );
  let text = works(&app, &["check", "--json", "other.ds"]);
  assert!(text.contains("is only in a page"), "{}", text);
  // Wrong for both: said once.
  write(&app, &[("other.ds", "let x: string = 1\n")]);
  let text = works(&app, &["check", "--json", "other.ds"]);
  assert_eq!(
    text.matches("doesn't match its declared type").count(),
    1,
    "{}",
    text
  );
  let text = fails(&app, &["compile"]);
  assert_eq!(
    text.matches("doesn't match its declared type").count(),
    1,
    "{}",
    text
  );
  // Not when they're only for the other.
  write(
    &app,
    &[
      ("duckstruct.toml", &format!("{modules}backend = \"llvm\"\n")),
      (
        "other.ds",
        "use os::{ env }\npub f home() = env(\"HOME\")\n",
      ),
    ],
  );
  let text = works(&app, &["compile"]);
  assert!(text.contains("is fine for llvm"), "{}", text);
}

#[test]
fn a_new_project_joins_the_workspace_its_in() {
  let (_dir, app) = app(&[
    (
      "duckstruct.toml",
      "entrypoint = \"main.ds\" # here\n\n[workspace]\nmembers = [\"web\"]\n",
    ),
    ("main.ds", ""),
    ("web/duckstruct.toml", MEMBER),
    ("web/main.ds", ""),
  ]);
  let text = works(&app, &["init", "libs/shared"]);
  assert!(text.contains("Added it to the workspace"), "{}", text);
  let manifest = std::fs::read_to_string(app.join("duckstruct.toml")).unwrap();
  assert_eq!(
    manifest,
    "entrypoint = \"main.ds\" # here\n\n[workspace]\nmembers = [\"web\", \"libs/shared\"]\n"
  );
  // Not where there's no workspace.
  let (_dir, alone) = self::app(&[("duckstruct.toml", MEMBER), ("main.ds", "")]);
  let text = works(&alone, &["init", "inside"]);
  assert!(!text.contains("workspace"), "{}", text);
  assert_eq!(
    std::fs::read_to_string(alone.join("duckstruct.toml")).unwrap(),
    MEMBER
  );
}

#[test]
fn a_member_that_isnt_there_is_said_by_what_needs_it() {
  let (_dir, app) = app(&[("duckstruct.toml", TOP), ("main.ds", "print(1)\n")]);
  let text = fails(&app, &["compile", "--workspace"]);
  assert!(
    text.contains("the member `web` of [workspace] isn't there"),
    "{}",
    text
  );
  works(&app, &["compile"]);
}

/// A build that's used again isn't, once the top's settings or members are others.
#[cfg(feature = "llvm")]
#[test]
fn a_member_is_built_again_when_the_top_changes() {
  let native = "entrypoint = \"main.ds\"\n[target]\nbackend = \"llvm\"\n";
  let (_dir, app) = app(&[
    ("duckstruct.toml", TOP),
    ("main.ds", ""),
    ("web/duckstruct.toml", native),
    ("web/main.ds", "print(1)\n"),
    ("shared/duckstruct.toml", MEMBER),
    ("shared/main.ds", ""),
  ]);
  let web = app.join("web");
  let again = || works(&web, &["compile", "--dev"]).contains("(unchanged)");
  assert!(!again());
  assert!(again());
  let optimized = format!("{TOP}[profile.dev]\noptimize = \"full\"\n");
  write(&app, &[("duckstruct.toml", &optimized)]);
  assert!(!again());
  assert!(again());
  let without = optimized.replace("\"web\", ", "");
  write(&app, &[("duckstruct.toml", &without)]);
  assert!(!again());
}

#[test]
fn a_top_that_only_lists_its_members() {
  if !has_node() {
    return;
  }
  let top = "[workspace]\nmembers = [\"core\", \"text\"]\n";
  let (_dir, app) = app(&[
    ("duckstruct.toml", top),
    ("core/duckstruct.toml", MEMBER),
    (
      "core/main.ds",
      "pub f one() = 1\ntest \"in core\" { assert(one() == 1) }\n",
    ),
    (
      "text/duckstruct.toml",
      "entrypoint = \"main.ds\"\n[dependencies]\nacme.core = { path = \"../core\" }\n",
    ),
    (
      "text/main.ds",
      "use acme::core::{ one }\nprint(one())\ntest \"in text\" { assert(one() == 1) }\n",
    ),
  ]);
  // From the top, or a folder that isn't a member's, both are about all of them.
  std::fs::create_dir(app.join("notes")).unwrap();
  for (dir, args) in [
    (app.clone(), &["test"][..]),
    (app.join("notes"), &["test"]),
    (app.clone(), &["test", "--workspace"]),
    (app.join("text"), &["test", "--workspace"]),
  ] {
    let said = works(&dir, args);
    assert!(
      said.contains("in core") && said.contains("in text"),
      "{}",
      said
    );
  }
  works(&app, &["compile"]);
  assert!(app.join("core/output/js/index.js").is_file());
  assert!(app.join("text/output/js/index.js").is_file());
  works(&app, &["fetch"]);
  works(&app, &["fmt"]);
  assert_eq!(works(&app, &["run", "text"]), "1\n");

  let said = fails(&app, &["run"]);
  assert!(
    said.contains("only lists projects: name one of them (core, text)"),
    "{}",
    said
  );
  let said = fails(&app, &["add", "x", "--path", "core"]);
  assert!(said.contains("[dependencies] is for a project"), "{}", said);
  assert_eq!(
    std::fs::read_to_string(app.join("duckstruct.toml")).unwrap(),
    top
  );

  // A new project in the folder joins the list.
  works(&app, &["init", "http"]);
  let listed = std::fs::read_to_string(app.join("duckstruct.toml")).unwrap();
  assert!(listed.contains("\"http\""), "{}", listed);

  // It's not a package for others to use.
  write(
    &app,
    &[(
      "core/duckstruct.toml",
      "entrypoint = \"main.ds\"\n[dependencies]\nall = { path = \"..\" }\n",
    )],
  );
  let said = fails(&app.join("core"), &["fetch"]);
  assert!(said.contains("depend on one of them"), "{}", said);

  // Without a `[workspace]` there's no doing without an `entrypoint`.
  write(&app, &[("duckstruct.toml", "name = \"x\"\n")]);
  let said = fails(&app, &["compile"]);
  assert!(said.contains("missing field `entrypoint`"), "{}", said);
}
