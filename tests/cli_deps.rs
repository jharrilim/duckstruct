//! Dependencies: `[dependencies]` in duckstruct.toml, on this machine (`path`) or in a git
//! repository (`git`), with `ds add`, `ds fetch` and `ds update`, and `duckstruct.lock`. The
//! repositories are made here, so nothing depends on the network.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn ds(dir: &Path, cache: &Path, args: &[&str]) -> Output {
  Command::new(env!("CARGO_BIN_EXE_ds"))
    .args(args)
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", cache)
    .output()
    .unwrap()
}

fn text(bytes: &[u8]) -> String {
  String::from_utf8_lossy(bytes).into_owned()
}

/// What to run programs as: JavaScript with Node, or natively with LLVM.
fn target() -> Option<&'static str> {
  let node = Command::new("node").arg("--version").output();
  if node.is_ok_and(|o| o.status.success()) {
    Some("js")
  } else if cfg!(feature = "llvm") {
    Some("llvm")
  } else {
    None
  }
}

/// `files` written under `dir`, making folders as needed.
fn write(dir: &Path, files: &[(&str, &str)]) {
  for (path, content) in files {
    let path = dir.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, content).unwrap();
  }
}

/// What `ds run` prints, failing with what it said if it fails.
fn runs(dir: &Path, cache: &Path) -> String {
  let target = target().expect("node or LLVM");
  let out = ds(dir, cache, &["run", "--target", target]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  text(&out.stdout)
}

/// What a failing `ds` command says on stderr.
fn fails(dir: &Path, cache: &Path, args: &[&str]) -> String {
  let out = ds(dir, cache, args);
  assert!(!out.status.success(), "it worked: {}", text(&out.stdout));
  text(&out.stderr)
}

fn git(dir: &Path, args: &[&str]) -> String {
  let out = Command::new("git")
    .args(args)
    .current_dir(dir)
    .env("GIT_AUTHOR_NAME", "t")
    .env("GIT_AUTHOR_EMAIL", "t@example.com")
    .env("GIT_COMMITTER_NAME", "t")
    .env("GIT_COMMITTER_EMAIL", "t@example.com")
    .output()
    .unwrap();
  assert!(
    out.status.success(),
    "git {:?}: {}",
    args,
    text(&out.stderr)
  );
  text(&out.stdout).trim().to_string()
}

/// A git repository at `dir`, a package whose `hello` says `greeting`, tagged with each of
/// `tags` in turn (an annotated tag for each second one): each tag's `hello` says the tag.
fn repository(dir: &Path, tags: &[&str]) -> PathBuf {
  repository_hashed(dir, "sha1", tags)
}

/// [`repository`], with git's object format: `sha1` or `sha256`.
fn repository_hashed(dir: &Path, format: &str, tags: &[&str]) -> PathBuf {
  std::fs::create_dir_all(dir).unwrap();
  let format = format!("--object-format={format}");
  git(dir, &["init", "-q", "-b", "main", &format]);
  write(dir, &[("duckstruct.toml", "entrypoint = \"src/lib.ds\"\n")]);
  for (i, tag) in tags.iter().enumerate() {
    write(
      dir,
      &[(
        "src/lib.ds",
        &format!("pub f hello(name: string): string = \"{tag}: \" + name\n"),
      )],
    );
    git(dir, &["add", "-A"]);
    git(dir, &["commit", "-qm", tag]);
    if i % 2 == 0 {
      git(dir, &["tag", tag]);
    } else {
      git(dir, &["tag", "-a", tag, "-m", tag]);
    }
  }
  dir.to_path_buf()
}

/// A project at `dir` whose main is `main`, with `dependencies` (the inside of its
/// `[dependencies]`).
fn app(dir: &Path, dependencies: &str, main: &str) {
  write(
    dir,
    &[
      (
        "duckstruct.toml",
        &format!("entrypoint = \"src/main.ds\"\n\n[dependencies]\n{dependencies}"),
      ),
      ("src/main.ds", main),
    ],
  );
}

#[test]
fn path_dependencies_and_theirs() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  write(
    root,
    &[
      // A dependency with modules of its own, beside its entry and under it, and a
      // dependency of its own, which it calls by a name of its own.
      ("shapes/duckstruct.toml", "entrypoint = \"src/lib.ds\"\n\n[dependencies]\nnumbers = { path = \"../maths\" }\n"),
      (
        "shapes/src/lib.ds",
        "use geometry::area::{ square }\nuse numbers::{ twice }\npub struct Circle { r: number }\npub f ring(outer: number, inner: number): number = twice(square(outer) - square(inner))\n",
      ),
      ("shapes/src/geometry/area.ds", "pub f square(x: number): number = x * x\n"),
      ("maths/duckstruct.toml", "entrypoint = \"lib.ds\"\n"),
      ("maths/lib.ds", "pub f twice(x: number): number = x * 2\n"),
      // A module of the project's own, reached from root.
      ("app/src/util.ds", "pub f shout(s: string): string = s + \"!\"\n"),
    ],
  );
  app(
    &root.join("app"),
    "geometry = { path = \"../shapes\" }\n",
    "use geometry::{ Circle, ring }\nuse geometry::geometry::area::{ square }\nuse root::src::util::{ shout }\nprint(ring(3, 2))\nprint(square(Circle { r: 4 }.r))\nprint(shout(\"quack\"))\n",
  );
  assert_eq!(runs(&root.join("app"), &cache), "10\n16\nquack!\n");
  // Path dependencies aren't locked.
  assert!(!root.join("app/duckstruct.lock").exists());

  // A dependency's name means the dependency, even with a file of that name beside.
  write(
    root,
    &[(
      "app/src/geometry.ds",
      "pub f ring(a: number, b: number): number = 0\n",
    )],
  );
  assert_eq!(runs(&root.join("app"), &cache), "10\n16\nquack!\n");

  // A module of one with the name of the project's own, in a folder no module could be named
  // for.
  write(
    root,
    &[
      ("my-lib.v2/duckstruct.toml", "entrypoint = \"lib.ds\"\n"),
      (
        "my-lib.v2/lib.ds",
        "use util::{ quiet }\npub f hush(s: string): string = quiet(s) + \".\"\n",
      ),
      (
        "my-lib.v2/util.ds",
        "pub f quiet(s: string): string = \"(\" + s + \")\"\n",
      ),
    ],
  );
  app(
    &root.join("app"),
    "hushed = { path = \"../my-lib.v2\" }\n",
    "use util::{ shout }\nuse hushed::{ hush }\nprint(shout(hush(\"quack\")))\n",
  );
  assert_eq!(runs(&root.join("app"), &cache), "(quack).!\n");

  // One that isn't there.
  app(
    &root.join("app"),
    "gone = { path = \"../gone\" }\n",
    "use gone::{ x }\nprint(x())\n",
  );
  let said = fails(&root.join("app"), &cache, &["run"]);
  assert!(
    said.contains("the project: dependency `gone` is at") && said.contains("which doesn't exist"),
    "{}",
    said
  );
}

#[test]
fn git_dependencies_are_locked_to_a_commit() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let repo = repository(&root.join("greet"), &["v1.0.0", "v1.1.0", "v2.0.0"]);
  let url = repo.to_string_lossy().into_owned();
  let project = root.join("app");
  app(
    &project,
    "",
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );

  // `ds add` writes it in, fetches it and locks it.
  let out = ds(
    &project,
    &cache,
    &["add", "greet", "--git", &url, "--tag", "v1.0.0"],
  );
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert_eq!(text(&out.stdout), "1 dependency ready\n");
  let manifest = std::fs::read_to_string(project.join("duckstruct.toml")).unwrap();
  assert!(
    manifest.ends_with(&format!(
      "[dependencies]\ngreet = {{ git = \"{url}\", tag = \"v1.0.0\" }}\n"
    )),
    "{}",
    manifest
  );
  let v1 = git(&repo, &["rev-parse", "v1.0.0^{commit}"]);
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(
    lock.contains(&format!(
      "[[package]]\ngit = \"{url}\"\ntag = \"v1.0.0\"\ncommit = \"{v1}\"\n"
    )),
    "{}",
    lock
  );
  assert_eq!(runs(&project, &cache), "v1.0.0: duck\n");

  // Once fetched, it's built from the checkout: the repository can go.
  let moved = root.join("moved");
  std::fs::rename(&repo, &moved).unwrap();
  assert_eq!(runs(&project, &cache), "v1.0.0: duck\n");
  // But it's needed for one that isn't checked out.
  let said = fails(&project, &root.join("other-cache"), &["run"]);
  assert!(
    said.contains("dependency `greet`") && said.contains("`git"),
    "{}",
    said
  );
  std::fs::rename(&moved, &repo).unwrap();

  // A dependency asking for a higher version of the same major raises it for both (an
  // annotated tag, here).
  write(
    root,
    &[
      (
        "polite/duckstruct.toml",
        &format!("entrypoint = \"lib.ds\"\n\n[dependencies]\ngreet = {{ git = \"{url}\", tag = \"v1.1.0\" }}\n"),
      ),
      ("polite/lib.ds", "use greet::{ hello }\npub f kindly(name: string): string = hello(name) + \", please\"\n"),
    ],
  );
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", tag = \"v1.0.0\" }}\npolite = {{ path = \"../polite\" }}\n"),
    "use greet::{ hello }\nuse polite::{ kindly }\nprint(hello(\"duck\"))\nprint(kindly(\"goose\"))\n",
  );
  assert_eq!(
    runs(&project, &cache),
    "v1.1.0: duck\nv1.1.0: goose, please\n"
  );
  let v11 = git(&repo, &["rev-parse", "v1.1.0^{commit}"]);
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(
    lock.contains(&format!("tag = \"v1.1.0\"\ncommit = \"{v11}\"")),
    "{}",
    lock
  );
  assert!(!lock.contains("v1.0.0"), "{}", lock);
  // With the lockfile and nothing fetched, the editor's check says to fetch.
  let out = ds(
    &project,
    &root.join("cache-new"),
    &["check", "--json", "src/main.ds"],
  );
  assert!(
    text(&out.stdout).contains("isn't fetched: run `ds fetch`"),
    "{}",
    text(&out.stdout)
  );
  // A fresh checkout of the project, with its lockfile, fetches what it says.
  assert_eq!(
    runs(&project, &root.join("cache-new")),
    "v1.1.0: duck\nv1.1.0: goose, please\n"
  );

  // Another major version, or a branch, can't be both.
  write(
    root,
    &[(
      "polite/duckstruct.toml",
      &format!("entrypoint = \"lib.ds\"\n\n[dependencies]\ngreet = {{ git = \"{url}\", tag = \"v2.0.0\" }}\n"),
    )],
  );
  let said = fails(&project, &cache, &["run"]);
  assert!(
    said.contains(&format!(
      "the project and dependency `polite` both depend on {url}, but on different commits: tag `v1.0.0` for one, tag `v2.0.0` for the other"
    )),
    "{}", said
  );
}

#[test]
fn ds_update_moves_a_branch_on() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let repo = repository(&root.join("greet"), &["first"]);
  let url = repo.to_string_lossy().into_owned();
  let project = root.join("app");
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", branch = \"main\" }}\n"),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  assert_eq!(runs(&project, &cache), "first: duck\n");

  // The branch moves on; the build doesn't, until `ds update`.
  write(
    &repo,
    &[(
      "src/lib.ds",
      "pub f hello(name: string): string = \"second: \" + name\n",
    )],
  );
  git(&repo, &["commit", "-qam", "second"]);
  assert_eq!(runs(&project, &cache), "first: duck\n");
  let out = ds(&project, &cache, &["update", "greet"]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert_eq!(runs(&project, &cache), "second: duck\n");
  let head = git(&repo, &["rev-parse", "HEAD"]);
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(
    lock.contains(&format!("branch = \"main\"\ncommit = \"{head}\"")),
    "{}",
    lock
  );

  // A commit, by the start of its hash.
  let first = git(&repo, &["rev-parse", "HEAD~1"]);
  app(
    &project,
    &format!(
      "greet = {{ git = \"{url}\", rev = \"{}\" }}\n",
      &first[..10]
    ),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  assert_eq!(runs(&project, &cache), "first: duck\n");
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(lock.contains(&format!("commit = \"{first}\"")), "{}", lock);

  // What isn't there.
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", tag = \"v9.9.9\" }}\n"),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  let said = fails(&project, &cache, &["run"]);
  assert!(
    said.contains(&format!("{url} has no tag `v9.9.9`")),
    "{}",
    said
  );
}

#[test]
fn ds_add_leaves_the_manifest_when_it_fails() {
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let project = root.join("app");
  write(
    &project,
    &[
      ("duckstruct.toml", "entrypoint = \"src/main.ds\"\n"),
      ("src/main.ds", ""),
    ],
  );
  let said = fails(&project, &cache, &["add", "shapes", "--path", "../nowhere"]);
  assert!(said.contains("doesn't exist"), "{}", said);
  assert_eq!(
    std::fs::read_to_string(project.join("duckstruct.toml")).unwrap(),
    "entrypoint = \"src/main.ds\"\n"
  );
  let said = fails(&project, &cache, &["add", "json", "--path", "."]);
  assert!(
    said.contains("it's the standard library's `json`"),
    "{}",
    said
  );
}

#[test]
fn versions_take_the_lowest_tag_until_updated() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let repo = repository(
    &root.join("greet"),
    &["v1.0.0", "v1.1.0", "v1.2.0", "v2.0.0"],
  );
  let url = repo.to_string_lossy().into_owned();
  let project = root.join("app");
  app(
    &project,
    "",
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  let out = ds(
    &project,
    &cache,
    &["add", "greet", "--git", &url, "--version", "1.1"],
  );
  assert!(out.status.success(), "{}", text(&out.stderr));
  // The lowest that fits: what was asked for, not what's newest.
  assert_eq!(runs(&project, &cache), "v1.1.0: duck\n");
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(lock.contains("tag = \"v1.1.0\""), "{}", lock);

  // Another package asking for more raises it.
  write(
    root,
    &[
      (
        "polite/duckstruct.toml",
        &format!("entrypoint = \"lib.ds\"\n\n[dependencies]\ngreet = {{ git = \"{url}\", version = \"1.2\" }}\n"),
      ),
      ("polite/lib.ds", "use greet::{ hello }\npub f kindly(name: string): string = hello(name) + \", please\"\n"),
    ],
  );
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", version = \"1.1\" }}\npolite = {{ path = \"../polite\" }}\n"),
    "use greet::{ hello }\nuse polite::{ kindly }\nprint(hello(\"duck\"))\nprint(kindly(\"goose\"))\n",
  );
  assert_eq!(
    runs(&project, &cache),
    "v1.2.0: duck\nv1.2.0: goose, please\n"
  );

  // A new release isn't taken until `ds update`, which takes the newest of major version 1.
  write(
    &repo,
    &[(
      "src/lib.ds",
      "pub f hello(name: string): string = \"v1.3.0: \" + name\n",
    )],
  );
  git(&repo, &["commit", "-qam", "v1.3.0"]);
  git(&repo, &["tag", "v1.3.0"]);
  assert_eq!(
    runs(&project, &cache),
    "v1.2.0: duck\nv1.2.0: goose, please\n"
  );
  let out = ds(&project, &cache, &["update"]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  assert_eq!(
    runs(&project, &cache),
    "v1.3.0: duck\nv1.3.0: goose, please\n"
  );
  let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
  assert!(lock.contains("tag = \"v1.3.0\""), "{}", lock);
  assert!(!lock.contains("version = \""), "{}", lock);

  // A version with no tag to fit it.
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", version = \"3\" }}\n"),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  let said = fails(&project, &cache, &["run"]);
  assert!(
    said.contains(&format!("{url} has no version tag from 3.0.0 below 4.0.0")),
    "{}",
    said
  );
}

#[test]
fn locked_and_offline() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let repo = repository(&root.join("greet"), &["v1.0.0", "v1.1.0"]);
  let url = repo.to_string_lossy().into_owned();
  let project = root.join("app");
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", tag = \"v1.0.0\" }}\n"),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );

  // Nothing fetched: --offline won't, and says what to do.
  let said = fails(&project, &cache, &["run", "--offline"]);
  assert!(
    said.contains("isn't in duckstruct.lock: run `ds fetch`"),
    "{}",
    said
  );
  let said = fails(&project, &cache, &["fetch", "--offline"]);
  assert!(said.contains("Fetching can't be --offline"), "{}", said);
  // Nor will --locked, with no lockfile to say what to use.
  let said = fails(&project, &cache, &["run", "--locked"]);
  assert!(
    said.contains("duckstruct.lock isn't up to date with the dependencies (--locked)"),
    "{}",
    said
  );
  assert!(!project.join("duckstruct.lock").exists());

  let out = ds(&project, &cache, &["fetch"]);
  assert!(out.status.success(), "{}", text(&out.stderr));
  let target = target().unwrap();
  for flags in [["--offline", "--locked"], ["--locked", "--offline"]] {
    let out = ds(
      &project,
      &cache,
      &["run", "--target", target, flags[0], flags[1]],
    );
    assert_eq!(text(&out.stdout), "v1.0.0: duck\n", "{}", text(&out.stderr));
  }

  // The manifest changed, the lockfile didn't.
  app(
    &project,
    &format!("greet = {{ git = \"{url}\", tag = \"v1.1.0\" }}\n"),
    "use greet::{ hello }\nprint(hello(\"duck\"))\n",
  );
  let said = fails(&project, &cache, &["run", "--locked"]);
  assert!(said.contains("isn't up to date"), "{}", said);
  let said = fails(&project, &cache, &["update", "--locked"]);
  assert!(said.contains("can't be --locked"), "{}", said);
  assert_eq!(runs(&project, &cache), "v1.1.0: duck\n");
  let out = ds(&project, &cache, &["run", "--target", target, "--locked"]);
  assert_eq!(text(&out.stdout), "v1.1.0: duck\n", "{}", text(&out.stderr));
}

/// A repository at `dir` of two packages, `core` and `text`, the second using the first by its
/// path, each with a `util` of its own, tagged `v1.0.0`.
fn packages(dir: &Path) -> PathBuf {
  std::fs::create_dir_all(dir).unwrap();
  git(dir, &["init", "-q", "-b", "main"]);
  write(
    dir,
    &[
      ("core/duckstruct.toml", "entrypoint = \"src/lib.ds\"\n"),
      (
        "core/src/lib.ds",
        "use util::{ tag }\npub f core(s: string) = tag(s)\n",
      ),
      ("core/src/util.ds", "pub f tag(s: string) = \"core \" + s\n"),
      (
        "text/duckstruct.toml",
        "entrypoint = \"src/lib.ds\"\n\n[dependencies]\nacme.core = { path = \"../core\" }\n",
      ),
      (
        "text/src/lib.ds",
        "use acme::core::{ core }\nuse util::{ tag }\npub f wrap(s: string) = tag(core(s))\n",
      ),
      ("text/src/util.ds", "pub f tag(s: string) = \"text \" + s\n"),
    ],
  );
  git(dir, &["add", "-A"]);
  git(dir, &["commit", "-qm", "one"]);
  git(dir, &["tag", "v1.0.0"]);
  dir.to_path_buf()
}

#[test]
fn scoped_packages_of_one_repository() {
  if target().is_none() {
    return;
  }
  let tmp = tempfile::tempdir().unwrap();
  let (root, cache) = (tmp.path(), tmp.path().join("cache"));
  let repo = packages(&root.join("repo"));
  let repo = repo.to_str().unwrap();
  let dir = root.join("app");
  app(
    &dir,
    "",
    // (A name in a scope can be the standard library's.)
    "use acme::text::{ wrap }\nuse acme::json\nprint(wrap(\"hi\"))\nprint(json::core(\"x\"))\n",
  );
  for (name, folder) in [("acme::text", "text"), ("acme::json", "core")] {
    let args = [
      "add",
      name,
      "--git",
      repo,
      "--dir",
      folder,
      "--version",
      "1",
    ];
    let out = ds(&dir, &cache, &args);
    assert!(out.status.success(), "{}", text(&out.stderr));
  }
  assert_eq!(runs(&dir, &cache), "text core hi\ncore x\n");
  // One commit for the repository.
  let lock = std::fs::read_to_string(dir.join("duckstruct.lock")).unwrap();
  assert_eq!(lock.matches("[[package]]").count(), 1, "{}", lock);

  // Updating one package, or the scope, moves the repository on.
  for name in ["acme::json", "acme"] {
    let tag = if name == "acme" { "v1.2.0" } else { "v1.1.0" };
    git(Path::new(repo), &["commit", "-qm", tag, "--allow-empty"]);
    git(Path::new(repo), &["tag", tag]);
    let out = ds(&dir, &cache, &["update", name]);
    assert!(out.status.success(), "{}", text(&out.stderr));
    let lock = std::fs::read_to_string(dir.join("duckstruct.lock")).unwrap();
    assert!(lock.contains(tag), "{}: {}", name, lock);
  }

  write(&dir, &[("src/main.ds", "use acme::nope\n")]);
  let said = fails(&dir, &cache, &["run"]);
  assert!(
    said.contains("`acme` is a scope, with `acme::json`, `acme::text`"),
    "{}",
    said
  );
  write(
    &dir,
    &[("src/main.ds", "use acme::json\nuse json\nprint(1)\n")],
  );
  let said = fails(&dir, &cache, &["run"]);
  assert!(said.contains("would both be `json` here"), "{}", said);

  let said = fails(&dir, &cache, &["add", "acme", "--path", "../x"]);
  assert!(said.contains("is a scope"), "{}", said);
  let args = [
    "add",
    "acme::x",
    "--git",
    repo,
    "--dir",
    "none",
    "--version",
    "1",
  ];
  let said = fails(&dir, &cache, &args);
  assert!(said.contains("in `none` of its repository"), "{}", said);
  let args = ["add", "acme::x", "--git", repo, "--dir", "../x"];
  let said = fails(&dir, &cache, &args);
  assert!(
    said.contains("isn't a folder inside the repository"),
    "{}",
    said
  );

  // A tag that another package raises doesn't take the place of a branch a third asks for.
  let asks = |name: &str, reference: &str| {
    format!("{name} = {{ git = \"{repo}\", dir = \"core\", {reference} }}\n")
  };
  let mixed = [
    asks("a", "version = \"1.0\""),
    asks("b", "version = \"1.1\""),
    asks("c", "branch = \"main\""),
  ];
  app(&dir, &mixed.concat(), "print(1)\n");
  let said = fails(&dir, &cache, &["fetch"]);
  assert!(said.contains("`a` and `c`, of the project,"), "{}", said);
}

#[test]
fn sha1_and_sha256_repositories() {
  let Some(target) = target() else {
    return;
  };
  let tmp = tempfile::tempdir().unwrap();
  let root = tmp.path();
  let old = repository(&root.join("old"), &["v1.0.0"]);
  let new = repository_hashed(&root.join("new"), "sha256", &["v2.0.0"]);
  let commit = git(&new, &["rev-parse", "HEAD"]);
  assert_eq!(commit.len(), 64);
  let project = root.join("app");

  // Whatever format the user has git make repositories with, or none.
  for default in [None, Some("sha1"), Some("sha256")] {
    // All of a SHA-256 commit's hash, the start of it, and as much as a SHA-1 one has.
    for rev in [&commit[..], &commit[..12], &commit[..40]] {
      app(
        &project,
        &format!(
          "old = {{ git = \"file://{}\" }}\nnew = {{ git = \"file://{}\", rev = \"{rev}\" }}\n",
          old.display(),
          new.display()
        ),
        "use old::{ hello }\nuse new::{ hello as newer }\nprint(hello(\"a\"))\nprint(newer(\"b\"))\n",
      );
      let _ = std::fs::remove_file(project.join("duckstruct.lock"));
      // From the manifest, then from the lockfile; each with nothing fetched yet.
      for pass in ["unlocked", "locked"] {
        let cache = root.join(format!("cache-{default:?}-{}-{pass}", rev.len()));
        let mut run = Command::new(env!("CARGO_BIN_EXE_ds"));
        run
          .args(["run", "--target", target])
          .current_dir(&project)
          .env("NO_COLOR", "1")
          .env("DUCKSTRUCT_CACHE", &cache)
          .env_remove("GIT_DEFAULT_HASH");
        if let Some(default) = default {
          run.env("GIT_DEFAULT_HASH", default);
        }
        let out = run.output().unwrap();
        let case = format!("{default:?}, rev of {}, {pass}", rev.len());
        assert!(out.status.success(), "{case}: {}", text(&out.stderr));
        assert_eq!(text(&out.stdout), "v1.0.0: a\nv2.0.0: b\n", "{case}");
        let lock = std::fs::read_to_string(project.join("duckstruct.lock")).unwrap();
        assert!(
          lock.contains(&format!("commit = \"{commit}\"")),
          "{}: {}",
          case,
          lock
        );
      }
    }
  }
}
