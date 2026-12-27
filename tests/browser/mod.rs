//! JavaScript output in a page of a headless Chrome or Chromium, which is what it's for:
//! Node, which runs it elsewhere, has a `process` to end, and no elements or events. `run.js`
//! opens the pages.
//!
//! - Each program of `tests/programs` that runs on JavaScript must print the same there.
//! - Those of `tests/browser/programs` are for what only a page does.
//!
//! In a page, a program that fails doesn't end: the code that's running does, by an error
//! that nothing catches. Its message is what a `.err` has, as it is on stderr elsewhere. (One
//! of `tests/browser/programs` can have several.)
//!
//! Skipped, with a message, without Node or a browser: Chrome or Chromium as it's usually
//! installed, or the one that `DS_BROWSER` is the path of.

use serde::Deserialize;

use super::*;

/// What a program printed in its page.
#[derive(Deserialize)]
struct Printed {
  stdout: String,
  stderr: String,
  /// The messages of the errors nothing caught.
  uncaught: Vec<String>,
}

/// A script to run in a page of its own.
struct Script<'a> {
  js: &'a Path,
  /// Whether it's loaded as scripts were before there were modules, in the page's own scope.
  classic: bool,
  /// What it's to print, after which it's done.
  out: &'a str,
  /// How many lines its errors are to be.
  errors: usize,
  /// Whether it's a project's, with what else that has beside it.
  project: bool,
}

/// How many pages are open at a time in one browser. (They mostly wait.)
const PAGES: usize = 4;

/// How many programs one browser runs.
const PROGRAMS: usize = 50;

/// The browser to run programs in, if there's one, and Node.
fn browser() -> Option<String> {
  if !has_node() {
    return None;
  }
  if let Ok(browser) = std::env::var("DS_BROWSER") {
    return Some(browser);
  }
  let usual = [
    "google-chrome",
    "google-chrome-stable",
    "chromium",
    "chromium-browser",
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/Applications/Chromium.app/Contents/MacOS/Chromium",
  ];
  let found = usual
    .iter()
    .find(|b| Command::new(b).arg("--version").output().is_ok());
  if found.is_none() {
    eprintln!("skipping programs in a page: there's no Chrome or Chromium (or `DS_BROWSER`)");
  }
  found.map(|b| b.to_string())
}

/// Runs `scripts` in a browser of their own, which ends with them.
fn run_in_pages(browser: &str, scripts: &[Script]) -> Result<Vec<Printed>, String> {
  let dir = tempfile::tempdir().map_err(|e| e.to_string())?;
  let (jobs, results) = (
    dir.path().join("jobs.json"),
    dir.path().join("results.json"),
  );
  let programs: Vec<serde_json::Value> = scripts
    .iter()
    .map(
      |s| serde_json::json!({ "js": s.js, "classic": s.classic, "out": s.out, "errors": s.errors, "project": s.project }),
    )
    .collect();
  let wanted = serde_json::json!({ "jobs": PAGES, "programs": programs });
  fs::write(&jobs, wanted.to_string()).map_err(|e| e.to_string())?;
  let runner = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/browser/run.js");
  run_with_stderr(
    Command::new("node")
      .arg(runner)
      .arg(browser)
      .args([&jobs, &results]),
  )?;
  let results = fs::read_to_string(&results).map_err(|e| e.to_string())?;
  serde_json::from_str(&results).map_err(|e| e.to_string())
}

/// Checks what `program` printed in its page against its `.out`, and its `.err` if it has one.
fn compare(program: &Program, printed: &Printed) -> Result<(), String> {
  let uncaught: String = printed
    .uncaught
    .iter()
    .map(|e| format!("{}\n", e))
    .collect();
  let stderr = without_directories(&format!("{}{}", printed.stderr, uncaught));
  let failed_right = match &program.failure {
    Some(failure) => stderr == *failure,
    None => uncaught.is_empty(),
  };
  if failed_right && printed.stdout == program.expected {
    return Ok(());
  }
  Err(format!(
    "{} (in a page): output differs\n--- expected\n{}{}--- actual\n{}{}",
    program.name,
    program.expected,
    program.failure.as_deref().unwrap_or_default(),
    printed.stdout,
    stderr
  ))
}

/// Compiles `programs` and checks what each prints in a page, failing with every mismatch.
fn check_in_pages(browser: &str, programs: &[Program]) {
  let made = in_parallel(programs.len(), |i| {
    let dir = tempfile::tempdir().expect("temp dir");
    match compile_js(&programs[i], dir.path()) {
      Ok(()) => Ok((&programs[i], dir.path().join("main.js"), dir)),
      Err(e) => Err(format!("{} (in a page): {}", programs[i].name, e)),
    }
  });
  let (made, wrong): (Vec<_>, Vec<_>) = made.into_iter().partition(Result::is_ok);
  let made: Vec<_> = made.into_iter().flatten().collect();
  let several: Vec<_> = made.chunks(PROGRAMS).collect();
  let failures = in_parallel(several.len(), |i| {
    let mut failures = Vec::new();
    let compiled = several[i];
    let scripts: Vec<Script> = compiled
      .iter()
      .map(|(program, js, _)| Script {
        js,
        project: false,
        classic: false,
        out: &program.expected,
        errors: program
          .failure
          .as_deref()
          .map_or(0, |failure| failure.lines().count()),
      })
      .collect();
    match run_in_pages(browser, &scripts) {
      Ok(printed) => failures.extend(
        compiled
          .iter()
          .zip(&printed)
          .filter_map(|((program, _, _), printed)| compare(program, printed).err()),
      ),
      Err(e) => failures.push(e),
    }
    failures
  });
  let failures: Vec<String> = wrong
    .into_iter()
    .filter_map(Result::err)
    .chain(failures.into_iter().flatten())
    .collect();
  assert!(
    failures.is_empty(),
    "{} of {} programs failed in a page:\n\n{}",
    failures.len(),
    programs.len(),
    failures.join("\n\n")
  );
}

#[test]
fn programs_in_a_page() {
  if let Some(browser) = browser() {
    check_in_pages(&browser, &programs_for("js"));
  }
}

/// `tests/browser/programs`.
#[test]
fn programs_for_a_page() {
  if let Some(browser) = browser() {
    check_in_pages(&browser, &programs_in("tests/browser/programs"));
  }
}

/// `tests/browser/projects`: what a project has beside its page's program, its workers and packages.
/// Each prints its `main.out`.
#[test]
fn projects_for_a_page() {
  let Some(browser) = browser() else { return };
  let projects = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/browser/projects");
  let entries = fs::read_dir(projects).expect("read the projects' directory");
  let mut projects: Vec<std::path::PathBuf> = entries.flatten().map(|e| e.path()).collect();
  projects.sort();
  let made = in_parallel(projects.len(), |i| {
    let dir = tempfile::tempdir().expect("temp dir");
    copy(&projects[i], dir.path()).expect("copy the project");
    let root = dir.path().to_path_buf();
    let built = Compiler::new().compile_file(
      root.join("src/main.ds"),
      Some(root.clone()),
      TargetLang::Javascript,
    );
    built.unwrap_or_else(|e| panic!("{}: {}", projects[i].display(), e));
    let expected = fs::read_to_string(projects[i].join("main.out")).expect("read main.out");
    (root.join("output/js/index.js"), expected, dir)
  });
  let scripts: Vec<Script> = made
    .iter()
    .map(|(js, expected, _)| Script {
      js,
      classic: false,
      out: expected,
      errors: 0,
      project: true,
    })
    .collect();
  let printed = run_in_pages(&browser, &scripts).expect("runs");
  for ((project, (_, expected, _)), printed) in projects.iter().zip(&made).zip(&printed) {
    assert_eq!(printed.uncaught, Vec::<String>::new(), "{project:?}");
    assert_eq!(printed.stdout, *expected, "{project:?}: {}", printed.stderr);
  }
}

/// Copies the folder `from`, and what's in it, to `to`.
fn copy(from: &Path, to: &Path) -> std::io::Result<()> {
  fs::create_dir_all(to)?;
  for entry in fs::read_dir(from)? {
    let entry = entry?;
    let to = to.join(entry.file_name());
    match entry.file_type()?.is_dir() {
      true => copy(&entry.path(), &to)?,
      false => fs::copy(entry.path(), to).map(|_| ())?,
    }
  }
  Ok(())
}

/// A program's names are its own, whatever a page has: as a script from before modules, whose
/// names are the page's too, and can't be some of the ones it has.
#[test]
fn a_program_as_a_classic_script() {
  let Some(browser) = browser() else { return };
  let programs = programs_in("tests/programs");
  let program = programs
    .iter()
    .find(|p| p.name == "names_the_output_uses")
    .expect("tests/programs/names_the_output_uses.ds");
  let dir = tempfile::tempdir().expect("temp dir");
  compile_js(program, dir.path()).expect("compiles");
  let script = Script {
    js: &dir.path().join("main.js"),
    classic: true,
    project: false,
    out: &program.expected,
    errors: 0,
  };
  let printed = run_in_pages(&browser, &[script]).expect("runs");
  if let Err(e) = compare(program, &printed[0]) {
    panic!("{}", e);
  }
}

/// What the page made isn't a Duckstruct value: it's equal to itself alone, whatever its
/// fields, and is written as what it is. (No program can get one yet.)
#[test]
fn objects_that_are_the_pages() {
  let Some(browser) = browser() else { return };
  let ids = std::collections::HashSet::from(["values"]);
  let runtime = duckstruct_std::js_runtime_for_ids(&ids);
  let checks = r#"
const { equals, text, printed, json, finished } = Duckstruct.Lib.Values;
const div = document.createElement("div");
const other = document.createElement("div");
const click = new MouseEvent("click");
class Own { constructor() { this.x = 1; } }
console.log(equals(div, div), equals(div, other), equals([div], [div]), equals([div], [other]));
console.log(equals(click, new MouseEvent("click")), equals(new Own(), new Own()), equals(div, {}));
console.log(printed(div));
console.log(printed(click));
console.log(printed(new Own()));
console.log(text({ on: div, all: [click] }));
console.log(json({ box: new DOMRect(1, 2, 3, 4) }));
// Those a program makes, or `JSON.parse`, are as they were: by their fields.
const parsed = JSON.parse('{"x":1}');
console.log(equals({ x: 1 }, parsed), equals({ x: 1 }, { x: 2 }), text(parsed), json(parsed));
// One from a frame is an object there as much as one is here.
const frame = document.body.appendChild(document.createElement("iframe"));
console.log(equals({ x: 1 }, frame.contentWindow.JSON.parse('{"x":1}')));
// An element can refer to itself, by what's been put on it.
div.self = div;
console.log(finished(div) === div);
"#;
  let expected = "\
true false true false
false false false
HTMLDivElement
MouseEvent
Own
{ all: [MouseEvent], on: HTMLDivElement }
{\"box\":{\"x\":1,\"y\":2,\"width\":3,\"height\":4,\"top\":2,\"right\":4,\"bottom\":6,\"left\":1}}
true false { x: 1 } {\"x\":1}
true
true
";
  let dir = tempfile::tempdir().expect("temp dir");
  let js = dir.path().join("main.js");
  fs::write(&js, format!("{}{}", runtime, checks)).expect("write the script");
  let script = Script {
    js: &js,
    classic: false,
    project: false,
    out: expected,
    errors: 0,
  };
  let printed = run_in_pages(&browser, &[script]).expect("runs");
  assert_eq!(printed[0].uncaught, Vec::<String>::new());
  assert_eq!(printed[0].stdout, expected);
}
