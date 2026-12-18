//! The `log` module's lines on stderr, and what `LOG` and `LOG_FORMAT` make of them, on each
//! backend this machine can run (`tests/programs/log.ds` has the rest, through a handler).
//! Each line's time is checked for its shape, then masked as `<time>`.

use std::path::Path;
use std::process::Command;

const PROGRAM: &str = r#"use log::{ Logger, Level }
let app = Logger::named("app")
let db = Logger::named("db").level(Level::Debug)
app.debug("app debug")
app.info("listening", { port: 5020, host: "0.0.0.0", note: "two words" })
db.debug("db debug")
db.trace("db trace")
log::info("process info")
log::debug("process debug")
app.json().warn("as json", { msg: "a field named msg" })
app.info("line\nbreak")
print("done")
"#;

/// What can be run here: JavaScript with Node, and natively with LLVM.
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

/// `PROGRAM`'s stderr on `target`, with `env` set (and nothing else of `LOG`'s): each time
/// checked and masked.
fn stderr(dir: &Path, target: &str, env: &[(&str, &str)]) -> Vec<String> {
  let mut command = Command::new(env!("CARGO_BIN_EXE_ds"));
  command
    .args(["run", "main.ds", "--target", target])
    .current_dir(dir)
    .env("NO_COLOR", "1")
    .env("DUCKSTRUCT_CACHE", dir.join("cache"))
    .env_remove("LOG")
    .env_remove("LOG_FORMAT");
  for (name, value) in env {
    command.env(name, value);
  }
  let out = command.output().unwrap();
  let stdout = String::from_utf8_lossy(&out.stdout);
  assert!(
    out.status.success() && stdout == "done\n",
    "{target} {env:?}: {stdout}\n{}",
    String::from_utf8_lossy(&out.stderr)
  );
  String::from_utf8_lossy(&out.stderr)
    .lines()
    .map(|line| masked(line, target))
    .collect()
}

/// `line` with its time, `2026-12-16T21:47:23.123Z`, as `<time>`.
fn masked(line: &str, target: &str) -> String {
  let Some(at) = line.find(|c: char| c.is_ascii_digit()) else {
    return line.to_string();
  };
  if !(at == 0 || line.starts_with("{\"time\":\"")) {
    return line.to_string();
  }
  let time = &line[at..at + 24];
  let shape: String = time
    .chars()
    .map(|c| if c.is_ascii_digit() { '9' } else { c })
    .collect();
  assert_eq!(shape, "9999-99-99T99:99:99.999Z", "{target}: {line}");
  format!("{}<time>{}", &line[..at], &line[at + 24..])
}

fn check(env: &[(&str, &str)], expected: &[&str]) {
  let dir = tempfile::tempdir().unwrap();
  std::fs::write(dir.path().join("main.ds"), PROGRAM).unwrap();
  for target in targets() {
    assert_eq!(
      stderr(dir.path(), target, env),
      expected,
      "{target} {env:?}"
    );
  }
}

#[test]
fn lines_are_text_at_info_unless_a_logger_says_otherwise() {
  check(
    &[],
    &[
      "<time> INFO  app: listening host=0.0.0.0 note=\"two words\" port=5020",
      "<time> DEBUG db: db debug",
      "<time> INFO  process info",
      "{\"time\":\"<time>\",\"level\":\"warn\",\"logger\":\"app\",\"msg\":\"as json\",\"_msg\":\"a field named msg\"}",
      "<time> INFO  app: line\\nbreak",
    ],
  );
}

#[test]
fn log_sets_every_loggers_level_over_its_own() {
  check(
    &[("LOG", "warn")],
    &["{\"time\":\"<time>\",\"level\":\"warn\",\"logger\":\"app\",\"msg\":\"as json\",\"_msg\":\"a field named msg\"}"],
  );
}

#[test]
fn log_sets_named_loggers_and_a_bare_level_the_rest() {
  check(
    &[("LOG", "app=error, TRACE,db=info")],
    &["<time> INFO  process info", "<time> DEBUG process debug"],
  );
}

#[test]
fn log_format_wins_over_a_loggers_own() {
  check(
    &[("LOG", "app=warn,db=off,info"), ("LOG_FORMAT", "text")],
    &[
      "<time> INFO  process info",
      "<time> WARN  app: as json msg=\"a field named msg\"",
    ],
  );
  check(
    &[("LOG", "app=off,db=off"), ("LOG_FORMAT", "JSON")],
    &["{\"time\":\"<time>\",\"level\":\"info\",\"msg\":\"process info\"}"],
  );
}

#[test]
fn what_log_says_that_cant_be_read_is_said_once_and_left_out() {
  check(
    &[("LOG", "loud,db=very,app=off"), ("LOG_FORMAT", "xml")],
    &[
      "log: left out what LOG or LOG_FORMAT says that can't be read: loud, db=very, LOG_FORMAT=xml",
      "<time> DEBUG db: db debug",
      "<time> INFO  process info",
    ],
  );
}
