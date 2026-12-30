//! What `ds test` and `ds bench` share: finding the files to run, and following a program as it goes
//! through what it runs.

use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError};
use std::sync::{Arc, Mutex};
use std::thread::JoinHandle;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use ast::stmt::Stmt;
use compile::manifest::{self, Backend};
use compile::workspace;

use super::run::{command, not_started, project_around, shown};

pub(super) const RED: &str = "31";
pub(super) const GREEN: &str = "32";

pub(super) fn paint(text: &str, color: &str) -> String {
  use std::io::IsTerminal;
  if std::env::var_os("NO_COLOR").is_some() || !std::io::stdout().is_terminal() {
    return text.to_string();
  }
  format!("\x1b[{}m{}\x1b[0m", color, text)
}

/// The `.ds` files to look for tests in: one, or those in a directory but not in hidden
/// ones, `node_modules`, or the project's output. Or those of every project of the workspace.
pub(super) fn files(path: Option<&Path>, workspace: bool) -> Result<Vec<PathBuf>, String> {
  let here = std::env::current_dir().map_err(|e| format!("No current directory: {}", e))?;
  let root = match path {
    None if workspace => {
      let mut found = Vec::new();
      for project in super::workspace_here()? {
        files_in(&project, &mut found)?;
      }
      return Ok(found);
    }
    Some(path) if !path.exists() => return Err(format!("There's no {}", path.display())),
    Some(path) if path.is_file() => return Ok(vec![path.to_path_buf()]),
    Some(path) => path.to_path_buf(),
    None => manifest::find_manifest_dir(&here).unwrap_or_else(|_| here.clone()),
  };
  let mut found = Vec::new();
  match super::members_listed_in(&root)? {
    Some(members) => {
      for project in members {
        files_in(&project, &mut found)?;
      }
    }
    None => files_in(&root, &mut found)?,
  }
  Ok(found.iter().map(|f| shown(f, &here)).collect())
}

/// Adds the `.ds` files in the directory `root` to `all`, in order: not its project's output, nor,
/// when it's a project's own folder, those of the other projects in its workspace.
pub(super) fn files_in(root: &Path, all: &mut Vec<PathBuf>) -> Result<(), String> {
  let full = root.canonicalize().unwrap_or_else(|_| root.to_path_buf());
  let project = project_around(root);
  let mut others = Vec::new();
  if project.as_ref() == Some(&full) {
    if let Some(top) = workspace::root_of(&full)? {
      others = workspace::projects(&top)?;
      others.retain(|other| *other != full && other.starts_with(&full));
    }
  }
  let output = project
    .and_then(|project| {
      let m = manifest::load_manifest(&project).ok()?;
      Some(project.join(m.output.as_deref().unwrap_or(manifest::DEFAULT_OUTPUT_DIR)))
    })
    .and_then(|dir| dir.canonicalize().ok());
  let mut found = Vec::new();
  super::fmt::sources_in(root, &mut found)?;
  others.extend(output);
  found.retain(|file| {
    let full = file.canonicalize().ok();
    !full.is_some_and(|file| others.iter().any(|other| file.starts_with(other)))
  });
  found.sort();
  all.extend(found);
  Ok(())
}

/// Whether `source` has a statement at its top level that `is` one of those looked for, which start
/// with `word`. One with mistakes that keep it from being parsed does if it looks like it: compiling it
/// says what they are.
pub(super) fn has(source: &str, word: &str, is: impl Fn(&Stmt) -> bool) -> bool {
  source.contains(word)
    && ast::Root::cast(parser::parse(source).syntax())
      .is_some_and(|root| root.stmts().any(|s| is(&s)))
}

/// A word nothing a program prints starts a line with.
fn made_up_word() -> String {
  let now = SystemTime::now()
    .duration_since(UNIX_EPOCH)
    .unwrap_or_default();
  format!("\u{1}ds-test-{:x}-{:x}", std::process::id(), now.as_nanos())
}

/// A test that failed, and everything it wrote.
pub(super) struct Failure {
  pub name: String,
  pub output: String,
}

pub(super) struct Ran {
  pub passed: Vec<String>,
  pub failure: Option<Failure>,
  /// After a test that failed, where to go on from.
  next: Option<usize>,
}

/// What a program has written so far.
#[derive(Default)]
struct Written {
  out: Vec<u8>,
  err: Vec<u8>,
  /// Where the line of `out` still being written starts.
  line: usize,
  /// Those of its lines that say which test it's at, without the word.
  events: Vec<String>,
}

impl Written {
  fn add(&mut self, out: &[u8], word: &str) {
    self.out.extend_from_slice(out);
    while let Some(end) = self.out[self.line..].iter().position(|b| *b == b'\n') {
      if self.out[self.line..].starts_with(word.as_bytes()) {
        let event = &self.out[self.line + word.len()..self.line + end];
        self
          .events
          .push(String::from_utf8_lossy(event).trim().to_string());
      }
      self.line += end + 1;
    }
  }
}

/// Runs `test`, following which test it's at, until it ends or a test takes longer than
/// `limit`. `event` is given each line that says so, as it comes.
fn watch(
  mut test: Command,
  word: &str,
  limit: Duration,
  event: &mut dyn FnMut(&str),
) -> Result<Ran, String> {
  let mut child = test.spawn().map_err(|e| not_started(&test, &e))?;
  let written = Arc::new(Mutex::new(Written::default()));
  let reader = |mut from: Box<dyn Read + Send>, to_err: bool| {
    let written = Arc::clone(&written);
    let word = word.to_string();
    std::thread::spawn(move || {
      let mut buffer = [0; 8192];
      while let Ok(n @ 1..) = from.read(&mut buffer) {
        let mut written = written.lock().expect("no reader panics");
        match to_err {
          true => written.err.extend_from_slice(&buffer[..n]),
          false => written.add(&buffer[..n], &word),
        }
      }
    })
  };
  let out = reader(Box::new(child.stdout.take().expect("piped")), false);
  let err = reader(Box::new(child.stderr.take().expect("piped")), true);

  // A test is timed from when its line comes, and so is what's between tests.
  let mut events = 0;
  let mut since = Instant::now();
  let mut timed_out = false;
  let status = loop {
    if let Some(status) = child.try_wait().map_err(|e| e.to_string())? {
      break status;
    }
    let new = written.lock().expect("no reader panics").events[events..].to_vec();
    if !new.is_empty() {
      events += new.len();
      since = Instant::now();
      new.iter().for_each(|line| event(line));
    }
    if since.elapsed() > limit {
      timed_out = true;
      let _ = child.kill();
      break child.wait().map_err(|e| e.to_string())?;
    }
    std::thread::sleep(Duration::from_millis(2));
  };
  let _ = (out.join(), err.join());
  let written = written.lock().expect("no reader panics");
  written.events[events..].iter().for_each(|line| event(line));
  let why = ended_badly(status, timed_out.then_some(limit));
  Ok(read(
    &String::from_utf8_lossy(&written.out),
    &String::from_utf8_lossy(&written.err),
    word,
    why,
  ))
}

/// Which of a program's tests, or benchmarks, to run and how.
pub(super) struct Turns<'a> {
  pub program: &'a Path,
  pub backend: Backend,
  pub benchmarks: bool,
  /// Only those with this in their names.
  pub only: Option<&'a str>,
  /// How long one may take between the lines it says it's at, in seconds.
  pub timeout: u64,
}

/// Runs the tests of a program, starting it again after one that fails. `event` is given what it
/// says as it goes (see [`watch`]), and `ran` what came of each start.
pub(super) fn go_through(
  turns: &Turns,
  mut event: impl FnMut(&str),
  mut ran: impl FnMut(Ran),
) -> Result<(), String> {
  let word = made_up_word();
  let mut from = 0;
  loop {
    let mut test = command(turns.program, turns.backend);
    test
      .env("DS_TEST_WORD", &word)
      .env("DS_TEST_FROM", from.to_string())
      .env("DS_TEST_ONLY", turns.only.unwrap_or(""))
      .stdin(Stdio::null())
      .stdout(Stdio::piped())
      .stderr(Stdio::piped());
    match turns.benchmarks {
      true => test.env("DS_TEST_BENCHMARKS", "1"),
      false => test.env_remove("DS_TEST_BENCHMARKS"),
    };
    let limit = Duration::from_secs(turns.timeout);
    let went = watch(test, &word, limit, &mut event)?;
    // On from the one that failed, unless that was outside a test: it would fail again.
    let next = went.next;
    ran(went);
    match next {
      Some(next) => from = next,
      None => return Ok(()),
    }
  }
}

/// A program that waits for its turns (`ds bench --against`), so that only one of two runs at a
/// time.
pub(super) struct Paired {
  child: Child,
  word: String,
  /// Each line it writes, until it ends.
  lines: Receiver<String>,
  err: JoinHandle<Vec<u8>>,
  out: String,
}

/// Where a [`Paired`] program stopped.
pub(super) enum Stopped {
  /// It waits for its next turn.
  Waiting,
  Ended(Ran),
}

impl Paired {
  /// Starts `program`, to run only the benchmark of this number. Or, without one, to say what
  /// they are.
  pub(super) fn start(program: &Path, one: Option<usize>) -> Result<Self, String> {
    let word = made_up_word();
    let mut command = Command::new(program);
    command
      .env("DS_TEST_WORD", &word)
      .env("DS_TEST_BENCHMARKS", "1")
      .stdin(Stdio::piped())
      .stdout(Stdio::piped())
      .stderr(Stdio::piped());
    for other in [
      "DS_TEST_FROM",
      "DS_TEST_ONLY",
      "DS_TEST_ONE",
      "DS_TEST_LIST",
    ] {
      command.env_remove(other);
    }
    match one {
      Some(one) => command.env("DS_TEST_ONE", one.to_string()),
      None => command.env("DS_TEST_LIST", "1"),
    };
    let mut child = command.spawn().map_err(|e| not_started(&command, &e))?;
    let out = child.stdout.take().expect("piped");
    let mut err = child.stderr.take().expect("piped");
    let (send, lines) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
      let mut out = BufReader::new(out);
      let mut line = Vec::new();
      while out.read_until(b'\n', &mut line).is_ok_and(|n| n > 0) {
        let text = String::from_utf8_lossy(&line).into_owned();
        line.clear();
        if send.send(text).is_err() {
          return;
        }
      }
    });
    let err = std::thread::spawn(move || {
      let mut all = Vec::new();
      let _ = err.read_to_end(&mut all);
      all
    });
    Ok(Self {
      child,
      word,
      lines,
      err,
      out: String::new(),
    })
  }

  /// Has it take a sample, or, with `false`, clean up and end.
  pub(super) fn go(&mut self, sample: bool) {
    let said: &[u8] = if sample { b"1" } else { b"0" };
    // (One that has ended says why when it's followed.)
    let mut to = self.child.stdin.as_ref().expect("piped");
    let _ = to.write_all(said);
  }

  /// Follows it until it waits or ends, for `limit` at most between its lines. `event` is given
  /// those that say what it's at.
  pub(super) fn follow(
    &mut self,
    limit: Duration,
    mut event: impl FnMut(&str),
  ) -> Result<Stopped, String> {
    let mut late = false;
    loop {
      let line = match self.lines.recv_timeout(limit) {
        Ok(line) => line,
        Err(RecvTimeoutError::Disconnected) => break,
        Err(RecvTimeoutError::Timeout) => {
          late = true;
          let _ = self.child.kill();
          break;
        }
      };
      self.out.push_str(&line);
      if let Some(said) = line.strip_prefix(&self.word) {
        match said.trim() {
          "wait" => return Ok(Stopped::Waiting),
          said => event(said),
        }
      }
    }
    let status = self.child.wait().map_err(|e| e.to_string())?;
    let err = std::mem::replace(&mut self.err, std::thread::spawn(Vec::new));
    let err = err.join().expect("no reader panics");
    let why = ended_badly(status, late.then_some(limit));
    let err = String::from_utf8_lossy(&err);
    Ok(Stopped::Ended(read(&self.out, &err, &self.word, why)))
  }
}

impl Drop for Paired {
  fn drop(&mut self) {
    // (Nothing to do for one that has ended.)
    let _ = self.child.kill();
    let _ = self.child.wait();
  }
}

/// How a program ended, if not well (empty when it will have said itself). `late` is how long it
/// had, if it took longer.
fn ended_badly(status: ExitStatus, late: Option<Duration>) -> Option<String> {
  if let Some(limit) = late {
    let seconds = limit.as_secs();
    let unit = if seconds == 1 { "second" } else { "seconds" };
    return Some(format!("took longer than {} {}", seconds, unit));
  }
  match status.code() {
    Some(0) => None,
    Some(1) => Some(String::new()),
    Some(code) => Some(format!("ended with status {}", code)),
    None => Some("crashed".to_string()),
  }
}

/// Says that a test or benchmark failed.
pub(super) fn say_failed(failure: &Failure) {
  println!("  {}  {}", paint("FAIL", RED), failure.name);
  for line in failure.output.lines() {
    println!("        {}", line);
  }
}

/// What happened, from what the program wrote. `why` is how it ended, if not well (empty when
/// it will have said itself).
fn read(out: &str, err: &str, word: &str, why: Option<String>) -> Ran {
  let mut passed = Vec::new();
  // The test or group it's in, and what it wrote since.
  let mut at: Option<(Option<usize>, String)> = None;
  let mut said = String::new();
  let mut done = false;
  for line in out.lines() {
    let Some(event) = line.strip_prefix(word) else {
      said.push_str(line);
      said.push('\n');
      continue;
    };
    let (what, rest) = event
      .trim_start()
      .split_once(' ')
      .unwrap_or((event.trim(), ""));
    match what {
      "start" => {
        let (number, name) = rest.split_once(' ').unwrap_or((rest, ""));
        at = Some((number.parse().ok(), name.to_string()));
        said.clear();
      }
      "end" => {
        if let Some((_, name)) = at.take() {
          passed.push(name);
        }
        said.clear();
      }
      "group" => {
        at = Some((None, rest.to_string()));
        said.clear();
      }
      "done" => done = true,
      _ => {}
    }
  }
  // It ended without its tests being done: a `process.exit`, say.
  let why = why.or_else(|| (!done).then(|| "ended before the test did".to_string()));
  let Some(why) = why else {
    return Ran {
      passed,
      failure: None,
      next: None,
    };
  };
  // Each test starts with the word on stderr too.
  let last = err.rsplit(&format!("{}\n", word)).next().unwrap_or(err);
  let mut output = said + last;
  if !output.is_empty() && !output.ends_with('\n') {
    output.push('\n');
  }
  output.push_str(&why);
  let (number, name) = match at {
    Some((Some(number), name)) => (Some(number), name),
    Some((None, group)) => (None, format!("{} (outside its tests)", group)),
    None => (None, "outside a test".to_string()),
  };
  Ran {
    passed,
    failure: Some(Failure { name, output }),
    next: number.map(|n| n + 1),
  }
}
