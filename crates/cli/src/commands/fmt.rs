//! `fmt` command: format Duckstruct files in place, or stdin to stdout (for editors).

use std::collections::{BTreeSet, HashMap};
use std::io::{Read, Write};
use std::path::{Path, PathBuf};

use compile::manifest;
use diagnostics::{bundle_from_parse_errors, emit_human_string, HumanEmitConfig};
use formatter::{format, FormatError, Options};

/// Run the fmt command. Returns whether everything could be formatted and, with `check`,
/// was formatted already.
pub fn run(paths: Vec<PathBuf>, check: bool, stdin_path: Option<PathBuf>) -> bool {
  let is_stdin = |p: &PathBuf| p.as_os_str() == "-";
  if paths.iter().any(is_stdin) {
    if paths.len() > 1 {
      return fail("`-` (stdin) can't be formatted along with other paths");
    }
    return format_stdin(check, stdin_path.as_deref());
  }
  if stdin_path.is_some() {
    return fail("`--stdin-path` is only for formatting stdin: `ds fmt - --stdin-path <FILE>`");
  }
  format_files(paths, check)
}

fn fail(message: &str) -> bool {
  eprintln!("error: {message}");
  false
}

fn format_stdin(check: bool, path: Option<&Path>) -> bool {
  let options = match Settings::default().for_path(path.unwrap_or(Path::new("."))) {
    Ok(options) => options,
    Err(e) => return fail(&e),
  };
  let mut source = String::new();
  if let Err(e) = std::io::stdin().read_to_string(&mut source) {
    return fail(&format!("<stdin>: {e}"));
  }
  let label = path.map_or("<stdin>".to_string(), |p| p.display().to_string());
  match format(&source, &options) {
    Ok(formatted) if check => formatted == source,
    Ok(formatted) => match std::io::stdout().write_all(formatted.as_bytes()) {
      Ok(()) => true,
      Err(e) => fail(&format!("<stdout>: {e}")),
    },
    Err(e) => {
      report(&label, &source, &e);
      false
    }
  }
}

fn format_files(paths: Vec<PathBuf>, check: bool) -> bool {
  let paths = if paths.is_empty() {
    vec![current_project()]
  } else {
    paths
  };
  let mut ok = true;
  let mut files = Vec::new();
  for path in &paths {
    if let Err(e) = sources_in(path, &mut files) {
      ok = fail(&e);
    }
  }
  // The same file can be named more than once.
  let mut seen = BTreeSet::new();
  files.retain(|f| seen.insert(resolved(f)));
  if files.is_empty() && ok {
    eprintln!("no .ds files to format");
  }

  let mut settings = Settings::default();
  let mut unformatted = 0;
  for file in &files {
    match format_file(file, check, &mut settings) {
      Ok(true) => {
        unformatted += 1;
        println!("{}", file.display());
      }
      Ok(false) => {}
      Err(()) => ok = false,
    }
  }
  if unformatted > 0 {
    let files = if unformatted == 1 { "file" } else { "files" };
    if check {
      eprintln!("{unformatted} {files} to format: run `ds fmt`");
    } else {
      eprintln!("formatted {unformatted} {files}");
    }
  }
  ok && !(check && unformatted > 0)
}

/// Formats one file, writing it only if that changes it (and never with `check`). Returns
/// whether it wasn't formatted before; what goes wrong is reported here.
fn format_file(file: &Path, check: bool, settings: &mut Settings) -> Result<bool, ()> {
  let label = file.display().to_string();
  let failed = |e: String| {
    fail(&e);
  };
  let options = settings.for_path(file).map_err(|e| {
    // One mistake, though every file of the project needs the settings.
    if settings.reported.insert(e.clone()) {
      fail(&e);
    }
  })?;
  let source = std::fs::read_to_string(file).map_err(|e| failed(format!("{label}: {e}")))?;
  let formatted = format(&source, &options).map_err(|e| report(&label, &source, &e))?;
  if formatted == source {
    return Ok(false);
  }
  if !check {
    std::fs::write(file, formatted).map_err(|e| failed(format!("{label}: {e}")))?;
  }
  Ok(true)
}

fn report(label: &str, source: &str, error: &FormatError) {
  match error {
    FormatError::Syntax(errors) => {
      let config = HumanEmitConfig::from_env(label).without_summary();
      let bundle = bundle_from_parse_errors(errors);
      eprintln!("{}", emit_human_string(source, &bundle, &config).trim_end());
    }
    FormatError::Changed(_) => {
      fail(&format!("{label}: {error}; it was left as it is"));
    }
  }
}

/// The directory of the project around the current directory, or else that directory.
fn current_project() -> PathBuf {
  let here = resolved(Path::new("."));
  match manifest::find_manifest_dir(&here) {
    Ok(project) if project != here => project,
    // `.`, so that files are listed as they're named from here.
    _ => PathBuf::from("."),
  }
}

/// `path` from the root of the file system, for finding what's above it. A file that isn't
/// saved yet has a path too.
fn resolved(path: &Path) -> PathBuf {
  path
    .canonicalize()
    .or_else(|_| std::path::absolute(path))
    .unwrap_or_else(|_| path.to_path_buf())
}

/// Adds `path` to `files` if it's a file, or every `.ds` file in it if it's a directory, in
/// order. Hidden directories and `node_modules` inside it are skipped, and so are links,
/// which could lead out of it or around in circles.
pub(super) fn sources_in(path: &Path, files: &mut Vec<PathBuf>) -> Result<(), String> {
  let failed = |e: std::io::Error| format!("{}: {e}", path.display());
  if !std::fs::metadata(path).map_err(failed)?.is_dir() {
    files.push(path.to_path_buf());
    return Ok(());
  }
  let mut entries = std::fs::read_dir(path)
    .and_then(|entries| entries.collect::<Result<Vec<_>, _>>())
    .map_err(failed)?;
  entries.sort_by_key(|e| e.file_name());
  for entry in entries {
    let name = entry.file_name();
    let inside = if path == Path::new(".") {
      PathBuf::from(&name)
    } else {
      path.join(&name)
    };
    let kind = entry.file_type().map_err(failed)?;
    if kind.is_dir() {
      if !name.to_string_lossy().starts_with('.') && name != "node_modules" {
        sources_in(&inside, files)?;
      }
    } else if kind.is_file() && inside.extension().is_some_and(|x| x == "ds") {
      files.push(inside);
    }
  }
  Ok(())
}

/// The formatter's options for each project, by its directory.
#[derive(Default)]
struct Settings {
  projects: HashMap<PathBuf, Result<Options, String>>,
  /// The mistakes in them reported so far.
  reported: BTreeSet<String>,
}

impl Settings {
  /// The options for the file at `path`: those of the nearest `duckstruct.toml` above it, or
  /// the defaults.
  fn for_path(&mut self, path: &Path) -> Result<Options, String> {
    let Ok(project) = manifest::find_manifest_dir(&resolved(path)) else {
      return Ok(Options::default());
    };
    self
      .projects
      .entry(project)
      .or_insert_with_key(|project| options_of(project))
      .clone()
  }
}

fn options_of(project: &Path) -> Result<Options, String> {
  let settings =
    compile::workspace::settings(project, manifest::Manifest::fmt_settings).map_err(|e| {
      let own = project.join(manifest::MANIFEST_FILENAME);
      // (A mistake at the top of its workspace says it's there.)
      match e.contains(manifest::MANIFEST_FILENAME) {
        true => e,
        false => format!("{}: {e}", own.display()),
      }
    })?;
  let defaults = Options::default();
  Ok(Options {
    width: settings.width.unwrap_or(defaults.width),
    semicolons: settings.semicolons.unwrap_or(defaults.semicolons),
  })
}
