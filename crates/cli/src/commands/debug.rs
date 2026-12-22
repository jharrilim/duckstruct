//! `debug` command: build a program with debug info and start a debugger on it, with the
//! scripts that show its values as `print` writes them loaded (`codegen::llvm::printers`).

use std::ffi::OsString;
use std::path::PathBuf;
use std::process::Command;

use compile::manifest::Profile;

/// The debugger to start.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Debugger {
  Gdb,
  Lldb,
}

impl Debugger {
  fn program(self) -> &'static str {
    match self {
      Debugger::Gdb => "gdb",
      Debugger::Lldb => "lldb",
    }
  }

  /// The one asked for, or this system's own: lldb on macOS, gdb elsewhere if it's on the
  /// PATH, lldb if only that is.
  fn chosen(asked: Option<Debugger>) -> Result<Debugger, String> {
    if let Some(asked) = asked {
      return Ok(asked);
    }
    let order = if cfg!(target_os = "macos") {
      [Debugger::Lldb, Debugger::Gdb]
    } else {
      [Debugger::Gdb, Debugger::Lldb]
    };
    order
      .iter()
      .copied()
      .find(|d| on_path(d.program()))
      .ok_or_else(|| "`ds debug` starts gdb or lldb, and neither is on the PATH".to_string())
  }

  /// The command that starts it on `program`, given `args`, with the scripts beside it
  /// loaded.
  #[cfg(feature = "llvm")]
  fn command(self, program: &std::path::Path, args: &[OsString]) -> Command {
    use codegen::llvm::printers::{gdb_script_name, LLDB_SCRIPT};
    use std::path::Path;
    let dir = program.parent().unwrap_or(Path::new("."));
    let name = program.file_name().unwrap_or_default().to_string_lossy();
    match self {
      Debugger::Gdb => {
        let script = dir.join(gdb_script_name(&name));
        let mut gdb = Command::new("gdb");
        // Trusting the script beside it, which gdb then loads with it.
        gdb
          .arg("-q")
          .arg("-iex")
          .arg(format!("add-auto-load-safe-path {}", script.display()));
        gdb.arg("--args").arg(program).args(args);
        gdb
      }
      Debugger::Lldb => {
        let script = dir.join(LLDB_SCRIPT);
        let mut lldb = Command::new("lldb");
        lldb
          .arg("-o")
          .arg(format!("command script import \"{}\"", script.display()));
        lldb.arg("--").arg(program).args(args);
        lldb
      }
    }
  }
}

fn on_path(program: &str) -> bool {
  std::env::var_os("PATH")
    .is_some_and(|paths| std::env::split_paths(&paths).any(|dir| dir.join(program).is_file()))
}

/// Builds the program at `path` (the current project, without one) for `profile`, with debug
/// info, and starts `debugger` on it, giving it `args`. Gives the status to exit with: where
/// it can, this process becomes the debugger, and this returns only if it didn't start.
pub fn run(
  path: Option<PathBuf>,
  profile: Profile,
  debugger: Option<Debugger>,
  args: &[OsString],
) -> i32 {
  let started =
    Debugger::chosen(debugger).and_then(|debugger| started(path, profile, debugger, args));
  match started {
    Ok(debugger) => super::run::start(debugger),
    Err(err) => {
      super::compile::report(&err);
      1
    }
  }
}

#[cfg(not(feature = "llvm"))]
fn started(_: Option<PathBuf>, _: Profile, _: Debugger, _: &[OsString]) -> Result<Command, String> {
  Err("`ds debug` needs a `ds` built with LLVM, for a native program".to_string())
}

/// The debugger, to start on the program at `path` built with debug info.
#[cfg(feature = "llvm")]
fn started(
  path: Option<PathBuf>,
  profile: Profile,
  debugger: Debugger,
  args: &[OsString],
) -> Result<Command, String> {
  use compile::{Compiler, TargetLang};
  // Native, whatever the project is built for: there's nothing to debug in JavaScript here.
  let program = super::run::find(path.as_deref())?;
  let purpose = format!("debug-{}", profile.as_str());
  let dir = compile::run_dir(&program.entry, program.root.as_deref(), &purpose)?;
  let built = Compiler::new()
    .exiting_after(true)
    .reusing_builds()
    .with_profile(profile)
    .with_debug(true)
    .compile_to_run(program.entry, program.root, TargetLang::Llvm, &dir)?;
  Ok(debugger.command(&built, args))
}
