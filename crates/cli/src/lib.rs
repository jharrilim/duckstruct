//! CLI argument parsing and command dispatch for the Duckstruct binary.

mod commands;
mod repl;

use std::path::PathBuf;

use clap::{Parser, Subcommand};
use compile::manifest::{Backend, Profile};
use compile::Compiler;
use rustyline::Result;

#[derive(Parser, Debug)]
#[command(author, version, about, long_about = None)]
struct Args {
  #[command(subcommand)]
  command: Option<Command>,

  #[arg(short, long)]
  eval: Option<String>,

  /// Fetch no dependencies: what isn't here already is an error
  #[arg(long, global = true)]
  offline: bool,

  /// Fail rather than change duckstruct.lock: it must already say what's used (for CI)
  #[arg(long, global = true)]
  locked: bool,
}

#[derive(Subcommand, Debug)]
enum Command {
  /// Compile a Duckstruct file or project to the target language (JS by default, or from manifest).
  #[command(visible_aliases = ["c", "build"])]
  Compile {
    /// A .ds file or a project directory (default: the current project)
    path: Option<PathBuf>,
    /// Every project in the workspace: the one whose `[workspace]` lists the others, and those
    #[arg(long, conflicts_with = "path")]
    workspace: bool,
    /// Build for `js` or `llvm`, rather than what the project says
    #[arg(long, value_name = "BACKEND")]
    target: Option<Backend>,
    /// Build with the dev profile, quick to compile, into `llvm-dev` beside the release build
    #[arg(long)]
    dev: bool,
    /// Native builds: give the program debug info (lines and variables) for debuggers and profilers
    #[arg(long)]
    debug: bool,
    /// Native builds: optimize in units that are kept, quick to build again after an edit, into
    /// `llvm-incremental` beside the release build, which can run a little faster
    #[arg(long, conflicts_with_all = ["dev", "debug"])]
    incremental: bool,
  },

  /// Compile a program and run it
  Run {
    /// A .ds file or a project directory (default: the current project)
    path: Option<PathBuf>,
    /// Build for `js` (run by Node) or `llvm`, rather than what the project says
    #[arg(long, value_name = "BACKEND")]
    target: Option<Backend>,
    /// Build with the release profile, optimized as `ds compile` does, rather than dev
    #[arg(long)]
    release: bool,
    /// With --release: optimize in units that are kept, quick to build again after an edit. The
    /// program can run a little slower
    #[arg(long, requires = "release", conflicts_with = "debug")]
    incremental: bool,
    /// Native builds: give the program debug info (lines and variables) for debuggers and profilers
    #[arg(long)]
    debug: bool,
    /// What the program is given as its own arguments, after `--`
    #[arg(last = true)]
    args: Vec<std::ffi::OsString>,
  },

  /// Build a native program with debug info and start gdb or lldb on it, showing its values
  /// as `print` writes them
  Debug {
    /// A .ds file or a project directory (default: the current project)
    path: Option<PathBuf>,
    /// Build with the release profile, optimized as `ds compile` does, rather than dev
    #[arg(long)]
    release: bool,
    /// Start gdb (the default where it's installed, but on macOS)
    #[arg(long, conflicts_with = "lldb")]
    gdb: bool,
    /// Start lldb (the default on macOS)
    #[arg(long)]
    lldb: bool,
    /// What the program is given as its own arguments, after `--`
    #[arg(last = true)]
    args: Vec<std::ffi::OsString>,
  },

  /// Run the tests in a project's files: `test "name" { ... }`
  Test {
    /// A .ds file, or a directory for every one in it (default: the current project)
    path: Option<PathBuf>,
    /// The tests of every project in the workspace, not only the current one's
    #[arg(long, conflicts_with = "path")]
    workspace: bool,
    /// Build for `js` (run by Node) or `llvm`, rather than what the project says
    #[arg(long, value_name = "BACKEND")]
    target: Option<Backend>,
    /// Build with the release profile, optimized as `ds compile` does, rather than dev
    #[arg(long)]
    release: bool,
    /// With --release: optimize in units that are kept, quick to build again after an edit. The
    /// program can run a little slower
    #[arg(long, requires = "release", conflicts_with = "debug")]
    incremental: bool,
    /// Native builds: give the program debug info (lines and variables) for debuggers and profilers
    #[arg(long)]
    debug: bool,
    /// Run only the tests with this text in their names, or their groups'
    #[arg(long, value_name = "TEXT")]
    only: Option<String>,
    /// How long a test may take, in seconds
    #[arg(long, value_name = "SECONDS", default_value_t = 60)]
    timeout: u64,
  },

  /// Time the benchmarks in a project's files: `bench "name" { ... }`
  Bench {
    /// A .ds file, or a directory for every one in it (default: the current project)
    path: Option<PathBuf>,
    /// The benchmarks of every project in the workspace, not only the current one's
    #[arg(long, conflicts_with = "path")]
    workspace: bool,
    /// Build with the dev profile, which optimizes nothing, rather than release
    #[arg(long)]
    dev: bool,
    /// Run only the benchmarks with this text in their names, or their groups'
    #[arg(long, value_name = "TEXT")]
    only: Option<String>,
    /// Write every sample, as JSON
    #[arg(long)]
    json: bool,
    /// How long a round of a benchmark may take, in seconds
    #[arg(long, value_name = "SECONDS", default_value_t = 60)]
    timeout: u64,
    /// Keep the built benchmarks under a name, to compare with after a change. Times nothing
    #[arg(long, value_name = "NAME", conflicts_with_all = ["against", "only", "json"])]
    save: Option<String>,
    /// Run in turns with the benchmarks kept under a name, and say what changed
    #[arg(long, value_name = "NAME")]
    against: Option<String>,
  },

  /// Fetch the project's git dependencies that aren't here yet, and write duckstruct.lock
  Fetch,

  /// Move the project's git dependencies on to what their tags or branches name now
  Update {
    /// The dependencies to update (default: all of them)
    names: Vec<String>,
  },

  /// Add a dependency to the project's duckstruct.toml, and fetch it
  Add {
    /// What the project's `use` calls it: `text`, or `acme::text` in a scope
    name: String,
    /// A folder on this machine with a duckstruct.toml
    #[arg(long, conflicts_with = "git")]
    path: Option<String>,
    /// A git repository's URL
    #[arg(long)]
    git: Option<String>,
    /// With --git: the package's folder in the repository, when it isn't the top
    #[arg(long, requires = "git")]
    dir: Option<String>,
    /// With --git: the lowest version tag from this version up, within its major version
    /// (`1.2`: v1.2.0 or higher, below v2), which `ds update` moves on to the highest
    #[arg(long, requires = "git", conflicts_with_all = ["tag", "branch", "rev"])]
    version: Option<String>,
    /// With --git: a tag
    #[arg(long, requires = "git", conflicts_with_all = ["branch", "rev"])]
    tag: Option<String>,
    /// With --git: a branch
    #[arg(long, requires = "git", conflicts_with = "rev")]
    branch: Option<String>,
    /// With --git: a commit
    #[arg(long, requires = "git")]
    rev: Option<String>,
  },

  /// Create a new Duckstruct project in the given directory
  Init {
    /// Directory in which to create the project (default: current directory)
    path: Option<PathBuf>,
  },

  /// Teach a coding agent the language: a skill with a syntax cheatsheet and links to the docs
  Skill {
    #[command(subcommand)]
    sub: SkillSub,
  },

  /// Parse and report diagnostics as JSON (for LSP/editors). Reads file or stdin.
  Check {
    /// Path to a .ds file (omit to read from stdin)
    path: Option<PathBuf>,
    /// Output LSP-style diagnostics as JSON
    #[arg(long)]
    json: bool,
  },

  /// Format Duckstruct files in place.
  ///
  /// The `[fmt]` section of a project's duckstruct.toml sets the `width` and `semicolons`.
  Fmt {
    /// Files, or directories to format every .ds file in (default: the current project).
    /// `-` formats stdin to stdout
    paths: Vec<PathBuf>,
    /// Change nothing: list the files that aren't formatted, and fail if there are any
    #[arg(long)]
    check: bool,
    /// With `-`, the file that stdin is the text of, to find its project's settings
    #[arg(long, value_name = "FILE")]
    stdin_path: Option<PathBuf>,
  },

  /// IDE support: hover types, go-to-definition, symbol export (JSON).
  Ide {
    #[command(subcommand)]
    sub: IdeSub,
  },
}

#[derive(Subcommand, Debug)]
enum SkillSub {
  /// Write the skill to `duckstruct/SKILL.md` in a skills folder: `.claude/skills` here, unless said
  Install {
    /// The skills folder to write into, for an agent that reads another, such as `.agents/skills`
    #[arg(long, value_name = "FOLDER", conflicts_with = "user")]
    dir: Option<PathBuf>,
    /// Into `~/.claude/skills`, for every project of yours
    #[arg(long)]
    user: bool,
    /// Replace a skill that's there and differs
    #[arg(long)]
    force: bool,
  },
  /// Print the skill, to read or to put where you like
  Show,
}

#[derive(Subcommand, Debug)]
enum IdeSub {
  /// Hover + definition at LSP position. Reads **source from stdin**; `--file` is the document path.
  Query {
    /// Path to the `.ds` file (for `use` / `root::` resolution; may differ from stdin when unsaved)
    #[arg(long)]
    file: PathBuf,
    /// 0-based line (UTF-16 columns; matches LSP)
    #[arg(long)]
    line: u32,
    #[arg(long)]
    character: u32,
    /// Project root (directory with duckstruct.toml), for imports
    #[arg(long)]
    project: Option<PathBuf>,
  },
  /// Top-level symbols for the project entrypoint and `use` dependencies (JSON array).
  Symbols {
    #[arg(long)]
    project: PathBuf,
  },
}

/// The profile `ds run` and `ds test` build for: dev, unless `--release`.
fn profile(release: bool) -> Profile {
  if release {
    Profile::Release
  } else {
    Profile::Dev
  }
}

/// Re-export for use as the binary's main return type.
pub use rustyline::Result as CliResult;

/// Parse arguments and run the appropriate command or the REPL.
pub fn run() -> Result<()> {
  let args = Args::parse();

  if let Some(Command::Check { path, json }) = args.command {
    commands::check::run(path, json);
    return Ok(());
  }

  if let Some(Command::Ide { sub }) = args.command {
    match sub {
      IdeSub::Query {
        file,
        line,
        character,
        project,
      } => commands::ide::run_query(file, line, character, project),
      IdeSub::Symbols { project } => commands::ide::run_symbols(project),
    }
    return Ok(());
  }

  if let Some(Command::Skill { sub }) = args.command {
    match sub {
      SkillSub::Install { dir, user, force } => {
        std::process::exit(commands::skill::install(dir, user, force))
      }
      SkillSub::Show => commands::skill::show(),
    }
    return Ok(());
  }

  if let Some(Command::Fmt {
    paths,
    check,
    stdin_path,
  }) = args.command
  {
    if !commands::fmt::run(paths, check, stdin_path) {
      std::process::exit(1);
    }
    return Ok(());
  }

  if let Some(Command::Init { path }) = args.command {
    commands::init::run(path);
    return Ok(());
  }

  // Building fetches dependencies that aren't here yet; checking (for editors) doesn't.
  if matches!(
    args.command,
    Some(
      Command::Run { .. }
        | Command::Debug { .. }
        | Command::Test { .. }
        | Command::Bench { .. }
        | Command::Compile { .. }
    )
  ) {
    compile::deps::allow_fetching();
  }
  if args.offline {
    compile::deps::set_offline();
  }
  if args.locked {
    compile::deps::set_locked();
  }

  match args.command {
    Some(Command::Fetch) => std::process::exit(commands::deps::run_fetch()),
    Some(Command::Update { names }) => std::process::exit(commands::deps::run_update(names)),
    Some(Command::Add {
      name,
      path,
      git,
      dir,
      version,
      tag,
      branch,
      rev,
    }) => std::process::exit(commands::deps::run_add(commands::deps::Add {
      name,
      path,
      git,
      dir,
      version,
      tag,
      branch,
      rev,
    })),
    _ => {}
  }

  if let Some(Command::Run {
    path,
    target,
    release,
    incremental,
    debug,
    args,
  }) = args.command
  {
    std::process::exit(commands::run::run(
      path,
      target,
      profile(release),
      incremental,
      debug,
      &args,
    ));
  }

  if let Some(Command::Debug {
    path,
    release,
    gdb,
    lldb,
    args,
  }) = args.command
  {
    use commands::debug::Debugger;
    let debugger = match (gdb, lldb) {
      (true, _) => Some(Debugger::Gdb),
      (_, true) => Some(Debugger::Lldb),
      _ => None,
    };
    std::process::exit(commands::debug::run(
      path,
      profile(release),
      debugger,
      &args,
    ));
  }

  if let Some(Command::Test {
    path,
    workspace,
    target,
    release,
    incremental,
    debug,
    only,
    timeout,
  }) = args.command
  {
    let options = commands::test::Options {
      path,
      workspace,
      target,
      profile: profile(release),
      incremental,
      debug,
      only,
      timeout,
    };
    std::process::exit(commands::test::run(options));
  }

  if let Some(Command::Bench {
    path,
    workspace,
    dev,
    only,
    json,
    timeout,
    save,
    against,
  }) = args.command
  {
    let options = commands::bench::Options {
      path,
      workspace,
      profile: profile(!dev),
      only,
      json,
      timeout,
      save,
      against,
    };
    std::process::exit(commands::bench::run(options));
  }

  if let Some(Command::Compile {
    path,
    workspace,
    target,
    dev,
    debug,
    incremental,
  }) = args.command
  {
    let profile = if dev { Profile::Dev } else { Profile::Release };
    if !commands::compile::run(path, workspace, target, profile, incremental, debug) {
      std::process::exit(1);
    }
    return Ok(());
  }

  match args.eval {
    Some(source) => {
      let compiler = Compiler::new();
      let result = compiler.eval(&source);
      if let Ok(ty) = result {
        println!("{}", ty);
      } else {
        println!("{}", result.unwrap_err());
      }
      Ok(())
    }
    _ => repl::repl(),
  }
}
