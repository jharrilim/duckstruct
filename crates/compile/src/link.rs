//! Linking a native program: its object, the C runtimes of the standard library modules
//! it uses, and the libraries those need. A program gets only what its modules ask for.

use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

use codegen::llvm::{net, sqlite};

/// The C compilers to try, which link too.
const COMPILERS: [&str; 2] = ["clang", "cc"];

/// SQLite's options beyond its defaults: without loadable extensions it needs no `-ldl`.
const SQLITE_FLAGS: [&str; 4] = ["-O2", "-w", "-pthread", "-DSQLITE_OMIT_LOAD_EXTENSION"];

/// What a standard library module adds to a program's link.
#[derive(Default)]
struct Parts {
  /// C files compiled along with the program, each beside its object.
  sources: Vec<PathBuf>,
  /// Objects already compiled.
  objects: Vec<PathBuf>,
  /// Where the sources' headers are.
  includes: Vec<PathBuf>,
  threads: bool,
}

/// Link `obj_path` into `exe_path`, with what the standard library `modules` it uses need.
pub(crate) fn link_executable(
  obj_path: &Path,
  exe_path: &Path,
  modules: &[&str],
) -> Result<(), String> {
  // One that runs, not only starts: under emulation (an x86-64 container on an ARM
  // machine), starting a program that isn't there can look like it worked.
  let compiler = COMPILERS
    .into_iter()
    .find(|c| {
      let version = Command::new(c).arg("--version").output();
      version.is_ok_and(|o| o.status.success())
    })
    .ok_or("No linker found (tried clang, cc). Install clang or gcc to link executables.")?;
  let mut parts = Parts::default();
  for module in modules {
    match *module {
      "net" => {
        let source = obj_path.with_extension("net.c");
        write(&source, net::RUNTIME_C)?;
        parts.sources.push(source);
        parts.threads = true;
      }
      "sqlite" => {
        let source = obj_path.with_extension("sqlite.c");
        write(&source, sqlite::RUNTIME_C)?;
        let built = sqlite_object(compiler, obj_path)?;
        parts.sources.push(source);
        parts.includes.extend(built.parent().map(Path::to_path_buf));
        parts.objects.push(built);
        parts.threads = true;
      }
      _ => {}
    }
  }

  let mut command = Command::new(compiler);
  command.arg(obj_path);
  if !parts.sources.is_empty() {
    command.arg("-O2").args(&parts.sources);
  }
  for dir in &parts.includes {
    command.arg("-I").arg(dir);
  }
  command.args(&parts.objects);
  if parts.threads {
    command.arg("-pthread");
  }
  let status = command
    .arg("-o")
    .arg(exe_path)
    .arg("-lc")
    // `%` on numbers is C's `fmod`, in the math library.
    .arg("-lm")
    .status()
    .map_err(|e| format!("couldn't run {}: {}", compiler, e))?;
  if status.success() {
    return Ok(());
  }
  Err(format!(
    "Linker {} exited with code {:?}",
    compiler,
    status.code()
  ))
}

fn write(path: &Path, text: &str) -> Result<(), String> {
  std::fs::write(path, text).map_err(|e| format!("couldn't write {}: {}", path.display(), e))
}

/// SQLite, compiled: from the cache, or compiled into it the first time (which takes
/// several seconds). Its directory also has `sqlite3.h`.
fn sqlite_object(compiler: &str, obj_path: &Path) -> Result<PathBuf, String> {
  let dir = cache_dir(obj_path).join(format!("sqlite-{:016x}", sqlite_key(compiler)?));
  let object = dir.join("sqlite3.o");
  if object.is_file() {
    return Ok(object);
  }
  eprintln!("Compiling SQLite (only the first time)...");
  std::fs::create_dir_all(&dir).map_err(|e| format!("couldn't make {}: {}", dir.display(), e))?;
  // Made under names of this compile's own, then renamed: another one at the same time, in
  // this process or not, never sees, or leaves, half a file.
  static COMPILES: AtomicUsize = AtomicUsize::new(0);
  let nth = COMPILES.fetch_add(1, Ordering::Relaxed);
  let own = |name: &str| dir.join(format!("{}-{}-{}", std::process::id(), nth, name));
  let (source, header, made) = (own("sqlite3.c"), own("sqlite3.h"), own("sqlite3.o"));
  write(&source, sqlite::SQLITE_C)?;
  write(&header, sqlite::SQLITE_H)?;
  let output = Command::new(compiler)
    .args(SQLITE_FLAGS)
    .arg("-c")
    .arg(&source)
    .arg("-o")
    .arg(&made)
    .output();
  let _ = std::fs::remove_file(&source);
  let output = output.map_err(|e| format!("couldn't run {}: {}", compiler, e))?;
  if !output.status.success() {
    let _ = std::fs::remove_file(&header);
    let _ = std::fs::remove_file(&made);
    return Err(format!(
      "couldn't compile SQLite with {} ({}):\n{}",
      compiler,
      output.status,
      String::from_utf8_lossy(&output.stderr)
    ));
  }
  // The object last: it's what says the directory is ready.
  for (from, to) in [(&header, dir.join("sqlite3.h")), (&made, object.clone())] {
    std::fs::rename(from, &to).map_err(|e| format!("couldn't write {}: {}", to.display(), e))?;
  }
  Ok(object)
}

/// What the compiled SQLite depends on: its source, the options, and the C compiler (its
/// version and target).
fn sqlite_key(compiler: &str) -> Result<u64, String> {
  let version = Command::new(compiler)
    .arg("--version")
    .output()
    .map_err(|e| format!("couldn't run {}: {}", compiler, e))?;
  let mut hasher = DefaultHasher::new();
  sqlite::SQLITE_C.hash(&mut hasher);
  SQLITE_FLAGS.hash(&mut hasher);
  compiler.hash(&mut hasher);
  version.stdout.hash(&mut hasher);
  (std::env::consts::OS, std::env::consts::ARCH).hash(&mut hasher);
  Ok(hasher.finish())
}

/// Where `ds` keeps what it compiles once: `$DUCKSTRUCT_CACHE`, or `duckstruct` in the
/// user's cache directory. With neither, beside the program (and not a shared temporary
/// directory, where another user could leave an object for this one to link).
fn cache_dir(obj_path: &Path) -> PathBuf {
  let var = |name: &str| {
    std::env::var_os(name)
      .filter(|v| !v.is_empty())
      .map(PathBuf::from)
  };
  if let Some(dir) = var("DUCKSTRUCT_CACHE") {
    return dir;
  }
  if let Some(dir) = var("XDG_CACHE_HOME") {
    return dir.join("duckstruct");
  }
  match var("HOME") {
    Some(home) if cfg!(target_os = "macos") => home.join("Library/Caches/duckstruct"),
    Some(home) => home.join(".cache/duckstruct"),
    None => obj_path.with_extension("cache"),
  }
}
