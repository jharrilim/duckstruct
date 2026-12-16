//! Linking a native program: its object, the C runtimes of the standard library modules
//! it uses, and the libraries those need. A program gets only what its modules ask for.

use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Mutex;

use codegen::llvm::{backtrace, maps, mbedtls, net, sort, sqlite, tasks, Needs};

/// The C compilers to try, which link too.
const COMPILERS: [&str; 2] = ["clang", "cc"];

/// A C library `ds` carries the source of, compiled the first time a program needs it.
struct Library {
  name: &'static str,
  /// Its C files, and the headers they and what uses it need, by path.
  files: Vec<(&'static str, &'static str)>,
  /// Where its headers are, among those paths.
  includes: &'static [&'static str],
  flags: Vec<&'static str>,
}

/// SQLite with its defaults, except that without loadable extensions it needs no `-ldl`.
fn sqlite_library() -> Library {
  Library {
    name: "SQLite",
    files: vec![
      ("sqlite3.c", sqlite::SQLITE_C),
      ("sqlite3.h", sqlite::SQLITE_H),
    ],
    includes: &[""],
    flags: vec!["-O2", "-w", "-pthread", "-DSQLITE_OMIT_LOAD_EXTENSION"],
  }
}

/// Mbed TLS, each function in a section of its own, so that a link can leave out those a
/// program doesn't use.
fn mbedtls_library() -> Library {
  let mut flags = vec!["-O2", "-w", "-ffunction-sections", "-fdata-sections"];
  flags.extend(mbedtls::OPTIONS);
  Library {
    name: "Mbed TLS",
    files: mbedtls::files(),
    includes: &mbedtls::INCLUDES,
    flags,
  }
}

/// A library that has been compiled.
struct Built {
  /// Where its headers are, by the paths they have in its source.
  dir: PathBuf,
  objects: Vec<PathBuf>,
}

/// What a standard library module adds to a program's link.
#[derive(Default)]
struct Parts {
  /// C files compiled along with the program, each beside its object.
  sources: Vec<PathBuf>,
  /// Objects already compiled.
  objects: Vec<PathBuf>,
  /// Where the sources' headers are.
  includes: Vec<PathBuf>,
  flags: Vec<&'static str>,
  threads: bool,
}

/// Leaves out the functions nothing uses: of a library whose functions are each in a section
/// of their own, most of them.
const DROP_UNUSED: &str = if cfg!(target_os = "macos") {
  "-Wl,-dead_strip"
} else {
  "-Wl,--gc-sections"
};

/// Link `obj_path` into `exe_path`, with what the standard library `modules` it uses need,
/// and what it `needs` itself.
pub(crate) fn link_executable(
  obj_path: &Path,
  exe_path: &Path,
  modules: &[&str],
  needs: &Needs,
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
  // `time` waits with the `net` runtime.
  let mut modules: Vec<&str> = modules
    .iter()
    .map(|m| if *m == "time" { "net" } else { m })
    .collect();
  modules.sort_unstable();
  modules.dedup();
  for module in modules {
    match module {
      "net" if needs.net => {
        let source = obj_path.with_extension("net.c");
        write(&source, net::RUNTIME_C)?;
        parts.sources.push(source);
        parts.threads = true;
      }
      "sqlite" => {
        let source = obj_path.with_extension("sqlite.c");
        write(&source, sqlite::RUNTIME_C)?;
        let built = compiled(&sqlite_library(), compiler, &cache_dir(obj_path))?;
        parts.sources.push(source);
        parts.includes.push(built.dir);
        parts.objects.extend(built.objects);
        parts.threads = true;
      }
      _ => {}
    }
  }
  if needs.tls {
    let source = obj_path.with_extension("tls.c");
    write(&source, mbedtls::RUNTIME_C)?;
    let built = compiled(&mbedtls_library(), compiler, &cache_dir(obj_path))?;
    parts.sources.push(source);
    parts
      .includes
      .extend(mbedtls::INCLUDES.iter().map(|dir| built.dir.join(dir)));
    parts.objects.extend(built.objects);
    parts.flags.extend(["-DDS_TLS", DROP_UNUSED]);
    parts.flags.extend(mbedtls::OPTIONS);
  }

  if needs.maps {
    let source = obj_path.with_extension("map.c");
    write(&source, maps::RUNTIME_C)?;
    parts.sources.push(source);
  }

  if needs.sort {
    let source = obj_path.with_extension("sort.c");
    write(&source, sort::RUNTIME_C)?;
    parts.sources.push(source);
  }

  if needs.backtrace {
    let source = obj_path.with_extension("backtrace.c");
    write(&source, backtrace::RUNTIME_C)?;
    parts.sources.push(source);
  }

  if needs.cancel {
    let source = obj_path.with_extension("cancel.c");
    write(&source, tasks::CANCEL_C)?;
    parts.sources.push(source);
    parts.flags.push("-DDS_CANCEL");
  }

  let mut command = Command::new(compiler);
  command.arg(obj_path);
  if !parts.sources.is_empty() {
    command.arg("-O2").args(&parts.sources);
  }
  for dir in &parts.includes {
    command.arg("-I").arg(dir);
  }
  command.args(&parts.flags).args(&parts.objects);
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

/// `library`, compiled: from `cache`, or compiled into it the first time (which can take
/// several seconds).
fn compiled(library: &Library, compiler: &str, cache: &Path) -> Result<Built, String> {
  let slug = library.name.to_lowercase().replace(' ', "-");
  let dir = cache.join(format!("{}-{:016x}", slug, key(library, compiler)?));
  let built = |dir: PathBuf| Built {
    objects: sources(library)
      .map(|(path, _)| dir.join(object_name(path)))
      .collect(),
    dir,
  };
  if dir.is_dir() {
    return Ok(built(dir));
  }
  eprintln!("Compiling {} (only the first time)...", library.name);
  // Made in a directory of this compile's own, then renamed: another one at the same time,
  // in this process or not, never sees, or leaves, half a library.
  static COMPILES: AtomicUsize = AtomicUsize::new(0);
  let nth = COMPILES.fetch_add(1, Ordering::Relaxed);
  let making = cache.join(format!("{}-making-{}-{}", slug, std::process::id(), nth));
  let made = compile(library, compiler, &making);
  let renamed = made.and_then(|()| match std::fs::rename(&making, &dir) {
    Err(e) if !dir.is_dir() => Err(format!("couldn't write {}: {}", dir.display(), e)),
    _ => Ok(()),
  });
  // Still there if it couldn't be compiled, or another compile finished first.
  let _ = std::fs::remove_dir_all(&making);
  renamed.map(|()| built(dir))
}

/// `library`'s C files.
fn sources(library: &Library) -> impl Iterator<Item = &(&'static str, &'static str)> {
  library
    .files
    .iter()
    .filter(|(path, _)| path.ends_with(".c"))
}

/// The object a C file is compiled to: `library/ssl_tls.c` to `library_ssl_tls.o`.
fn object_name(source: &str) -> String {
  format!("{}.o", source.trim_end_matches(".c").replace('/', "_"))
}

/// Compiles `library` in `dir`, as many files at once as there are processors, and leaves
/// its headers and objects there.
fn compile(library: &Library, compiler: &str, dir: &Path) -> Result<(), String> {
  for (path, text) in &library.files {
    let path = dir.join(path);
    let parent = path.parent().unwrap_or(dir);
    std::fs::create_dir_all(parent)
      .map_err(|e| format!("couldn't make {}: {}", parent.display(), e))?;
    write(&path, text)?;
  }
  let sources: Vec<&str> = sources(library).map(|(path, _)| *path).collect();
  let next = AtomicUsize::new(0);
  let failed = AtomicBool::new(false);
  let problem = Mutex::new(None);
  let work = || {
    while !failed.load(Ordering::Relaxed) {
      let Some(source) = sources.get(next.fetch_add(1, Ordering::Relaxed)) else {
        return;
      };
      if let Err(e) = compile_file(library, compiler, dir, source) {
        failed.store(true, Ordering::Relaxed);
        problem.lock().unwrap().get_or_insert(e);
      }
    }
  };
  let processors = std::thread::available_parallelism().map_or(1, |n| n.get());
  std::thread::scope(|scope| {
    for _ in 1..processors.min(sources.len()) {
      scope.spawn(work);
    }
    work();
  });
  if let Some(e) = problem.into_inner().unwrap() {
    return Err(e);
  }
  for source in sources {
    let _ = std::fs::remove_file(dir.join(source));
  }
  Ok(())
}

fn compile_file(library: &Library, compiler: &str, dir: &Path, source: &str) -> Result<(), String> {
  let mut command = Command::new(compiler);
  command.args(&library.flags);
  for include in library.includes {
    command.arg("-I").arg(dir.join(include));
  }
  let output = command
    .arg("-c")
    .arg(dir.join(source))
    .arg("-o")
    .arg(dir.join(object_name(source)))
    .output()
    .map_err(|e| format!("couldn't run {}: {}", compiler, e))?;
  if output.status.success() {
    return Ok(());
  }
  Err(format!(
    "couldn't compile {} with {} ({}):\n{}",
    library.name,
    compiler,
    output.status,
    String::from_utf8_lossy(&output.stderr)
  ))
}

/// What a compiled library depends on: its source, its options, and the C compiler (its
/// version and target).
fn key(library: &Library, compiler: &str) -> Result<u64, String> {
  let version = Command::new(compiler)
    .arg("--version")
    .output()
    .map_err(|e| format!("couldn't run {}: {}", compiler, e))?;
  let mut hasher = DefaultHasher::new();
  library.files.hash(&mut hasher);
  library.includes.hash(&mut hasher);
  library.flags.hash(&mut hasher);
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

#[cfg(test)]
mod tests {
  use super::*;

  fn compiler() -> &'static str {
    let works = |c: &&str| Command::new(c).arg("--version").output().is_ok();
    COMPILERS.into_iter().find(works).expect("a C compiler")
  }

  fn small(body: &'static str) -> Library {
    Library {
      name: "Small Thing",
      files: vec![
        (
          "src/one.c",
          "#include \"one.h\"\nint one(void) { return ONE; }",
        ),
        ("src/two.c", body),
        ("headers/one.h", "#define ONE 1\nint one(void);"),
      ],
      includes: &["headers"],
      flags: vec!["-O2"],
    }
  }

  /// What's in the cache.
  fn entries(cache: &Path) -> Vec<String> {
    let name = |e: std::io::Result<std::fs::DirEntry>| e.unwrap().file_name().into_string();
    let mut names: Vec<String> = std::fs::read_dir(cache)
      .map(|d| d.map(|e| name(e).unwrap()).collect())
      .unwrap_or_default();
    names.sort();
    names
  }

  #[test]
  fn a_library_is_compiled_once() {
    let cache = tempfile::tempdir().unwrap();
    let library = small("int two(void) { return 2; }");
    let first = compiled(&library, compiler(), cache.path()).unwrap();
    assert!(first.objects.iter().all(|o| o.is_file()));
    assert!(first.dir.join("headers/one.h").is_file());
    assert!(!first.dir.join("src/one.c").exists());
    let made = |b: &Built| {
      std::fs::metadata(&b.objects[0])
        .unwrap()
        .modified()
        .unwrap()
    };
    let again = compiled(&library, compiler(), cache.path()).unwrap();
    assert_eq!(made(&first), made(&again));
    assert_eq!(entries(cache.path()).len(), 1);
    // Other source is another library.
    compiled(
      &small("int two(void) { return 3; }"),
      compiler(),
      cache.path(),
    )
    .unwrap();
    assert_eq!(entries(cache.path()).len(), 2);
  }

  #[test]
  fn compiling_at_the_same_time_leaves_one() {
    let cache = tempfile::tempdir().unwrap();
    std::thread::scope(|scope| {
      let compiles: Vec<_> = (0..4)
        .map(|_| {
          scope.spawn(|| {
            let library = small("int two(void) { return 2; }");
            let built = compiled(&library, compiler(), cache.path()).unwrap();
            assert!(built.objects.iter().all(|o| o.is_file()));
          })
        })
        .collect();
      compiles.into_iter().for_each(|c| c.join().unwrap());
    });
    assert_eq!(entries(cache.path()).len(), 1);
  }

  #[test]
  fn one_that_cant_be_compiled_says_so_and_leaves_nothing() {
    let cache = tempfile::tempdir().unwrap();
    let Err(e) = compiled(&small("int two(void) { return"), compiler(), cache.path()) else {
      panic!("it compiled");
    };
    assert!(e.starts_with("couldn't compile Small Thing with"), "{e}");
    assert!(e.contains("two.c"), "{e}");
    assert_eq!(entries(cache.path()), Vec::<String>::new());
  }

  /// All that Mbed TLS needs is bundled, and it works with our options.
  #[test]
  fn mbedtls_compiles_and_runs() {
    let cache = tempfile::tempdir().unwrap();
    let built = compiled(&mbedtls_library(), compiler(), cache.path()).unwrap();
    let (source, program) = (cache.path().join("try.c"), cache.path().join("try"));
    write(
      &source,
      r#"
#include <stdio.h>
#include "mbedtls/ssl.h"
#include "psa/crypto.h"
int main(void) {
  mbedtls_ssl_config config;
  mbedtls_ssl_context tls;
  if (psa_crypto_init() != PSA_SUCCESS) return 1;
  mbedtls_ssl_config_init(&config);
  mbedtls_ssl_init(&tls);
  if (mbedtls_ssl_config_defaults(&config, MBEDTLS_SSL_IS_CLIENT, MBEDTLS_SSL_TRANSPORT_STREAM,
                                  MBEDTLS_SSL_PRESET_DEFAULT)) return 2;
  if (mbedtls_ssl_setup(&tls, &config) || mbedtls_ssl_set_hostname(&tls, "example.com")) return 3;
  /* With nowhere to send it, the handshake stops as it starts. */
  if (mbedtls_ssl_handshake(&tls) != MBEDTLS_ERR_SSL_BAD_INPUT_DATA) return 4;
  for (const int *c = mbedtls_ssl_list_ciphersuites(); *c; c++)
    puts(mbedtls_ssl_get_ciphersuite_name(*c));
  mbedtls_ssl_free(&tls);
  mbedtls_ssl_config_free(&config);
  mbedtls_psa_crypto_free();
  return 0;
}
"#,
    )
    .unwrap();
    let mut command = Command::new(compiler());
    command.args(mbedtls::OPTIONS).arg(&source);
    for include in mbedtls::INCLUDES {
      command.arg("-I").arg(built.dir.join(include));
    }
    let status = command
      .args(&built.objects)
      .arg("-o")
      .arg(&program)
      .status();
    assert!(status.unwrap().success());
    let output = Command::new(&program).output().unwrap();
    assert_eq!(output.status.code(), Some(0));
    let suites = String::from_utf8(output.stdout).unwrap();
    assert!(suites.contains("TLS1-3-AES-128-GCM-SHA256"), "{suites}");
    // Only ones with forward secrecy and authenticated encryption.
    for suite in suites.lines() {
      assert!(
        suite.starts_with("TLS1-3-") || suite.starts_with("TLS-ECDHE-"),
        "{suite}"
      );
      assert!(
        suite.contains("GCM") || suite.contains("POLY1305"),
        "{suite}"
      );
    }
  }
}
