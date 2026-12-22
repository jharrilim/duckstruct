//! Linking a native program: its object, the C runtimes of the standard library modules
//! it uses, and the libraries those need. A program gets only what its modules ask for.

use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Mutex, OnceLock};

use codegen::llvm::{
  backtrace, channels, compress, crypto, ffi, maps, mbedtls, net, sort, sqlite, tasks, threads,
  Needs,
};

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

/// zlib, as it comes, for the `compress` module.
fn zlib_library() -> Library {
  Library {
    name: "zlib",
    files: compress::ZLIB.to_vec(),
    includes: &[""],
    flags: vec!["-O2", "-w"],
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

/// A C compiler that runs, and what it says it is: its version and target, which what it
/// compiles depends on.
pub(crate) struct CCompiler {
  pub name: &'static str,
  pub version: Vec<u8>,
}

/// The first of [`COMPILERS`] that runs, not only starts: under emulation (an x86-64
/// container on an ARM machine), starting a program that isn't there can look like it
/// worked. Found once: a build asks more than once, and each time runs the compiler.
pub(crate) fn c_compiler() -> Option<&'static CCompiler> {
  static FOUND: OnceLock<Option<CCompiler>> = OnceLock::new();
  let found = FOUND.get_or_init(|| {
    COMPILERS.into_iter().find_map(|name| {
      let output = Command::new(name).arg("--version").output().ok()?;
      output.status.success().then_some(CCompiler {
        name,
        version: output.stdout,
      })
    })
  });
  found.as_ref()
}

/// The option that has `compiler` link with LLD, where that's there to use: it links a
/// program's many objects (one for each function of an unoptimized build, see
/// `docs/design/function-cache.md`) in less time than the linker `compiler` uses otherwise.
fn quicker_linker(compiler: &CCompiler) -> Option<&'static str> {
  static THERE: OnceLock<bool> = OnceLock::new();
  if !cfg!(target_os = "linux") || compiler.name != "clang" {
    return None;
  }
  let there = THERE.get_or_init(|| {
    let path = std::env::var_os("PATH").unwrap_or_default();
    std::env::split_paths(&path).any(|dir| dir.join("ld.lld").is_file())
  });
  there.then_some("-fuse-ld=lld")
}

/// A C runtime of the standard library, compiled on its own and linked with the program.
struct Runtime {
  /// What it's called in the cache: `net`, `map`...
  name: &'static str,
  text: &'static str,
}

/// What a standard library module adds to a program's link.
#[derive(Default)]
struct Parts {
  /// C runtimes to compile (or take from the cache) and link.
  runtimes: Vec<Runtime>,
  /// Objects already compiled.
  objects: Vec<PathBuf>,
  /// Where the runtimes' headers are.
  includes: Vec<PathBuf>,
  /// Options the runtimes are compiled with.
  defines: Vec<&'static str>,
  /// Options of the link alone.
  link_flags: Vec<&'static str>,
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
  let compiler = c_compiler()
    .ok_or("No linker found (tried clang, cc). Install clang or gcc to link executables.")?;
  let cache = libraries_dir(obj_path);
  let mut parts = Parts::default();
  let mut runtimes = Vec::new();
  let mut runtime = |name, text| runtimes.push(Runtime { name, text });
  // `time`, `task`, `testing`, `os`, `file` (for folders and paths), `crypto` (for
  // password hashing), `thread` and `term` (for its keys, from stdin) wait with the `net`
  // runtime.
  let mut modules: Vec<&str> = modules
    .iter()
    .map(|m| match *m {
      "time" | "task" | "testing" | "os" | "file" | "crypto" | "thread" | "term" => "net",
      other => other,
    })
    .collect();
  modules.sort_unstable();
  modules.dedup();
  let (mut sqlite, mut zlib) = (false, false);
  for module in modules {
    match module {
      "net" if needs.net => {
        runtime("net", net::RUNTIME_C);
        parts.threads = true;
      }
      "sqlite" => {
        runtime("sqlite", sqlite::RUNTIME_C);
        sqlite = true;
      }
      "compress" if needs.compress => {
        runtime("compress", compress::RUNTIME_C);
        zlib = true;
      }
      _ => {}
    }
  }
  if needs.tls {
    runtime("tls", mbedtls::RUNTIME_C);
  }
  if needs.crypto {
    runtime("crypto", crypto::RUNTIME_C);
  }
  if needs.maps {
    runtime("map", maps::RUNTIME_C);
  }
  if needs.channels {
    runtime("channel", channels::RUNTIME_C);
  }
  if needs.ffi {
    runtime("ffi", ffi::RUNTIME_C);
  }
  if needs.sort {
    runtime("sort", sort::RUNTIME_C);
  }
  if needs.testing {
    runtime("testing", net::TESTING_C);
  }
  if needs.process {
    runtime("process", net::PROCESS_C);
  }
  if needs.signals {
    runtime("signals", net::SIGNALS_C);
  }
  if needs.websocket {
    runtime("websocket", net::WEBSOCKET_C);
  }
  if needs.files {
    runtime("files", net::FILES_C);
  }
  if needs.term {
    runtime("term", net::TERM_C);
  }
  if needs.system {
    runtime("system", net::SYSTEM_C);
  }
  if needs.backtrace {
    runtime("backtrace", backtrace::RUNTIME_C);
  }
  if needs.cancel {
    runtime("cancel", tasks::CANCEL_C);
  }
  if needs.threads {
    runtime("thread", threads::RUNTIME_C);
    parts.threads = true;
  }

  parts.runtimes = runtimes;
  if sqlite {
    let built = compiled(&sqlite_library(), compiler, &cache)?;
    parts.includes.push(built.dir);
    parts.objects.extend(built.objects);
    parts.threads = true;
  }
  if zlib {
    let built = compiled(&zlib_library(), compiler, &cache)?;
    parts.includes.push(built.dir);
    parts.objects.extend(built.objects);
  }
  if needs.tls || needs.crypto {
    let built = compiled(&mbedtls_library(), compiler, &cache)?;
    parts
      .includes
      .extend(mbedtls::INCLUDES.iter().map(|dir| built.dir.join(dir)));
    parts.objects.extend(built.objects);
    parts.defines.extend(mbedtls::OPTIONS);
    parts.link_flags.push(DROP_UNUSED);
  }
  if needs.tls {
    parts.defines.push("-DDS_TLS");
  }
  if needs.testing {
    parts.defines.push("-DDS_TESTING");
  }
  if needs.process {
    parts.defines.push("-DDS_PROCESS");
  }
  if needs.signals {
    parts.defines.push("-DDS_SIGNALS");
  }
  if needs.websocket {
    parts.defines.push("-DDS_WEBSOCKET");
  }
  if needs.files {
    parts.defines.push("-DDS_FILES");
  }
  if needs.cancel {
    parts.defines.push("-DDS_CANCEL");
  }
  if needs.channels {
    parts.defines.push("-DDS_CHANNELS");
  }
  if needs.crypto_jobs {
    parts.defines.push("-DDS_CRYPTO");
  }
  if needs.threads {
    parts.defines.push("-DDS_THREADS");
  }

  let mut flags = vec!["-O2".to_string()];
  flags.extend(parts.defines.iter().map(|d| d.to_string()));
  if parts.threads {
    flags.push("-pthread".to_string());
  }
  for dir in &parts.includes {
    flags.push("-I".to_string());
    flags.push(dir.to_string_lossy().into_owned());
  }
  let runtimes = runtime_objects(&parts.runtimes, &flags, compiler, &cache)?;

  let link = || {
    let mut command = Command::new(compiler.name);
    command
      // The program's functions in the order of its module, its own object last: where its
      // code ends is in that (`ds_frames_end`).
      .args(&needs.objects)
      .arg(obj_path)
      .args(&runtimes)
      .args(&parts.link_flags)
      .args(&parts.objects);
    if parts.threads {
      command.arg("-pthread");
    }
    command
      .arg("-o")
      .arg(exe_path)
      .arg("-lc")
      // `%` on numbers is C's `fmod`, in the math library.
      .arg("-lm");
    command
  };
  // With the quicker linker first, saying nothing of how that goes: what it can't link
  // (or an LLD the compiler can't use) is left to the usual one, which says what's wrong.
  if let Some(quicker) = quicker_linker(compiler) {
    let linked = link().arg(quicker).output();
    if linked.is_ok_and(|output| output.status.success()) {
      return Ok(());
    }
  }
  let status = link()
    .status()
    .map_err(|e| format!("couldn't run {}: {}", compiler.name, e))?;
  if status.success() {
    return Ok(());
  }
  Err(format!(
    "Linker {} exited with code {:?}",
    compiler.name,
    status.code()
  ))
}

/// The objects of `runtimes`, each compiled with `flags`: from `cache`, or compiled into it
/// (at the same time) when they aren't there. A runtime's object depends on its source, the
/// options, and the compiler; the headers it includes are those of a compiled library, in
/// a directory named for a key of their own, so naming the directory covers them.
fn runtime_objects(
  runtimes: &[Runtime],
  flags: &[String],
  compiler: &CCompiler,
  cache: &Path,
) -> Result<Vec<PathBuf>, String> {
  let dir = cache.join("runtime");
  let objects: Vec<PathBuf> = runtimes
    .iter()
    .map(|r| {
      let mut hasher = DefaultHasher::new();
      (r.name, r.text, flags).hash(&mut hasher);
      compiler_key(compiler, &mut hasher);
      dir.join(format!("{}-{:016x}.o", r.name, hasher.finish()))
    })
    .collect();
  let missing: Vec<(&Runtime, &PathBuf)> = runtimes
    .iter()
    .zip(&objects)
    .filter(|(_, object)| !object.is_file())
    .collect();
  if missing.is_empty() {
    return Ok(objects);
  }
  std::fs::create_dir_all(&dir).map_err(|e| format!("couldn't make {}: {}", dir.display(), e))?;
  let problems: Vec<String> = std::thread::scope(|scope| {
    let compiles: Vec<_> = missing
      .iter()
      .map(|(runtime, object)| scope.spawn(|| compile_runtime(runtime, object, flags, compiler)))
      .collect();
    compiles
      .into_iter()
      .filter_map(|c| c.join().unwrap().err())
      .collect()
  });
  match problems.into_iter().next() {
    Some(e) => Err(e),
    None => Ok(objects),
  }
}

/// Compiles `runtime` to `object`: beside it first, then renamed, so that another compile
/// at the same time, in this process or not, never links half an object.
fn compile_runtime(
  runtime: &Runtime,
  object: &Path,
  flags: &[String],
  compiler: &CCompiler,
) -> Result<(), String> {
  static COMPILES: AtomicUsize = AtomicUsize::new(0);
  let nth = COMPILES.fetch_add(1, Ordering::Relaxed);
  let making = |extension: &str| {
    object.with_extension(format!(
      "making-{}-{}.{}",
      std::process::id(),
      nth,
      extension
    ))
  };
  let (source, made) = (making("c"), making("o"));
  write(&source, runtime.text)?;
  let output = Command::new(compiler.name)
    .args(flags)
    .arg("-c")
    .arg(&source)
    .arg("-o")
    .arg(&made)
    .output();
  let _ = std::fs::remove_file(&source);
  let output = output.map_err(|e| format!("couldn't run {}: {}", compiler.name, e))?;
  if !output.status.success() {
    let _ = std::fs::remove_file(&made);
    return Err(format!(
      "couldn't compile the {} runtime with {} ({}):\n{}",
      runtime.name,
      compiler.name,
      output.status,
      String::from_utf8_lossy(&output.stderr)
    ));
  }
  match std::fs::rename(&made, object) {
    Err(e) if !object.is_file() => {
      let _ = std::fs::remove_file(&made);
      Err(format!("couldn't write {}: {}", object.display(), e))
    }
    _ => Ok(()),
  }
}

fn write(path: &Path, text: &str) -> Result<(), String> {
  std::fs::write(path, text).map_err(|e| format!("couldn't write {}: {}", path.display(), e))
}

/// `library`, compiled: from `cache`, or compiled into it the first time (which can take
/// several seconds).
fn compiled(library: &Library, compiler: &CCompiler, cache: &Path) -> Result<Built, String> {
  let slug = library.name.to_lowercase().replace(' ', "-");
  let dir = cache.join(format!("{}-{:016x}", slug, key(library, compiler)));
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
fn compile(library: &Library, compiler: &CCompiler, dir: &Path) -> Result<(), String> {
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

fn compile_file(
  library: &Library,
  compiler: &CCompiler,
  dir: &Path,
  source: &str,
) -> Result<(), String> {
  let mut command = Command::new(compiler.name);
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
    .map_err(|e| format!("couldn't run {}: {}", compiler.name, e))?;
  if output.status.success() {
    return Ok(());
  }
  Err(format!(
    "couldn't compile {} with {} ({}):\n{}",
    library.name,
    compiler.name,
    output.status,
    String::from_utf8_lossy(&output.stderr)
  ))
}

/// What a compiled library depends on: its source, its options, and the C compiler.
fn key(library: &Library, compiler: &CCompiler) -> u64 {
  let mut hasher = DefaultHasher::new();
  library.files.hash(&mut hasher);
  library.includes.hash(&mut hasher);
  library.flags.hash(&mut hasher);
  compiler_key(compiler, &mut hasher);
  hasher.finish()
}

/// What of `compiler` what it compiles depends on: which it is, its version and target, and
/// the platform.
fn compiler_key(compiler: &CCompiler, hasher: &mut impl Hasher) {
  compiler.name.hash(hasher);
  compiler.version.hash(hasher);
  (std::env::consts::OS, std::env::consts::ARCH).hash(hasher);
}

/// Where the libraries compiled once are kept: with nowhere of the user's, beside the
/// program.
fn libraries_dir(obj_path: &Path) -> PathBuf {
  crate::cache::cache_dir().unwrap_or_else(|| obj_path.with_extension("cache"))
}

#[cfg(test)]
mod tests {
  use super::*;

  fn compiler() -> &'static CCompiler {
    c_compiler().expect("a C compiler")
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

  #[test]
  fn a_runtime_is_compiled_once_for_its_options() {
    let cache = tempfile::tempdir().unwrap();
    let runtimes = [
      Runtime {
        name: "one",
        text: "int one(void) { return 1; }",
      },
      Runtime {
        name: "two",
        text: "#ifdef TWO\nint two(void) { return TWO; }\n#endif",
      },
    ];
    let flags = |f: &[&str]| f.iter().map(|f| f.to_string()).collect::<Vec<_>>();
    let first = runtime_objects(&runtimes, &flags(&["-O2"]), compiler(), cache.path()).unwrap();
    assert!(first.iter().all(|o| o.is_file()));
    let made = |o: &PathBuf| std::fs::metadata(o).unwrap().modified().unwrap();
    let again = runtime_objects(&runtimes, &flags(&["-O2"]), compiler(), cache.path()).unwrap();
    assert_eq!(first, again);
    assert_eq!(made(&first[0]), made(&again[0]));
    assert_eq!(entries(&cache.path().join("runtime")).len(), 2);
    // Other options are other objects.
    let other = flags(&["-O2", "-DTWO=2"]);
    let defined = runtime_objects(&runtimes, &other, compiler(), cache.path()).unwrap();
    assert_ne!(first, defined);
    assert_eq!(entries(&cache.path().join("runtime")).len(), 4);
  }

  #[test]
  fn a_runtime_that_cant_be_compiled_says_so_and_leaves_nothing() {
    let cache = tempfile::tempdir().unwrap();
    let broken = [Runtime {
      name: "broken",
      text: "int broken(void) { return",
    }];
    let flags = ["-O2".to_string()];
    let Err(e) = runtime_objects(&broken, &flags, compiler(), cache.path()) else {
      panic!("it compiled");
    };
    assert!(
      e.starts_with("couldn't compile the broken runtime with"),
      "{e}"
    );
    assert_eq!(entries(&cache.path().join("runtime")), Vec::<String>::new());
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
    let mut command = Command::new(compiler().name);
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
