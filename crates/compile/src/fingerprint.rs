//! Reusing a whole build: when nothing a build read has changed (the files the loader
//! read, the `ds` that built it, and how it was asked to build), its output is still what
//! building again would write, and the build can be skipped.
//!
//! Each build of an output leaves a stamp in the cache, named for where the output is:
//! what it was built with (a key, as the compiled C libraries of `link.rs` have), each file
//! it read with a hash of what was in it, each file it wrote with its size and time, and the
//! warnings it gave, to give them again. A file's modules are found from what's in it, so
//! hashing the files read covers the modules a changed `use` would read instead.

use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::path::{Path, PathBuf};
use std::time::UNIX_EPOCH;

use serde::{Deserialize, Serialize};

/// Changed when what a stamp holds, or what goes into a key, does.
const FORMAT: u32 = 3;

/// What a build depends on besides the files it reads: `how`, it was asked to build, and
/// the `ds` building it. `None` when that `ds` can't be told from another (its executable
/// can't be found), so nothing is reused.
pub(crate) fn key(how: &impl Hash) -> Option<u64> {
  // The version alone doesn't change from one build of `ds` to the next: its executable
  // does.
  let exe = std::env::current_exe().ok()?;
  let meta = std::fs::metadata(&exe).ok()?;
  let mut hasher = DefaultHasher::new();
  FORMAT.hash(&mut hasher);
  env!("CARGO_PKG_VERSION").hash(&mut hasher);
  exe.hash(&mut hasher);
  meta.len().hash(&mut hasher);
  nanos(&meta).hash(&mut hasher);
  (std::env::consts::OS, std::env::consts::ARCH).hash(&mut hasher);
  how.hash(&mut hasher);
  Some(hasher.finish())
}

fn hash_text(text: &[u8]) -> u64 {
  let mut hasher = DefaultHasher::new();
  text.hash(&mut hasher);
  hasher.finish()
}

fn nanos(meta: &std::fs::Metadata) -> u64 {
  meta
    .modified()
    .ok()
    .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
    .map_or(0, |d| d.as_nanos() as u64)
}

fn absolute(path: &Path) -> PathBuf {
  std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf())
}

/// What a build left, as kept in its stamp.
#[derive(Serialize, Deserialize)]
struct Stamp {
  /// Hex: TOML's integers are signed.
  key: String,
  read: Vec<Read>,
  wrote: Vec<Wrote>,
  /// What there is to run, of what it wrote.
  built: PathBuf,
  /// Its warnings, rendered.
  warnings: String,
}

/// A file (or a folder, whose files' names are what's in it) that a build read.
#[derive(Clone, Serialize, Deserialize)]
pub(crate) struct Read {
  path: PathBuf,
  hash: String,
}

impl Read {
  pub(crate) fn new(path: &Path, text: &[u8]) -> Self {
    Self {
      path: absolute(path),
      hash: format!("{:016x}", hash_text(text)),
    }
  }

  /// The folder at `path`, for which files are in it (`public::files`).
  pub(crate) fn folder(path: &Path, files: &[PathBuf]) -> Self {
    Self::new(path, &names(files))
  }

  fn is_same(&self) -> bool {
    let now = match self.path.is_dir() {
      true => crate::public::files(&self.path).map(|files| names(&files)),
      false => std::fs::read(&self.path),
    };
    now.is_ok_and(|text| format!("{:016x}", hash_text(&text)) == self.hash)
  }
}

fn names(files: &[PathBuf]) -> Vec<u8> {
  let mut out = Vec::new();
  for file in files {
    out.extend_from_slice(file.as_os_str().as_encoded_bytes());
    out.push(0);
  }
  out
}

#[derive(Serialize, Deserialize)]
struct Wrote {
  path: PathBuf,
  len: u64,
  modified: u64,
}

impl Wrote {
  fn of(path: &Path) -> Option<Self> {
    let meta = std::fs::metadata(path).ok()?;
    Some(Self {
      path: absolute(path),
      len: meta.len(),
      modified: nanos(&meta),
    })
  }
}

/// The builds of one output, by one key.
pub(crate) struct Fingerprint {
  stamp: PathBuf,
  key: String,
}

/// A build that can be reused: what there is to run, and the warnings to give again.
pub(crate) struct Reused {
  pub built: PathBuf,
  pub warnings: String,
  pub read: Vec<Read>,
  pub wrote: Vec<PathBuf>,
}

impl Fingerprint {
  /// The builds of `output` (the JavaScript, or the LLVM IR), stamped in `cache`.
  pub(crate) fn new(cache: &Path, output: &Path, key: u64) -> Self {
    let output = absolute(output);
    let stem = output.file_name().unwrap_or(output.as_os_str());
    let name = format!(
      "{}-{:016x}.toml",
      stem.to_string_lossy(),
      hash_text(output.as_os_str().as_encoded_bytes())
    );
    Self {
      stamp: cache.join("builds").join(name),
      key: format!("{:016x}", key),
    }
  }

  /// The last build, if it was by this key, nothing it read has changed, and what it wrote
  /// is still there as it was.
  pub(crate) fn reusable(&self) -> Option<Reused> {
    let text = std::fs::read_to_string(&self.stamp).ok()?;
    let stamp: Stamp = toml::from_str(&text).ok()?;
    if stamp.key != self.key {
      return None;
    }
    let same_wrote = |w: &Wrote| {
      Wrote::of(&w.path).is_some_and(|now| now.len == w.len && now.modified == w.modified)
    };
    (stamp.read.iter().all(Read::is_same) && stamp.wrote.iter().all(same_wrote)).then_some(Reused {
      built: stamp.built,
      warnings: stamp.warnings,
      read: stamp.read,
      wrote: stamp.wrote.into_iter().map(|w| w.path).collect(),
    })
  }

  /// Forgets the last build, before one that will write over it: if that one stops half
  /// way, nothing says its output can be reused.
  pub(crate) fn forget(&self) {
    let _ = std::fs::remove_file(&self.stamp);
  }

  /// Stamps a build that read `read`, wrote `wrote`,
  /// built `built` and warned `warnings`. Best-effort: without a stamp, the next build is
  /// only built again.
  pub(crate) fn record(&self, read: &[Read], wrote: &[&Path], built: &Path, warnings: &str) {
    let Some(wrote) = wrote
      .iter()
      .map(|p| Wrote::of(p))
      .collect::<Option<Vec<_>>>()
    else {
      return;
    };
    let stamp = Stamp {
      key: self.key.clone(),
      read: read.to_vec(),
      wrote,
      built: absolute(built),
      warnings: warnings.to_string(),
    };
    let Ok(text) = toml::to_string(&stamp) else {
      return;
    };
    let Some(dir) = self.stamp.parent() else {
      return;
    };
    if std::fs::create_dir_all(dir).is_err() {
      return;
    }
    // Written beside it, then renamed: another build never reads half a stamp.
    let making = self
      .stamp
      .with_extension(format!("making-{}", std::process::id()));
    if std::fs::write(&making, text).is_ok() && std::fs::rename(&making, &self.stamp).is_err() {
      let _ = std::fs::remove_file(&making);
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn a_build_is_reused_until_what_it_read_or_wrote_changes() {
    let dir = tempfile::tempdir().unwrap();
    let cache = dir.path().join("cache");
    let (source, output) = (dir.path().join("main.ds"), dir.path().join("main.js"));
    std::fs::write(&source, "print(1)").unwrap();
    std::fs::write(&output, "console.log(1)").unwrap();
    let builds = Fingerprint::new(&cache, &output, 7);
    assert!(builds.reusable().is_none());
    builds.record(
      &[Read::new(&source, b"print(1)")],
      &[&output],
      &output,
      "a warning",
    );
    let reused = builds.reusable().expect("reused");
    assert_eq!(reused.built, absolute(&output));
    assert_eq!(reused.warnings, "a warning");
    // Another key is another build.
    assert!(Fingerprint::new(&cache, &output, 8).reusable().is_none());
    // So is what it read changed.
    std::fs::write(&source, "print(2)").unwrap();
    assert!(builds.reusable().is_none());
    std::fs::write(&source, "print(1)").unwrap();
    assert!(builds.reusable().is_some());
    // Or what it wrote gone.
    std::fs::remove_file(&output).unwrap();
    assert!(builds.reusable().is_none());
  }

  #[test]
  fn a_forgotten_build_isnt_reused() {
    let dir = tempfile::tempdir().unwrap();
    let output = dir.path().join("main.js");
    std::fs::write(&output, "").unwrap();
    let builds = Fingerprint::new(dir.path(), &output, 1);
    builds.record(&[], &[&output], &output, "");
    assert!(builds.reusable().is_some());
    builds.forget();
    assert!(builds.reusable().is_none());
  }
}
