//! Dependencies: the `[dependencies]` of a project's `duckstruct.toml`, each another project
//! that `use name::{ ... }` reaches, on this machine (`path`) or in a git repository (`git`).
//!
//! Names can be grouped in a scope (`acme.text = { ... }`, used as `use acme::text`), and a
//! repository can hold several packages, each a folder of it that `dir` names.
//!
//! The [`Graph`] says, for each package (the project, and each dependency, transitively),
//! where the packages it names are. A git dependency is checked out once per commit, in the
//! cache; `duckstruct.lock`, beside the project's `duckstruct.toml`, pins each to its commit,
//! so a build is the same until `ds update`. Fetching runs the `git` command, so the user's
//! own credentials and keys reach private repositories. Only the commands that build fetch
//! ([`allow_fetching`]); the others (`ds check`, the language server) use what's there.
//!
//! A dependency can ask for a version rather than a tag: `version = "1.2"` is the lowest of
//! the repository's version tags (`v1.2.0`, or `1.2.0`) from 1.2.0 up within major version 1,
//! when it's first fetched, and `ds update` moves it to the highest. Two packages asking for one
//! repository must agree on its commit, but for versions and version tags of one major
//! version: then the highest of those asked for is taken, as Go's minimal version selection
//! does.

use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};
use std::path::{Component, Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::manifest::{self, Manifest};

/// The file beside `duckstruct.toml` that pins git dependencies.
pub const LOCK_FILENAME: &str = "duckstruct.lock";

static FETCHING: AtomicBool = AtomicBool::new(false);
static OFFLINE: AtomicBool = AtomicBool::new(false);
static LOCKED: AtomicBool = AtomicBool::new(false);

/// Lets building fetch what's missing: git dependencies not checked out yet, or not in the
/// lockfile, which is then written. Without it, they're an error that says to `ds fetch`.
pub fn allow_fetching() {
  FETCHING.store(true, Ordering::Relaxed);
}

/// `--offline`: nothing is fetched, even by a build; what isn't here is an error.
pub fn set_offline() {
  OFFLINE.store(true, Ordering::Relaxed);
}

/// `--locked`: `duckstruct.lock` must already say what's used. A build that would change it
/// fails instead, as a CI build should when the lockfile wasn't updated with the manifest.
pub fn set_locked() {
  LOCKED.store(true, Ordering::Relaxed);
}

/// Which commit of a git repository a dependency wants.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Reference {
  /// The repository's default branch, as it is when first fetched.
  Default,
  Tag(String),
  Branch(String),
  /// A commit: all of its hash, or the start of it.
  Rev(String),
  /// A version tag from this one up, within its major version (`1.2`: from 1.2.0, below 2).
  Version(String),
}

impl std::fmt::Display for Reference {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Reference::Default => f.write_str("its default branch"),
      Reference::Tag(t) => write!(f, "tag `{t}`"),
      Reference::Branch(b) => write!(f, "branch `{b}`"),
      Reference::Rev(r) => write!(f, "commit `{r}`"),
      Reference::Version(v) => write!(f, "version `{v}`"),
    }
  }
}

/// Where a dependency is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Source {
  /// A folder on this machine, as written (relative to the package that names it).
  Path(PathBuf),
  Git {
    url: String,
    reference: Reference,
    /// The package's folder in the repository (`dir`); empty for the repository's top.
    dir: PathBuf,
  },
}

/// One entry of `[dependencies]`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Dependency {
  /// What the package's `use` calls it: `text`, or `acme::text` for one in a scope.
  pub name: String,
  pub source: Source,
  /// Whether it's what the project builds to that the package uses (`artifact = "js"`).
  pub artifact: bool,
}

#[derive(Debug, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct Spec {
  path: Option<String>,
  git: Option<String>,
  tag: Option<String>,
  branch: Option<String>,
  rev: Option<String>,
  version: Option<String>,
  dir: Option<String>,
  artifact: Option<String>,
}

/// Whether `name` can name a dependency: what a `use` path's first part can be, and not the
/// standard library's or `root`.
fn check_name(name: &str) -> Result<(), String> {
  let mut chars = name.chars();
  let starts = chars
    .next()
    .is_some_and(|c| c.is_ascii_lowercase() || c == '_');
  if !starts || !chars.all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_') {
    return Err(format!(
      "`{name}` can't name a dependency: use lowercase letters, digits and `_`, starting with a letter"
    ));
  }
  if name == "root" || duckstruct_std::is_stdlib_module(name) {
    return Err(format!(
      "`{name}` can't name a dependency: it's the standard library's `{name}`"
    ));
  }
  Ok(())
}

/// Whether `value`, under a name in `[dependencies]`, is a scope (a table of dependencies,
/// each a table) rather than one dependency (whose values are strings).
pub fn is_scope(value: &toml::Value) -> bool {
  value
    .as_table()
    .is_some_and(|t| t.values().any(toml::Value::is_table))
}

/// Whether `name` can name a package in a scope. It can be the standard library's (`acme::http`),
/// as the scope tells them apart.
fn check_scoped_name(name: &str) -> Result<(), String> {
  if name == "root" {
    return Err("`root` can't name a dependency".to_string());
  }
  if duckstruct_std::is_stdlib_module(name) {
    return Ok(());
  }
  check_name(name)
}

/// The `[dependencies]` of `manifest`, in the order of their names.
pub fn dependencies(manifest: &Manifest) -> Result<Vec<Dependency>, String> {
  let Some(section) = &manifest.dependencies else {
    return Ok(Vec::new());
  };
  let table = section
    .as_table()
    .ok_or("Invalid [dependencies] section: it should be a table")?;
  let section = |e: String| format!("Invalid [dependencies] section: {e}");
  let mut out = Vec::new();
  for (name, value) in table {
    check_name(name).map_err(section)?;
    if !is_scope(value) {
      out.push(dependency(name.clone(), value)?);
      continue;
    }
    for (package, value) in value.as_table().into_iter().flatten() {
      check_scoped_name(package).map_err(section)?;
      if !value.is_table() || is_scope(value) {
        return Err(section(format!(
          "`{name}` is a scope, as it has tables in it, so `{name}.{package}` must be a dependency: a table with `path` or `git`"
        )));
      }
      out.push(dependency(format!("{name}::{package}"), value)?);
    }
  }
  Ok(out)
}

/// The dependency `name`, which `[dependencies]` says is at `value`.
fn dependency(name: String, value: &toml::Value) -> Result<Dependency, String> {
  let invalid = |why: &str| format!("Invalid dependency `{name}`: {why}");
  let spec: Spec = value.clone().try_into().map_err(|e: toml::de::Error| {
    invalid(&format!(
      "{} (give `path = \"...\"`, or `git = \"...\"` with `tag`, `branch` or `rev`)",
      e.message()
    ))
  })?;
  let artifact = match spec.artifact.as_deref() {
    None => false,
    Some("js") => true,
    Some(other) => {
      return Err(invalid(&format!(
        "`artifact` is \"js\", for what a project for JavaScript builds to, not {other:?}"
      )))
    }
  };
  let dir = match &spec.dir {
    None => PathBuf::new(),
    Some(dir) => inside_repository(dir).ok_or_else(|| {
      invalid(&format!(
        "`dir = \"{dir}\"` isn't a folder inside the repository: write one such as \"text\" or \"packages/text\""
      ))
    })?,
  };
  let source = match (spec.path, spec.git) {
    (Some(path), None) => {
      if spec.dir.is_some() {
        return Err(invalid(
          "`dir` is for a `git` dependency: put the folder in `path`",
        ));
      }
      if spec.tag.is_some() || spec.branch.is_some() || spec.rev.is_some() || spec.version.is_some()
      {
        return Err(invalid(
          "`version`, `tag`, `branch` and `rev` are for a `git` dependency",
        ));
      }
      Source::Path(PathBuf::from(path))
    }
    (None, Some(url)) => {
      let reference = match (spec.version, spec.tag, spec.branch, spec.rev) {
        (None, None, None, None) => Reference::Default,
        (Some(v), None, None, None) => {
          if minimum(&v).is_none() {
            return Err(invalid(&format!(
              "`version = \"{v}\"` isn't a version: write one such as \"1\", \"1.2\" or \"1.2.3\""
            )));
          }
          Reference::Version(v)
        }
        (None, Some(t), None, None) => Reference::Tag(t),
        (None, None, Some(b), None) => Reference::Branch(b),
        (None, None, None, Some(r)) => Reference::Rev(r),
        _ => return Err(invalid("give one of `version`, `tag`, `branch` and `rev`")),
      };
      Source::Git {
        url,
        reference,
        dir,
      }
    }
    (Some(_), Some(_)) => return Err(invalid("give `path` or `git`, not both")),
    (None, None) => return Err(invalid("give `path = \"...\"` or `git = \"...\"`")),
  };
  Ok(Dependency {
    name,
    source,
    artifact,
  })
}

/// `dir` as a path below a repository's top, if that's what it is.
fn inside_repository(dir: &str) -> Option<PathBuf> {
  let mut path = PathBuf::new();
  for part in Path::new(dir).components() {
    match part {
      Component::Normal(part) => path.push(part),
      Component::CurDir => {}
      _ => return None,
    }
  }
  (!path.as_os_str().is_empty()).then_some(path)
}

/// A git dependency pinned to a commit: an entry of `duckstruct.lock`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, serde::Serialize, serde::Deserialize)]
struct Locked {
  git: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  tag: Option<String>,
  #[serde(skip_serializing_if = "Option::is_none")]
  branch: Option<String>,
  #[serde(skip_serializing_if = "Option::is_none")]
  rev: Option<String>,
  commit: String,
}

impl Locked {
  fn reference(&self) -> Reference {
    match (&self.tag, &self.branch, &self.rev) {
      (Some(t), _, _) => Reference::Tag(t.clone()),
      (_, Some(b), _) => Reference::Branch(b.clone()),
      (_, _, Some(r)) => Reference::Rev(r.clone()),
      _ => Reference::Default,
    }
  }

  fn new(url: &str, reference: &Reference, commit: &str) -> Self {
    let (mut tag, mut branch, mut rev) = (None, None, None);
    match reference {
      Reference::Default => {}
      Reference::Tag(t) => tag = Some(t.clone()),
      Reference::Branch(b) => branch = Some(b.clone()),
      Reference::Rev(r) => rev = Some(r.clone()),
      // A version is locked as the tag it came to.
      Reference::Version(_) => unreachable!("a version is resolved to a tag"),
    }
    Locked {
      git: url.to_string(),
      tag,
      branch,
      rev,
      commit: commit.to_string(),
    }
  }
}

#[derive(Debug, Default, serde::Serialize, serde::Deserialize)]
struct LockFile {
  version: u32,
  #[serde(default, rename = "package")]
  packages: Vec<Locked>,
}

const LOCK_HEADER: &str = "# Written by `ds`: the commit of each git dependency, so that every build uses the\n# same ones. Keep it with the project. `ds update` moves them on.\n\n";

fn read_lock(root: &Path) -> Result<Vec<Locked>, String> {
  let path = root.join(LOCK_FILENAME);
  let Ok(text) = std::fs::read_to_string(&path) else {
    return Ok(Vec::new());
  };
  let lock: LockFile =
    toml::from_str(&text).map_err(|e| format!("Invalid {}: {}", path.display(), e.message()))?;
  Ok(lock.packages)
}

fn write_lock(root: &Path, mut packages: Vec<Locked>) -> Result<(), String> {
  let path = root.join(LOCK_FILENAME);
  packages.sort();
  packages.dedup();
  if packages.is_empty() {
    if path.exists() {
      std::fs::remove_file(&path)
        .map_err(|e| format!("Failed to remove {}: {}", path.display(), e))?;
    }
    return Ok(());
  }
  let lock = LockFile {
    version: 1,
    packages,
  };
  let text = format!(
    "{LOCK_HEADER}{}",
    toml::to_string(&lock).map_err(|e| e.to_string())?
  );
  if std::fs::read_to_string(&path).ok().as_deref() == Some(text.as_str()) {
    return Ok(());
  }
  std::fs::write(&path, text).map_err(|e| format!("Failed to write {}: {}", path.display(), e))
}

/// Which locked commits to set aside, to ask the repository again: `ds update`.
#[derive(Debug, Clone, Default)]
pub enum Unlock {
  #[default]
  None,
  All,
  /// Those of the dependencies of these names, wherever they're named.
  Names(Vec<String>),
}

/// A package: the project, or a dependency's.
#[derive(Debug, Clone)]
struct Package {
  /// Its entry file, from its `duckstruct.toml`.
  entry: PathBuf,
  /// Where the packages it names are, by name.
  dependencies: HashMap<String, PathBuf>,
  /// The names of those whose own name is what they build to.
  artifacts: HashSet<String>,
}

/// Every package a project reaches, by the folder its `duckstruct.toml` is in.
#[derive(Debug, Clone, Default)]
pub struct Graph {
  packages: HashMap<PathBuf, Package>,
  /// The folder with the lockfile: the project's, or that of the top of its workspace.
  top: PathBuf,
  /// How many of the packages are the projects it was asked for.
  projects: usize,
}

impl Graph {
  /// The package the file at `file` is part of: the deepest whose folder holds it.
  pub fn package_of(&self, file: &Path) -> Option<&Path> {
    let file = absolute(file);
    self
      .packages
      .keys()
      .filter(|root| file.starts_with(root))
      .max_by_key(|root| root.components().count())
      .map(PathBuf::as_path)
  }

  /// How many packages the project depends on, directly or not (or its workspace's projects do,
  /// from [`fetch`]).
  pub fn dependency_count(&self) -> usize {
    self.packages.len().saturating_sub(self.projects)
  }

  /// The files that say which packages there are: each one's `duckstruct.toml`, that of the top
  /// of the workspace, and the lockfile if there is one.
  pub fn files(&self) -> Vec<PathBuf> {
    let roots = self.packages.keys().chain([&self.top]);
    let mut files: Vec<PathBuf> = roots
      .map(|p| p.join(manifest::MANIFEST_FILENAME))
      .chain(Some(self.top.join(LOCK_FILENAME)).filter(|lock| lock.exists()))
      .collect();
    files.sort();
    files.dedup();
    files
  }

  /// The folder of the package that `package` calls `name`, if it names one.
  pub fn dependency(&self, package: &Path, name: &str) -> Option<&Path> {
    self
      .packages
      .get(package)?
      .dependencies
      .get(name)
      .map(PathBuf::as_path)
  }

  /// The names `package` has in the scope `scope`, in full (`acme::text`): none, if `scope`
  /// isn't one of its scopes.
  pub fn scope(&self, package: &Path, scope: &str) -> Vec<&str> {
    let prefix = format!("{scope}::");
    let mut names: Vec<&str> = self
      .packages
      .get(package)
      .into_iter()
      .flat_map(|p| p.dependencies.keys())
      .filter(|name| name.starts_with(&prefix))
      .map(String::as_str)
      .collect();
    names.sort_unstable();
    names
  }

  /// The folder of the project that `package` calls `name`, if that name is what it builds to
  /// (`artifact = "js"`) rather than its entry.
  pub fn artifact(&self, package: &Path, name: &str) -> Option<&Path> {
    let is_one = self.packages.get(package)?.artifacts.contains(name);
    is_one.then(|| self.dependency(package, name)).flatten()
  }

  /// The file of the module `rest` (`a::b`) in the package at `root`, which is its entry when
  /// `rest` is empty: modules are found beside the entry, as `use` finds them beside a file.
  pub fn module_path(&self, root: &Path, rest: &[&str]) -> PathBuf {
    let entry = &self.packages[root].entry;
    if rest.is_empty() {
      return entry.clone();
    }
    let mut path = entry.parent().unwrap_or(root).to_path_buf();
    for (i, part) in rest.iter().enumerate() {
      if i + 1 == rest.len() {
        path.push(format!("{part}.ds"));
      } else {
        path.push(part);
      }
    }
    path
  }
}

/// `path`, made absolute and with links followed, as packages are keyed.
pub(crate) fn absolute(path: &Path) -> PathBuf {
  path
    .canonicalize()
    .or_else(|_| std::path::absolute(path))
    .unwrap_or_else(|_| path.to_path_buf())
}

/// The packages the project at `project_root` reaches. Builds ([`allow_fetching`]) fetch
/// what's missing, and write `duckstruct.lock`.
pub fn graph(project_root: &Path) -> Result<Graph, String> {
  let fetching = FETCHING.load(Ordering::Relaxed) && !OFFLINE.load(Ordering::Relaxed);
  let root = absolute(project_root);
  let top = crate::workspace::root_of(&root)?;
  let Some(top) = top else {
    return resolve(&root, std::slice::from_ref(&root), fetching, &Unlock::None);
  };
  // The lockfile is all of the workspace's, so writing it takes all of its projects. When it has what
  // this one needs already, and that's here, the others aren't looked at: a build of one doesn't
  // fail for a mistake in another.
  let locked = LOCKED.load(Ordering::Relaxed);
  let alone = || {
    let lock = read_lock(&top)?;
    let (graph, used) = settle(
      &top,
      std::slice::from_ref(&root),
      false,
      &Unlock::None,
      &lock,
    )?;
    Ok::<_, String>((graph, used.iter().all(|u| lock.contains(u))))
  };
  if !locked {
    match alone() {
      Ok((graph, all_locked)) if all_locked || !fetching => return Ok(graph),
      Err(e) if !fetching => return Err(e),
      _ => {}
    }
  }
  let projects = crate::workspace::projects(&top)?;
  resolve(&top, &projects, fetching, &Unlock::None)?;
  alone().map(|(graph, _)| graph)
}

/// The packages the project's whole workspace reaches (or the project, when it's in none), fetching
/// what's missing: `ds fetch`, and `ds update` with what to `unlock`.
pub fn fetch(project_root: &Path, unlock: &Unlock) -> Result<Graph, String> {
  if OFFLINE.load(Ordering::Relaxed) {
    return Err("Fetching can't be --offline".to_string());
  }
  if LOCKED.load(Ordering::Relaxed) && !matches!(unlock, Unlock::None) {
    return Err("`ds update` changes duckstruct.lock, so it can't be --locked".to_string());
  }
  let root = absolute(project_root);
  let top = crate::workspace::root_of(&root)?.unwrap_or(root);
  resolve(&top, &crate::workspace::projects(&top)?, true, unlock)
}

/// A version tag's numbers: `v1.2.3` or `1.2.3`.
fn version(tag: &str) -> Option<(u64, u64, u64)> {
  let mut parts = tag.strip_prefix('v').unwrap_or(tag).split('.');
  let mut next = || parts.next()?.parse::<u64>().ok();
  let v = (next()?, next()?, next()?);
  parts.next().is_none().then_some(v)
}

/// The lowest version a `version = "..."` takes: `1` is 1.0.0, `1.2` is 1.2.0.
fn minimum(req: &str) -> Option<(u64, u64, u64)> {
  let parts: Vec<&str> = req.strip_prefix('v').unwrap_or(req).split('.').collect();
  if parts.is_empty() || parts.len() > 3 {
    return None;
  }
  let mut numbers = [0u64; 3];
  for (i, part) in parts.iter().enumerate() {
    numbers[i] = part.parse().ok()?;
  }
  Some((numbers[0], numbers[1], numbers[2]))
}

/// What a dependency on a git repository resolved to.
#[derive(Debug, Clone)]
struct Chosen {
  reference: Reference,
  commit: String,
  /// The package that first asked for it, and what it asked for, for a conflict's message.
  by: String,
  name: String,
  asked: Reference,
}

/// The packages `projects` reach, by the lockfile in `top`, which is written if this may fetch.
fn resolve(
  top: &Path,
  projects: &[PathBuf],
  fetching: bool,
  unlock: &Unlock,
) -> Result<Graph, String> {
  let locked = read_lock(top)?;
  let (graph, used) = settle(top, projects, fetching, unlock, &locked)?;
  if LOCKED.load(Ordering::Relaxed) && !same_packages(&locked, &used) {
    return Err(format!(
      "{LOCK_FILENAME} isn't up to date with the dependencies (--locked): run `ds fetch`, and keep the {LOCK_FILENAME} it writes"
    ));
  }
  if fetching {
    write_lock(top, used)?;
  }
  Ok(graph)
}

/// The packages `projects` reach, given what's `locked`, and what to lock.
fn settle(
  top: &Path,
  projects: &[PathBuf],
  fetching: bool,
  unlock: &Unlock,
  locked: &[Locked],
) -> Result<(Graph, Vec<Locked>), String> {
  // A version tag asked for by one package can be raised by another's: then it all starts
  // again with the higher one. Each round raises one, so this ends.
  let mut raised: HashMap<String, Reference> = HashMap::new();
  // A repository's packages share its commit, so naming one to `ds update` moves them all.
  // Which repositories that is comes out as the packages are reached.
  let mut moving = HashSet::new();
  loop {
    match walk(top, projects, fetching, unlock, locked, &raised, &moving)? {
      Walked::Done(graph, used) => return Ok((graph, used)),
      Walked::Raise(url, reference) => {
        // (Each repository can only be raised so often.)
        if raised.insert(url, reference.clone()) == Some(reference) {
          return Err("Dependencies' versions didn't settle".to_string());
        }
      }
      Walked::Move(url) => {
        moving.insert(url);
      }
    }
  }
}

/// Whether two lockfiles' packages are the same, in whatever order.
fn same_packages(a: &[Locked], b: &[Locked]) -> bool {
  let sorted = |l: &[Locked]| {
    let mut l = l.to_vec();
    l.sort();
    l.dedup();
    l
  };
  sorted(a) == sorted(b)
}

enum Walked {
  Done(Graph, Vec<Locked>),
  /// Start again, with this repository at this version tag.
  Raise(String, Reference),
  /// Start again, asking this repository again.
  Move(String),
}

fn walk(
  top: &Path,
  projects: &[PathBuf],
  fetching: bool,
  unlock: &Unlock,
  locked: &[Locked],
  raised: &HashMap<String, Reference>,
  moving: &HashSet<String>,
) -> Result<Walked, String> {
  let mut graph = Graph {
    top: top.to_path_buf(),
    projects: projects.len(),
    ..Graph::default()
  };
  let mut chosen: BTreeMap<String, Chosen> = BTreeMap::new();
  let mut queue: VecDeque<(PathBuf, String)> = projects
    .iter()
    .map(|project| {
      let label = match project.strip_prefix(top) {
        Ok(inside) if !inside.as_os_str().is_empty() => format!("`{}`", inside.display()),
        _ => "the project".to_string(),
      };
      (project.clone(), label)
    })
    .collect();
  let mut seen = HashSet::new();
  while let Some((package_root, label)) = queue.pop_front() {
    if !seen.insert(package_root.clone()) {
      continue;
    }
    let manifest = manifest::load_manifest(&package_root).map_err(|e| format!("{label}: {e}"))?;
    if manifest.lists_only() && !projects.contains(&package_root) {
      return Err(format!(
        "{label}: {} only lists projects: depend on one of them, with `dir` for a `git` dependency, or its folder in `path`",
        package_root.join(manifest::MANIFEST_FILENAME).display()
      ));
    }
    let deps = dependencies(&manifest).map_err(|e| format!("{label}: {e}"))?;
    let mut named = HashMap::new();
    let mut artifacts = HashSet::new();
    for dep in deps {
      let dep_root = match &dep.source {
        Source::Path(path) => {
          let at = package_root.join(path);
          let found = at.canonicalize().map_err(|_| {
            format!(
              "{label}: dependency `{}` is at {}, which doesn't exist",
              dep.name,
              at.display()
            )
          })?;
          if !found.join(manifest::MANIFEST_FILENAME).is_file() {
            return Err(format!(
              "{label}: dependency `{}` at {} has no {}",
              dep.name,
              found.display(),
              manifest::MANIFEST_FILENAME
            ));
          }
          found
        }
        Source::Git {
          url,
          reference,
          dir: folder,
        } => {
          if let Unlock::Names(names) = unlock {
            // A name, or a scope's, for all of its packages.
            let named = names.iter().any(|n| {
              dep.name == *n
                || dep
                  .name
                  .strip_prefix(n.as_str())
                  .is_some_and(|rest| rest.starts_with("::"))
            });
            if named && !moving.contains(url) {
              return Ok(Walked::Move(url.clone()));
            }
          }
          let asked = reference;
          // (What another package raised it to, for one asking for less of that major version.)
          let mut reference = match (version_of(reference), raised.get(url)) {
            (Some(want), Some(higher))
              if version_of(higher).is_some_and(|have| have.0 == want.0 && have >= want) =>
            {
              higher
            }
            _ => reference,
          }
          .clone();
          let commit = match chosen.get(url) {
            Some(c) if c.reference == reference => c.commit.clone(),
            Some(c) => match (version_of(&c.reference), version_of(&reference)) {
              // What's chosen is as high as this asks for, or higher.
              (Some(have), Some(want)) if have.0 == want.0 && have >= want => {
                reference = c.reference.clone();
                c.commit.clone()
              }
              (Some(have), Some(want)) if have.0 == want.0 => {
                return Ok(Walked::Raise(url.clone(), reference.clone()));
              }
              _ => {
                let who = match c.by == label {
                  true => format!("`{}` and `{}`, of {label},", c.name, dep.name),
                  false => format!("{} and {label}", c.by),
                };
                return Err(format!(
                  "{who} both depend on {url}, but on different commits: {} for one, {} for the other. They must ask for the same one, or for versions of one major version",
                  c.asked, asked
                ));
              }
            },
            None => {
              let unlocked = match unlock {
                Unlock::None => false,
                Unlock::All => true,
                Unlock::Names(_) => moving.contains(url),
              };
              // What's locked for this reference; or for a version tag, a higher one of
              // the same major version, which another package raised it to.
              let pinned = locked.iter().find(|l| {
                !unlocked
                  && &l.git == url
                  && (l.reference() == reference
                    || matches!(
                      (version_of(&l.reference()), version_of(&reference)),
                      (Some(have), Some(want)) if have.0 == want.0 && have >= want
                    ))
              });
              match pinned {
                Some(l) => {
                  reference = l.reference();
                  l.commit.clone()
                }
                None if is_commit(&reference) && !(fetching && starts_sha256(url, &reference)?) => {
                  match &reference {
                  Reference::Rev(r) => r.to_lowercase(),
                    _ => unreachable!(),
                  }
                }
                None if fetching => {
                  let (resolved, commit) = git_resolve(url, &reference, unlocked)
                    .map_err(|e| format!("{label}: dependency `{}`: {e}", dep.name))?;
                  reference = resolved;
                  commit
                }
                None => {
                  return Err(format!(
                    "{label}: dependency `{}` ({url}, {reference}) isn't in {LOCK_FILENAME}: run `ds fetch`",
                    dep.name
                  ))
                }
              }
            }
          };
          chosen.entry(url.clone()).or_insert_with(|| Chosen {
            reference,
            commit: commit.clone(),
            by: label.clone(),
            name: dep.name.clone(),
            asked: asked.clone(),
          });
          let checkout = checkout_dir(url, &commit)?;
          if !checkout.is_dir() {
            if !fetching {
              return Err(format!(
                "{label}: dependency `{}` ({url}) isn't fetched: run `ds fetch`",
                dep.name
              ));
            }
            git_checkout(url, &commit, &checkout)
              .map_err(|e| format!("{label}: dependency `{}`: {e}", dep.name))?;
          }
          let package = checkout.join(folder);
          let where_ = match folder.as_os_str().is_empty() {
            true => "at the top of its repository".to_string(),
            false => format!("in `{}` of its repository", folder.display()),
          };
          // (A link in the repository can't lead out of it.)
          if !package.join(manifest::MANIFEST_FILENAME).is_file()
            || !absolute(&package).starts_with(absolute(&checkout))
          {
            return Err(format!(
              "{label}: dependency `{}` ({url}) has no {} {where_}",
              dep.name,
              manifest::MANIFEST_FILENAME
            ));
          }
          absolute(&package)
        }
      };
      if dep.artifact {
        let built = manifest::load_manifest(&dep_root)
          .map_err(|e| format!("dependency `{}`: {e}", dep.name))?;
        let is_page = !built.lists_only()
          && built.backend() == manifest::Backend::Js
          && built.kind().is_ok_and(|k| k == manifest::Kind::Program);
        if !is_page {
          return Err(format!(
            "{label}: dependency `{}` has `artifact = \"js\"`, but {} isn't a program for JavaScript",
            dep.name,
            dep_root.join(manifest::MANIFEST_FILENAME).display()
          ));
        }
        artifacts.insert(dep.name.clone());
      }
      queue.push_back((dep_root.clone(), format!("dependency `{}`", dep.name)));
      named.insert(dep.name, dep_root);
    }
    let entry = package_root.join(&manifest.entrypoint);
    graph.packages.insert(
      package_root,
      Package {
        entry,
        dependencies: named,
        artifacts,
      },
    );
  }
  let used = chosen
    .into_iter()
    .map(|(url, c)| Locked::new(&url, &c.reference, &c.commit))
    .collect();
  Ok(Walked::Done(graph, used))
}

/// The lowest version `reference` takes, if it's a version or a version tag.
fn version_of(reference: &Reference) -> Option<(u64, u64, u64)> {
  match reference {
    Reference::Tag(t) => version(t),
    Reference::Version(v) => minimum(v),
    _ => None,
  }
}

/// Whether `reference` is a whole commit hash, which needs no asking.
fn is_commit(reference: &Reference) -> bool {
  matches!(reference, Reference::Rev(r) if matches!(r.len(), SHA1_DIGITS | SHA256_DIGITS) && r.chars().all(|c| c.is_ascii_hexdigit()))
}

/// How many hex digits a commit's whole hash has, in a repository of each object format.
const SHA1_DIGITS: usize = 40;
const SHA256_DIGITS: usize = 64;

/// Whether `reference`, which [`is_commit`], is only the start of a hash: as long as a whole
/// SHA-1 one, in a SHA-256 repository. Only the repository can tell, so it's asked, unless
/// the commit is checked out already.
fn starts_sha256(url: &str, reference: &Reference) -> Result<bool, String> {
  let Reference::Rev(r) = reference else {
    return Ok(false);
  };
  if r.len() != SHA1_DIGITS || checkout_dir(url, &r.to_lowercase())?.is_dir() {
    return Ok(false);
  }
  // A repository that can't be listed fails when it's fetched, which says why.
  let listed = git(&["ls-remote", url], None).unwrap_or_default();
  Ok(
    listed
      .split_once('\t')
      .is_some_and(|(hash, _)| hash.len() == SHA256_DIGITS),
  )
}

/// Where the repository at `url` is checked out at `commit`.
fn checkout_dir(url: &str, commit: &str) -> Result<PathBuf, String> {
  let cache = crate::cache::cache_dir()
    .ok_or("Set HOME, or DUCKSTRUCT_CACHE to a directory to keep dependencies in")?;
  let tail: String = url
    .trim_end_matches('/')
    .trim_end_matches(".git")
    .rsplit(['/', ':', '\\'])
    .next()
    .unwrap_or("repo")
    .chars()
    .map(|c| {
      if c.is_ascii_alphanumeric() || c == '-' || c == '_' {
        c
      } else {
        '_'
      }
    })
    .collect();
  Ok(
    cache
      .join("git")
      .join(format!("{tail}-{:016x}", fnv(url)))
      .join(commit),
  )
}

/// A hash of `text` that's the same in every build of `ds` (the cache outlives them).
fn fnv(text: &str) -> u64 {
  text.bytes().fold(0xcbf29ce484222325, |h, b| {
    (h ^ b as u64).wrapping_mul(0x100000001b3)
  })
}

/// Runs `git` with `args` (in `dir`), giving its stdout, or why it failed.
fn git(args: &[&str], dir: Option<&Path>) -> Result<String, String> {
  let mut cmd = Command::new("git");
  cmd.args(args).env("GIT_TERMINAL_PROMPT", "0");
  if let Some(dir) = dir {
    cmd.current_dir(dir);
  }
  let out = cmd.output().map_err(|e| match e.kind() {
    std::io::ErrorKind::NotFound => {
      "it's fetched with git, which isn't installed (or isn't on PATH)".to_string()
    }
    _ => format!("couldn't run git: {e}"),
  })?;
  if !out.status.success() {
    let said = String::from_utf8_lossy(&out.stderr);
    return Err(format!("`git {}` failed: {}", args.join(" "), said.trim()));
  }
  Ok(String::from_utf8_lossy(&out.stdout).into_owned())
}

/// The commit `reference` names in the repository at `url`, and the reference to lock it
/// as: for a version, the tag it came to, which is the lowest from its minimum within its
/// major version, or with `newest` the highest.
fn git_resolve(
  url: &str,
  reference: &Reference,
  newest: bool,
) -> Result<(Reference, String), String> {
  let refs: Vec<String> = match reference {
    Reference::Default => vec!["HEAD".to_string()],
    Reference::Tag(t) => vec![format!("refs/tags/{t}"), format!("refs/tags/{t}^{{}}")],
    Reference::Branch(b) => vec![format!("refs/heads/{b}")],
    Reference::Rev(r) => return Ok((reference.clone(), git_find_commit(url, r)?)),
    Reference::Version(v) => {
      let min = minimum(v).ok_or_else(|| format!("`{v}` isn't a version"))?;
      let tags = git_tags(url)?;
      let fits = tags
        .iter()
        .filter_map(|(name, commit)| Some((version(name)?, name, commit)))
        .filter(|(have, _, _)| have.0 == min.0 && *have >= min);
      let found = if newest {
        fits.max_by_key(|(have, _, _)| *have)
      } else {
        fits.min_by_key(|(have, _, _)| *have)
      };
      return found
        .map(|(_, name, commit)| (Reference::Tag(name.clone()), commit.clone()))
        .ok_or_else(|| {
          format!(
            "{url} has no version tag from {}.{}.{} below {}.0.0",
            min.0,
            min.1,
            min.2,
            min.0 + 1
          )
        });
    }
  };
  let mut args = vec!["ls-remote", url];
  args.extend(refs.iter().map(String::as_str));
  let listed = git(&args, None)?;
  let lines: Vec<(&str, &str)> = listed.lines().filter_map(|l| l.split_once('\t')).collect();
  // An annotated tag's own object comes with the commit it's on, as `^{}`.
  lines
    .iter()
    .find(|(_, name)| name.ends_with("^{}"))
    .or(lines.first())
    .map(|(commit, _)| (reference.clone(), commit.to_string()))
    .ok_or_else(|| format!("{url} has no {reference}"))
}

/// The repository's tags, each with the commit it's on.
fn git_tags(url: &str) -> Result<Vec<(String, String)>, String> {
  let listed = git(&["ls-remote", "--tags", url], None)?;
  let mut tags: BTreeMap<String, String> = BTreeMap::new();
  for (commit, name) in listed.lines().filter_map(|l| l.split_once('\t')) {
    let Some(name) = name.strip_prefix("refs/tags/") else {
      continue;
    };
    match name.strip_suffix("^{}") {
      // An annotated tag's commit, which takes the place of the tag's own object.
      Some(tag) => {
        tags.insert(tag.to_string(), commit.to_string());
      }
      None => {
        tags
          .entry(name.to_string())
          .or_insert_with(|| commit.to_string());
      }
    }
  }
  Ok(tags.into_iter().collect())
}

/// The whole hash of the commit whose hash starts with `rev`, cloning the repository to
/// look.
fn git_find_commit(url: &str, rev: &str) -> Result<String, String> {
  let tmp = tempdir()?;
  let clone = tmp.join("repo");
  git(
    &["clone", "-q", "--bare", url, &clone.to_string_lossy()],
    None,
  )?;
  let found = git(
    &["rev-parse", "--verify", &format!("{rev}^{{commit}}")],
    Some(&clone),
  )
  .map_err(|_| format!("{url} has no commit `{rev}`"));
  let _ = std::fs::remove_dir_all(&tmp);
  Ok(found?.trim().to_string())
}

/// A new empty folder in the cache, for this process's own use.
fn tempdir() -> Result<PathBuf, String> {
  let cache = crate::cache::cache_dir()
    .ok_or("Set HOME, or DUCKSTRUCT_CACHE to a directory to keep dependencies in")?;
  let dir = cache.join("git").join(format!(
    "tmp-{}-{}",
    std::process::id(),
    std::time::SystemTime::now()
      .duration_since(std::time::UNIX_EPOCH)
      .map_or(0, |d| d.as_nanos())
  ));
  std::fs::create_dir_all(&dir).map_err(|e| format!("Failed to make {}: {}", dir.display(), e))?;
  Ok(dir)
}

/// Checks the repository at `url` out at `commit` into `dest`: in a folder beside it, then
/// renamed, so that another `ds` at the same time never sees half of one.
fn git_checkout(url: &str, commit: &str, dest: &Path) -> Result<(), String> {
  let tmp = tempdir()?;
  let work = tmp.join("checkout");
  let result = (|| {
    // A repository only fetches from one with the same hashes, so it's made for the commit's,
    // whatever git's own default is (`GIT_DEFAULT_HASH`).
    let format = match commit.len() {
      SHA256_DIGITS => "--object-format=sha256",
      _ => "--object-format=sha1",
    };
    git(&["init", "-q", format, &work.to_string_lossy()], None)?;
    // Just that commit, if the server lets a commit be asked for by its hash; else all.
    if git(&["fetch", "-q", "--depth", "1", url, commit], Some(&work)).is_err() {
      git(
        &[
          "fetch",
          "-q",
          url,
          "+refs/heads/*:refs/remotes/origin/*",
          "+refs/tags/*:refs/tags/*",
        ],
        Some(&work),
      )?;
    }
    git(
      &["-c", "advice.detachedHead=false", "checkout", "-q", commit],
      Some(&work),
    )
    .map_err(|_| format!("{url} has no commit `{commit}`"))?;
    std::fs::remove_dir_all(work.join(".git")).map_err(|e| e.to_string())?;
    std::fs::create_dir_all(dest.parent().unwrap()).map_err(|e| e.to_string())?;
    match std::fs::rename(&work, dest) {
      Ok(()) => Ok(()),
      // Another `ds` got there first: the same commit, so the same files.
      Err(_) if dest.is_dir() => Ok(()),
      Err(e) => Err(format!(
        "Failed to move the checkout to {}: {}",
        dest.display(),
        e
      )),
    }
  })();
  let _ = std::fs::remove_dir_all(&tmp);
  result
}

#[cfg(test)]
mod tests {
  use super::*;

  fn manifest(text: &str) -> Manifest {
    toml::from_str(&format!("entrypoint = \"main.ds\"\n{text}")).unwrap()
  }

  #[test]
  fn dependencies_are_read_from_the_manifest() {
    let m = manifest(
      r#"
[dependencies]
shapes = { path = "../shapes" }
text = { git = "https://example.com/text.git", tag = "v1.2.0" }
edge = { git = "https://example.com/edge.git", branch = "main" }
pinned = { git = "https://example.com/p.git", rev = "abc123" }
latest = { git = "https://example.com/l.git" }
"#,
    );
    let deps = dependencies(&m).unwrap();
    let find = |n: &str| deps.iter().find(|d| d.name == n).unwrap().source.clone();
    assert_eq!(find("shapes"), Source::Path(PathBuf::from("../shapes")));
    assert_eq!(
      find("text"),
      Source::Git {
        url: "https://example.com/text.git".into(),
        reference: Reference::Tag("v1.2.0".into()),
        dir: PathBuf::new(),
      }
    );
    assert!(matches!(
      find("edge"),
      Source::Git {
        reference: Reference::Branch(_),
        ..
      }
    ));
    assert!(matches!(
      find("pinned"),
      Source::Git {
        reference: Reference::Rev(_),
        ..
      }
    ));
    assert!(matches!(
      find("latest"),
      Source::Git {
        reference: Reference::Default,
        ..
      }
    ));
  }

  #[test]
  fn mistaken_dependencies_say_what_to_write() {
    let err = |text: &str| dependencies(&manifest(text)).unwrap_err();
    assert_eq!(
      err("[dependencies]\nhttp = { path = \"x\" }"),
      "Invalid [dependencies] section: `http` can't name a dependency: it's the standard library's `http`"
    );
    assert!(err("[dependencies]\nShapes = { path = \"x\" }").contains("lowercase"));
    assert!(err("[dependencies]\nroot = { path = \"x\" }").contains("`root`"));
    assert_eq!(
      err("[dependencies]\na = { path = \"x\", git = \"y\" }"),
      "Invalid dependency `a`: give `path` or `git`, not both"
    );
    assert_eq!(
      err("[dependencies]\na = { git = \"y\", tag = \"v1\", branch = \"main\" }"),
      "Invalid dependency `a`: give one of `version`, `tag`, `branch` and `rev`"
    );
    assert_eq!(
      err("[dependencies]\na = { path = \"x\", tag = \"v1\" }"),
      "Invalid dependency `a`: `version`, `tag`, `branch` and `rev` are for a `git` dependency"
    );
    assert!(err("[dependencies]\na = { url = \"y\" }").contains("unknown field `url`"));
  }

  #[test]
  fn scopes_and_folders_are_read() {
    let m = manifest(
      r#"
[dependencies]
acme.text = { git = "y", dir = "./packages/text" }
acme.http = { path = "h" }
plain = { path = "p" }
"#,
    );
    let deps = dependencies(&m).unwrap();
    let names: Vec<&str> = deps.iter().map(|d| d.name.as_str()).collect();
    assert_eq!(names, ["acme::http", "acme::text", "plain"]);
    assert_eq!(
      deps[1].source,
      Source::Git {
        url: "y".into(),
        reference: Reference::Default,
        dir: PathBuf::from("packages/text"),
      }
    );
    let err = |text: &str| dependencies(&manifest(text)).unwrap_err();
    assert!(err("[dependencies]\njson.a = { path = \"x\" }").contains("standard library"));
    assert!(err("[dependencies]\nacme.root = { path = \"x\" }").contains("`root`"));
    assert!(err("[dependencies]\na.b.c = { path = \"x\" }").contains("`a.b` must be a dependency"));
    assert!(err("[dependencies]\na = { path = \"x\", dir = \"d\" }").contains("is for a `git`"));
    for dir in ["..", "/x", "."] {
      let said = err(&format!(
        "[dependencies]\na = {{ git = \"y\", dir = \"{dir}\" }}"
      ));
      assert!(said.contains("inside the repository"), "{}", said);
    }
  }

  #[test]
  fn versions_are_read() {
    let m = manifest("[dependencies]\na = { git = \"y\", version = \"1.2\" }");
    assert_eq!(
      dependencies(&m).unwrap()[0].source,
      Source::Git {
        url: "y".into(),
        reference: Reference::Version("1.2".into()),
        dir: PathBuf::new(),
      }
    );
    assert_eq!(minimum("1"), Some((1, 0, 0)));
    assert_eq!(minimum("1.2"), Some((1, 2, 0)));
    assert_eq!(minimum("v0.3.1"), Some((0, 3, 1)));
    assert_eq!(minimum("1.2.3.4"), None);
    assert_eq!(minimum("one"), None);
    assert_eq!(
      dependencies(&manifest("[dependencies]\na = { git = \"y\", version = \"^1.2\" }")).unwrap_err(),
      "Invalid dependency `a`: `version = \"^1.2\"` isn't a version: write one such as \"1\", \"1.2\" or \"1.2.3\""
    );
  }

  #[test]
  fn version_tags_are_read() {
    assert_eq!(version("v1.2.3"), Some((1, 2, 3)));
    assert_eq!(version("0.10.0"), Some((0, 10, 0)));
    assert_eq!(version("v1.2"), None);
    assert_eq!(version("v1.2.3-beta"), None);
    assert_eq!(version("main"), None);
  }
}
