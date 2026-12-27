//! The C libraries a package's `[libraries]` describes, and which of them a program links
//! (docs/design/ffi.md, decision 7).
//!
//! Each `[libraries.<name>]` table says how to link one library: found on the system
//! (`lib`, `search`), by `pkg-config`, built from `sources`, or as prebuilt `objects`. A
//! `[libraries.<name>.linux]` or `.macos` table replaces its keys on that system. Its paths
//! are relative to the folder of the `duckstruct.toml` it's in. A program links a library
//! when one of its files, or of the modules it uses, names it in `extern "c" from "<name>"`,
//! with the libraries that one `uses`.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};

use diagnostics::Diagnostic;

use crate::manifest;

/// The system's name in `[libraries.<name>.<system>]`, if it has one.
const SYSTEM: Option<&str> = if cfg!(target_os = "macos") {
  Some("macos")
} else if cfg!(target_os = "linux") {
  Some("linux")
} else {
  None
};

const SYSTEMS: [&str; 2] = ["linux", "macos"];

/// One library, as its table describes it on this system, its paths made absolute.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub(crate) struct Table {
  /// `-l<lib>`.
  pub lib: Option<String>,
  /// Where `lib` is looked for first, as well as where the compiler looks.
  pub search: Vec<PathBuf>,
  pub pkg_config: Option<String>,
  /// Compiled with the library's own settings, the language by extension.
  pub sources: Vec<PathBuf>,
  /// Where its sources' headers are, and the headers of a library that `uses` it.
  pub include: Vec<PathBuf>,
  /// `NAME` or `NAME=VALUE`, for its sources alone.
  pub defines: Vec<String>,
  /// Libraries of the same `duckstruct.toml` whose headers its sources include, and which
  /// are linked after it.
  pub uses: Vec<String>,
  /// Prebuilt archives and objects.
  pub objects: Vec<PathBuf>,
  /// macOS only.
  pub framework: Option<String>,
}

impl Table {
  /// Whether it says how to link anything.
  #[cfg_attr(not(feature = "llvm"), allow(dead_code))]
  fn links_something(&self) -> bool {
    self.lib.is_some()
      || self.pkg_config.is_some()
      || !self.sources.is_empty()
      || !self.objects.is_empty()
      || self.framework.is_some()
  }
}

/// A library a program links: its name, the folder of the package describing it, and how.
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(not(feature = "llvm"), allow(dead_code))]
pub(crate) struct Used {
  pub name: String,
  pub package: PathBuf,
  pub table: Table,
  /// The libraries it uses, by name: their headers are its sources' too.
  pub uses: Vec<String>,
}

/// A table's keys, each as it was written, before the system's table replaces some.
#[derive(Default, Clone)]
struct Raw {
  lib: Option<String>,
  search: Option<Vec<String>>,
  pkg_config: Option<String>,
  sources: Option<Vec<String>>,
  include: Option<Vec<String>>,
  defines: Option<Vec<String>>,
  uses: Option<Vec<String>>,
  objects: Option<Vec<String>>,
  framework: Option<String>,
}

impl Raw {
  /// `self`, with what `system` says instead.
  fn with(mut self, system: Raw) -> Raw {
    macro_rules! replace {
      ($($key:ident),*) => { $( if system.$key.is_some() { self.$key = system.$key; } )* };
    }
    replace!(lib, search, pkg_config, sources, include, defines, uses, objects, framework);
    self
  }
}

/// The `[libraries]` of the package in `package`, for this system.
pub(crate) fn tables(package: &Path) -> Result<BTreeMap<String, Table>, String> {
  let manifest = manifest::load_manifest(package)?;
  let path = package.join(manifest::MANIFEST_FILENAME);
  parse(manifest.libraries.as_ref(), package)
    .map_err(|problem| format!("{}: {}", path.display(), problem))
}

/// `section`, the value of `[libraries]`, with its paths relative to `package`.
fn parse(section: Option<&toml::Value>, package: &Path) -> Result<BTreeMap<String, Table>, String> {
  let Some(section) = section else {
    return Ok(BTreeMap::new());
  };
  let toml::Value::Table(section) = section else {
    return Err("`libraries` is a table of libraries, each `[libraries.<name>]`".to_string());
  };
  let mut tables = BTreeMap::new();
  for (name, value) in section {
    let at = format!("[libraries.{name}]");
    let toml::Value::Table(table) = value else {
      return Err(format!("{at} is a table, of how to link `{name}`"));
    };
    let mut written = raw(table, &at, None)?;
    for system in SYSTEMS {
      let Some(value) = table.get(system) else {
        continue;
      };
      let at = format!("[libraries.{name}.{system}]");
      let toml::Value::Table(table) = value else {
        return Err(format!(
          "{at} is a table, of how to link `{name}` on {system}"
        ));
      };
      let own = raw(table, &at, Some(system))?;
      if Some(system) == SYSTEM {
        written = written.with(own);
      }
    }
    tables.insert(name.clone(), resolved(written, package));
  }
  Ok(tables)
}

/// The keys of `table` (at `at`, which is of `system`, if of one).
fn raw(
  table: &toml::map::Map<String, toml::Value>,
  at: &str,
  system: Option<&str>,
) -> Result<Raw, String> {
  let text = |key: &str| -> Result<Option<String>, String> {
    match table.get(key) {
      None => Ok(None),
      Some(toml::Value::String(s)) if !s.is_empty() => Ok(Some(s.clone())),
      Some(_) => Err(format!(
        "{at}: `{key}` is a string, such as `{key} = \"name\"`"
      )),
    }
  };
  let texts = |key: &str| -> Result<Option<Vec<String>>, String> {
    match table.get(key) {
      None => Ok(None),
      Some(toml::Value::Array(items)) => items
        .iter()
        .map(|item| match item {
          toml::Value::String(s) if !s.is_empty() => Ok(s.clone()),
          _ => Err(format!(
            "{at}: `{key}` is a list of strings, such as `{key} = [\"a\"]`"
          )),
        })
        .collect::<Result<Vec<_>, _>>()
        .map(Some),
      Some(_) => Err(format!(
        "{at}: `{key}` is a list of strings, such as `{key} = [\"a\"]`"
      )),
    }
  };
  const KEYS: [&str; 9] = [
    "lib",
    "search",
    "pkg-config",
    "sources",
    "include",
    "defines",
    "uses",
    "objects",
    "framework",
  ];
  for key in table.keys() {
    let system_table = system.is_none() && SYSTEMS.contains(&key.as_str());
    if !KEYS.contains(&key.as_str()) && !system_table {
      return Err(format!(
        "{at}: there's no `{key}` in a library's table: it has {}{}",
        KEYS.map(|k| format!("`{k}`")).join(", "),
        if system.is_none() {
          ", and a table for each system (`linux`, `macos`)"
        } else {
          ""
        }
      ));
    }
  }
  if table.contains_key("framework") && system != Some("macos") {
    return Err(format!(
      "{at}: a `framework` is macOS's: put it in a `.macos` table of its own"
    ));
  }
  Ok(Raw {
    lib: text("lib")?,
    search: texts("search")?,
    pkg_config: text("pkg-config")?,
    sources: texts("sources")?,
    include: texts("include")?,
    defines: texts("defines")?,
    uses: texts("uses")?,
    objects: texts("objects")?,
    framework: text("framework")?,
  })
}

/// `raw` with its paths made absolute, from `package`.
fn resolved(raw: Raw, package: &Path) -> Table {
  let paths = |list: Option<Vec<String>>| -> Vec<PathBuf> {
    list
      .unwrap_or_default()
      .into_iter()
      .map(|p| {
        let joined = package.join(p);
        std::path::absolute(&joined).unwrap_or(joined)
      })
      .collect()
  };
  Table {
    lib: raw.lib,
    search: paths(raw.search),
    pkg_config: raw.pkg_config,
    sources: paths(raw.sources),
    include: paths(raw.include),
    defines: raw.defines.unwrap_or_default(),
    uses: raw.uses.unwrap_or_default(),
    objects: paths(raw.objects),
    framework: raw.framework,
  }
}

/// `path`, from the current directory when it's inside that.
pub(crate) fn shown(path: &Path) -> String {
  let here = std::env::current_dir().unwrap_or_default();
  let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
  absolute
    .strip_prefix(&here)
    .unwrap_or(path)
    .display()
    .to_string()
}

/// The libraries `root`'s `extern` blocks name, and where each is named.
pub(crate) fn named(root: &ast::Root) -> Vec<(String, syntax::TextRange)> {
  root
    .stmts()
    .filter_map(|stmt| match stmt {
      ast::Stmt::Extern(block) if !block.is_js() => block.library(),
      _ => None,
    })
    .collect()
}

/// An error for each library `root`, a file of the package in `package` (`None` for a file
/// without one), names that its `duckstruct.toml` doesn't describe; or what's wrong with that
/// `duckstruct.toml`'s `[libraries]`.
pub(crate) fn unknown(root: &ast::Root, package: Option<&Path>) -> Result<Vec<Diagnostic>, String> {
  let named = named(root);
  if named.is_empty() {
    return Ok(Vec::new());
  }
  let tables = match package {
    Some(package) => Some(tables(package)?),
    None => None,
  };
  Ok(
    named
      .into_iter()
      .filter(|(name, _)| !tables.as_ref().is_some_and(|t| t.contains_key(name)))
      .map(|(name, span)| {
        let (label, help) = match package {
          Some(package) => (
            format!("not in the `[libraries]` of {}", shown(&package.join(manifest::MANIFEST_FILENAME))),
            format!(
              "describe it there, such as `[libraries.{name}]` with `lib = \"{name}\"` for one installed on the system"
            ),
          ),
          None => (
            "a file without a duckstruct.toml has no libraries".to_string(),
            "`extern \"c\" { }`, without `from`, calls the C library and the math library: put the file in a project to name another".to_string(),
          ),
        };
        Diagnostic::error(
          "ffi::unknown_library",
          format!("there's no library `{name}`"),
          span,
        )
        .with_primary_label(label)
        .with_help(help)
      })
      .collect(),
  )
}

/// The libraries a program links, a library before those it uses: those that `named` (each
/// file's package folder, or `None` without one, and the libraries its `extern` blocks
/// name) name, with what they use.
#[cfg_attr(not(feature = "llvm"), allow(dead_code))]
pub(crate) fn used(named: &[(Option<PathBuf>, Vec<String>)]) -> Result<Vec<Used>, String> {
  let mut packages: HashMap<PathBuf, BTreeMap<String, Table>> = HashMap::new();
  let mut done: Vec<Used> = Vec::new();
  // Who described each one first.
  let mut by_name: HashMap<String, usize> = HashMap::new();
  let mut visiting: Vec<(PathBuf, String)> = Vec::new();
  let mut finished: HashSet<(PathBuf, String)> = HashSet::new();

  #[allow(clippy::too_many_arguments)]
  fn visit(
    package: &Path,
    name: &str,
    by: Option<&str>,
    packages: &mut HashMap<PathBuf, BTreeMap<String, Table>>,
    done: &mut Vec<Used>,
    by_name: &mut HashMap<String, usize>,
    visiting: &mut Vec<(PathBuf, String)>,
    finished: &mut HashSet<(PathBuf, String)>,
  ) -> Result<(), String> {
    let key = (package.to_path_buf(), name.to_string());
    if finished.contains(&key) {
      return Ok(());
    }
    if let Some(at) = visiting.iter().position(|k| *k == key) {
      let cycle: Vec<String> = visiting[at..]
        .iter()
        .map(|(_, n)| format!("`{n}`"))
        .chain(std::iter::once(format!("`{name}`")))
        .collect();
      return Err(format!(
        "{}: the libraries {} use each other: one of them has to come first",
        package.join(manifest::MANIFEST_FILENAME).display(),
        cycle.join(" uses ")
      ));
    }
    if !packages.contains_key(package) {
      packages.insert(package.to_path_buf(), tables(package)?);
    }
    let manifest_path = package.join(manifest::MANIFEST_FILENAME);
    let Some(table) = packages[package].get(name).cloned() else {
      return Err(match by {
        Some(by) => format!(
          "{}: [libraries.{by}] uses `{name}`, which it doesn't describe: a library uses only those of its own duckstruct.toml",
          manifest_path.display()
        ),
        None => format!(
          "{}: there's no [libraries.{name}]",
          manifest_path.display()
        ),
      });
    };
    if !table.links_something() {
      return Err(format!(
        "{}: [libraries.{name}] says nothing about how to link it on {}: give it `lib`, `pkg-config`, `sources` or `objects`{}",
        manifest_path.display(),
        SYSTEM.unwrap_or(std::env::consts::OS),
        SYSTEM.map_or(String::new(), |s| format!(", in it or in [libraries.{name}.{s}]"))
      ));
    }
    visiting.push(key.clone());
    for dep in &table.uses {
      visit(
        package,
        dep,
        Some(name),
        packages,
        done,
        by_name,
        visiting,
        finished,
      )?;
    }
    visiting.pop();
    finished.insert(key);
    if let Some(&first) = by_name.get(name) {
      let other = &done[first];
      if other.table != table {
        return Err(format!(
          "{} and {} both describe a library `{name}`, differently: a program links one library of a name, so they must describe it the same way",
          other.package.join(manifest::MANIFEST_FILENAME).display(),
          manifest_path.display()
        ));
      }
      return Ok(());
    }
    by_name.insert(name.to_string(), done.len());
    done.push(Used {
      name: name.to_string(),
      package: package.to_path_buf(),
      uses: table.uses.clone(),
      table,
    });
    Ok(())
  }

  for (package, names) in named {
    for name in names {
      let Some(package) = package else {
        return Err(format!(
          "there's no library `{name}`: a file without a duckstruct.toml has no libraries"
        ));
      };
      visit(
        package,
        name,
        None,
        &mut packages,
        &mut done,
        &mut by_name,
        &mut visiting,
        &mut finished,
      )?;
    }
  }
  // Each after those it uses, so far: a library comes before them in a link.
  done.reverse();
  Ok(done)
}

#[cfg(test)]
mod tests {
  use super::*;

  fn tables_of(text: &str) -> Result<BTreeMap<String, Table>, String> {
    let value: toml::Value = toml::from_str(text).unwrap();
    parse(value.get("libraries"), Path::new("/p"))
  }

  #[test]
  fn a_table_says_how_to_link_one_library() {
    let tables = tables_of(
      "[libraries.moo]\nlib = \"moo\"\nsearch = [\"vendor/lib\"]\n[libraries.shim]\nsources = [\"shim/a.c\"]\ninclude = [\"shim\"]\ndefines = [\"X=1\"]\nuses = [\"moo\"]\n",
    )
    .unwrap();
    assert_eq!(tables["moo"].lib.as_deref(), Some("moo"));
    assert_eq!(tables["moo"].search, vec![PathBuf::from("/p/vendor/lib")]);
    assert_eq!(tables["shim"].sources, vec![PathBuf::from("/p/shim/a.c")]);
    assert_eq!(tables["shim"].uses, vec!["moo".to_string()]);
  }

  #[test]
  fn a_systems_table_replaces_its_keys_there() {
    let tables = tables_of(
      "[libraries.gl]\nlib = \"base\"\n[libraries.gl.linux]\nlib = \"GL\"\n[libraries.gl.macos]\nframework = \"OpenGL\"\n",
    )
    .unwrap();
    let gl = &tables["gl"];
    if cfg!(target_os = "linux") {
      assert_eq!(gl.lib.as_deref(), Some("GL"));
      assert_eq!(gl.framework, None);
    }
    if cfg!(target_os = "macos") {
      assert_eq!(gl.lib.as_deref(), Some("base"));
      assert_eq!(gl.framework.as_deref(), Some("OpenGL"));
    }
  }

  #[test]
  fn a_mistake_names_the_library_and_the_key() {
    let err = tables_of("[libraries.moo]\nlibs = \"moo\"\n").unwrap_err();
    assert!(
      err.starts_with("[libraries.moo]: there's no `libs` in a library's table"),
      "{err}"
    );
    let err = tables_of("[libraries.moo]\nsources = \"a.c\"\n").unwrap_err();
    assert_eq!(
      err,
      "[libraries.moo]: `sources` is a list of strings, such as `sources = [\"a\"]`"
    );
    let err = tables_of("[libraries.gl]\nframework = \"OpenGL\"\n").unwrap_err();
    assert_eq!(
      err,
      "[libraries.gl]: a `framework` is macOS's: put it in a `.macos` table of its own"
    );
    let err = tables_of("[libraries.gl.linux.macos]\nlib = \"GL\"\n").unwrap_err();
    assert!(
      err.starts_with("[libraries.gl.linux]: there's no `macos`"),
      "{err}"
    );
  }

  fn package(dir: &Path, name: &str, libraries: &str) -> PathBuf {
    let root = dir.join(name);
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(
      root.join(manifest::MANIFEST_FILENAME),
      format!("entrypoint = \"main.ds\"\n{libraries}"),
    )
    .unwrap();
    root
  }

  #[test]
  fn a_library_comes_before_those_it_uses() {
    let dir = tempfile::tempdir().unwrap();
    let app = package(
      dir.path(),
      "app",
      "[libraries.a]\nlib = \"a\"\nuses = [\"b\"]\n[libraries.b]\nlib = \"b\"\nuses = [\"c\"]\n[libraries.c]\nlib = \"c\"\n[libraries.unused]\npkg-config = \"nothing-at-all\"\n",
    );
    let used = used(&[(Some(app.clone()), vec!["c".into(), "a".into()])]).unwrap();
    let names: Vec<&str> = used.iter().map(|u| u.name.as_str()).collect();
    assert_eq!(names, ["a", "b", "c"]);
  }

  #[test]
  fn libraries_that_use_each_other_are_an_error() {
    let dir = tempfile::tempdir().unwrap();
    let app = package(
      dir.path(),
      "app",
      "[libraries.a]\nlib = \"a\"\nuses = [\"b\"]\n[libraries.b]\nlib = \"b\"\nuses = [\"a\"]\n",
    );
    let err = used(&[(Some(app), vec!["a".into()])]).unwrap_err();
    assert!(
      err.ends_with(
        "the libraries `a` uses `b` uses `a` use each other: one of them has to come first"
      ),
      "{err}"
    );
  }

  #[test]
  fn two_packages_describing_a_library_differently_is_an_error() {
    let dir = tempfile::tempdir().unwrap();
    let one = package(dir.path(), "one", "[libraries.z]\nlib = \"z\"\n");
    let same = package(dir.path(), "same", "[libraries.z]\nlib = \"z\"\n");
    let other = package(dir.path(), "other", "[libraries.z]\nsources = [\"z.c\"]\n");
    let both = used(&[
      (Some(one.clone()), vec!["z".into()]),
      (Some(same), vec!["z".into()]),
    ])
    .unwrap();
    assert_eq!(both.len(), 1);
    let err = used(&[
      (Some(one), vec!["z".into()]),
      (Some(other), vec!["z".into()]),
    ])
    .unwrap_err();
    assert!(
      err.contains("both describe a library `z`, differently"),
      "{err}"
    );
  }

  #[test]
  fn a_library_with_nothing_for_this_system_is_an_error_when_its_used() {
    let dir = tempfile::tempdir().unwrap();
    let app = package(
      dir.path(),
      "app",
      "[libraries.win]\n[libraries.win.linux]\n[libraries.win.macos]\n",
    );
    let err = used(&[(Some(app), vec!["win".into()])]).unwrap_err();
    assert!(
      err.contains("[libraries.win] says nothing about how to link it"),
      "{err}"
    );
  }
}
