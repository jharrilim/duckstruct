//! The JavaScript packages a project's `[packages]` describes, and where a program's output
//! imports each from (docs/design/browser.md, step 6).
//!
//! Each says where one is: `url`, an address; `file`, a file of the project's, which is copied beside
//! the output; or `name`, for the page's import map or a bundler to find. A program imports a
//! package when one of its files, or of the modules it uses, names it in
//! `extern "js" from "<name>"`. In the output it's `Duckstruct.From["<name>"]`.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use diagnostics::Diagnostic;

use crate::libraries::shown;
use crate::manifest;

/// The folder beside the output that packages which are files are copied to.
const FOLDER: &str = "packages";

/// Where a package is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Place {
  /// What the output imports it as: an address, or a name.
  At(String),
  File(PathBuf),
}

/// The `[packages]` of the project in `root`.
pub(crate) fn places(root: &Path) -> Result<BTreeMap<String, Place>, String> {
  let manifest = manifest::load_manifest(root)?;
  let path = root.join(manifest::MANIFEST_FILENAME);
  parse(manifest.packages.as_ref(), root)
    .map_err(|problem| format!("{}: {}", path.display(), problem))
}

fn parse(section: Option<&toml::Value>, root: &Path) -> Result<BTreeMap<String, Place>, String> {
  let Some(section) = section else {
    return Ok(BTreeMap::new());
  };
  let toml::Value::Table(section) = section else {
    return Err("`packages` is a table of packages, each `name = { url = \"...\" }`".to_string());
  };
  let mut places = BTreeMap::new();
  for (name, value) in section {
    let wrong = || {
      Err(format!(
        "[packages.{name}] says where `{name}` is with one of `url`, `file` and `name`, such as `{name} = {{ url = \"https://example.com/{name}.js\" }}`"
      ))
    };
    let toml::Value::Table(table) = value else {
      return wrong();
    };
    let mut keys = table.iter();
    let (Some((key, toml::Value::String(at))), None) = (keys.next(), keys.next()) else {
      return wrong();
    };
    let place = match key.as_str() {
      _ if at.is_empty() => return wrong(),
      "url" => {
        // (A bare word would be taken for a package's name.)
        let is_address = at.contains("://") || ["/", "./", "../"].iter().any(|s| at.starts_with(s));
        if !is_address {
          return Err(format!(
            "[packages.{name}]: `url` is an address, such as `\"https://example.com/{name}.js\"` or `\"/{name}.js\"`, not `{at:?}`"
          ));
        }
        Place::At(at.clone())
      }
      "name" => Place::At(at.clone()),
      "file" => Place::File(root.join(at)),
      _ => return wrong(),
    };
    places.insert(name.clone(), place);
  }
  Ok(places)
}

/// The packages `root`'s `extern "js"` blocks name, and where each is named.
pub(crate) fn named(root: &ast::Root) -> Vec<(String, syntax::TextRange)> {
  let blocks = root.stmts().filter_map(|stmt| match stmt {
    ast::Stmt::Extern(block) if block.is_js() => block.library(),
    _ => None,
  });
  blocks.collect()
}

/// An error for each package that `root`, a file of the project in `project` (`None` for a file
/// without one), names and its `duckstruct.toml` doesn't describe; or what's wrong with that
/// `duckstruct.toml`'s `[packages]`.
pub(crate) fn unknown(root: &ast::Root, project: Option<&Path>) -> Result<Vec<Diagnostic>, String> {
  let named = named(root);
  if named.is_empty() {
    return Ok(Vec::new());
  }
  let places = project.map(places).transpose()?;
  let missing = named
    .into_iter()
    .filter(|(name, _)| !places.as_ref().is_some_and(|p| p.contains_key(name)));
  let report = |(name, span): (String, _)| {
    let (label, help) = match project {
      Some(project) => {
        let manifest = shown(&project.join(manifest::MANIFEST_FILENAME));
        (
          format!("not in the `[packages]` of {manifest}"),
          format!(
            "say there where it is, such as `{name} = {{ url = \"https://example.com/{name}.js\" }}`"
          ),
        )
      }
      None => (
        "a file without a duckstruct.toml has no packages".to_string(),
        "`extern \"js\" { }`, without `from`, declares what the page has: put the file in a project to name a package".to_string(),
      ),
    };
    Diagnostic::error(
      "js::unknown_package",
      format!("there's no package `{name}`"),
      span,
    )
    .with_primary_label(label)
    .with_help(help)
  };
  Ok(missing.map(report).collect())
}

/// Where each package a program uses is, from those that `named` (each file's project, and the
/// packages it names) name.
pub(crate) fn used(
  named: &[(Option<PathBuf>, Vec<String>)],
) -> Result<BTreeMap<String, Place>, String> {
  let mut used: BTreeMap<String, Place> = BTreeMap::new();
  for (project, names) in named.iter().filter(|(_, names)| !names.is_empty()) {
    let places = project.as_deref().map(places).transpose()?;
    for name in names {
      let Some(place) = places.as_ref().and_then(|p| p.get(name)) else {
        continue;
      };
      // One copy of it: two would be two of each of its classes.
      if used.get(name).is_some_and(|had| had != place) {
        return Err(format!(
          "the package `{name}` is said to be in two places by the projects this one is made of: have each `[packages]` say the same"
        ));
      }
      used.insert(name.clone(), place.clone());
    }
  }
  Ok(used)
}

/// What's in front of a program that uses `packages`, to be written in `folder`: an import of each.
/// Those that are files are copied there, and are in the list given back, with what was read.
pub(crate) fn imports(
  packages: &BTreeMap<String, Place>,
  folder: &Path,
) -> Result<(String, Vec<PathBuf>, Vec<PathBuf>), String> {
  let (mut imports, mut from) = (String::new(), String::new());
  let (mut read, mut wrote) = (Vec::new(), Vec::new());
  for (at, (name, place)) in packages.iter().enumerate() {
    let address = match place {
      Place::At(address) => address.clone(),
      Place::File(file) => {
        let to = folder.join(FOLDER).join(format!("{name}.js"));
        std::fs::create_dir_all(to.parent().unwrap_or(folder))
          .and_then(|()| std::fs::copy(file, &to))
          .map_err(|e| format!("the package `{}`, {}: {}", name, shown(file), e))?;
        read.push(file.clone());
        wrote.push(to);
        format!("./{FOLDER}/{name}.js")
      }
    };
    imports.push_str(&format!("import * as __ds_from_{at} from {address:?};\n"));
    from.push_str(&format!("  {name:?}: __ds_from_{at},\n"));
  }
  if packages.is_empty() {
    return Ok((String::new(), read, wrote));
  }
  let before = format!(
    "{imports}var Duckstruct = (typeof Duckstruct === \"object\" && Duckstruct) || {{}};\nDuckstruct.From = {{\n{from}}};\n"
  );
  Ok((before, read, wrote))
}

#[cfg(test)]
mod tests {
  use super::*;

  fn places(text: &str) -> Result<BTreeMap<String, Place>, String> {
    let manifest: toml::Value = toml::from_str(text).expect("TOML");
    parse(manifest.get("packages"), Path::new("/project"))
  }

  #[test]
  fn a_package_is_an_address_a_file_or_a_name() {
    let text = "[packages]\na = { url = \"https://a.example/a.js\" }\nb = { file = \"js/b.js\" }\n[packages.c]\nname = \"c\"";
    let got = places(text).expect("three packages");
    assert_eq!(got["a"], Place::At("https://a.example/a.js".to_string()));
    assert_eq!(got["b"], Place::File(PathBuf::from("/project/js/b.js")));
    assert_eq!(got["c"], Place::At("c".to_string()));
  }

  #[test]
  fn what_is_wrong_with_one_is_said() {
    for (text, says) in [
      ("[packages]\na = \"https://a.example\"", "with one of `url`"),
      ("[packages]\na = { url = \"three\" }", "is an address"),
      (
        "[packages]\na = { url = \"/a\", name = \"a\" }",
        "with one of",
      ),
      ("[packages]\na = { path = \"/a\" }", "with one of `url`"),
      ("packages = 1", "is a table of packages"),
    ] {
      let problem = places(text).expect_err(text);
      assert!(problem.contains(says), "{}: {}", text, problem);
    }
  }
}
