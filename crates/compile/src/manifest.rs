//! Manifest file (duckstruct.toml) parsing and project root discovery.

use std::path::{Path, PathBuf};

pub use codegen::OptLevel;

pub const MANIFEST_FILENAME: &str = "duckstruct.toml";

/// Default output directory relative to project root when `output` is not set.
pub const DEFAULT_OUTPUT_DIR: &str = "output";

/// Target backend: `js` or `llvm`. Used when compiling with a project root.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Backend {
  #[default]
  Js,
  Llvm,
}

impl Backend {
  pub fn as_str(self) -> &'static str {
    match self {
      Backend::Js => "js",
      Backend::Llvm => "llvm",
    }
  }
}

impl std::str::FromStr for Backend {
  type Err = String;
  fn from_str(s: &str) -> Result<Self, Self::Err> {
    match s.to_ascii_lowercase().as_str() {
      "js" => Ok(Backend::Js),
      "llvm" => Ok(Backend::Llvm),
      _ => Err(format!("Unknown backend '{}', expected 'js' or 'llvm'", s)),
    }
  }
}

/// What a project is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
  Program,
  /// A shared library C loads.
  Library,
  /// Code for other projects to use, which builds to nothing.
  Modules,
}

#[derive(Debug, serde::Deserialize)]
struct TargetSection {
  #[serde(default)]
  backend: Option<String>,
  /// When backend is "llvm", if true also link the object file to an executable (default: false).
  #[serde(default)]
  link: Option<bool>,
  /// What's built: `"program"` (the default); `"library"`, a shared library whose
  /// `export f` functions C calls (docs/design/ffi.md, phase 4); or `"modules"`, nothing: it's for
  /// other projects to use (docs/design/workspaces.md).
  #[serde(default)]
  kind: Option<String>,
}

/// The `[fmt]` section: how `ds fmt` lays code out. What isn't set is up to the formatter.
#[derive(Debug, Clone, Default, PartialEq, Eq, serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub struct FmtSettings {
  /// The columns lines should fit in.
  pub width: Option<usize>,
  /// Whether statements end with `;`.
  pub semicolons: Option<bool>,
}

/// A build's purpose, which picks how much it's optimized: `dev` for `ds run` and `ds test`,
/// `release` for `ds compile`. Each has a `[profile.dev]` / `[profile.release]` section in
/// `duckstruct.toml` to change that.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Profile {
  Dev,
  Release,
}

impl Profile {
  pub fn as_str(self) -> &'static str {
    match self {
      Profile::Dev => "dev",
      Profile::Release => "release",
    }
  }

  /// How much the profile optimizes when `duckstruct.toml` doesn't say: nothing for `dev`,
  /// where building quickly matters more than the program's speed, and fully for `release`.
  pub fn default_opt_level(self) -> OptLevel {
    match self {
      Profile::Dev => OptLevel::None,
      Profile::Release => OptLevel::Full,
    }
  }
}

/// What debug info a native build has, for debuggers and profilers (a profile's `debug`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Default)]
pub enum DebugInfo {
  /// None.
  #[default]
  None,
  /// Where each function and line of code is written (DWARF line tables).
  Lines,
  /// That, and the program's variables and their types.
  Full,
}

/// A `[profile.<name>]` section.
#[derive(Debug, Clone, Default, PartialEq, Eq, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct ProfileSettings {
  /// `"none"` or `"full"`.
  optimize: Option<String>,
  /// `"none"`, `"lines"` or `"full"`: debug info for debuggers and profilers.
  debug: Option<String>,
}

/// The `[profile]` sections.
#[derive(Debug, Clone, Default, PartialEq, Eq, serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct ProfileSections {
  dev: Option<ProfileSettings>,
  release: Option<ProfileSettings>,
}

/// The narrowest `width` that `[fmt]` can ask for.
pub const MIN_FMT_WIDTH: usize = 20;

/// Manifest schema. First property is `entrypoint`. Optional `output` configures the output directory.
/// Optional `[target]` section with `backend = "js"` or `backend = "llvm"` (default: "js").
#[derive(Debug, serde::Deserialize)]
pub struct Manifest {
  /// Entry point path relative to the directory containing the manifest. Empty when there's no
  /// project here, only a list of them ([`Manifest::lists_only`]).
  #[serde(default)]
  pub entrypoint: String,
  /// Project name; when linking an LLVM executable, this is the output binary name (default: "index").
  #[serde(default)]
  pub name: Option<String>,
  /// Output directory relative to project root (e.g. "output" → emit JS to output/js/index.js). Default: "output".
  #[serde(default)]
  pub output: Option<String>,
  /// A folder of the project's whose files are copied beside its JavaScript, for its page: see
  /// `public::folder`.
  #[serde(default)]
  pub public: Option<String>,
  /// Optional [target] section. When present, backend selects codegen (default: "js").
  #[serde(default)]
  target: Option<TargetSection>,
  /// Optional [fmt] section, read by [`Manifest::fmt_settings`]: a mistake in it stops
  /// `ds fmt`, not a compile.
  #[serde(default)]
  pub(crate) fmt: Option<toml::Value>,
  /// Optional `[profile.dev]` and `[profile.release]` sections, read by
  /// [`Manifest::opt_level`]: a mistake in them stops a build, not `ds fmt`.
  #[serde(default)]
  pub(crate) profile: Option<toml::Value>,
  /// Optional `[workspace]`: the projects in its folder it's worked on with, read by
  /// `workspace::projects`.
  #[serde(default)]
  pub workspace: Option<toml::Value>,
  /// Optional `[dependencies]`, read by [`crate::deps::dependencies`].
  #[serde(default)]
  pub dependencies: Option<toml::Value>,
  /// Optional `[libraries]`, read by `libraries::tables`.
  #[serde(default)]
  pub libraries: Option<toml::Value>,
  /// Optional `[packages]`, read by `packages::places`.
  #[serde(default)]
  pub packages: Option<toml::Value>,
  /// Optional `[workers]`, read by `workers::workers`.
  #[serde(default)]
  pub workers: Option<toml::Value>,
}

impl Manifest {
  /// Whether this is only a `[workspace]`: the top of a repository of projects, without being
  /// one.
  pub fn lists_only(&self) -> bool {
    self.entrypoint.is_empty() && self.workspace.is_some()
  }

  /// What's wrong with a manifest that has no `entrypoint`: it must have a `[workspace]`, and
  /// nothing that's about a project.
  fn check_entrypoint(&self) -> Result<(), String> {
    if !self.entrypoint.is_empty() {
      return Ok(());
    }
    if self.workspace.is_none() {
      return Err("missing field `entrypoint`".to_string());
    }
    let of_a_project = [
      ("name", self.name.is_some()),
      ("output", self.output.is_some()),
      ("public", self.public.is_some()),
      ("[target]", self.target.is_some()),
      ("[dependencies]", self.dependencies.is_some()),
      ("[libraries]", self.libraries.is_some()),
      ("[packages]", self.packages.is_some()),
      ("[workers]", self.workers.is_some()),
    ];
    match of_a_project.iter().find(|(_, given)| *given) {
      Some((key, _)) => Err(format!(
        "{key} is for a project, and without an `entrypoint` this only lists them: put it in a member's duckstruct.toml"
      )),
      None => Ok(()),
    }
  }

  /// Resolved backend from [target] backend field. Defaults to Js when missing or invalid.
  pub fn backend(&self) -> Backend {
    let s = self
      .target
      .as_ref()
      .and_then(|t| t.backend.as_deref())
      .unwrap_or("js");
    s.parse().unwrap_or(Backend::Js)
  }

  /// The `[fmt]` section's settings, or what's wrong with them.
  pub fn fmt_settings(&self) -> Result<FmtSettings, String> {
    let Some(section) = &self.fmt else {
      return Ok(FmtSettings::default());
    };
    let settings: FmtSettings = section
      .clone()
      .try_into()
      .map_err(|e: toml::de::Error| format!("Invalid [fmt] section: {}", e.message()))?;
    match settings.width {
      Some(width) if width < MIN_FMT_WIDTH => Err(format!(
        "Invalid [fmt] section: `width` must be at least {MIN_FMT_WIDTH}, not {width}"
      )),
      _ => Ok(settings),
    }
  }

  /// The `[profile.<name>]` section for `profile`, if there is one, or what's wrong with
  /// the sections.
  fn profile_settings(&self, profile: Profile) -> Result<Option<ProfileSettings>, String> {
    let Some(section) = &self.profile else {
      return Ok(None);
    };
    let sections: ProfileSections = section
      .clone()
      .try_into()
      .map_err(|e: toml::de::Error| format!("Invalid [profile] section: {}", e.message()))?;
    Ok(match profile {
      Profile::Dev => sections.dev,
      Profile::Release => sections.release,
    })
  }

  /// What debug info a build for `profile` has: what its `[profile.<name>]` section's
  /// `debug` says (`"none"` by default). Or what's wrong with the section.
  pub fn debug_info(&self, profile: Profile) -> Result<DebugInfo, String> {
    match self
      .profile_settings(profile)?
      .and_then(|s| s.debug)
      .as_deref()
    {
      None | Some("none") => Ok(DebugInfo::None),
      Some("lines") => Ok(DebugInfo::Lines),
      Some("full") => Ok(DebugInfo::Full),
      Some(other) => Err(format!(
        "Invalid [profile.{}] section: `debug` is \"none\", \"lines\" or \"full\", not {other:?}",
        profile.as_str()
      )),
    }
  }

  /// How much a build for `profile` optimizes: what its `[profile.<name>]` section's
  /// `optimize` says, or the profile's default. Or what's wrong with the section.
  pub fn opt_level(&self, profile: Profile) -> Result<OptLevel, String> {
    let settings = self.profile_settings(profile)?;
    match settings.and_then(|s| s.optimize) {
      None => Ok(profile.default_opt_level()),
      Some(level) => level
        .parse()
        .map_err(|e| format!("Invalid [profile.{}] section: {}", profile.as_str(), e)),
    }
  }

  /// What the project is (`[target] kind`).
  pub fn kind(&self) -> Result<Kind, String> {
    match self.target.as_ref().and_then(|t| t.kind.as_deref()) {
      None | Some("program") => Ok(Kind::Program),
      Some("library") => Ok(Kind::Library),
      Some("modules") => Ok(Kind::Modules),
      Some(other) => Err(format!(
        "Invalid [target] section: kind is `\"program\"`, `\"library\"` or `\"modules\"`, not `\"{}\"`",
        other
      )),
    }
  }

  /// Whether `[target] kind = "library"`: a shared library C loads, not a program.
  pub fn is_library(&self) -> Result<bool, String> {
    Ok(self.kind()? == Kind::Library)
  }

  /// What the project's code is for: its `backend`, or for modules without one, both.
  pub fn backends(&self) -> Vec<Backend> {
    let says = self.target.as_ref().is_some_and(|t| t.backend.is_some());
    match self.kind() {
      Ok(Kind::Modules) if !says => vec![Backend::Js, Backend::Llvm],
      _ => vec![self.backend()],
    }
  }

  /// The shared library's file name for `kind = "library"`: `libname.so`, or
  /// `libname.dylib` on macOS.
  pub fn library_file_name(&self) -> String {
    let extension = if cfg!(target_os = "macos") {
      "dylib"
    } else {
      "so"
    };
    format!("lib{}.{}", self.executable_name(), extension)
  }

  /// When backend is llvm, whether to link the object file to an executable. Default: false.
  pub fn link_executable(&self) -> bool {
    self.target.as_ref().and_then(|t| t.link).unwrap_or(false)
  }

  /// Name for the linked executable when backend is llvm and link is true. Default: "index".
  pub fn executable_name(&self) -> &str {
    self
      .name
      .as_deref()
      .filter(|s| !s.is_empty())
      .unwrap_or("index")
  }
}

impl From<&str> for Manifest {
  fn from(s: &str) -> Self {
    toml::from_str(s).unwrap()
  }
}

impl From<&Path> for Manifest {
  fn from(p: &Path) -> Self {
    let path = p.join(MANIFEST_FILENAME);
    let contents = std::fs::read_to_string(&path).unwrap();
    Self::from(contents.as_str())
  }
}

/// Load and parse the manifest from the given directory (which must contain duckstruct.toml).
/// Returns an error on I/O or parse failure.
pub fn load_manifest(manifest_dir: &Path) -> Result<Manifest, String> {
  let path = manifest_dir.join(MANIFEST_FILENAME);
  let contents = std::fs::read_to_string(&path)
    .map_err(|e| format!("Failed to read {}: {}", path.display(), e))?;
  let manifest: Manifest =
    toml::from_str(&contents).map_err(|e| format!("Invalid manifest: {}", e))?;
  manifest
    .check_entrypoint()
    .map_err(|e| format!("Invalid manifest: {e}"))?;
  Ok(manifest)
}

/// The entry file of the project in `root`, which has one unless it only lists projects.
pub fn entry_path(root: &Path) -> Result<PathBuf, String> {
  let manifest = load_manifest(root)?;
  if manifest.lists_only() {
    let members = crate::workspace::projects(root)?;
    let root = crate::deps::absolute(root);
    let members: Vec<String> = members
      .iter()
      .map(|m| m.strip_prefix(&root).unwrap_or(m).display().to_string())
      .collect();
    return Err(format!(
      "{} only lists projects: name one of them ({})",
      root.join(MANIFEST_FILENAME).display(),
      members.join(", ")
    ));
  }
  Ok(root.join(&manifest.entrypoint))
}

/// Maximum number of parent directories to traverse when searching for the manifest.
/// Prevents infinite loops from symlink cycles.
const MAX_MANIFEST_SEARCH_DEPTH: u32 = 100;

/// Walk up from the given path (file or directory) until we find `duckstruct.toml`.
/// Returns the directory that contains the manifest, or an error if not found or if
/// the search exceeds `MAX_MANIFEST_SEARCH_DEPTH` (e.g. symlink loop).
pub fn find_manifest_dir(from: &Path) -> Result<PathBuf, String> {
  let mut current = if from.is_file() {
    from
      .parent()
      .map(PathBuf::from)
      .ok_or_else(|| "Path has no parent".to_string())?
  } else {
    from.to_path_buf()
  };

  for _ in 0..MAX_MANIFEST_SEARCH_DEPTH {
    // (`src/main.ds` is in `src`, which is in the working directory: that has an empty path.)
    if current.as_os_str().is_empty() {
      current = PathBuf::from(".");
    }
    let manifest_path = current.join(MANIFEST_FILENAME);
    if manifest_path.is_file() {
      return Ok(current);
    }
    let above_here = (current == Path::new("."))
      .then(|| std::path::absolute(".").ok())
      .flatten();
    current = match above_here.as_deref().unwrap_or(&current).parent() {
      Some(p) => p.to_path_buf(),
      None => {
        return Err(format!(
          "No {} found in {} or any parent directory",
          MANIFEST_FILENAME,
          from.display()
        ));
      }
    };
  }

  Err(format!(
    "Manifest search exceeded maximum depth of {} (possible link cycle)",
    MAX_MANIFEST_SEARCH_DEPTH
  ))
}

#[cfg(test)]
mod tests {
  use super::*;
  use std::fs;

  #[test]
  fn test_parse_manifest() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"
"#,
    );
    assert_eq!(m.entrypoint, "src/main.ds");
    assert_eq!(m.output, None);
  }

  #[test]
  fn test_parse_manifest_with_output() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"
output = "dist"
"#,
    );
    assert_eq!(m.entrypoint, "src/main.ds");
    assert_eq!(m.output.as_deref(), Some("dist"));
  }

  #[test]
  fn test_parse_manifest_default_backend_is_js() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"
"#,
    );
    assert_eq!(m.backend(), Backend::Js);
  }

  #[test]
  fn test_parse_manifest_target_backend_llvm() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"

[target]
backend = "llvm"
"#,
    );
    assert_eq!(m.entrypoint, "src/main.ds");
    assert_eq!(m.backend(), Backend::Llvm);
  }

  #[test]
  fn test_parse_manifest_target_backend_js_explicit() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"

[target]
backend = "js"
"#,
    );
    assert_eq!(m.backend(), Backend::Js);
  }

  #[test]
  fn test_parse_manifest_target_link_executable() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"

[target]
backend = "llvm"
link = true
"#,
    );
    assert_eq!(m.backend(), Backend::Llvm);
    assert!(m.link_executable());
  }

  /// `kind = "library"`: a shared library C loads (docs/design/ffi.md, phase 4).
  #[test]
  fn a_manifest_says_what_kind_is_built() {
    let library = Manifest::from(
      "name = \"duck\"\nentrypoint = \"src/main.ds\"\n\n[target]\nbackend = \"llvm\"\nkind = \"library\"\n",
    );
    assert_eq!(library.is_library(), Ok(true));
    let extension = if cfg!(target_os = "macos") {
      "dylib"
    } else {
      "so"
    };
    assert_eq!(
      library.library_file_name(),
      format!("libduck.{}", extension)
    );
    let program = Manifest::from("entrypoint = \"src/main.ds\"\n");
    assert_eq!(program.is_library(), Ok(false));
    let wrong = Manifest::from("entrypoint = \"src/main.ds\"\n\n[target]\nkind = \"plugin\"\n");
    assert!(wrong.is_library().is_err());
  }

  /// `kind = "modules"`: for both backends, unless it says.
  #[test]
  fn modules_are_for_both_backends() {
    let backends = |target: &str| {
      Manifest::from(format!("entrypoint = \"lib.ds\"\n[target]\n{target}").as_str()).backends()
    };
    assert_eq!(backends("kind = \"modules\""), [Backend::Js, Backend::Llvm]);
    assert_eq!(
      backends("kind = \"modules\"\nbackend = \"llvm\""),
      [Backend::Llvm]
    );
    assert_eq!(backends(""), [Backend::Js]);
  }

  #[test]
  fn test_parse_manifest_link_default_false() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"

[target]
backend = "llvm"
"#,
    );
    assert!(!m.link_executable());
  }

  #[test]
  fn test_fmt_settings() {
    let settings = |section: &str| {
      Manifest::from(format!("entrypoint = \"main.ds\"\n{section}").as_str()).fmt_settings()
    };
    assert_eq!(settings(""), Ok(FmtSettings::default()));
    assert_eq!(
      settings("[fmt]\nwidth = 80\nsemicolons = true"),
      Ok(FmtSettings {
        width: Some(80),
        semicolons: Some(true)
      })
    );
    let error = |section: &str| settings(section).unwrap_err();
    assert!(error("[fmt]\nsemicolon = true").contains("unknown field `semicolon`"));
    assert!(error("[fmt]\nsemicolons = \"yes\"").contains("expected a boolean"));
    assert!(error("[fmt]\nwidth = 5").contains("at least 20"));
    assert!(error("[fmt]\nwidth = -5").contains("Invalid [fmt] section"));
  }

  #[test]
  fn test_opt_level() {
    let level = |section: &str, profile: Profile| {
      Manifest::from(format!("entrypoint = \"main.ds\"\n{section}").as_str()).opt_level(profile)
    };
    assert_eq!(level("", Profile::Dev), Ok(OptLevel::None));
    assert_eq!(level("", Profile::Release), Ok(OptLevel::Full));
    let both = "[profile.dev]\noptimize = \"full\"\n[profile.release]\noptimize = \"none\"";
    assert_eq!(level(both, Profile::Dev), Ok(OptLevel::Full));
    assert_eq!(level(both, Profile::Release), Ok(OptLevel::None));
    // One section leaves the other profile at its default.
    let dev = "[profile.dev]\noptimize = \"full\"";
    assert_eq!(level(dev, Profile::Release), Ok(OptLevel::Full));
    assert_eq!(level("[profile.dev]", Profile::Dev), Ok(OptLevel::None));
    let error = |section: &str| level(section, Profile::Dev).unwrap_err();
    assert!(error("[profile.dev]\noptimize = \"O2\"").contains("expected 'none' or 'full'"));
    assert!(error("[profile.dev]\noptimise = \"none\"").contains("unknown field `optimise`"));
    assert!(error("[profile.test]\noptimize = \"none\"").contains("unknown field `test`"));
  }

  #[test]
  fn test_parse_manifest_name_and_executable_name() {
    let m = Manifest::from(
      r#"entrypoint = "src/main.ds"
name = "myapp"
"#,
    );
    assert_eq!(m.executable_name(), "myapp");
  }

  #[test]
  fn test_executable_name_default() {
    let m = Manifest::from("entrypoint = \"src/main.ds\"\n");
    assert_eq!(m.executable_name(), "index");
  }

  #[test]
  fn test_find_manifest_dir_from_file() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    fs::write(root.join(MANIFEST_FILENAME), "entrypoint = \"main.ds\"\n").expect("write manifest");
    let sub = root.join("src");
    fs::create_dir_all(&sub).expect("create src");
    let main_ds = sub.join("main.ds");
    fs::write(&main_ds, "").expect("write main.ds");
    let found = find_manifest_dir(&main_ds).expect("should find manifest");
    assert_eq!(found, root.to_path_buf());
  }

  #[test]
  fn test_find_manifest_dir_from_directory() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    fs::write(root.join(MANIFEST_FILENAME), "entrypoint = \"main.ds\"\n").expect("write manifest");
    let found = find_manifest_dir(root).expect("should find manifest");
    assert_eq!(found, root.to_path_buf());
  }

  #[test]
  fn test_find_manifest_dir_not_found() {
    let dir = tempfile::tempdir().expect("temp dir");
    let sub = dir.path().join("a").join("b");
    fs::create_dir_all(&sub).expect("create dirs");
    let found = find_manifest_dir(&sub);
    assert!(found.is_err());
  }
}
