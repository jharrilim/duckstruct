//! Which of the linked modules' top-level items to lower at all, worked out from their
//! syntax before any is lowered (see docs/design/reachable-modules.md, step 4).
//!
//! This is the coarse pass: it reads names as they're written, so it keeps more than
//! [`crate::Database::keep_reached`], which runs on the linked program after it and leaves
//! out the rest. What it must never do is leave out an item something kept refers to, so
//! where it can't tell, it keeps:
//!
//! - Every name in a kept item counts, wherever it's written (a local variable or a field
//!   named like an item keeps the item), except one after a `.`, which is a field or a
//!   method.
//! - A name is the module's own item, or what its `use`s import by that name (or rename it
//!   to); a path (`json::parse`, `root::lib::shapes::ring`, or `shapes::ring` after
//!   `use root::lib::shapes`) is a module's item.
//! - What a module runs when it starts is kept: a `let` of anything but a function, and
//!   any other statement that isn't an item.
//! - An `impl` of a trait is kept with its type or its trait. One of a type's own functions
//!   and methods (`impl Shape { .. }`) is kept once its type is and something kept has one of
//!   their names in it, wherever: a block of what few programs use costs the others nothing.
//!   (Unless the compiler calls one that isn't written: [`CALLED_UNWRITTEN`].) An impl for a type that isn't the module's
//!   own is kept always, unless its trait is the module's own (`math`'s `impl Math for
//!   number`): then it's kept once something kept names the trait, or calls a method of that
//!   name (`x.sqrt()`), since a method call doesn't say which impl it reaches.
//! - An item named like one of the prelude's is kept: it takes the prelude's place.
//! - `json` and `sqlite` are kept whole once something kept names a method the linker
//!   writes functions for (`Shape::from_json`, `Row::from_row`): those functions use their
//!   items by name.

use data_structures::{FxHashMap, FxHashSet};
use rowan::Language;
use syntax::{SyntaxKind, SyntaxNode};

use crate::link::{Imports, Module, Unreached};

/// A file's top-level statements, and what they define and import.
struct File<'a> {
  stmts: Vec<SyntaxNode>,
  /// Each item's statements, by its name.
  defines: FxHashMap<String, Vec<usize>>,
  /// Each type's impls by its name as written, and the impls in `by_method` by their
  /// trait's.
  impls: FxHashMap<String, Vec<usize>>,
  /// The impls of the module's own traits for types that aren't its own, by each method
  /// name they have: kept once something kept calls a method of that name.
  by_method: FxHashMap<String, Vec<usize>>,
  /// Each impl of a type's own functions and methods that may be left out, and their names.
  own: FxHashMap<usize, Vec<String>>,
  /// What each name the file's `use`s import stands for: a module and its item.
  imported: FxHashMap<String, (String, String)>,
  /// Modules a `use` imports everything of.
  globs: Vec<String>,
  /// What the file's module paths name.
  imports: &'a Imports,
  /// Each module `use`d whole, by the name it has here (`units` for `use geometry::units`),
  /// and its path as written.
  modules: FxHashMap<String, String>,
}

/// For each module, by name, whether to lower each of its top-level statements other than
/// its `use`s (in order, as `ast::Root::stmts` gives them). Those in `kept` are, whatever reaches
/// them.
pub(crate) fn reached(
  program: &ast::Root,
  imports: &Imports,
  modules: &[Module],
  kept: &Unreached,
) -> FxHashMap<String, Vec<bool>> {
  let linked: FxHashSet<&str> = modules.iter().map(|m| m.name.as_str()).collect();
  let program_file = file(program, imports, &linked);
  let files: FxHashMap<&str, File> = modules
    .iter()
    .map(|m| (m.name.as_str(), file(&m.root, &m.imports, &linked)))
    .collect();
  let mut keep: FxHashMap<&str, Vec<bool>> = files
    .iter()
    .map(|(name, f)| (*name, vec![false; f.stmts.len()]))
    .collect();
  // Statements to walk: the file (`None`, the program), and the statement.
  let mut work: Vec<(Option<&str>, usize)> =
    (0..program_file.stmts.len()).map(|i| (None, i)).collect();
  for (name, f) in &files {
    for (i, stmt) in f.stmts.iter().enumerate() {
      let asked_for = kept.get(*name).is_some_and(|its| its.contains(&i));
      if asked_for || runs_or_stays(f, stmt) {
        keep.get_mut(name).expect("each file")[i] = true;
        work.push((Some(name), i));
      }
    }
  }
  let mut reached_names: FxHashSet<(&str, String)> = FxHashSet::default();
  let mut called: FxHashSet<String> = FxHashSet::default();
  // Every name in what's kept, and the impls whose type is reached that wait for one.
  let mut mentioned: FxHashSet<String> = FxHashSet::default();
  let mut waiting: FxHashMap<String, Vec<(&str, usize)>> = FxHashMap::default();
  let mut writes_functions = false;
  while let Some((at, i)) = work.pop() {
    let f = match at {
      Some(name) => &files[name],
      None => &program_file,
    };
    let mut targets: Vec<(&str, String)> = Vec::new();
    let mut globs: Vec<&str> = f.globs.iter().map(String::as_str).collect();
    let (written, methods) = paths(&f.stmts[i]);
    for name in written.iter().flatten().chain(&methods) {
      if !mentioned.insert(name.clone()) {
        continue;
      }
      for (module, j) in waiting.remove(name).into_iter().flatten() {
        let k = keep.get_mut(module).expect("each file");
        if !k[j] {
          k[j] = true;
          work.push((Some(module), j));
        }
      }
    }
    for method in methods {
      if !called.insert(method.clone()) {
        continue;
      }
      for (&module, target) in &files {
        for &j in target.by_method.get(&method).into_iter().flatten() {
          let k = keep.get_mut(module).expect("each file");
          if !k[j] {
            k[j] = true;
            work.push((Some(module), j));
          }
        }
      }
    }
    for path in written {
      if !writes_functions && path.len() > 1 && writes_for(&path[path.len() - 1]) {
        writes_functions = true;
        globs.extend(["json", "sqlite", "dataframe"]);
      }
      resolve(f, at, &path, &files, &mut targets);
    }
    for (module, item) in targets {
      if !reached_names.insert((module, item.clone())) {
        continue;
      }
      let Some(target) = files.get(module) else {
        continue;
      };
      let found = target.defines.get(&item).into_iter();
      let found = found.chain(target.impls.get(&item)).flatten();
      let module = *files.get_key_value(module).expect("found").0;
      for &j in found {
        if let Some(names) = target.own.get(&j) {
          if !names.iter().any(|n| mentioned.contains(n)) {
            for name in names {
              waiting.entry(name.clone()).or_default().push((module, j));
            }
            continue;
          }
        }
        let k = keep.get_mut(module).expect("each file");
        if !k[j] {
          k[j] = true;
          work.push((Some(module), j));
        }
      }
    }
    // A `use x::*` brings in all of `x`.
    for glob in globs {
      if let Some((module, target)) = files.get_key_value(glob) {
        let k = keep.get_mut(module).expect("each file");
        for (j, kept) in k.iter_mut().enumerate().take(target.stmts.len()) {
          if !*kept {
            *kept = true;
            work.push((Some(module), j));
          }
        }
      }
    }
  }
  keep
    .into_iter()
    .map(|(name, k)| (name.to_string(), k))
    .collect()
}

/// `root`'s statements other than `use`s, with what they define and import.
fn file<'a>(root: &ast::Root, imports: &'a Imports, linked: &FxHashSet<&str>) -> File<'a> {
  let mut f = File {
    stmts: Vec::new(),
    defines: FxHashMap::default(),
    impls: FxHashMap::default(),
    by_method: FxHashMap::default(),
    own: FxHashMap::default(),
    imported: FxHashMap::default(),
    globs: Vec::new(),
    imports,
    modules: FxHashMap::default(),
  };
  for node in root.syntax().children() {
    let Some(stmt) = ast::Stmt::cast(node.clone()) else {
      continue;
    };
    if let ast::Stmt::Use(u) = &stmt {
      let path = u.path().map(|p| p.segments()).unwrap_or_default();
      let module = module_named(&path.join("::"), imports, linked);
      if let Some(module) = module {
        if u.path().is_some_and(|p| p.is_glob()) {
          f.globs.push(module.clone());
        }
        for (item, local) in u.imports() {
          f.imported.insert(local, (module.clone(), item));
        }
        if u.is_whole() {
          if let Some(name) = path.last() {
            f.modules.insert(name.clone(), path.join("::"));
          }
        }
      }
      continue;
    }
    let i = f.stmts.len();
    let named = |t: Option<syntax::SyntaxToken>| t.map(|t| t.text().to_string());
    let name = match &stmt {
      ast::Stmt::FunctionDef(d) => named(d.name()),
      ast::Stmt::StructDef(d) => named(d.name()),
      ast::Stmt::EnumDef(d) => named(d.name()),
      ast::Stmt::TraitDef(d) => named(d.name()),
      ast::Stmt::VariableDef(d) => named(d.name()),
      ast::Stmt::ImplDef(d) => {
        if let Some(ty) = named(d.target_type()) {
          f.impls.entry(ty).or_default().push(i);
        }
        if d.trait_name().is_none() {
          let names = d.methods().filter_map(|m| m.function_def()?.name());
          let names: Vec<String> = names.map(|t| t.text().to_string()).collect();
          if !names.iter().any(|n| CALLED_UNWRITTEN.contains(&n.as_str())) {
            f.own.insert(i, names);
          }
        }
        None
      }
      _ => None,
    };
    if let Some(name) = name {
      f.defines.entry(name).or_default().push(i);
    }
    f.stmts.push(node);
  }
  // Each impl of the module's own trait for a type that isn't its own, by the methods its
  // trait declares and it defines (the same names, once the impl is checked).
  let mut by_method: Vec<(String, usize)> = Vec::new();
  for (i, node) in f.stmts.iter().enumerate() {
    let Some(ast::Stmt::ImplDef(d)) = ast::Stmt::cast(node.clone()) else {
      continue;
    };
    let (Some(trait_name), Some(ty)) = (d.trait_name(), d.target_type()) else {
      continue;
    };
    if f.defines.contains_key(ty.text()) {
      continue;
    }
    let Some(trait_def) = own_trait(&f, trait_name.text()) else {
      continue;
    };
    let names = trait_def
      .methods()
      .filter_map(|m| m.name())
      .chain(d.methods().filter_map(|m| m.function_def()?.name()))
      .map(|t| t.text().to_string());
    by_method.extend(names.map(|name| (name, i)));
    by_method.push((format!("trait {}", trait_name.text()), i));
  }
  for (name, i) in by_method {
    if let Some(trait_name) = name.strip_prefix("trait ") {
      f.impls.entry(trait_name.to_string()).or_default().push(i);
      continue;
    }
    let at = f.by_method.entry(name).or_default();
    if !at.contains(&i) {
      at.push(i);
    }
  }
  f
}

/// The trait `name` the file itself defines, if it does.
fn own_trait(f: &File, name: &str) -> Option<ast::stmt::TraitDef> {
  f.defines
    .get(name)?
    .iter()
    .find_map(|&j| match ast::Stmt::cast(f.stmts[j].clone()) {
      Some(ast::Stmt::TraitDef(t)) => Some(t),
      _ => None,
    })
}

/// The linked module a module path written in a file names, if it's one.
fn module_named(written: &str, imports: &Imports, linked: &FxHashSet<&str>) -> Option<String> {
  match imports.get(written) {
    Some(name) => Some(name.clone()),
    None => linked.contains(written).then(|| written.to_string()),
  }
}

/// Whether `stmt`, of `f`, is kept whatever refers to it: it runs when the program starts,
/// is an impl for a type that isn't the module's own, or takes the prelude's place.
fn runs_or_stays(f: &File, stmt: &SyntaxNode) -> bool {
  match ast::Stmt::cast(stmt.clone()) {
    // C calls what's exported, and holds the types (docs/design/ffi.md, phase 4).
    Some(ast::Stmt::FunctionDef(d)) if d.export().is_some() => true,
    Some(ast::Stmt::ExportType(_)) => true,
    Some(ast::Stmt::FunctionDef(d)) => d
      .name()
      .is_some_and(|n| crate::prelude::ITEMS.contains(&n.text())),
    Some(ast::Stmt::StructDef(d)) => d
      .name()
      .is_some_and(|n| crate::prelude::ITEMS.contains(&n.text())),
    Some(ast::Stmt::EnumDef(d)) => d
      .name()
      .is_some_and(|n| crate::prelude::ITEMS.contains(&n.text())),
    Some(ast::Stmt::TraitDef(d)) => d
      .name()
      .is_some_and(|n| crate::prelude::ITEMS.contains(&n.text())),
    // A `let` of a function is an item; of anything else (or a pattern), it runs.
    Some(ast::Stmt::VariableDef(d)) => {
      d.name().is_none() || !matches!(d.value(), Some(ast::Expr::Function(_)))
    }
    Some(ast::Stmt::ImplDef(d)) => match d.target_type() {
      Some(ty) => {
        !f.defines.contains_key(ty.text())
          && !d
            .trait_name()
            .is_some_and(|t| own_trait(f, t.text()).is_some())
      }
      None => true,
    },
    _ => true,
  }
}

/// Every name and path written in `node`, but a field's or a method's after a `.`: each
/// path's segments, in order. And the names after a `.`: the fields and methods.
fn paths(node: &SyntaxNode) -> (Vec<Vec<String>>, Vec<String>) {
  let mut paths = Paths::default();
  // The tree's own data, read in place: cheaper than a cursor for each node.
  paths.node(&node.green());
  if !paths.current.is_empty() {
    paths.out.push(paths.current);
  }
  (paths.out, paths.after_periods)
}

#[derive(Default)]
struct Paths {
  out: Vec<Vec<String>>,
  /// The names after a `.`.
  after_periods: Vec<String>,
  current: Vec<String>,
  /// Whether the last token was `::` (the path goes on), or `.` (a field's name follows).
  after_colons: bool,
  after_period: bool,
}

impl Paths {
  fn node(&mut self, green: &rowan::GreenNodeData) {
    for child in green.children() {
      match child {
        rowan::NodeOrToken::Node(n) => self.node(n),
        rowan::NodeOrToken::Token(t) => {
          self.token(syntax::Duckstruct::kind_from_raw(t.kind()), t.text())
        }
      }
    }
  }

  fn token(&mut self, kind: SyntaxKind, text: &str) {
    match kind {
      SyntaxKind::Whitespace | SyntaxKind::Comment => {}
      SyntaxKind::Identifier | SyntaxKind::RootPath => {
        if self.after_colons && !self.current.is_empty() {
          self.current.push(text.to_string());
        } else {
          if !self.current.is_empty() {
            self.out.push(std::mem::take(&mut self.current));
          }
          if self.after_period {
            self.after_periods.push(text.to_string());
          } else {
            self.current.push(text.to_string());
          }
        }
        self.after_colons = false;
        self.after_period = false;
      }
      SyntaxKind::DoubleColon => self.after_colons = true,
      // `re"..."` calls the `regex` module's `__literal` (see `Database::lower_regex`).
      SyntaxKind::Regex => {
        if !self.current.is_empty() {
          self.out.push(std::mem::take(&mut self.current));
        }
        self
          .out
          .push(vec!["regex".to_string(), "__literal".to_string()]);
        self.after_colons = false;
        self.after_period = false;
      }
      _ => {
        self.after_colons = false;
        self.after_period = kind == SyntaxKind::Period;
        if !self.current.is_empty() {
          self.out.push(std::mem::take(&mut self.current));
        }
      }
    }
  }
}

/// The items `path`, written in `f` (the module `at`, or the program), may name.
fn resolve<'f>(
  f: &File,
  at: Option<&'f str>,
  path: &[String],
  files: &'f FxHashMap<&str, File>,
  out: &mut Vec<(&'f str, String)>,
) {
  let first = &path[0];
  if let Some(module) = at {
    if f.defines.contains_key(first) {
      out.push((module, first.clone()));
    }
  }
  if let Some((module, item)) = f.imported.get(first) {
    if let Some((name, _)) = files.get_key_value(module.as_str()) {
      out.push((name, item.clone()));
    }
  }
  for k in 1..path.len() {
    let written = path[..k].join("::");
    let written = f.modules.get(&written).cloned().unwrap_or(written);
    let module = f
      .imports
      .get(&written)
      .map(String::as_str)
      .unwrap_or(&written);
    if let Some((name, _)) = files.get_key_value(module) {
      out.push((name, path[k].clone()));
      return;
    }
  }
}

/// The methods the compiler calls where none is written: at the end of a `with let`, for an
/// error nothing handles, and for a value in a string.
const CALLED_UNWRITTEN: [&str; 3] = ["close", "message", "to_string"];

/// Whether `method` is one the linker writes functions for (`Shape::from_json`).
fn writes_for(method: &str) -> bool {
  crate::decode::METHODS.contains(&method)
    || method == crate::rows::METHOD
    || crate::tables::METHODS.contains(&method)
}

#[cfg(test)]
mod tests {
  use crate::link::{link_reached, Imports, Module};
  use crate::{Database, Stmt};

  fn root(source: &str) -> ast::Root {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    ast::Root::cast(parse.syntax()).unwrap()
  }

  /// `program` linked with `modules` (name, source), lowering what it may reach.
  fn linked(program: &str, modules: &[(&str, &str)]) -> (Database, Vec<crate::LinkProblem>) {
    let modules = modules
      .iter()
      .map(|(name, source)| Module {
        name: name.to_string(),
        root: root(source),
        imports: Imports::default(),
      })
      .collect();
    link_reached(root(program), &Imports::default(), modules)
  }

  /// The modules' items lowered, and the types their impls are for.
  fn lowered(db: &Database) -> Vec<String> {
    db.defs_iter()
      .into_iter()
      .filter_map(|(name, stmt)| match stmt {
        Stmt::ImplDef {
          for_type, methods, ..
        } => {
          let from_module = methods
            .first()
            .is_some_and(|m| db.module_of(m.value).is_some());
          from_module.then(|| format!("impl for {for_type}"))
        }
        _ => name.contains('/').then(|| name.clone()),
      })
      .collect()
  }

  const SHAPES: &str = "
f square(x) = x * x
pub f ring(outer, inner) = square(outer) - square(inner)
pub f unused(x) = x
";

  #[test]
  fn only_what_may_be_reached_is_lowered() {
    let (db, problems) = linked(
      "use shapes::{ ring }\nprint(ring(2, 1))",
      &[("shapes", SHAPES)],
    );
    assert_eq!(problems, vec![]);
    assert_eq!(lowered(&db), vec!["shapes/square", "shapes/ring"]);
  }

  #[test]
  fn an_impl_of_a_types_own_methods_is_lowered_once_one_is_named() {
    let shapes = "
pub struct Shape { size: number }
impl Shape { f new(size) = Shape { size } }
impl Shape { f area(self) = square(self.size) }
impl Shape { f round(self) = self.halved() }
impl Shape { f halved(self) = self.size / 2 }
impl Shape { f close(self) = 0 }
f square(x) = x * x
";
    let impls = |program: &str| {
      let program = format!("use shapes::{{ Shape }}\nlet s = Shape::new(1)\n{program}");
      let (db, problems) = linked(&program, &[("shapes", shapes)]);
      assert_eq!(problems, vec![]);
      let left_out = db.left_out.iter();
      let left_out: Vec<String> = left_out
        .map(|m| format!("{}.{} {}", m.ty, m.name, m.takes_self))
        .collect();
      (lowered(&db), left_out)
    };
    // `close` stays: `with let` calls it where it isn't written.
    let (kept, left_out) = impls("print(1)");
    assert!(!kept.contains(&"shapes/square".to_string()), "{kept:?}");
    assert_eq!(
      left_out,
      [
        "shapes/Shape.area true",
        "shapes/Shape.round true",
        "shapes/Shape.halved true"
      ]
    );
    // What a kept one names is kept too, also one written before it.
    assert_eq!(impls("print(s.round())").1, ["shapes/Shape.area true"]);
    let (kept, left_out) = impls("print(s.area())");
    assert!(kept.contains(&"shapes/square".to_string()), "{kept:?}");
    assert_eq!(
      left_out,
      ["shapes/Shape.round true", "shapes/Shape.halved true"]
    );
    // Any use of the name will do, as the walk doesn't know what it's of.
    assert_eq!(impls("let halved = 1").1.len(), 2);
  }

  #[test]
  fn what_isnt_lowered_can_still_be_imported() {
    let (db, problems) = linked(
      "use shapes::{ unused, ring }\nprint(1)",
      &[("shapes", SHAPES)],
    );
    assert_eq!(problems, vec![]);
    assert_eq!(lowered(&db), Vec::<String>::new());
    let (_, problems) = linked("use shapes::{ square }\nprint(1)", &[("shapes", SHAPES)]);
    assert!(
      matches!(problems.as_slice(), [crate::LinkProblem::Private { .. }]),
      "{problems:?}"
    );
  }

  #[test]
  fn a_module_path_and_a_modules_import_are_followed() {
    let lib = "use shapes::{ ring }\npub f twice(x) = ring(x, 0) * 2\nf unused() = 1";
    let (db, problems) = linked("print(lib::twice(3))", &[("shapes", SHAPES), ("lib", lib)]);
    assert_eq!(problems, vec![]);
    assert_eq!(
      lowered(&db),
      vec!["shapes/square", "shapes/ring", "lib/twice"]
    );
  }

  #[test]
  fn an_impl_goes_with_its_type() {
    let module = "
pub enum Shape { Circle { r: number }, Square { side: number } }
pub trait Area { f area(self): number; }
impl Area for Shape { f area(self) = 1 }
pub struct Point { x: number }
impl Area for Point { f area(self) = 0 }
impl Area for number { f area(self) = self }
";
    let (db, problems) = linked(
      "use shapes::{ Shape }\nprint((Shape::Circle { r: 1 }).area())",
      &[("shapes", module)],
    );
    assert_eq!(problems, vec![]);
    let lowered = lowered(&db);
    for name in [
      "shapes/Shape::Circle",
      "shapes/Area",
      "impl for shapes/Shape",
      "impl for number",
    ] {
      assert!(lowered.iter().any(|l| l == name), "{name} in {lowered:?}");
    }
    assert!(!lowered.iter().any(|l| l.contains("Point")), "{lowered:?}");
  }

  /// `math`'s `impl Math for number`: an impl of the module's own trait for a type that
  /// isn't its own goes with the trait, or with a call of one of its methods.
  #[test]
  fn an_impl_of_the_modules_own_trait_goes_with_a_call_or_the_trait() {
    let module = "
pub let pi = 3
pub trait Twice { f twice(self): number; }
impl Twice for number { f twice(self) = helper(self) }
f helper(x) = x * 2
";
    let has_impl = |program: &str| {
      let (db, problems) = linked(program, &[("nums", module)]);
      assert_eq!(problems, vec![]);
      lowered(&db).iter().any(|l| l == "impl for number")
    };
    assert!(!has_impl("use nums::{ pi }\nprint(pi)"));
    assert!(!has_impl("use nums::{ Twice }\nprint(1)"));
    assert!(has_impl("use nums::{ Twice }\nprint((2).twice())"));
    assert!(has_impl("use nums::{ Twice }\nf g(x: Twice) = 1\nprint(1)"));
    let (db, _) = linked(
      "use nums::{ Twice }\nprint((2).twice())",
      &[("nums", module)],
    );
    assert!(lowered(&db).iter().any(|l| l == "nums/helper"));
  }

  /// The functions written for `from_json` use the module's items by name.
  #[test]
  fn a_method_the_linker_writes_keeps_its_module_whole() {
    let json = "pub f parse(s) = s\nf __helper() = 1";
    let program = "struct P { x: number }\nprint(P::from_json(\"{}\"))";
    let (db, _) = linked(program, &[("json", json)]);
    assert!(lowered(&db).iter().any(|l| l == "json/__helper"));
    let (db, _) = linked("print(1)", &[("json", json)]);
    assert_eq!(lowered(&db), Vec::<String>::new());
  }
}
