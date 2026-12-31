//! Linking: a program's modules lowered into its HIR before it's checked, so the program is
//! checked and compiled as one whole (see docs/design/modules.md).
//!
//! A module's items get qualified names (`lib/shapes/square` for `square` in
//! `lib::shapes`), so two modules' items never clash and a program can't name one it
//! didn't import: nobody can write `/` in a name. The module's references to its own
//! items, and its imports, are renamed to match, except where a local name shadows them.
//! A program's own items keep their names; its imports are renamed the same way.

use std::cell::RefCell;

use data_structures::{FxHashMap, FxHashSet};

use syntax::TextRange;

use crate::db::{TopLevel, Written};
use crate::expr::{CaseStep, Piece};
use crate::pat::Pat;
use crate::stmt::Stmt;
use crate::ty::TypeExpr;
use crate::{Database, DatabaseIdx, Expr, Tests};

/// A module to link: its name in the linked program (`lib::shapes`, `math`), its syntax,
/// and what the paths its `use`s write name (see [`Imports`]).
pub struct Module {
  pub name: String,
  pub root: ast::Root,
  pub imports: Imports,
}

/// The module each path a file's `use`s write stands for, by its name in the linked
/// program. Paths are relative to the file, so one path can mean different modules in two
/// files (`shapes` beside each), and two paths the same module. A path that isn't here is
/// the module's name itself.
pub type Imports = FxHashMap<String, String>;

/// Statements of modules, by the modules' names: which of each file's they are, its `use`s not
/// counted.
pub type Unreached = FxHashMap<String, FxHashSet<usize>>;

/// Where a problem is: a module (by name), or the program (`None`), and the span in it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Location {
  pub module: Option<String>,
  pub span: TextRange,
}

/// An import that can't be linked.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LinkProblem {
  /// The module has no item of that name.
  NotFound {
    module: String,
    item: String,
    at: Location,
  },
  /// The item isn't `pub`.
  Private {
    module: String,
    item: String,
    at: Location,
  },
  /// `ty::decode`, `ty::from_row` or the like for a type that doesn't have that
  /// conversion, and why.
  Unconvertible {
    ty: String,
    conversion: Conversion,
    reason: String,
    at: Location,
  },
}

impl LinkProblem {
  /// The module it's in, if that isn't the program.
  fn module(&self) -> Option<&str> {
    let (LinkProblem::NotFound { at, .. }
    | LinkProblem::Private { at, .. }
    | LinkProblem::Unconvertible { at, .. }) = self;
    at.module.as_deref()
  }
}

/// A conversion written from a type's declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Conversion {
  /// `ty::decode` and `ty::from_json`.
  FromJson,
  /// `ty::encode` and `ty::to_json`.
  ToJson,
  /// `ty::from_row`.
  FromRow,
  /// `ty::to_table` and `ty::from_table`.
  Table,
}

/// `name`, an item of `module`, as it's called in a linked program.
pub fn qualified(module: &str, name: &str) -> String {
  format!("{}/{}", module.replace("::", "/"), name)
}

/// What the name of each block that defines types starts with, before its number (see
/// [`Database::blocks`]).
const BLOCK: &str = "__block";

/// The module that declares the item a linked program calls `name` (`lib/shapes`): `None` for
/// the program's own, and in a block or not.
pub fn module_of_item(name: &str) -> Option<&str> {
  let (owner, _) = name.rsplit_once('/')?;
  match owner.rsplit_once('/') {
    Some((module, block)) if block.starts_with(BLOCK) => Some(module),
    None if owner.starts_with(BLOCK) => None,
    _ => Some(owner),
  }
}

/// Whether `name` is an item of a block, as a linked program calls it.
fn is_in_block(name: &str) -> bool {
  let owner = name.rsplit_once('/').map_or("", |(owner, _)| owner);
  owner
    .rsplit('/')
    .next()
    .is_some_and(|b| b.starts_with(BLOCK))
}

/// An item's own name, without the module a linked program qualifies it with:
/// `lib/shapes/square` is `square`. Any other name is itself.
pub fn own_name(name: &str) -> &str {
  let own = name.rsplit('/').next().unwrap_or(name);
  // The native backend names a `Ptr`'s layout for what it's to as well (`Ptr<i32>`).
  own.split('<').next().unwrap_or(own)
}

/// What the built-in `Map` is called where a program's own `Map` mustn't be meant: in its
/// modules, and by impls for every map.
pub const MAP: &str = "__ds_map";

/// The same for the built-in `Channel` (docs/design/channels.md).
pub const CHANNEL: &str = "__ds_channel";

/// What a module gives: each of its items' qualified name and whether it's `pub`.
#[derive(Default)]
struct Exports {
  items: FxHashMap<String, (String, bool)>,
}

/// `program` (whose `use`s name modules as `imports` says) with `modules` (in dependency
/// order: each after the modules it uses) lowered into it, then the prelude. The program's
/// `uses` are kept, for what still reads them.
pub fn link(
  program: ast::Root,
  imports: &Imports,
  modules: Vec<Module>,
) -> (Database, Vec<LinkProblem>) {
  let kept = Unreached::default();
  link_as(program, imports, modules, None, false, Tests::LeftOut, kept)
}

/// `link`, for running the program's tests or benchmarks, or checking them too.
pub fn link_tests(
  program: ast::Root,
  imports: &Imports,
  modules: Vec<Module>,
  tests: Tests,
) -> (Database, Vec<LinkProblem>) {
  let prune = !tests.is_run();
  let kept = Unreached::default();
  link_as(program, imports, modules, None, prune, tests, kept)
}

/// `link`, lowering only the modules' items the program may reach (`crate::prune`): the
/// rest aren't lowered, though `use`s still find them. `Database::keep_reached` then
/// leaves out what isn't reached of what is.
pub fn link_reached(
  program: ast::Root,
  imports: &Imports,
  modules: Vec<Module>,
) -> (Database, Vec<LinkProblem>) {
  let kept = Unreached::default();
  link_as(program, imports, modules, None, true, Tests::LeftOut, kept)
}

/// `modules` linked with no program, for the statements `unreached` of theirs (which a program that uses
/// them doesn't reach) to be checked: those, and what they may reach.
pub fn link_unreached(modules: Vec<Module>, unreached: &Unreached) -> (Database, Vec<LinkProblem>) {
  let nothing = ast::Root::cast(parser::parse("").syntax()).expect("a root");
  link_as(
    nothing,
    &Imports::default(),
    modules,
    None,
    true,
    Tests::LeftOut,
    unreached.clone(),
  )
}

/// `link`, for the standard library module named `module` checked on its own with the
/// modules it uses: it may declare `opaque struct`s, and gets its own part of the prelude
/// (`net`'s `NetError`) whether or not it uses itself, as `lower_standard_library` does.
pub fn link_standard_library(
  program: ast::Root,
  module: &str,
  imports: &Imports,
  modules: Vec<Module>,
) -> (Database, Vec<LinkProblem>) {
  link_as(
    program,
    imports,
    modules,
    Some(module),
    false,
    Tests::LeftOut,
    Unreached::default(),
  )
}

fn link_as(
  program: ast::Root,
  imports: &Imports,
  modules: Vec<Module>,
  standard_library: Option<&str>,
  prune: bool,
  tests: Tests,
  kept: Unreached,
) -> (Database, Vec<LinkProblem>) {
  // The modules' code means the prelude's items, also one the program's own hides.
  let mut db = Database::default();
  db.redefined = crate::prelude::Redefined::by(&program);
  let mut exports: FxHashMap<String, Exports> = FxHashMap::default();
  let mut problems = Vec::new();
  // The modules used, by the program or a module: those with a part of the prelude add it.
  let mut used: Vec<String> = Vec::new();
  // What the `json` and `sqlite` modules' own code calls its items, for the functions
  // written into them.
  let mut module_names: FxHashMap<String, FxHashMap<String, String>> = FxHashMap::default();
  // Each module's statements, added once the functions they and the program ask for are
  // written: those go right after their module, ahead of any use.
  let mut linked_stmts: Vec<(String, Vec<TopLevel>)> = Vec::new();
  // The modules' functions and `let`s, by their qualified names: what isn't a type.
  let mut values: FxHashSet<String> = FxHashSet::default();
  // The parts of the prelude that each module has when it's checked by itself.
  let mut parts_of: Vec<(String, Vec<String>)> = Vec::new();
  let mut lowered = if prune {
    crate::prune::reached(&program, imports, &modules, &kept)
  } else {
    FxHashMap::default()
  };
  db.kept = kept;
  for module in modules {
    used.push(module.name.clone());
    let mistakes = db.mistakes();
    // A module's references aren't the program's: hover and go to definition look up
    // the program's spans, which a module's would overlap.
    let refs = std::mem::take(&mut db.ref_expr_hir_idx_by_span);
    let start = db.next_expr();
    // A module's `opaque`s were reported when it was checked on its own (a standard
    // library module may have them).
    db.standard_library = true;
    let redefined = crate::prelude::Redefined::by(&module.root);
    let keep = lowered.remove(&module.name);
    let not_lowered = keep.iter().flatten().enumerate();
    let not_lowered: FxHashSet<usize> = not_lowered.filter(|(_, k)| !**k).map(|(i, _)| i).collect();
    if !not_lowered.is_empty() {
      db.unreached.insert(module.name.clone(), not_lowered);
    }
    let functions = module.root.stmts().filter_map(|stmt| match stmt {
      ast::Stmt::FunctionDef(d) => d.name(),
      ast::Stmt::VariableDef(d) => d.name(),
      _ => None,
    });
    values.extend(functions.map(|name| qualified(&module.name, name.text())));
    // (One that a type of the file's has too is that, where it's a type that's meant.)
    let types = module.root.stmts().filter_map(|stmt| match stmt {
      ast::Stmt::StructDef(d) => d.name(),
      ast::Stmt::EnumDef(d) => d.name(),
      ast::Stmt::TraitDef(d) => d.name(),
      _ => None,
    });
    for name in types {
      values.remove(&qualified(&module.name, name.text()));
    }
    let left_out = left_out(&module.root, keep.as_deref());
    let methods = methods_left_out(&module.root, keep.as_deref());
    db.left_out.extend(methods.into_iter().map(|m| LeftOut {
      ty: qualified(&module.name, &m.ty),
      ..m
    }));
    let (stmts, uses) = lower_items(&mut db, module.root, keep.as_deref());
    db.standard_library = false;
    db.linked.push((module.name.clone(), start..db.next_expr()));
    db.ref_expr_hir_idx_by_span = refs;
    used.extend(uses.iter().filter_map(|u| u.path.first().cloned()));

    let mut names = db.redefined.hidden.clone();
    // The program may have a `Map` of its own, which isn't what a module means by it.
    names.insert("Map".to_string(), MAP.to_string());
    names.insert("Channel".to_string(), CHANNEL.to_string());
    let mut given = Exports::default();
    // An item declared as the prelude's is the prelude's, for what imports it too.
    let prelude_name = |name: &str| db.prelude_name(name).to_string();
    let stmts: Vec<(Option<usize>, Stmt)> = stmts
      .into_iter()
      .filter(|(_, stmt)| {
        let Some((name, public)) = item_name(stmt) else {
          return true;
        };
        let item = name.split("::").next().unwrap_or(&name);
        if !redefined.replaced.contains(item) {
          return true;
        }
        given
          .items
          .insert(item.to_string(), (prelude_name(item), public));
        let its = (prelude_name(&name), public);
        given.items.insert(name, its);
        false
      })
      .collect();
    db.redefined_in.insert(module.name.clone(), redefined);
    for (_, stmt) in &stmts {
      let Some((name, public)) = item_name(stmt) else {
        continue;
      };
      let q = qualified(&module.name, &name);
      // An enum is its variants (`Shape::Circle`): the enum's own name too. (A type's
      // function, `Shape::unit`, is a function: its type is an item of its own.)
      if let Some((enum_name, _)) = name
        .split_once("::")
        .filter(|_| matches!(stmt, Stmt::StructDef { .. }))
      {
        let qe = qualified(&module.name, enum_name);
        names.insert(enum_name.to_string(), qe.clone());
        given.items.insert(enum_name.to_string(), (qe, public));
      }
      names.insert(name.clone(), q.clone());
      given.items.insert(name, (q, public));
    }
    // What wasn't lowered can still be imported, and named (should anything kept turn
    // out to name it, the check says it isn't defined).
    for (name, public) in left_out {
      let q = qualified(&module.name, &name);
      names.entry(name.clone()).or_insert_with(|| q.clone());
      given.items.entry(name).or_insert((q, public));
    }
    let mut renamer = Renamer {
      values: &values,
      own: names.keys().cloned().collect(),
      names,
      exports: &exports,
      imports: &module.imports,
      imported: FxHashSet::default(),
      modules: FxHashMap::default(),
      used: FxHashSet::default(),
      scopes: Vec::new(),
      at: Some(module.name.clone()),
      problems: &mut problems,
      unresolved: RefCell::default(),
    };
    renamer.import(&uses);
    db.lower_pending_exports(Some(&module.name), renamer.names.clone());
    if matches!(module.name.as_str(), "json" | "sqlite" | "dataframe") {
      module_names.insert(module.name.clone(), renamer.names.clone());
    }
    let imported = std::mem::take(&mut renamer.imported);
    db.imported.insert(Some(module.name.clone()), imported);
    let written = db.linked.len() - 1;
    let stmts: Vec<TopLevel> = stmts
      .into_iter()
      .map(|(at, stmt)| {
        let written = Written {
          module: written,
          at,
        };
        TopLevel {
          written: Some(written),
          ..top_level(renamer.top_level(&mut db, stmt))
        }
      })
      .collect();
    let unresolved = renamer.unresolved.take();
    linked_stmts.push((module.name.clone(), stmts));
    if db.forget_mistakes(mistakes) {
      db.suspects.insert(module.name.clone());
    }
    parts_of.push((module.name.clone(), parts_used(&db, &used)));
    db.unresolved.insert(module.name.clone(), unresolved);
    exports.insert(module.name, given);
  }

  db.standard_library = standard_library.is_some();
  db.tests = tests;
  let (stmts, uses) = lower_items(&mut db, program, None);
  db.tests = Tests::LeftOut;
  db.standard_library = false;
  used.extend(uses.iter().filter_map(|u| u.path.first().cloned()));
  used.extend(standard_library.map(str::to_string));
  let own: FxHashSet<String> = stmts
    .iter()
    .filter_map(|(_, stmt)| item_name(stmt))
    .map(|(name, _)| name)
    .collect();
  let types = stmts.iter().filter_map(|(_, stmt)| match stmt {
    Stmt::StructDef { name, .. } | Stmt::TraitDef { name, .. } | Stmt::Host { name, .. } => {
      Some(name.split("::").next().unwrap_or(name).to_string())
    }
    _ => None,
  });
  let own_types: FxHashSet<String> = types.collect();
  let mut renamer = Renamer {
    values: &values,
    own: own.clone(),
    names: FxHashMap::default(),
    exports: &exports,
    imports,
    imported: FxHashSet::default(),
    modules: FxHashMap::default(),
    used: FxHashSet::default(),
    scopes: Vec::new(),
    at: None,
    problems: &mut problems,
    unresolved: RefCell::default(),
  };
  renamer.import(&uses);
  let imported = std::mem::take(&mut renamer.imported);
  db.imported.insert(None, imported);
  // The program's own items win over what it imports.
  renamer.names.retain(|name, _| !own.contains(name));
  db.lower_pending_exports(None, renamer.names.clone());
  let stmts: Vec<TopLevel> = stmts
    .into_iter()
    .map(|(_, stmt)| top_level(renamer.top_level(&mut db, stmt)))
    .collect();
  let structs: Vec<crate::decode::StructInfo> = linked_stmts
    .iter()
    .flat_map(|(_, s)| s.iter())
    .chain(&stmts)
    .filter_map(|stmt| match &stmt.stmt {
      Stmt::StructDef {
        name,
        type_params,
        fields,
        opaque,
        ..
      } => Some((name.clone(), type_params.clone(), fields.clone(), *opaque)),
      _ => None,
    })
    .collect();
  let generated = link_generated(&mut db, &structs, module_names, &exports, &mut problems);
  let modules_end: usize = linked_stmts.iter().map(|(_, s)| s.len()).sum();
  let mut all: Vec<TopLevel> = Vec::new();
  let mut module_ends: FxHashMap<String, usize> = FxHashMap::default();
  for (name, module_stmts) in linked_stmts {
    all.extend(module_stmts);
    module_ends.insert(name, all.len());
  }
  all.extend(stmts);
  // Each generated function goes after its module and the types it converts, so before the
  // first statement after those. One that converts a type further on waits for it alone:
  // the others can be used before it.
  let mut type_ends: FxHashMap<&str, usize> = FxHashMap::default();
  for (i, stmt) in all.iter().enumerate() {
    if let Stmt::StructDef { name, .. } = &stmt.stmt {
      type_ends.insert(name, i + 1);
      if let Some((enum_name, _)) = name.split_once("::") {
        type_ends.insert(enum_name, i + 1);
      }
    }
  }
  let mut generated: Vec<(usize, Option<Stmt>)> = generated
    .into_iter()
    .flat_map(|g| {
      let module_end = module_ends.get(g.module).copied().unwrap_or(0);
      let places = places(&db, &g.stmts, module_end, &type_ends);
      places.into_iter().zip(g.stmts.into_iter().map(Some))
    })
    .collect();
  let count = all.len();
  let mut add_after = |db: &mut Database, i: usize| {
    for (after, stmt) in &mut generated {
      if *after == i {
        stmt.take().into_iter().for_each(|s| add(db, top_level(s)));
      }
    }
  };
  for (i, stmt) in all.into_iter().enumerate() {
    add_after(&mut db, i);
    // The program's result is its own last expression, not a module's.
    if i == modules_end {
      db.defs.shift_remove("");
    }
    add(&mut db, stmt);
  }
  add_after(&mut db, count);
  if modules_end == count {
    db.defs.shift_remove("");
  }
  for u in &uses {
    for (item, _) in &u.items {
      let path = u.path.iter().cloned().chain([item.clone()]).collect();
      db.uses.push((path, None));
    }
  }
  if db.has_extern {
    used.push("extern".to_string());
  }
  if db.has_extern_js {
    used.push("browser".to_string());
  }
  // A name that a module doesn't have, and the program does, or a part of the prelude that the module
  // hasn't by itself: there it means nothing.
  let all_parts = parts_used(&db, &used);
  let item = |name: &String| name.split("::").next().unwrap_or(name).to_string();
  let own_items: FxHashSet<String> = own.iter().map(item).collect();
  for (module, parts) in parts_of {
    let more = all_parts.iter().filter(|part| !parts.contains(part));
    let more: FxHashSet<String> = more.flat_map(|p| crate::prelude::items_of(p)).collect();
    let unresolved = &db.unresolved[&module];
    let mut values = unresolved.values.iter();
    let mut types = unresolved.types.iter();
    if values.any(|name| own_items.contains(name) || more.contains(name))
      || types.any(|name| own_types.contains(name) || more.contains(name))
    {
      db.suspects.insert(module);
    }
  }
  let in_modules = problems.iter().filter_map(LinkProblem::module);
  db.suspects.extend(in_modules.map(str::to_string));
  db.lower_prelude(&used);
  (db, problems)
}

/// The modules whose parts of the prelude a program has that's linked as far as `db` is, and uses `used`.
fn parts_used(db: &Database, used: &[String]) -> Vec<String> {
  let extern_c = db.has_extern.then_some("extern");
  let extern_js = db.has_extern_js.then_some("browser");
  let used = used.iter().map(String::as_str);
  let used: Vec<&str> = used.chain(extern_c).chain(extern_js).collect();
  let parts = crate::MODULE_PRELUDES.iter().map(|(module, _)| *module);
  let its = parts.filter(|part| Database::uses_part(&used, part));
  its.map(str::to_string).collect()
}

/// Where each of `stmts`, functions written for a module that ends at `module_end`, goes:
/// after every type that it, or a function it calls among them, refers to. `type_ends` is
/// where each type has been declared by.
fn places(
  db: &Database,
  stmts: &[Stmt],
  module_end: usize,
  type_ends: &FxHashMap<&str, usize>,
) -> Vec<usize> {
  let own: FxHashMap<String, usize> = stmts
    .iter()
    .enumerate()
    .filter_map(|(i, stmt)| item_name(stmt).map(|(name, _)| (name, i)))
    .collect();
  let mut places = vec![module_end; stmts.len()];
  let mut calls: Vec<Vec<usize>> = Vec::with_capacity(stmts.len());
  for (i, stmt) in stmts.iter().enumerate() {
    let mut names = Vec::new();
    db.stmt_refs(stmt, &mut names);
    for name in &names {
      places[i] = places[i].max(type_ends.get(name).copied().unwrap_or(0));
    }
    calls.push(
      names
        .iter()
        .filter_map(|name| own.get(*name).copied())
        .collect(),
    );
  }
  // They can call each other in a ring (a type with itself in it), so until nothing moves.
  loop {
    let mut moved = false;
    for (i, called) in calls.iter().enumerate() {
      let after = called.iter().map(|&c| places[c]).max().unwrap_or(0);
      if after > places[i] {
        places[i] = after;
        moved = true;
      }
    }
    if !moved {
      return places;
    }
  }
}

/// Functions written for the program's types, as `module`'s: each goes after the module's
/// own and those declaring the types it converts (`places`).
struct Generated {
  module: &'static str,
  stmts: Vec<Stmt>,
}

/// `Shape::decode`, `Shape::from_row` and the like wherever they're written: functions
/// written for them (`crate::decode`, as the `json` module's, `crate::rows`, as `sqlite`'s, and
/// `crate::tables`, as `dataframe`'s), each path then naming its function. One for a type that can't be converted
/// is reported, and names nothing. `module_names` is what each of those modules' own code
/// calls its items. (Without the module, only when the program isn't compiled, as in
/// tests, there's nothing to write them with.)
fn link_generated(
  db: &mut Database,
  structs: &[crate::decode::StructInfo],
  mut module_names: FxHashMap<String, FxHashMap<String, String>>,
  exports: &FxHashMap<String, Exports>,
  problems: &mut Vec<LinkProblem>,
) -> Vec<Generated> {
  let mut json: Vec<(DatabaseIdx, String, String)> = Vec::new();
  let mut rows: Vec<(DatabaseIdx, String, String)> = Vec::new();
  let mut tables: Vec<(DatabaseIdx, String, String)> = Vec::new();
  for (idx, expr) in db.exprs.iter() {
    if let Expr::PathRef { path, .. } = expr {
      if let [ty, method] = path.as_slice() {
        if crate::decode::METHODS.contains(&method.as_str()) {
          json.push((idx, ty.clone(), method.clone()));
        } else if method == crate::rows::METHOD {
          rows.push((idx, ty.clone(), method.clone()));
        } else if crate::tables::METHODS.contains(&method.as_str()) {
          tables.push((idx, ty.clone(), method.clone()));
        }
      }
    }
  }
  let mut out = Vec::new();
  if let Some(names) = module_names.remove("json").filter(|_| !json.is_empty()) {
    let mut requests: Vec<(String, String)> = Vec::new();
    for (_, ty, method) in &json {
      let request = (ty.clone(), method.clone());
      if !requests.contains(&request) {
        requests.push(request);
      }
    }
    let (decoders, undecodable) = crate::decode::generate(
      structs,
      crate::decode::Prelude {
        option: db.prelude_name("Option"),
        set: db.prelude_name("Set"),
      },
      &requests,
    );
    for (idx, ty, method) in &json {
      let writes = crate::decode::writes(method);
      if let Some((_, _, reason)) = undecodable.iter().find(|(t, w, _)| t == ty && *w == writes) {
        let conversion = if writes {
          Conversion::ToJson
        } else {
          Conversion::FromJson
        };
        let reason = why_unconvertible(ty, reason);
        problems.push(unconvertible(db, *idx, ty, conversion, reason));
      }
    }
    out.push(add_generated(db, "json", decoders, json, names, exports));
  }
  if let Some(names) = module_names.remove("sqlite").filter(|_| !rows.is_empty()) {
    let mut requests: Vec<String> = Vec::new();
    for (_, ty, _) in &rows {
      if !requests.contains(ty) {
        requests.push(ty.clone());
      }
    }
    let (readers, unreadable) =
      crate::rows::generate(structs, db.prelude_name("Option"), &requests);
    for (idx, ty, _) in &rows {
      if let Some((_, reason)) = unreadable.iter().find(|(t, _)| t == ty) {
        let reason = why_unconvertible(ty, reason);
        problems.push(unconvertible(db, *idx, ty, Conversion::FromRow, reason));
      }
    }
    out.push(add_generated(db, "sqlite", readers, rows, names, exports));
  }
  let names = module_names.remove("dataframe");
  if let Some(names) = names.filter(|_| !tables.is_empty()) {
    let mut requests: Vec<(String, String)> = Vec::new();
    for (_, ty, method) in &tables {
      let request = (ty.clone(), method.clone());
      if !requests.contains(&request) {
        requests.push(request);
      }
    }
    let (made, not_kept) = crate::tables::generate(structs, db.prelude_name("Option"), &requests);
    for (idx, ty, _) in &tables {
      if let Some((_, reason)) = not_kept.iter().find(|(t, _)| t == ty) {
        let reason = why_unconvertible(ty, reason);
        problems.push(unconvertible(db, *idx, ty, Conversion::Table, reason));
      }
    }
    out.push(add_generated(db, "dataframe", made, tables, names, exports));
  }
  out
}

/// Why `ty` can't be converted, where `reason` is what looking for it found.
fn why_unconvertible<'r>(ty: &str, reason: &'r str) -> &'r str {
  match is_in_block(ty) {
    true => "it's defined in a block, and only a type of the file's top level can be",
    false => reason,
  }
}

/// The problem with the path `idx`, asking for a `conversion` that `ty` doesn't have.
fn unconvertible(
  db: &mut Database,
  idx: DatabaseIdx,
  ty: &str,
  conversion: Conversion,
  reason: &str,
) -> LinkProblem {
  let span = db.exprs[idx].span();
  let module = db
    .linked
    .iter()
    .find(|(_, range)| range.contains(&u32::from(idx.into_raw())))
    .map(|(name, _)| name.clone());
  db.reported.insert(idx);
  LinkProblem::Unconvertible {
    ty: own_name(ty).to_string(),
    conversion,
    reason: reason.to_string(),
    at: Location { module, span },
  }
}

/// `decoders` lowered into `db` as `module`'s (whose own code calls its items `names`), and
/// each of the paths `at` naming the function written for it.
fn add_generated(
  db: &mut Database,
  module: &'static str,
  decoders: crate::decode::Decoders,
  at: Vec<(DatabaseIdx, String, String)>,
  mut names: FxHashMap<String, String>,
  exports: &FxHashMap<String, Exports>,
) -> Generated {
  let root = ast::Root::cast(parser::parse(&decoders.source).syntax()).expect("a root");
  let refs = std::mem::take(&mut db.ref_expr_hir_idx_by_span);
  let start = db.next_expr();
  let (stmts, _) = lower_items(db, root, None);
  let stmts: Vec<Stmt> = stmts.into_iter().map(|(_, stmt)| stmt).collect();
  db.linked.push((module.to_string(), start..db.next_expr()));
  db.ref_expr_hir_idx_by_span = refs;
  names.extend(decoders.types);
  for stmt in &stmts {
    if let Some((name, _)) = item_name(stmt) {
      names.insert(name.clone(), qualified(module, &name));
    }
  }
  let mut ignored = Vec::new();
  let mut renamer = Renamer {
    values: &FxHashSet::default(),
    names,
    exports,
    imports: &Imports::default(),
    imported: FxHashSet::default(),
    modules: FxHashMap::default(),
    used: FxHashSet::default(),
    own: FxHashSet::default(),
    scopes: Vec::new(),
    at: Some(module.to_string()),
    problems: &mut ignored,
    unresolved: RefCell::default(),
  };
  let stmts: Vec<Stmt> = stmts
    .into_iter()
    .map(|stmt| renamer.top_level(db, stmt))
    .collect();
  for (idx, ty, method) in at {
    if let Some(name) = decoders.entries.get(&(ty, method)) {
      if let Expr::PathRef { path, .. } = &mut db.exprs[idx] {
        *path = vec![qualified(module, name)];
      }
    }
  }
  Generated { module, stmts }
}

/// A `use` statement: the module's path, the names it imports (each as the module has it,
/// and as it's called here), whether it's the module itself (`use helper`), and where it's
/// written.
struct Use {
  path: Vec<String>,
  items: Vec<(String, String)>,
  whole: bool,
  span: TextRange,
}

/// A module's (or the program's) top-level statements, lowered into `db` but not yet
/// added to it, and its `use` statements.
/// `root`'s statements, lowered, each with which of those of the file other than `use`s it's from
/// (`None` for what's made for them all), and its `use`s. With `keep`, only those it says to (in order).
fn lower_items(
  db: &mut Database,
  root: ast::Root,
  keep: Option<&[bool]>,
) -> (Vec<(Option<usize>, Stmt)>, Vec<Use>) {
  db.check_foreign_names(&root);
  db.forget_type_functions();
  let mut stmts = Vec::new();
  let mut uses = Vec::new();
  // When they're what's run, after everything they can use.
  let mut tests = Vec::new();
  let mut i = 0;
  for stmt in root.stmts() {
    if let ast::Stmt::Use(u) = &stmt {
      uses.push(Use {
        path: u.path().map(|p| p.segments()).unwrap_or_default(),
        items: u.imports(),
        whole: u.is_whole(),
        span: u.span(),
      });
      continue;
    }
    let at = i;
    i += 1;
    if keep.is_some_and(|k| !k[at]) {
      continue;
    }
    if db.tests.is_run() {
      if let ast::Stmt::Test(_) | ast::Stmt::Bench(_) = stmt {
        tests.extend(db.lower_stmts(stmt).into_iter().map(|s| (Some(at), s)));
        continue;
      }
      if let ast::Stmt::Expr(_) | ast::Stmt::Guard(_) = stmt {
        continue;
      }
    }
    stmts.extend(db.lower_stmts(stmt).into_iter().map(|s| (Some(at), s)));
  }
  stmts.extend(tests);
  // The file's regex literals' patterns, compiled before anything uses them.
  let regexes = db.take_regex_lets().into_iter().map(|s| (None, s));
  (regexes.chain(stmts).collect(), uses)
}

/// The items of `root` that `keep` leaves out, each with whether it's `pub`: an enum, and
/// each of its variants (`Shape::Circle`).
fn left_out(root: &ast::Root, keep: Option<&[bool]>) -> Vec<(String, bool)> {
  let Some(keep) = keep else {
    return Vec::new();
  };
  let mut out = Vec::new();
  let named = |t: Option<syntax::SyntaxToken>| t.map(|t| t.text().to_string());
  let items = root.stmts().filter(|s| !matches!(s, ast::Stmt::Use(_)));
  for (stmt, kept) in items.zip(keep) {
    if *kept {
      continue;
    }
    match stmt {
      ast::Stmt::FunctionDef(d) => out.extend(named(d.name()).map(|n| (n, d.is_pub()))),
      ast::Stmt::StructDef(d) => out.extend(named(d.name()).map(|n| (n, d.is_pub()))),
      ast::Stmt::TraitDef(d) => out.extend(named(d.name()).map(|n| (n, d.is_pub()))),
      ast::Stmt::VariableDef(d) => out.extend(named(d.name()).map(|n| (n, d.is_pub()))),
      ast::Stmt::EnumDef(d) => {
        if let Some(name) = named(d.name()) {
          for v in d.variants() {
            if let Some(variant) = named(v.name()) {
              out.push((format!("{}::{}", name, variant), d.is_pub()));
            }
          }
          out.push((name, d.is_pub()));
        }
      }
      _ => {}
    }
  }
  out
}

/// A function or method of a type's own that the program has no use of, and so isn't lowered:
/// for a message that says what the type has.
#[derive(Debug)]
pub struct LeftOut {
  /// The type, as linked (`dataframe/DataFrame`).
  pub ty: String,
  pub name: String,
  pub takes_self: bool,
}

/// Those in the impls of `root` that `keep` leaves out.
fn methods_left_out(root: &ast::Root, keep: Option<&[bool]>) -> Vec<LeftOut> {
  let mut out = Vec::new();
  let items = root.stmts().filter(|s| !matches!(s, ast::Stmt::Use(_)));
  for (stmt, kept) in items.zip(keep.unwrap_or_default()) {
    let ast::Stmt::ImplDef(d) = stmt else {
      continue;
    };
    if *kept || d.trait_name().is_some() {
      continue;
    }
    let Some(ty) = d.target_type() else { continue };
    out.extend(d.methods().filter_map(|m| {
      let function = m.function_def()?;
      Some(LeftOut {
        ty: ty.text().to_string(),
        name: function.name()?.text().to_string(),
        takes_self: function.param_names().first().is_some_and(|p| p == "self"),
      })
    }));
  }
  out
}

/// `stmt`, with the name it defines.
fn top_level(stmt: Stmt) -> TopLevel {
  let name = item_name(&stmt).map(|(name, _)| name);
  TopLevel::new(name.unwrap_or_default(), stmt)
}

/// A top-level statement added to `db`, as `Database::lower` adds it.
fn add(db: &mut Database, stmt: TopLevel) {
  match &stmt.stmt {
    Stmt::VariableDef { .. }
    | Stmt::FunctionDef { .. }
    | Stmt::StructDef { .. }
    | Stmt::Host { .. }
    | Stmt::TraitDef { .. } => db.define(stmt),
    Stmt::ImplDef { .. } => db.stmts.push(stmt),
    Stmt::Expr(_) => {
      db.defs.insert(String::new(), db.stmts.len());
      db.stmts.push(stmt);
    }
    Stmt::Use { .. } => {}
  }
}

/// A statement of the prelude's, meaning by each item's name the prelude's own where the
/// program's hides it.
pub(crate) fn rename_hidden(db: &mut Database, stmt: Stmt) -> Stmt {
  if db.redefined.hidden.is_empty() {
    return stmt;
  }
  let mut renamer = Renamer {
    values: &FxHashSet::default(),
    names: db.redefined.hidden.clone(),
    exports: &FxHashMap::default(),
    imports: &Imports::default(),
    imported: FxHashSet::default(),
    modules: FxHashMap::default(),
    used: FxHashSet::default(),
    own: FxHashSet::default(),
    scopes: Vec::new(),
    at: None,
    problems: &mut Vec::new(),
    unresolved: RefCell::default(),
  };
  renamer.top_level(db, stmt)
}

impl Database {
  /// `stmt`, of a program with nothing linked, with the types its blocks define renamed.
  pub(crate) fn rename_block_types(&mut self, stmt: Stmt) -> Stmt {
    let mut renamer = Renamer {
      values: &FxHashSet::default(),
      names: FxHashMap::default(),
      exports: &FxHashMap::default(),
      imports: &Imports::default(),
      imported: FxHashSet::default(),
      modules: FxHashMap::default(),
      used: FxHashSet::default(),
      own: FxHashSet::default(),
      scopes: Vec::new(),
      at: None,
      problems: &mut Vec::new(),
      unresolved: RefCell::default(),
    };
    renamer.top_level(self, stmt)
  }

  /// A new block of `module` (or the program) that defines types: its name, as if it were a
  /// module in that.
  fn new_block(&mut self, module: Option<&str>) -> String {
    let start = module.map_or(BLOCK.to_string(), |m| qualified(m, BLOCK));
    let is_its = |b: &&String| {
      let number = b.strip_prefix(&start);
      number.is_some_and(|n| n.bytes().all(|b| b.is_ascii_digit()))
    };
    let count = self.blocks.iter().filter(is_its).count();
    let block = format!("{start}{}", count + 1);
    self.blocks.push(block.clone());
    block
  }
}

/// The name a top-level statement defines, and whether it's `pub`.
fn item_name(stmt: &Stmt) -> Option<(String, bool)> {
  match stmt {
    Stmt::VariableDef { name, pub_vis, .. }
    | Stmt::FunctionDef { name, pub_vis, .. }
    | Stmt::StructDef { name, pub_vis, .. }
    | Stmt::Host { name, pub_vis, .. }
    | Stmt::TraitDef { name, pub_vis, .. } => Some((name.clone(), *pub_vis)),
    _ => None,
  }
}

/// Renames a module's (or the program's) references to linked items.
struct Renamer<'a> {
  /// The linked items that aren't types, by their qualified names.
  values: &'a FxHashSet<String>,
  /// Each name the code can use for a linked item: its own items, and what it imports.
  names: FxHashMap<String, String>,
  exports: &'a FxHashMap<String, Exports>,
  /// What the code's module paths name.
  imports: &'a Imports,
  /// The linked items its `use`s import, by their qualified names.
  imported: FxHashSet<String>,
  /// What each module it `use`s whole is called here (`use geometry::units` is `units`),
  /// and its path as written.
  modules: FxHashMap<String, String>,
  /// The path of each module it has a `use` of, as written. A path into another says nothing, though
  /// another file may use that.
  used: FxHashSet<String>,
  /// The file's own items.
  own: FxHashSet<String>,
  /// Local names, innermost last: they shadow `names`.
  scopes: Vec<FxHashSet<String>>,
  /// The module being renamed (`None`: the program), for problems.
  at: Option<String>,
  problems: &'a mut Vec<LinkProblem>,
  /// The names it met that are neither local nor linked items (see [`Database::unresolved`]).
  unresolved: RefCell<Unresolved>,
}

/// Names in a module's code that are neither its own nor imported: the prelude's, a built-in's, or a
/// mistake.
#[derive(Debug, Default)]
pub(crate) struct Unresolved {
  /// Of values, and of what's named as they are: a trait or a type in an `impl`.
  pub values: FxHashSet<String>,
  /// Of types where only a type can be: a function called `number` isn't what they mean.
  pub types: FxHashSet<String>,
}

impl<'a> Renamer<'a> {
  /// Binds the names `uses` import, reporting those that can't be.
  fn import(&mut self, uses: &[Use]) {
    for u in uses {
      let module = u.path.join("::");
      self.used.insert(module.clone());
      let exports = self.exports;
      // A module that wasn't linked (one only the old loader knows) has nothing here.
      let Some(given) = exports.get(self.linked_name(&module)) else {
        continue;
      };
      if u.whole {
        if let Some(name) = u.path.last() {
          self.modules.insert(name.clone(), module.clone());
        }
      }
      for (item, local) in &u.items {
        if let Some(q) = self.export(given, &module, item, u.span) {
          self.imported.insert(q.clone());
          self.names.insert(local.clone(), q);
          // An enum brings its variants (`Shape::Circle`), under the name it has here.
          let prefix = format!("{}::", item);
          for (name, (q, _)) in &given.items {
            if let Some(variant) = name.strip_prefix(&prefix) {
              self
                .names
                .insert(format!("{}::{}", local, variant), q.clone());
            }
          }
        }
      }
    }
  }

  /// `item` of `module`, if it has one that's `pub` (else reported).
  fn export(
    &mut self,
    given: &Exports,
    module: &str,
    item: &str,
    span: TextRange,
  ) -> Option<String> {
    let at = Location {
      module: self.at.clone(),
      span,
    };
    match given.items.get(item) {
      Some((q, true)) => Some(q.clone()),
      Some((_, false)) => {
        self.problems.push(LinkProblem::Private {
          module: module.to_string(),
          item: item.to_string(),
          at,
        });
        None
      }
      None => {
        self.problems.push(LinkProblem::NotFound {
          module: module.to_string(),
          item: item.to_string(),
          at,
        });
        None
      }
    }
  }

  /// The linked module a module path written in this code names: as written, or by the
  /// name a whole module's `use` gives it (`units` for `use geometry::units`).
  fn linked_name<'m>(&'m self, written: &'m str) -> &'m str {
    let written = self
      .modules
      .get(written)
      .map(String::as_str)
      .unwrap_or(written);
    self
      .imports
      .get(written)
      .map(String::as_str)
      .unwrap_or(written)
  }

  /// Whether `name` is a module this code can reach items of with `name::item`.
  fn is_module(&self, name: &str) -> bool {
    self.exports_of(name).is_some()
  }

  /// What the module that a path written in this code names has, if there's a `use` of it.
  fn exports_of(&self, written: &str) -> Option<&'a Exports> {
    let is_used = self.modules.contains_key(written) || self.used.contains(written);
    self
      .exports
      .get(self.linked_name(written))
      .filter(|_| is_used)
  }

  fn bound(&self, name: &str) -> bool {
    self.scopes.iter().any(|s| s.contains(name))
  }

  /// What `name` stands for here, if it's a linked item not shadowed by a local name.
  fn lookup(&self, name: &str) -> Option<String> {
    if self.bound(name) {
      return None;
    }
    self.names.get(name).cloned()
  }

  /// `name`, of what's defined there, as it's called in the linked program.
  fn rename(&self, name: &mut String) {
    if let Some(q) = self.lookup(name) {
      *name = q;
    }
  }

  /// `name`, that something else is meant by, as it's called in the linked program.
  fn refer(&self, name: &mut String) {
    match self.lookup(name) {
      Some(q) => *name = q,
      None if self.bound(name) => {}
      None => {
        self.unresolved.borrow_mut().values.insert(name.clone());
      }
    }
  }

  /// A path (`Shape::Circle`, `math::pi`, `root::lib::shapes::ring`): its first segment if
  /// that's a linked item, else the item a module path names. Whether it's something here.
  fn path(&mut self, path: &mut Vec<String>, span: TextRange) -> bool {
    let Some(first) = path.first() else {
      return true;
    };
    // A function has nothing after `::`, so where one of the file's own is called as a module is (`f
    // message` beside `use message`), `message::marked` is the module's. An enum's variant is its own.
    let is_path = path.len() > 1 && !self.bound(first);
    let is_member = is_path && self.own.contains(&format!("{}::{}", first, path[1]));
    let is_modules = is_path
      && !is_member
      && self.own.contains(first)
      && self
        .exports_of(first)
        .is_some_and(|given| given.items.contains_key(&path[1]));
    if is_member {
      self.rename(&mut path[0]);
      return true;
    }
    if let Some(q) = self.lookup(first).filter(|_| !is_modules) {
      path[0] = q;
      return true;
    }
    // A local value has nothing after `::`, so `path::join` with a local `path` is still the
    // module's.
    if self.bound(first) && !(path.len() > 1 && self.is_module(first)) {
      return true;
    }
    // What a regex literal calls, which needs no `use` (see `Database::lower_regex`).
    let is_literal =
      matches!(&path[..], [module, item] if module == "regex" && item == "__literal");
    for k in (1..path.len()).rev() {
      let module = path[..k].join("::");
      let given = match is_literal {
        true => self.exports.get(&module),
        false => self.exports_of(&module),
      };
      if let Some(given) = given {
        // Told by its path, also when it's called by its last name (`units`).
        let shown = self.modules.get(&module).cloned().unwrap_or(module);
        if let Some(q) = self.export(given, &shown, &path[k].clone(), span) {
          let rest = path.split_off(k + 1);
          *path = std::iter::once(q).chain(rest).collect();
        }
        return true;
      }
    }
    false
  }

  fn ty(&mut self, ty: &mut TypeExpr) {
    match ty {
      TypeExpr::Named { path, args, span } => {
        let span = *span;
        // (A function called `number` isn't what `x: number` means.)
        let is_value = path.len() == 1
          && self
            .lookup(&path[0])
            .is_some_and(|q| self.values.contains(&q));
        if is_value || !self.path(path, span) {
          self
            .unresolved
            .borrow_mut()
            .types
            .extend(path.first().cloned());
        }
        for a in args {
          self.ty(a);
        }
      }
      TypeExpr::Array(t) => self.ty(t),
      TypeExpr::Tuple(elements) => {
        for t in elements {
          self.ty(t);
        }
      }
      TypeExpr::Shape(fields) => {
        for (_, t) in fields {
          self.ty(t);
        }
      }
      TypeExpr::Function { params, ret } | TypeExpr::CFunction { params, ret, .. } => {
        for p in params.iter_mut().filter(|p| !p.is_context()) {
          self.ty(p);
        }
        if let Some(r) = ret {
          self.ty(r);
        }
      }
      TypeExpr::Union(members) => {
        for m in members {
          self.ty(m);
        }
      }
      TypeExpr::Missing => {}
    }
  }

  /// A top-level statement, renamed: its name qualified (a module's), and what it refers to.
  fn top_level(&mut self, db: &mut Database, mut stmt: Stmt) -> Stmt {
    match &mut stmt {
      Stmt::VariableDef {
        name, value, ty, ..
      } => {
        self.expr(db, *value);
        if let Some(t) = ty {
          self.ty(t);
        }
        self.rename(name);
      }
      Stmt::FunctionDef { name, value, .. } => {
        self.expr(db, *value);
        self.rename(name);
      }
      Stmt::StructDef {
        name,
        type_params,
        fields,
        ..
      } => {
        self.scopes.push(type_params.iter().cloned().collect());
        for f in fields {
          self.ty(&mut f.ty);
          if let Some(d) = &mut f.default {
            self.rename(d);
          }
        }
        self.scopes.pop();
        self.rename(name);
      }
      Stmt::TraitDef { name, methods, .. } => {
        for m in methods {
          for t in m.param_types.iter_mut().flatten() {
            self.ty(t);
          }
          for d in m.defaults.iter_mut().flatten() {
            self.rename(d);
          }
          if let Some(r) = &mut m.ret {
            self.ty(r);
          }
        }
        self.rename(name);
      }
      Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } => {
        self.refer(trait_name);
        self.refer(for_type);
        for m in methods {
          self.expr(db, m.value);
        }
      }
      Stmt::Expr(e) => self.expr(db, *e),
      Stmt::Host { name, item, .. } => {
        self.rename(name);
        for ty in item.types_mut() {
          self.ty(ty);
        }
      }
      Stmt::Use { .. } => {}
    }
    stmt
  }

  /// A statement in a block (its name, if any, is bound by the block).
  fn local(&mut self, db: &mut Database, stmt: &mut Stmt) {
    match stmt {
      Stmt::VariableDef {
        name, value, ty, ..
      } => {
        self.expr(db, *value);
        if let Some(t) = ty {
          self.ty(t);
        }
        self.bind(name);
      }
      // (Those that aren't types' are bound here: they keep their names.)
      Stmt::FunctionDef { name, value, .. } => {
        self.rename(name);
        self.expr(db, *value);
      }
      Stmt::StructDef {
        name,
        type_params,
        fields,
        ..
      } => {
        self.rename(name);
        self.scopes.push(type_params.iter().cloned().collect());
        for f in fields {
          self.ty(&mut f.ty);
          if let Some(d) = &mut f.default {
            self.rename(d);
          }
        }
        self.scopes.pop();
      }
      Stmt::TraitDef { name, methods, .. } => {
        self.rename(name);
        for m in methods {
          for t in m.param_types.iter_mut().flatten() {
            self.ty(t);
          }
          for d in m.defaults.iter_mut().flatten() {
            self.rename(d);
          }
          if let Some(r) = &mut m.ret {
            self.ty(r);
          }
        }
      }
      Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } => {
        self.refer(trait_name);
        self.refer(for_type);
        for m in methods {
          self.expr(db, m.value);
        }
      }
      Stmt::Expr(e) => self.expr(db, *e),
      Stmt::Host { name, item, .. } => {
        self.rename(name);
        for ty in item.types_mut() {
          self.ty(ty);
        }
      }
      Stmt::Use { .. } => {}
    }
  }

  /// Gives what a block's `stmts` define for types names that no other block or file has: a type
  /// is known by its name alone, and two functions may each have a `Point`. The block's code
  /// means them by those names, and the code outside it can't name them. Returns the names as
  /// written, and what names meant before, for after the block.
  fn qualify_types(
    &mut self,
    db: &mut Database,
    stmts: &[Stmt],
  ) -> Option<(FxHashSet<String>, FxHashMap<String, String>)> {
    // An enum is its variants, `Shape::Circle`, and has a name too.
    let type_of = |name: &str| name.split("::").next().unwrap_or(name).to_string();
    let types: FxHashSet<String> = stmts
      .iter()
      .filter_map(|stmt| match stmt {
        Stmt::StructDef { name, .. } => Some(type_of(name)),
        // (`Point::self` holds methods of `Point`, which may be from outside the block.)
        Stmt::TraitDef { name, .. } if !name.contains("::") => Some(name.clone()),
        _ => None,
      })
      .collect();
    let mut names = types.clone();
    for stmt in stmts {
      if let Some((name, _)) = item_name(stmt).filter(|(name, _)| name.contains("::")) {
        if self.at.is_some() || types.contains(&type_of(&name)) {
          names.insert(name);
        }
      }
    }
    if names.is_empty() {
      return None;
    }
    let outside = self.names.clone();
    let block = db.new_block(self.at.as_deref());
    for name in &names {
      let its = match types.contains(&type_of(name)) {
        true => qualified(&block, name),
        false => qualified(self.at.as_deref().unwrap_or_default(), name),
      };
      self.names.insert(name.clone(), its);
    }
    Some((names, outside))
  }

  fn bind(&mut self, name: &str) {
    if let Some(scope) = self.scopes.last_mut() {
      scope.insert(name.to_string());
    }
  }

  fn bind_pat(&mut self, pat: &Pat) {
    match pat {
      Pat::Ident { name } | Pat::Rest { name } => self.bind(name),
      Pat::Array { items } => items.iter().for_each(|p| self.bind_pat(p)),
      Pat::Object { items } => items.iter().for_each(|(_, p)| self.bind_pat(p)),
      Pat::None => {}
    }
  }

  fn expr(&mut self, db: &mut Database, idx: DatabaseIdx) {
    let mut e = db.exprs[idx].clone();
    match &mut e {
      Expr::Match { subject, cases, .. } => {
        self.expr(db, *subject);
        for case in cases {
          if let Some(t) = &mut case.ty {
            self.ty(t);
          }
          for l in &case.literals {
            self.expr(db, *l);
          }
          self.scopes.push(FxHashSet::default());
          if let Some(b) = &case.binding {
            self.bind(b);
          }
          for step in &mut case.steps {
            match step {
              CaseStep::Let(stmt) => self.local(db, stmt),
              CaseStep::Equals { read, values } => {
                self.expr(db, *read);
                for value in values {
                  self.expr(db, *value);
                }
              }
              CaseStep::Is { ty, .. } => self.ty(ty),
            }
          }
          if let Some(g) = case.guard {
            self.expr(db, g);
          }
          self.expr(db, case.body);
          self.scopes.pop();
        }
      }
      Expr::Is { subject, ty, .. } => {
        self.expr(db, *subject);
        self.ty(ty);
      }
      Expr::Cast { value, ty, .. } => {
        self.expr(db, *value);
        self.ty(ty);
      }
      Expr::Binary { lhs, rhs, .. } => {
        self.expr(db, *lhs);
        self.expr(db, *rhs);
      }
      Expr::Number { .. }
      | Expr::String { .. }
      | Expr::Bytes { .. }
      | Expr::Boolean { .. }
      | Expr::Missing => {}
      Expr::BadPattern { .. } => {}
      // Its types name the module's own (`File`), as the function's do.
      Expr::Foreign { params, ret_ty, .. } => {
        for param in params {
          self.ty(&mut param.ty);
        }
        if let Some(t) = ret_ty {
          self.ty(t);
        }
      }
      Expr::Block { stmts, .. } => {
        // Functions and types are known throughout their block; a `let` after its value.
        let (types, outside) = self.qualify_types(db, stmts).unzip();
        let is_type = |name: &String| {
          types
            .as_ref()
            .is_some_and(|t: &FxHashSet<_>| t.contains(name))
        };
        let hoisted: FxHashSet<String> = stmts
          .iter()
          .filter_map(|s| match s {
            Stmt::FunctionDef { name, .. }
            | Stmt::StructDef { name, .. }
            | Stmt::TraitDef { name, .. } => Some(name.clone()),
            _ => None,
          })
          .filter(|name| !is_type(name))
          .collect();
        self.scopes.push(hoisted);
        for stmt in stmts {
          self.local(db, stmt);
        }
        self.scopes.pop();
        if let Some(outside) = outside {
          self.names = outside;
        }
      }
      Expr::Unary { expr, .. }
      | Expr::Await { expr, .. }
      | Expr::Sync { expr, .. }
      | Expr::Unsafe { body: expr, .. }
      | Expr::Try { expr, .. } => self.expr(db, *expr),
      Expr::Break { value, .. } => {
        if let Some(v) = value {
          self.expr(db, *v);
        }
      }
      Expr::VariableRef { var, .. } => self.refer(var),
      Expr::PathRef { path, ast } => {
        let span = ast.span();
        if !self.path(path, span) {
          self
            .unresolved
            .borrow_mut()
            .values
            .extend(path.first().cloned());
        }
      }
      Expr::Function {
        name,
        type_params,
        params,
        param_types,
        defaults,
        ret,
        body,
        ..
      } => {
        // A top-level function's name is qualified with its definition; a local one's
        // is bound by its block.
        if let Some(n) = name {
          self.rename(n);
        }
        for d in defaults.iter_mut().flatten() {
          self.rename(d);
        }
        for (_, bound) in type_params.iter_mut() {
          if let Some(b) = bound {
            self.refer(b);
          }
        }
        let mut scope: FxHashSet<String> = params.iter().cloned().collect();
        scope.extend(type_params.iter().map(|(n, _)| n.clone()));
        self.scopes.push(scope);
        for t in param_types.iter_mut().flatten() {
          self.ty(t);
        }
        if let Some(r) = ret {
          self.ty(r);
        }
        self.expr(db, *body);
        self.scopes.pop();
      }
      Expr::Set { target, value, .. } => {
        self.expr(db, *target);
        self.expr(db, *value);
      }
      Expr::FunctionCall { func, args, .. } => {
        self.expr(db, *func);
        for a in args {
          self.expr(db, *a);
        }
      }
      Expr::Array { vals, .. } | Expr::Tuple { vals, .. } => {
        for v in vals {
          self.expr(db, *v);
        }
      }
      Expr::TupleShape { read, .. } => self.expr(db, *read),
      Expr::KnownAs { read, ty, .. } => {
        self.ty(ty);
        self.expr(db, *read);
      }
      Expr::Map { entries, .. } => {
        for (key, value) in entries {
          self.expr(db, *key);
          self.expr(db, *value);
        }
      }
      Expr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        self.expr(db, *condition);
        self.expr(db, *then_branch);
        self.expr(db, *else_branch);
      }
      Expr::Object { base, fields, .. } => {
        if let Some(base) = base {
          self.expr(db, *base);
        }
        for v in fields.values() {
          self.expr(db, *v);
        }
      }
      Expr::ObjectFieldAccess { object, .. } => self.expr(db, *object),
      Expr::Interpolated { pieces, .. } => {
        for p in pieces {
          if let Piece::Value(v) = p {
            self.expr(db, *v);
          }
        }
      }
      Expr::Range { start, end, .. } => {
        self.expr(db, *start);
        self.expr(db, *end);
      }
      Expr::Index { array, index, .. } => {
        self.expr(db, *array);
        self.expr(db, *index);
      }
      Expr::StructLiteral {
        type_expr,
        base,
        fields,
        ..
      } => {
        self.expr(db, *type_expr);
        if let Some(base) = base {
          self.expr(db, *base);
        }
        for v in fields.values() {
          self.expr(db, *v);
        }
      }
      Expr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        fold_params,
        body,
        ..
      } => {
        self.expr(db, *iterable);
        if let Some(a) = acc_init {
          self.expr(db, *a);
        }
        self.scopes.push(FxHashSet::default());
        self.bind_pat(binding);
        if let Some((acc, i)) = fold_params {
          self.bind(acc);
          if let Some(i) = i {
            self.bind(i);
          }
        }
        if let Some(w) = where_clause {
          self.expr(db, *w);
        }
        self.expr(db, *body);
        self.scopes.pop();
      }
      Expr::While {
        condition,
        state,
        body,
        ..
      } => {
        if let Some((_, init)) = state {
          self.expr(db, *init);
        }
        // The condition reads the state, too.
        self.scopes.push(FxHashSet::default());
        if let Some((name, _)) = state {
          self.bind(name);
        }
        self.expr(db, *condition);
        self.expr(db, *body);
        self.scopes.pop();
      }
      // (The block it's in binds the name `close` uses.)
      Expr::Closing { body, close, .. } => {
        self.expr(db, *body);
        self.expr(db, *close);
      }
      Expr::PatternRead { temp, .. } => self.rename(temp),
    }
    db.exprs[idx] = e;
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  fn root(source: &str) -> ast::Root {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    ast::Root::cast(parse.syntax()).unwrap()
  }

  /// `program` linked with `modules` (name, source), in order.
  fn linked(program: &str, modules: &[(&str, &str)]) -> (Database, Vec<LinkProblem>) {
    let modules = modules
      .iter()
      .map(|(name, source)| Module {
        name: name.to_string(),
        root: root(source),
        imports: Imports::default(),
      })
      .collect();
    link(root(program), &Imports::default(), modules)
  }

  /// Every name a variable reference uses, and every path, anywhere in the program.
  /// The names the program's and its modules' code reads (not the prelude's).
  fn references(db: &Database) -> Vec<String> {
    db.exprs
      .iter()
      .filter(|(idx, _)| !db.is_from_prelude(*idx))
      .filter_map(|(_, e)| match e {
        Expr::VariableRef { var, .. } => Some(var.clone()),
        Expr::PathRef { path, .. } => Some(path.join("::")),
        _ => None,
      })
      .collect()
  }

  fn names(db: &Database) -> Vec<String> {
    db.defs_iter()
      .into_iter()
      .map(|(n, _)| n.clone())
      .filter(|n| !n.is_empty() && !db.is_prelude(n))
      .collect()
  }

  const SHAPES: &str = "
f square(x) = x * x
pub f ring(outer, inner) = square(outer) - square(inner)
";

  #[test]
  fn a_modules_items_are_qualified_and_imports_bound() {
    let (db, problems) = linked(
      "use root::lib::shapes::{ ring }\nprint(ring(3, 2))",
      &[("root::lib::shapes", SHAPES)],
    );
    assert_eq!(problems, vec![]);
    assert_eq!(
      names(&db),
      vec!["root/lib/shapes/square", "root/lib/shapes/ring"]
    );
    let refs = references(&db);
    // `ring` calls the module's `square`; the program calls the module's `ring`.
    assert!(
      refs.contains(&"root/lib/shapes/square".to_string()),
      "{refs:?}"
    );
    assert!(
      refs.contains(&"root/lib/shapes/ring".to_string()),
      "{refs:?}"
    );
    assert!(!refs.contains(&"ring".to_string()), "{refs:?}");
    // A function's own name is qualified with it, for calls to itself.
    let Some(Stmt::FunctionDef { value, .. }) = db.get_def_by_name("root/lib/shapes/ring") else {
      panic!("ring is linked");
    };
    let Expr::Function { name, .. } = db.get_expr(value) else {
      panic!("ring is a function");
    };
    assert_eq!(name.as_deref(), Some("root/lib/shapes/ring"));
    assert_eq!(own_name("root/lib/shapes/ring"), "ring");
    assert_eq!(own_name("ring"), "ring");
  }

  #[test]
  fn local_names_shadow_a_modules_items() {
    let module = "
let n = 1
f param(n) = n
f later() {
  let m = n
  let n = 2
  n + m
}
f looped(xs) = for n in xs |0| |acc, i| acc + n
f matched(v) = match v { number n => n, _ => 0 }
pub f total() = param(1) + later() + looped([1]) + matched(1)
";
    let (db, problems) = linked("use m::{ total }\nprint(total())", &[("m", module)]);
    assert_eq!(problems, vec![]);
    let refs = references(&db);
    let count = |name: &str| refs.iter().filter(|r| *r == name).count();
    // Only `let m = n`, before the local `n`, reads the module's `n`; the parameter,
    // the local `let`, the loop's and the case's `n` are their own.
    assert_eq!(count("m/n"), 1, "{refs:?}");
    assert_eq!(count("n"), 4, "{refs:?}");
  }

  #[test]
  fn two_modules_private_names_dont_clash() {
    let a = "f helper() = 1\npub f a() = helper()";
    let b = "f helper() = 2\npub f b() = helper()";
    let (db, problems) = linked(
      "use a::{ a }\nuse b::{ b }\nprint(a() + b())",
      &[("a", a), ("b", b)],
    );
    assert_eq!(problems, vec![]);
    let refs = references(&db);
    assert!(refs.contains(&"a/helper".to_string()), "{refs:?}");
    assert!(refs.contains(&"b/helper".to_string()), "{refs:?}");
  }

  #[test]
  fn private_and_missing_items_cant_be_imported() {
    let program = "use root::lib::shapes::{ square, cube }\nprint(1)";
    let (_, problems) = linked(program, &[("root::lib::shapes", SHAPES)]);
    // The `use` statement, without the newline after it.
    let use_span = TextRange::new(0.into(), 39.into());
    assert_eq!(
      problems,
      vec![
        LinkProblem::Private {
          module: "root::lib::shapes".to_string(),
          item: "square".to_string(),
          at: Location {
            module: None,
            span: use_span
          },
        },
        LinkProblem::NotFound {
          module: "root::lib::shapes".to_string(),
          item: "cube".to_string(),
          at: Location {
            module: None,
            span: use_span
          },
        },
      ]
    );
  }

  #[test]
  fn a_module_path_names_its_item() {
    let program = "use shapes::{ ring }\nprint(shapes::ring(2, 1))\nprint(shapes::square(2))";
    let (db, problems) = linked(program, &[("shapes", SHAPES)]);
    let refs = references(&db);
    assert!(refs.contains(&"shapes/ring".to_string()), "{refs:?}");
    assert!(
      matches!(&problems[..], [LinkProblem::Private { item, at, .. }] if item == "square" && at.module.is_none()),
      "{problems:?}"
    );
  }

  #[test]
  fn enums_traits_and_impls_link_by_their_qualified_names() {
    let module = "
pub enum Shape { Circle { r: number }, Square { side: number } }
pub trait Area { f area(self): number; }
impl Area for Shape {
  f area(self) = match self {
    Shape::Circle { r } => r * r * 3,
    Shape::Square { side } => side * side,
  }
}
impl Area for number { f area(self) = self }
pub f unit(): Shape = Shape::Square { side: 1 }
";
    let program =
      "use shapes::{ Shape, Area }\nlet s: Shape = Shape::Circle { r: 1 }\nprint(s.area())";
    let (db, problems) = linked(program, &[("shapes", module)]);
    assert_eq!(problems, vec![]);
    assert!(names(&db).contains(&"shapes/Shape::Circle".to_string()));
    assert!(names(&db).contains(&"shapes/Area".to_string()));
    let refs = references(&db);
    assert!(
      refs.contains(&"shapes/Shape::Circle".to_string()),
      "{refs:?}"
    );
    assert!(
      refs.contains(&"shapes/Shape::Square".to_string()),
      "{refs:?}"
    );
    let impls: Vec<(String, String)> = db
      .defs_iter()
      .into_iter()
      .filter_map(|(_, s)| match s {
        Stmt::ImplDef {
          trait_name,
          for_type,
          ..
        } if !db.is_prelude(trait_name) && trait_name != "Search" && trait_name != "Get" => {
          Some((trait_name.clone(), for_type.clone()))
        }
        _ => None,
      })
      .collect();
    assert_eq!(
      impls,
      vec![
        ("shapes/Area".to_string(), "shapes/Shape".to_string()),
        ("shapes/Area".to_string(), "number".to_string()),
      ]
    );
    // Annotations name the qualified type, in the module and the program.
    let annotated = |name: &str| match db.get_def_by_name(name) {
      Some(Stmt::VariableDef {
        ty: Some(TypeExpr::Named { path, .. }),
        ..
      }) => path.join("::"),
      Some(Stmt::FunctionDef { value, .. }) => match db.get_expr(value) {
        Expr::Function {
          ret: Some(TypeExpr::Named { path, .. }),
          ..
        } => path.join("::"),
        _ => String::new(),
      },
      _ => String::new(),
    };
    assert_eq!(annotated("s"), "shapes/Shape");
    assert_eq!(annotated("shapes/unit"), "shapes/Shape");
  }

  #[test]
  fn the_programs_own_items_win_and_keep_their_names() {
    let (db, problems) = linked(
      "use root::lib::shapes::{ ring }\nf ring() = 0\nprint(ring())",
      &[("root::lib::shapes", SHAPES)],
    );
    assert_eq!(problems, vec![]);
    assert!(db.get_def_by_name("ring").is_some());
    let refs = references(&db);
    assert_eq!(refs.iter().filter(|r| *r == "ring").count(), 1, "{refs:?}");
  }

  #[test]
  fn the_prelude_is_still_everyones() {
    let module =
      "pub f first(xs) = if xs.length() > 0 { Option::Some(xs[0]) } else { Option::None }";
    let (db, problems) = linked("use m::{ first }\nprint(first([1]))", &[("m", module)]);
    assert_eq!(problems, vec![]);
    assert!(db.is_prelude("Option::Some"));
    let refs = references(&db);
    assert!(refs.contains(&"Option::Some".to_string()), "{refs:?}");
  }

  #[test]
  fn a_modules_destructuring_reads_its_own_hidden_name() {
    let (db, problems) = linked(
      "use m::{ b }\nprint(b)",
      &[("m", "let [a, c] = [1, 2]\npub let b = a + c")],
    );
    assert_eq!(problems, vec![]);
    let temps: Vec<&String> = db
      .exprs
      .iter()
      .filter(|(at, _)| !db.is_from_prelude(*at))
      .filter_map(|(_, e)| match e {
        Expr::PatternRead { temp, .. } => Some(temp),
        _ => None,
      })
      .collect();
    assert!(!temps.is_empty());
    for temp in temps {
      assert!(temp.starts_with("m/"), "{temp}");
      assert!(db.get_def_by_name(temp).is_some(), "{temp} is defined");
    }
  }

  #[test]
  fn an_opaque_struct_has_no_json_form() {
    // Its fields are its module's own business: JSON can't write them out or fill them in,
    // whether it's the type asked for or inside it.
    let field = |name: &str, ty: &str| crate::ty::StructField {
      name: name.to_string(),
      ty: crate::ty::TypeExpr::Named {
        path: vec![ty.to_string()],
        args: Vec::new(),
        span: TextRange::default(),
      },
      default: None,
    };
    let structs = vec![
      (
        "shop/Ticket".to_string(),
        Vec::new(),
        vec![field("id", "number")],
        true,
      ),
      (
        "Order".to_string(),
        Vec::new(),
        vec![field("ticket", "shop/Ticket")],
        false,
      ),
    ];
    let requests = [
      ("shop/Ticket".to_string(), "encode".to_string()),
      ("Order".to_string(), "decode".to_string()),
    ];
    let (_, problems) = crate::decode::generate(
      &structs,
      crate::decode::Prelude {
        option: "Option",
        set: "Set",
      },
      &requests,
    );
    let reasons: Vec<&str> = problems.iter().map(|(_, _, r)| r.as_str()).collect();
    assert_eq!(
      reasons,
      vec![
        "`Ticket` is opaque, so JSON has no form for it",
        "`Ticket` is opaque, so JSON has no form for it"
      ]
    );
  }

  #[test]
  fn a_path_names_the_module_its_file_means() {
    // Two modules both written `shapes`, beside two files: `geometry::shapes` (as the
    // linked program calls it) is what `units` means by `shapes`.
    let top = Module {
      name: "shapes".to_string(),
      root: root("pub let side = 1"),
      imports: Imports::default(),
    };
    let nested = Module {
      name: "geometry::shapes".to_string(),
      root: root("pub let side = 2"),
      imports: Imports::default(),
    };
    let units = Module {
      name: "geometry::units".to_string(),
      root: root("use shapes::{ side }\npub let unit = side + shapes::side"),
      imports: Imports::from_iter([("shapes".to_string(), "geometry::shapes".to_string())]),
    };
    let (db, problems) = link(
      root("use shapes::{ side }\nuse geometry::units::{ unit }\nprint(side + unit)"),
      &Imports::default(),
      vec![top, nested, units],
    );
    assert_eq!(problems, vec![]);
    let refs = references(&db);
    assert_eq!(
      refs.iter().filter(|r| *r == "geometry/shapes/side").count(),
      2,
      "{refs:?}"
    );
    assert_eq!(
      refs.iter().filter(|r| *r == "shapes/side").count(),
      1,
      "{refs:?}"
    );
  }

  #[test]
  fn a_function_isnt_the_type_of_its_name() {
    let (db, problems) = linked(
      "use a::{ string }\nlet s: string = string(1)",
      &[(
        "a",
        "struct Holds { n: number, w: wide }\nstruct wide { n: number }\nf wide() = 1\npub f number(x: number): number = x\npub f string(x) = Holds { n: number(x) }",
      )],
    );
    assert!(problems.is_empty(), "{problems:?}");
    let types = db
      .defs_iter()
      .into_iter()
      .filter_map(|(name, stmt)| match stmt {
        Stmt::StructDef { fields, .. } if name == "a/Holds" => {
          Some(fields.iter().map(|f| f.ty.clone()).collect())
        }
        Stmt::VariableDef { ty: Some(ty), .. } if name == "s" => Some(vec![ty.clone()]),
        _ => None,
      })
      .flat_map(|types: Vec<TypeExpr>| types);
    let written = |ty| match ty {
      TypeExpr::Named { path, .. } => path.join("::"),
      ty => format!("{ty:?}"),
    };
    let types: Vec<String> = types.map(written).collect();
    assert_eq!(types, ["number", "a/wide", "string"]);
  }

  #[test]
  fn each_expression_knows_its_module() {
    let (db, _) = linked(
      "use a::{ one }\nuse b::{ two }\nprint(one + two)",
      &[("a", "pub let one = 1"), ("b", "pub let two = 2")],
    );
    let value = |name: &str| match db.get_def_by_name(name) {
      Some(Stmt::VariableDef { value, .. }) => *value,
      _ => panic!("{name} is linked"),
    };
    assert_eq!(db.module_of(value("a/one")), Some("a"));
    assert_eq!(db.module_of(value("b/two")), Some("b"));
    let Some(Stmt::Expr(print)) = db.get_def_by_name("") else {
      panic!("the program's statement");
    };
    assert_eq!(db.module_of(*print), None);
    assert_eq!(db.linked_modules().collect::<Vec<_>>(), vec!["a", "b"]);
  }

  #[test]
  fn only_the_programs_references_are_found_by_position() {
    // The module's `square` call is at the same offset as the program's `print`.
    let (db, _) = linked(
      "use root::lib::shapes::{ ring }\nprint(ring(3, 2))",
      &[("root::lib::shapes", SHAPES)],
    );
    let at = |offset: usize| {
      db.ref_hir_idx_at_byte_offset(offset)
        .map(|i| references_at(&db, i))
    };
    assert_eq!(at(39), Some("root/lib/shapes/ring".to_string()));
    // Offset 15 is in the program's `use`, and in the module's `x * x`: nothing.
    assert_eq!(at(15), None);
  }

  fn references_at(db: &Database, idx: DatabaseIdx) -> String {
    match db.get_expr(&idx) {
      Expr::VariableRef { var, .. } => var.clone(),
      Expr::PathRef { path, .. } => path.join("::"),
      _ => String::new(),
    }
  }
}
