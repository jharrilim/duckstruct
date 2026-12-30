//! Making a program in units, each kept in a cache, so that it's quick to make again after an edit: one
//! that isn't optimized (`OptLevel::None`: `ds run`, `ds test`), and an incremental build
//! (`--incremental`), which is.
//!
//! A **unit** is some functions, compiled apart from the others, with its object file kept under a hash
//! of its text. The names in the text say what they name rather than when it was made (see `names`), so
//! an edit to one function leaves the others' units as they were.
//!
//! **Without optimizing**, nothing goes between functions, so each is a unit of its own, but for `main`,
//! the top level and the globals that change, which are the **rest**. Most are the standard library's,
//! the same in every program.
//!
//! **Optimized** functions depend on each other through inlining, so one can't be compiled by itself.
//! But it depends only on what can be inlined into it, so a unit has a copy of each small function that
//! its own call, directly or not.
//!
//! - A large function of a library is a unit of its own: the same in every program that has it.
//! - The large functions of one of the program's own modules are a unit together. What's called from one
//!   place in one goes in its caller's, as LLVM always inlines those.
//! - `main`, the top level, the functions of the program's own file and the globals that change are the
//!   rest.
//! - What's small is in each unit that names it, and the linker keeps one of those left.
//!
//! A program made like this can be slower than one optimized whole, as LLVM can't use what all the
//! callers of a function have in common. So it's only for who asks, and never what's shipped by
//! default. A small program is optimized whole anyway, being quick already.
//!
//! What's in a unit is worked out from the module's text, without LLVM, so finding that one's in the
//! cache takes next to no time. See docs/design/optimized-builds.md.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, SystemTime};

use inkwell::context::Context;
use inkwell::llvm_sys::core::{
  LLVMGetCalledValue, LLVMGetNumArgOperands, LLVMGetOperand, LLVMIsACallInst,
  LLVMSetInstructionCallConv,
};
use inkwell::module::{Linkage, Module};
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::FileType;
use inkwell::values::{AsValueRef, BasicValue, FunctionValue};

use super::backtrace;
use super::module::{host_target_machine, pipeline, still_valid, CALLED_FROM_OUTSIDE};
use super::names::{short, stable_hash};
use super::pieces::{self, in_the_rest, names_after, stays, Item, Piece, Text};
use crate::OptLevel;

/// Changed when what a unit's object depends on does, besides its text and LLVM's version: how it's
/// optimized (`compile`), and how the target machine is made.
fn format(level: OptLevel) -> &'static str {
  match level {
    OptLevel::Full => "1",
    OptLevel::None => "1, not optimized",
  }
}

/// How many instructions a program has for optimizing it in units to be worth it, by default.
pub(crate) const LEAST: usize = 10_000;

/// The most lines a function has to be copied to the units that name it. LLVM inlines few that are larger.
const SMALL: usize = 100;

/// How long a unit that no build has used is kept.
const KEPT: Duration = Duration::from_secs(30 * 24 * 60 * 60);

/// LLVM's number for its `fastcc` calling convention.
const FAST: u32 = 8;

/// How to make a program in units.
pub(crate) struct How<'a> {
  /// Where units are kept.
  pub(crate) cache: &'a Path,
  /// The names of the library modules: any other is the program's own.
  pub(crate) libraries: &'a HashSet<String>,
  /// The functions' names in the source, by LLVM name.
  pub(crate) source_names: &'a HashMap<String, String>,
  /// How much each is optimized.
  pub(crate) level: OptLevel,
}

/// Functions to compile together.
struct Unit {
  /// What they're called together: the same in every build.
  name: String,
  text: String,
  /// What LLVM names the functions that it may have code for, and what the source does.
  names: Vec<(String, Option<String>)>,
}

fn defined<'ctx>(module: &Module<'ctx>) -> impl Iterator<Item = FunctionValue<'ctx>> {
  module
    .get_functions()
    .filter(|f| f.count_basic_blocks() > 0)
}

/// How many instructions `module` has.
pub(crate) fn instructions(module: &Module) -> usize {
  defined(module)
    .flat_map(|f| f.get_basic_block_iter())
    .map(|b| b.get_instructions().count())
    .sum()
}

/// Gives the module's own functions that are only called, never pointed to, the calling convention that
/// LLVM gives a function when it sees every call of it, which it won't in a unit.
fn call_fast(module: &Module) {
  for f in defined(module).filter(|f| f.get_linkage() == Linkage::Internal) {
    let value = f.as_value_ref();
    let mut calls = Vec::new();
    let mut each = f.as_global_value().as_pointer_value().get_first_use();
    let mut only_called = true;
    while let Some(used) = each {
      let user = used.get_user().as_value_ref();
      // SAFETY: `user` is what uses `f` in a module that's there, and is asked about as a call
      // only once it's known to be one.
      only_called = unsafe {
        !LLVMIsACallInst(user).is_null()
          && LLVMGetCalledValue(user) == value
          && !(0..LLVMGetNumArgOperands(user)).any(|i| LLVMGetOperand(user, i) == value)
      };
      if !only_called {
        break;
      }
      calls.push(user);
      each = used.get_next_use();
    }
    if only_called {
      f.set_call_conventions(FAST);
      for call in calls {
        // SAFETY: each was found to be a call above.
        unsafe { LLVMSetInstructionCallConv(call, FAST) };
      }
    }
  }
}

/// Makes `module` ready to be cut into units to optimize, once what the program never uses is gone from it. What
/// this finds out about a function comes from it and what it calls, never from its callers, so that a
/// library's functions are the same in every program.
fn prepare(module: &Module) -> Result<(), String> {
  call_fast(module);
  module
    .run_passes(
      "cgscc(function-attrs)",
      &host_target_machine(OptLevel::Full)?,
      PassBuilderOptions::create(),
    )
    .map_err(|e| format!("LLVM optimization failed: {}", e.to_string_lossy()))
}

/// Which unit a function is in by its name, and whether LLVM can do more with those that nothing outside
/// it names: with the program's own code, optimized.
fn unit_of(name: &str, how: &How) -> (String, bool) {
  // The versions of one for wider processors go with it (`f.wide1`).
  let base = name.split('.').next().unwrap_or(name);
  if stays(base) {
    return (String::new(), true);
  }
  if how.level == OptLevel::None {
    return (base.to_string(), false);
  }
  match base.strip_prefix("f_").map(|f| f.rsplit_once('/')) {
    Some(Some((module, _))) if !how.libraries.contains(module) => (format!("f_{}/", module), true),
    Some(None) if !base.contains("_impl") => (String::new(), true),
    _ => (base.to_string(), false),
  }
}

/// `ir`, a module's text, cut into units: the last is the rest. `None` when it can't be.
fn plan(ir: &str, how: &How) -> Option<Vec<Unit>> {
  let text = Text::read(ir)?;
  let name = |i: usize| text.items[i].0.trim_matches('"');
  // What each names, and where it's named.
  let mut named_by: HashMap<usize, Vec<usize>> = HashMap::new();
  for (i, (_, item)) in text.items.iter().enumerate() {
    let of = match item {
      Item::Define { body, .. } => body.as_str(),
      Item::Global(value) => value,
      Item::Declare(_) => continue,
    };
    for named in names_after(of, '@').filter_map(|n| text.index.get(n)) {
      named_by.entry(*named).or_default().push(i);
    }
  }
  let functions = || {
    text
      .items
      .iter()
      .enumerate()
      .filter_map(|(i, (_, item))| match item {
        Item::Define { header, body } => Some((i, header.as_str(), body.as_str())),
        _ => None,
      })
  };
  // What's never inlined, so neither copied nor any quicker beside its caller.
  let whole = |header: &str| {
    how.level == OptLevel::None
      || header.contains(" noinline ")
      || header.contains(" presplitcoroutine ")
  };
  let copyable: HashSet<usize> = functions()
    .filter(|(i, header, body)| {
      !whole(header)
        && !stays(name(*i))
        && !CALLED_FROM_OUTSIDE.contains(&name(*i))
        && body.lines().count() <= SMALL
    })
    .map(|(i, ..)| i)
    .collect();
  let mut units: HashMap<usize, (String, bool)> = functions()
    .filter(|(i, ..)| !copyable.contains(i))
    .map(|(i, ..)| (i, unit_of(name(i), how)))
    .collect();

  // What's called from one place, in the program's own code, goes with its caller.
  let called_once: HashMap<usize, usize> = functions()
    .filter(|(i, header, _)| units.contains_key(i) && !whole(header))
    .filter(|(i, ..)| !stays(name(*i)) && !CALLED_FROM_OUTSIDE.contains(&name(*i)))
    .filter_map(|(i, ..)| match named_by.get(&i)?.as_slice() {
      [caller] if *caller != i && units.contains_key(caller) => Some((i, *caller)),
      _ => None,
    })
    .collect();
  let mut going: Vec<(usize, (String, bool))> = Vec::new();
  for &i in called_once.keys() {
    let mut at = i;
    let mut steps = 0;
    while let Some(caller) = called_once.get(&at) {
      at = *caller;
      steps += 1;
      // They only call each other.
      if steps > called_once.len() {
        break;
      }
    }
    if steps <= called_once.len() && units[&at].1 {
      going.push((i, units[&at].clone()));
    }
  }
  units.extend(going);

  let mut members: BTreeMap<&(String, bool), BTreeSet<usize>> = BTreeMap::new();
  for (i, unit) in &units {
    members.entry(unit).or_default().insert(*i);
  }
  // The rest is there whatever's in it, for the globals.
  let rest = (String::new(), true);
  members.entry(&rest).or_default();
  let mut made: Vec<(&(String, bool), Piece)> = Vec::new();
  for (unit, mut defined) in members {
    let is_rest = *unit == rest;
    if is_rest {
      for (i, (name, item)) in text.items.iter().enumerate() {
        if let Item::Global(value) = item {
          if in_the_rest(name, value)? {
            defined.insert(i);
          }
        }
      }
    }
    let mut piece = Piece::new(&text, defined, &copyable, is_rest);
    piece.gather()?;
    made.push((unit, piece));
  }

  // Of the program's own code, a function that nothing in another unit names is its unit's alone, which
  // LLVM can then do more with. (Of a library's, that would depend on the program.)
  let mut held_by: HashMap<usize, Vec<usize>> = HashMap::new();
  for (n, (_, piece)) in made.iter().enumerate() {
    for i in piece.defined.iter().chain(&piece.copied) {
      held_by.entry(*i).or_default().push(n);
    }
  }
  let mut out = Vec::new();
  for (n, ((unit, own), piece)) in made.iter().enumerate() {
    let kept: HashSet<usize> = piece
      .defined
      .iter()
      .copied()
      .filter(|i| {
        *own
          && matches!(text.items[*i].1, Item::Define { .. })
          && !stays(name(*i))
          && !CALLED_FROM_OUTSIDE.contains(&name(*i))
          && named_by.get(i).is_some_and(|by| {
            by.iter().all(|user| {
              held_by
                .get(user)
                .is_some_and(|units| units.as_slice() == [n])
            })
          })
      })
      .collect();
    let names = piece
      .defined
      .union(&piece.copied)
      .filter(|i| matches!(text.items[**i].1, Item::Define { .. }))
      .map(|i| {
        let source = backtrace::source_name(name(*i), |n| how.source_names.get(n).cloned());
        (name(*i).to_string(), source)
      })
      .collect();
    out.push(Unit {
      name: unit.clone(),
      text: piece.written(&kept)?,
      names,
    });
  }
  // (Its name being empty, it came first.)
  out.rotate_left(1);
  Some(out)
}

/// The name of the table of the functions in `unit`, for backtraces.
fn table(unit: &Unit) -> String {
  format!(
    "ds_frames_in_{}",
    short(stable_hash(&[unit.name.as_bytes()]))
  )
}

/// What `unit`'s object is kept under: a hash of all that decides what's in it.
fn key(unit: &Unit, level: OptLevel, machine: &str) -> String {
  let names: String = unit
    .names
    .iter()
    .map(|(llvm, source)| format!("{}={}\n", llvm, source.as_deref().unwrap_or("?")))
    .collect();
  pieces::key(
    format(level),
    &unit.text,
    &format!("{}\n{}\n{}", machine, unit.name, names),
  )
}

/// Optimizes `unit` as much as `level` says, and writes its object file to `path`.
fn compile(unit: &Unit, level: OptLevel, path: &Path) -> Result<(), String> {
  let context = Context::create();
  let module = pieces::module(&unit.text, &context)?;
  let machine = host_target_machine(level)?;
  module
    .run_passes(pipeline(level), &machine, PassBuilderOptions::create())
    .map_err(|e| format!("LLVM optimization failed: {}", e.to_string_lossy()))?;
  still_valid(&module)?;
  let names: HashMap<&str, &str> = unit
    .names
    .iter()
    .filter_map(|(llvm, source)| Some((llvm.as_str(), source.as_deref()?)))
    .collect();
  backtrace::add_unit_table(&module, &names, &table(unit));
  machine
    .write_to_file(&module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))
}

/// Writes what comes after all the units: where the program's code ends, and the table of their tables.
fn compile_last(tables: &[String], level: OptLevel, path: &Path) -> Result<(), String> {
  let context = Context::create();
  let module = context.create_module("last");
  let machine = host_target_machine(level)?;
  module.set_triple(&machine.get_triple());
  module.set_data_layout(&machine.get_target_data().get_data_layout());
  backtrace::add_table_of_tables(&module, tables);
  machine
    .write_to_file(&module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))
}

/// Makes the program `module` has, checked and with only what it uses, in units: gives their object
/// files, in the cache, to link ahead of the one this writes to `path`. `None` when it can't be cut,
/// which leaves it to be made whole. What was cut is written to `ir_path`, as it was before optimizing.
pub(crate) fn objects(
  module: &Module,
  how: &How,
  ir_path: &Path,
  path: &Path,
) -> Result<Option<Vec<PathBuf>>, String> {
  if how.level == OptLevel::Full {
    prepare(module)?;
  }
  let ir = module.print_to_string().to_string();
  let Some(units) = plan(&ir, how) else {
    return Ok(None);
  };
  std::fs::write(ir_path, &ir).map_err(|e| format!("Failed to write IR: {}", e))?;
  let machine = pieces::machine_name(&host_target_machine(how.level)?);
  let paths: Vec<PathBuf> = units
    .iter()
    .map(|unit| {
      let key = key(unit, how.level, &machine);
      how.cache.join(&key[..2]).join(format!("{}.o", key))
    })
    .collect();
  let now = SystemTime::now();
  let mut missing: Vec<usize> = Vec::new();
  for (i, path) in paths.iter().enumerate() {
    // Said to be used now, so that it's kept (`clear`).
    let used = std::fs::File::options().append(true).open(path);
    if used.and_then(|f| f.set_modified(now)).is_err() && !path.is_file() {
      missing.push(i);
    }
  }
  // The largest first, for none to be waited for at the end.
  missing.sort_by_key(|i| std::cmp::Reverse(units[*i].text.len()));
  let next = AtomicUsize::new(0);
  super::parts::at_once(missing.len(), || loop {
    let Some(&i) = missing.get(next.fetch_add(1, Ordering::Relaxed)) else {
      return Ok(());
    };
    pieces::keep(&paths[i], |path| compile(&units[i], how.level, path))
      .map_err(|e| format!("{} (in `{}`)", e, units[i].name))?;
  })?;
  let tables: Vec<String> = units.iter().map(table).collect();
  compile_last(&tables, how.level, path)?;
  if !missing.is_empty() {
    clear(how.cache, now);
  }
  Ok(Some(paths))
}

/// Removes the units from `cache` that no build has used for long, if that hasn't been done for a day.
/// What goes wrong is left: it's tried again another time.
fn clear(cache: &Path, now: SystemTime) {
  let age = |path: &Path| {
    let modified = path.metadata().and_then(|m| m.modified()).ok()?;
    now.duration_since(modified).ok()
  };
  let cleared = cache.join("cleared");
  if age(&cleared).is_some_and(|age| age < Duration::from_secs(24 * 60 * 60)) {
    return;
  }
  if std::fs::write(&cleared, "").is_err() {
    return;
  }
  let files = |dir: &Path| {
    let entries = std::fs::read_dir(dir).into_iter().flatten();
    entries.filter_map(|e| Some(e.ok()?.path()))
  };
  for dir in files(cache).filter(|p| p.is_dir()) {
    // Those a build left unfinished too.
    let kept = |p: &Path| p.extension().is_some_and(|e| e == "o" || e == "partial");
    for path in files(&dir).filter(|p| kept(p)) {
      if age(&path).is_some_and(|age| age > KEPT) {
        let _ = std::fs::remove_file(path);
      }
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// A module where `main` calls two functions of the program's `web`: `serve`, large, and `tiny`, small,
  /// which `serve` calls too. `tiny` calls the large `held`. `serve` calls, from one place, one of
  /// `api`'s, and the library's `http/read`, large, which calls a small one of the runtime's. `extra` is
  /// put in `serve`.
  fn module(extra: &str) -> String {
    let long = "  store i64 1, ptr @count, align 8\n".repeat(SMALL + 1);
    format!(
      r#"target triple = "x86_64-pc-linux-gnu"

@count = internal global i64 0
@word = private constant [3 x i8] c"!3\00"

define internal fastcc void @ds_small() #0 {{
  store i64 2, ptr @count, align 8, !tbaa !7
  ret void
}}

define internal fastcc void @"f_http/read__s"() #0 {{
{long}  call fastcc void @ds_small()
  ret void
}}

define internal fastcc void @"f_api/once"() #0 {{
{long}  ret void
}}

define internal fastcc void @"f_web/held"() #0 {{
{long}  ret void
}}

define internal fastcc void @"f_web/tiny"() #0 {{
  call fastcc void @"f_web/held"()
  call fastcc void @ds_small()
  ret void
}}

define internal fastcc void @"f_web/serve"() #0 {{
{long}{extra}  call fastcc void @"f_api/once"()
  call fastcc void @"f_web/tiny"()
  call fastcc void @"f_http/read__s"()
  call fastcc void @"f_http/read__s"()
  ret void
}}

define i32 @main() {{
  call fastcc void @"f_web/serve"()
  call fastcc void @"f_web/serve"()
  call fastcc void @"f_web/tiny"()
  call void @puts(ptr @word)
  ret i32 0
}}

declare void @puts(ptr)

attributes #0 = {{ nounwind }}

!3 = !{{!"a", !5}}
!5 = !{{!"!3 isn't one"}}
!7 = !{{!3, !3, i64 0}}
"#
    )
  }

  fn planned(ir: &str) -> Vec<Unit> {
    planned_at(OptLevel::Full, ir)
  }

  fn planned_at(level: OptLevel, ir: &str) -> Vec<Unit> {
    let how = How {
      cache: Path::new(""),
      libraries: &HashSet::from(["http".to_string()]),
      source_names: &HashMap::from([("f_api/once".to_string(), "api/once".to_string())]),
      level,
    };
    plan(ir, &how).expect("units")
  }

  /// The functions a unit's text defines, each with the words it's defined with.
  fn defines(unit: &Unit) -> Vec<String> {
    let lines = unit.text.lines().filter_map(|l| l.strip_prefix("define "));
    let named = |l: &str| l.split("()").next().unwrap_or_default().to_string();
    lines.map(named).collect()
  }

  #[test]
  fn what_goes_in_which_unit() {
    let units = planned(&module(""));
    let names: Vec<&str> = units.iter().map(|u| u.name.as_str()).collect();
    assert_eq!(names, ["f_http/read__s", "f_web/", ""]);
    // A copy of what's small is in each unit that can come to call it.
    assert_eq!(
      defines(&units[0]),
      [
        "linkonce_odr hidden fastcc void @ds_small",
        "hidden fastcc void @\"f_http/read__s\"",
      ]
    );
    // What nothing else calls is the unit's own, from whichever module it is. A copy of `tiny` calls
    // `held` in another unit.
    assert_eq!(
      defines(&units[1]),
      [
        "linkonce_odr hidden fastcc void @ds_small",
        "internal fastcc void @\"f_api/once\"",
        "hidden fastcc void @\"f_web/held\"",
        "linkonce_odr hidden fastcc void @\"f_web/tiny\"",
        "hidden fastcc void @\"f_web/serve\"",
      ]
    );
    assert!(units[1]
      .text
      .contains("declare hidden fastcc void @\"f_http/read__s\"()"));
    // What changes is in the rest.
    assert_eq!(
      defines(&units[2]),
      [
        "linkonce_odr hidden fastcc void @ds_small",
        "linkonce_odr hidden fastcc void @\"f_web/tiny\"",
        "i32 @main",
      ]
    );
    assert!(units[2].text.contains("@count = hidden global i64 0"));
    assert!(units[0]
      .text
      .contains("@count = external hidden global i64"));
    // LLVM can read each.
    for unit in &units {
      let context = Context::create();
      let module = pieces::module(&unit.text, &context).expect("a module");
      module.verify().expect("a valid one");
    }
  }

  /// Nothing goes between functions that aren't optimized: each is by itself, whatever its size.
  #[test]
  fn without_optimizing_each_function_is_a_unit() {
    let units = planned_at(OptLevel::None, &module(""));
    let all: Vec<(&str, Vec<String>)> = units
      .iter()
      .map(|u| (u.name.as_str(), defines(u)))
      .collect();
    let each = |name| match name {
      "ds_small" => (name, vec!["hidden fastcc void @ds_small".to_string()]),
      _ => (name, vec![format!("hidden fastcc void @\"{name}\"")]),
    };
    assert_eq!(
      all,
      [
        each("ds_small"),
        each("f_api/once"),
        each("f_http/read__s"),
        each("f_web/held"),
        each("f_web/serve"),
        each("f_web/tiny"),
        ("", vec!["i32 @main".to_string()]),
      ]
    );
    // Its text says nothing of the other functions, but how to call those it does.
    let edited = module("  store i64 7, ptr @count, align 8\n");
    let edited = planned_at(OptLevel::None, &edited);
    let changed = units.iter().zip(&edited).filter(|(a, b)| a.text != b.text);
    let changed: Vec<&str> = changed.map(|(a, _)| a.name.as_str()).collect();
    assert_eq!(changed, ["f_web/serve"]);
  }

  #[test]
  fn metadata_is_numbered_by_the_unit() {
    let units = planned(&module(""));
    let text = &units[0].text;
    assert!(text.contains("!tbaa !0"), "{text}");
    assert!(
      text.ends_with("!0 = !{!1, !1, i64 0}\n!1 = !{!\"a\", !2}\n!2 = !{!\"!3 isn't one\"}\n"),
      "{text}"
    );
    // A string's is left as it is.
    assert!(units[2].text.contains("c\"!3\\00\""), "{}", units[2].text);
  }

  #[test]
  fn an_edit_changes_the_key_of_its_unit() {
    let full = OptLevel::Full;
    let keys = |ir: &str| -> Vec<String> {
      planned(ir)
        .iter()
        .map(|u| key(u, full, "machine"))
        .collect()
    };
    let before = keys(&module(""));
    let after = keys(&module("  store i64 7, ptr @count, align 8\n"));
    assert_eq!(before[0], after[0]);
    assert_ne!(before[1], after[1]);
    assert_eq!(before[2], after[2]);
    let units = planned(&module(""));
    let first = key(&units[0], full, "a machine");
    assert_ne!(first, key(&units[0], full, "another"));
    assert_ne!(first, key(&units[0], OptLevel::None, "a machine"));
  }

  #[test]
  fn units_no_build_uses_are_cleared() {
    let cache = tempfile::tempdir().expect("temp dir");
    let now = SystemTime::now();
    let day = Duration::from_secs(24 * 60 * 60);
    let file = |name: &str, age: Duration| {
      let path = cache.path().join(name);
      std::fs::create_dir_all(path.parent().expect("a folder")).expect("folder");
      let file = std::fs::File::create(&path).expect("file");
      file.set_modified(now - age).expect("its time");
      path
    };
    let old = file("ab/old.o", KEPT + day);
    let left = file("ab/old.1-2.partial", KEPT + day);
    let used = file("ab/used.o", KEPT - day);
    let other = file("ab/other.txt", KEPT + day);
    let cleared = file("cleared", Duration::from_secs(60));
    clear(cache.path(), now);
    assert!(old.is_file(), "it was done a minute ago");
    std::fs::remove_file(cleared).expect("remove");
    clear(cache.path(), now);
    assert!(!old.exists() && !left.exists());
    assert!(used.is_file() && other.is_file());
  }
}
