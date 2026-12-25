//! A cache of compiled functions, for unoptimized builds (`OptLevel::None`: `ds run`,
//! `ds test`), where most of a build after checking is turning LLVM IR into machine code,
//! and most of that code is the standard library's, the same from one build to the next.
//!
//! An unoptimized module has nothing going between its functions: none is inlined into
//! another. So once LLVM's pipeline has run over the whole module (it lowers coroutines),
//! the module's text is cut into pieces, one for each function, each a module of its own:
//! the function, the types and constants it names, and declarations of what else it uses.
//! A piece's object file is kept in the cache under a hash of its text, so a function whose
//! text hasn't changed is never compiled again, in this program or another. The names in
//! the text say what they name rather than when it was made (see `names`), so an edit to one
//! function leaves the text of the others as it was.
//!
//! What can't be in several objects stays in one piece, the rest: every global that
//! changes, the table backtraces read, `main`. Constants are in each piece that names them,
//! for the linker to keep one of.
//!
//! Anything in the text this doesn't know leaves the module whole (`cut` gives `None`), to
//! be compiled as it always was.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};

use inkwell::context::Context;
use inkwell::memory_buffer::MemoryBuffer;
use inkwell::module::Module;
use inkwell::targets::{FileType, TargetMachine};

use super::names::stable_hash;

/// Changed when what a piece's object depends on does, besides its text and LLVM's
/// version: how pieces are cut, and how the target machine is made (`host_target_machine`).
const FORMAT: &str = "2";

/// The functions that stay in the rest: the program's own top, and the end of its code.
pub(super) fn stays(name: &str) -> bool {
  name == "main" || name == "ds_frames_end" || name.starts_with("ds_top")
}

/// A module's text, cut: each function's piece, in the module's order, and the rest.
pub(crate) struct Pieces {
  /// Each cached function's name and its piece's text.
  pub(crate) functions: Vec<(String, String)>,
  pub(crate) rest: String,
}

/// One thing at the top level of a module's text.
pub(super) enum Item<'a> {
  /// `define ... { ... }`: its first line (attributes written out), and its body after it.
  Define { header: String, body: String },
  /// `declare ...`, attributes written out.
  Declare(String),
  /// `@name = ...`: what's after the `=`.
  Global(&'a str),
}

pub(super) struct Text<'a> {
  /// `target datalayout` and `target triple`.
  target: String,
  types: Vec<(&'a str, &'a str)>,
  type_index: HashMap<&'a str, usize>,
  pub(super) items: Vec<(&'a str, Item<'a>)>,
  pub(super) index: HashMap<&'a str, usize>,
  /// `!3 = ...`: what's after the `=`, by its number.
  metadata: HashMap<&'a str, &'a str>,
}

/// The name at the start of `s` (after its `@` or `%`), quotes included: `"f_a/b"`, `ds_x`.
fn name_at(s: &str) -> Option<&str> {
  if let Some(rest) = s.strip_prefix('"') {
    let end = rest.find('"')?;
    return Some(&s[..end + 2]);
  }
  let end = s
    .find(|c: char| !(c.is_ascii_alphanumeric() || matches!(c, '$' | '.' | '_' | '-')))
    .unwrap_or(s.len());
  (end > 0).then(|| &s[..end])
}

/// The names in `text` after each `sigil` (`@` for functions and globals, `%` for types
/// and, which nothing is found for, local values).
pub(super) fn names_after(text: &str, sigil: char) -> impl Iterator<Item = &str> {
  let mut rest = text;
  std::iter::from_fn(move || loop {
    let at = rest.find(sigil)?;
    rest = &rest[at + 1..];
    if let Some(name) = name_at(rest) {
      rest = &rest[name.len()..];
      return Some(name);
    }
  })
}

/// `line` with each attribute group it names (`#3`) written out.
fn with_attributes(line: &str, groups: &HashMap<&str, &str>) -> Option<String> {
  let mut out = String::with_capacity(line.len());
  let mut rest = line;
  while let Some(at) = rest.find(" #") {
    let digits = &rest[at + 2..];
    let len = digits
      .find(|c: char| !c.is_ascii_digit())
      .unwrap_or(digits.len());
    out.push_str(&rest[..at + 1]);
    if len == 0 {
      out.push('#');
    } else {
      out.push_str(groups.get(&digits[..len])?);
    }
    rest = &digits[len..];
  }
  out.push_str(rest);
  Some(out)
}

/// The metadata a piece names, numbered as it comes to it: the numbers a module gives depend on all
/// that's in it.
struct Metadata<'t> {
  of: &'t HashMap<&'t str, &'t str>,
  numbers: HashMap<&'t str, usize>,
  order: Vec<&'t str>,
}

impl<'t> Metadata<'t> {
  /// `text` with the numbers of metadata (`!llvm.loop !7`) as this piece has them.
  fn renumbered(&mut self, text: &str, out: &mut String) -> Option<()> {
    let mut rest = text;
    while let Some(at) = rest.find(['!', '"']) {
      let after = &rest[at + 1..];
      out.push_str(&rest[..at + 1]);
      if rest[at..].starts_with('"') {
        // A string or a quoted name, which can have a `!` in it.
        let end = after.find('"')? + 1;
        out.push_str(&after[..end]);
        rest = &after[end..];
        continue;
      }
      let digits = after.len() - after.trim_start_matches(|c: char| c.is_ascii_digit()).len();
      if digits > 0 {
        let (number, _) = self.of.get_key_value(&after[..digits])?;
        let next = self.order.len();
        let given = *self.numbers.entry(number).or_insert_with(|| {
          self.order.push(number);
          next
        });
        out.push_str(&given.to_string());
      }
      rest = &after[digits..];
    }
    out.push_str(rest);
    Some(())
  }

  /// All that was named, and what that names, defined.
  fn written(&mut self, out: &mut String) -> Option<()> {
    let mut i = 0;
    while let Some(number) = self.order.get(i).copied() {
      out.push_str(&format!("!{} = ", i));
      self.renumbered(self.of[number], out)?;
      out.push('\n');
      i += 1;
    }
    Some(())
  }
}

impl<'a> Text<'a> {
  /// `ir` read, or `None` with something in it this doesn't know.
  pub(super) fn read(ir: &'a str) -> Option<Text<'a>> {
    let mut groups: HashMap<&str, &str> = HashMap::new();
    for line in ir.lines() {
      if let Some(group) = line.strip_prefix("attributes #") {
        let (n, attributes) = group.split_once(" = { ")?;
        groups.insert(n, attributes.strip_suffix(" }")?);
      }
    }
    let mut text = Text {
      target: String::new(),
      types: Vec::new(),
      type_index: HashMap::new(),
      items: Vec::new(),
      index: HashMap::new(),
      metadata: HashMap::new(),
    };
    let mut lines = ir.lines();
    while let Some(line) = lines.next() {
      if line.is_empty()
        || line.starts_with(';')
        || line.starts_with("source_filename")
        || line.starts_with("attributes #")
      {
        continue;
      }
      if line.starts_with("target ") {
        text.target.push_str(line);
        text.target.push('\n');
      } else if let Some((number, value)) = line
        .strip_prefix('!')
        .filter(|rest| rest.starts_with(|c: char| c.is_ascii_digit()))
        .and_then(|rest| rest.split_once(" = "))
      {
        text.metadata.insert(number, value);
      } else if let Some(rest) = line.strip_prefix('%') {
        let name = name_at(rest)?;
        let definition = rest[name.len()..].strip_prefix(" = type ")?;
        text.type_index.insert(name, text.types.len());
        text.types.push((name, definition));
      } else if let Some(rest) = line.strip_prefix('@') {
        let name = name_at(rest)?;
        let global = rest[name.len()..].strip_prefix(" = ")?;
        text.add(name, Item::Global(global));
      } else if line.starts_with("declare ") {
        let name = names_after(line, '@').next()?;
        text.add(name, Item::Declare(with_attributes(line, &groups)?));
      } else if line.starts_with("define ") {
        let name = names_after(line, '@').next()?;
        let header = with_attributes(line, &groups)?;
        // What a declaration can't say after its attributes.
        let after = &header[header.rfind(')')?..];
        if !header.ends_with(" {")
          || [
            " personality ",
            " comdat",
            " section ",
            " gc ",
            " prefix ",
            " !",
          ]
          .iter()
          .any(|word| after.contains(word))
        {
          return None;
        }
        let mut body = String::new();
        loop {
          let line = lines.next()?;
          body.push_str(&with_attributes(line, &groups)?);
          body.push('\n');
          if line == "}" {
            break;
          }
        }
        text.add(name, Item::Define { header, body });
      } else {
        return None;
      }
    }
    Some(text)
  }

  fn add(&mut self, name: &'a str, item: Item<'a>) {
    self.index.insert(name, self.items.len());
    self.items.push((name, item));
  }
}

/// The words of a global before its type, and what's after them: `private`,
/// `thread_local(localexec)`, ... then `global` or `constant`.
fn global_words(global: &str) -> Option<(Vec<&str>, &str)> {
  let mut words = Vec::new();
  let mut rest = global;
  loop {
    let (word, after) = rest.split_once(' ')?;
    words.push(word);
    rest = after;
    if word == "global" || word == "constant" {
      return Some((words, rest));
    }
  }
}

/// The type at the start of `s`: `double`, `[65 x ptr]`, `{ ptr, i64 }`, `%"a b"`.
fn type_at(s: &str) -> Option<&str> {
  let mut depth = 0usize;
  let mut quoted = false;
  for (i, c) in s.char_indices() {
    match c {
      '"' => quoted = !quoted,
      _ if quoted => {}
      '[' | '{' | '<' | '(' => depth += 1,
      ']' | '}' | '>' | ')' => depth = depth.checked_sub(1)?,
      ' ' | ',' if depth == 0 => return Some(&s[..i]),
      _ => {}
    }
  }
  (depth == 0 && !quoted).then_some(s)
}

/// How a global is shared between pieces.
enum Sharing {
  /// A constant of the module's own: each piece that names it has it, and the linker keeps
  /// one (`linkonce_odr`), so its address is the same everywhere.
  Everywhere(String),
  /// Anything else the module defines: in the rest (as `defined`), and declared in the
  /// pieces that name it (as `declared`).
  InTheRest { defined: String, declared: String },
  /// Not defined in the module.
  Outside,
}

fn sharing(name: &str, global: &str) -> Option<Sharing> {
  let (words, value) = global_words(global)?;
  if words.contains(&"external") || words.contains(&"extern_weak") {
    return Some(Sharing::Outside);
  }
  let own = matches!(words[0], "private" | "internal");
  let kept: Vec<&str> = words
    .iter()
    .copied()
    .filter(|w| !matches!(*w, "private" | "internal"))
    .collect();
  let thread_local = kept.iter().any(|w| w.starts_with("thread_local"));
  let constant = kept.last() == Some(&"constant");
  if own && constant && !thread_local {
    return Some(Sharing::Everywhere(format!(
      "@{} = linkonce_odr hidden {} {}\n",
      name,
      kept.join(" "),
      value
    )));
  }
  // Only what a declaration can say: where it is, and what it is.
  let declared: Vec<&str> = kept
    .iter()
    .copied()
    .filter(|w| w.starts_with("thread_local") || matches!(*w, "global" | "constant" | "hidden"))
    .collect();
  let hidden = if own && !kept.contains(&"hidden") {
    "hidden "
  } else {
    ""
  };
  Some(Sharing::InTheRest {
    defined: format!("@{} = {}{} {}\n", name, hidden, kept.join(" "), value),
    declared: format!(
      "@{} = external {}{} {}\n",
      name,
      hidden,
      declared.join(" "),
      type_at(value)?
    ),
  })
}

/// Whether a global is one the rest defines.
pub(super) fn in_the_rest(name: &str, global: &str) -> Option<bool> {
  Some(matches!(sharing(name, global)?, Sharing::InTheRest { .. }))
}

/// A function's first line as a declaration of it, and as the definition other pieces
/// link to: its own no longer (`internal`), since they're other objects, but the program's (`hidden`).
fn shared_header(header: &str) -> (String, String) {
  let words: Vec<&str> = header
    .split(' ')
    .enumerate()
    .map(|(i, w)| match w {
      "internal" | "private" if i == 1 => "hidden",
      w => w,
    })
    .collect();
  let defined = words.join(" ");
  let declared = format!(
    "declare {}\n",
    defined
      .strip_prefix("define ")
      .and_then(|d| d.strip_suffix(" {"))
      .unwrap_or_default()
  );
  (format!("{}\n", defined), declared)
}

/// A piece being put together: what it defines, and what that names.
pub(super) struct Piece<'t, 'a> {
  text: &'t Text<'a>,
  /// The functions (and, for the rest, the globals) defined in it, by index.
  pub(super) defined: BTreeSet<usize>,
  /// The functions it has a copy of if it names them, for LLVM to inline: the linker keeps one of
  /// those that are left.
  copyable: &'t HashSet<usize>,
  /// Those of them it does name.
  pub(super) copied: BTreeSet<usize>,
  /// What it names besides: by index, in the module's order.
  named: BTreeSet<usize>,
  types: BTreeSet<usize>,
  /// Whether it's the rest, which defines the globals that are in one place.
  rest: bool,
}

impl<'t, 'a> Piece<'t, 'a> {
  pub(super) fn new(
    text: &'t Text<'a>,
    defined: BTreeSet<usize>,
    copyable: &'t HashSet<usize>,
    rest: bool,
  ) -> Self {
    Piece {
      text,
      defined,
      copyable,
      copied: BTreeSet::new(),
      named: BTreeSet::new(),
      types: BTreeSet::new(),
      rest,
    }
  }

  /// Notes what `text` names, and what the constants and types among that name.
  fn names(&mut self, text: &str) -> Option<()> {
    for name in names_after(text, '%') {
      if let Some(&i) = self.text.type_index.get(name) {
        if self.types.insert(i) {
          self.names(self.text.types[i].1)?;
        }
      }
    }
    for name in names_after(text, '@') {
      let Some(&i) = self.text.index.get(name) else {
        continue;
      };
      if self.defined.contains(&i) || !self.named.insert(i) {
        continue;
      }
      match &self.text.items[i].1 {
        Item::Global(global) => match sharing(name, global)? {
          // Its type, where it's only declared.
          Sharing::InTheRest { declared, .. } if !self.rest => self.names(&declared)?,
          _ => self.names(global)?,
        },
        // The types its declaration is written with.
        Item::Define { header, body } => {
          self.names(header)?;
          if self.copyable.contains(&i) {
            self.copied.insert(i);
            self.names(body)?;
          }
        }
        Item::Declare(line) => self.names(line)?,
      }
    }
    Some(())
  }

  /// Finds all that what it defines names.
  pub(super) fn gather(&mut self) -> Option<()> {
    for i in self.defined.clone() {
      match &self.text.items[i].1 {
        Item::Define { header, body } => {
          self.names(header)?;
          self.names(body)?;
        }
        Item::Global(global) => self.names(global)?,
        Item::Declare(_) => {}
      }
    }
    Some(())
  }

  /// Its text, once it's `gather`ed. The functions in `kept` are its own: nothing else names them.
  pub(super) fn written(&self, kept: &HashSet<usize>) -> Option<String> {
    let mut metadata = Metadata {
      of: &self.text.metadata,
      numbers: HashMap::new(),
      order: Vec::new(),
    };
    let mut out = self.text.target.clone();
    for &i in &self.types {
      let (name, definition) = self.text.types[i];
      out.push_str(&format!("%{} = type {}\n", name, definition));
    }
    let all: BTreeSet<usize> = self.defined.union(&self.named).copied().collect();
    let mut functions = String::new();
    for i in all {
      let (name, item) = &self.text.items[i];
      let here = self.defined.contains(&i);
      match item {
        Item::Global(global) => match sharing(name, global)? {
          Sharing::Everywhere(text) => out.push_str(&text),
          Sharing::InTheRest { defined, declared } => {
            out.push_str(if self.rest { &defined } else { &declared })
          }
          Sharing::Outside => out.push_str(&format!("@{} = {}\n", name, global)),
        },
        Item::Declare(line) => {
          functions.push_str(line);
          functions.push('\n');
        }
        Item::Define { header, body } => {
          let (defined, declared) = shared_header(header);
          if here || self.copied.contains(&i) {
            if kept.contains(&i) {
              functions.push_str(&defined.replacen("define hidden ", "define internal ", 1));
            } else if here {
              functions.push_str(&defined);
            } else {
              // In a group of its own where there are such, for the linker to leave out the others.
              let comdat = !cfg!(target_os = "macos");
              if comdat {
                out.push_str(&format!("${} = comdat any\n", name));
              }
              let copy = defined.replacen("define hidden ", "define linkonce_odr hidden ", 1);
              functions.push_str(copy.strip_suffix(" {\n")?);
              functions.push_str(if comdat { " comdat {\n" } else { " {\n" });
            }
            if self.text.metadata.is_empty() {
              functions.push_str(body);
            } else {
              metadata.renumbered(body, &mut functions)?;
            }
          } else {
            functions.push_str(&declared);
          }
        }
      }
    }
    out.push_str(&functions);
    metadata.written(&mut out)?;
    Some(out)
  }
}

/// `ir`, a whole module's text, cut into pieces. `None` when it can't be.
pub(crate) fn cut(ir: &str) -> Option<Pieces> {
  let text = Text::read(ir)?;
  let copyable = HashSet::new();
  let piece = |defined: BTreeSet<usize>, rest: bool| {
    let mut piece = Piece::new(&text, defined, &copyable, rest);
    piece.gather()?;
    piece.written(&HashSet::new())
  };
  let mut functions = Vec::new();
  let mut rest = BTreeSet::new();
  for (i, (name, item)) in text.items.iter().enumerate() {
    match item {
      Item::Define { .. } if !stays(name.trim_matches('"')) => {
        functions.push((name.to_string(), piece(BTreeSet::from([i]), false)?));
      }
      Item::Define { .. } => {
        rest.insert(i);
      }
      Item::Global(global) => {
        if in_the_rest(name, global)? {
          rest.insert(i);
        }
      }
      Item::Declare(_) => {}
    }
  }
  Some(Pieces {
    functions,
    rest: piece(rest, true)?,
  })
}

/// What an object is kept under: a hash of the `text` it's made from, and of what else decides the
/// machine code: `format`, for how it's made, and `machine`.
pub(super) fn key(format: &str, text: &str, machine: &str) -> String {
  let (format, machine, text) = (format.as_bytes(), machine.as_bytes(), text.as_bytes());
  format!(
    "{:016x}{:016x}",
    stable_hash(&[b"a", format, machine, text]),
    stable_hash(&[text, machine, format, b"b"])
  )
}

/// LLVM's version and the machine `m` makes code for, for `key`.
pub(super) fn machine_name(m: &TargetMachine) -> String {
  let (major, minor, patch) = inkwell::support::get_llvm_version();
  format!(
    "llvm {}.{}.{} {} {} {}",
    major,
    minor,
    patch,
    m.get_triple().as_str().to_string_lossy(),
    m.get_cpu().to_string_lossy(),
    m.get_feature_string().to_string_lossy()
  )
}

/// `text`, a module, read.
pub(super) fn module<'ctx>(text: &str, context: &'ctx Context) -> Result<Module<'ctx>, String> {
  let buffer = MemoryBuffer::create_from_memory_range_copy(text.as_bytes(), "piece");
  context.create_module_from_ir(buffer).map_err(|e| {
    format!(
      "a piece of the module doesn't read: {}",
      e.to_string_lossy()
    )
  })
}

/// Compiles `text`, a module, to the object file `path`, with `machine`.
fn compile(text: &str, machine: &TargetMachine, path: &Path) -> Result<(), String> {
  let context = Context::create();
  let module = module(text, &context)?;
  machine
    .write_to_file(&module, FileType::Object, path)
    .map_err(|e| format!("Failed to write object file: {}", e))
}

/// Has `write` make the file `path` of a cache. It's written beside it, then moved into place: another
/// build, in this process or not, may be making the same one.
pub(super) fn keep(
  path: &Path,
  write: impl FnOnce(&Path) -> Result<(), String>,
) -> Result<(), String> {
  static WRITTEN: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
  let dir = path.parent().expect("in a directory of the cache");
  std::fs::create_dir_all(dir).map_err(|e| format!("Failed to create {}: {}", dir.display(), e))?;
  let partial = path.with_extension(format!(
    "{}-{}.partial",
    std::process::id(),
    WRITTEN.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
  ));
  write(&partial)?;
  std::fs::rename(&partial, path).map_err(|e| format!("Failed to keep {}: {}", path.display(), e))
}

/// The object files of `pieces`: each function's from `cache`, compiled into it first if it
/// isn't there (several at a time), in the module's order; and the rest's, compiled to
/// `rest_path` every time. `machine` makes a target machine, one for each thread.
pub(crate) fn objects(
  pieces: &Pieces,
  cache: &Path,
  rest_path: &Path,
  machine: &(dyn Fn() -> Result<TargetMachine, String> + Sync),
) -> Result<Vec<PathBuf>, String> {
  let described = machine_name(&machine()?);
  let paths: Vec<PathBuf> = pieces
    .functions
    .iter()
    .map(|(_, text)| {
      let key = key(FORMAT, text, &described);
      cache.join(&key[..2]).join(format!("{}.o", key))
    })
    .collect();
  let missing: Vec<usize> = (0..paths.len()).filter(|&i| !paths[i].is_file()).collect();
  let next = std::sync::atomic::AtomicUsize::new(0);
  let threads = std::thread::available_parallelism()
    .map_or(1, |n| n.get())
    .min(missing.len() / 16 + 1);
  let work = || -> Result<(), String> {
    let machine = machine()?;
    loop {
      let n = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
      let Some(&i) = missing.get(n) else {
        return Ok(());
      };
      let (name, text) = &pieces.functions[i];
      keep(&paths[i], |path| compile(text, &machine, path))
        .map_err(|e| format!("{} (`{}`)", e, name))?;
    }
  };
  let results: Vec<Result<(), String>> = std::thread::scope(|scope| {
    let others: Vec<_> = (1..threads).map(|_| scope.spawn(work)).collect();
    let mut results = vec![compile(&pieces.rest, &machine()?, rest_path), work()];
    results.extend(others.into_iter().map(|t| {
      t.join()
        .unwrap_or_else(|_| Err("a thread compiling stopped".to_string()))
    }));
    Ok::<_, String>(results)
  })?;
  results.into_iter().collect::<Result<Vec<()>, String>>()?;
  Ok(paths)
}

#[cfg(test)]
mod tests {
  use super::*;

  const MODULE: &str = r#"; ModuleID = 'main'
source_filename = "main"
target triple = "x86_64-pc-linux-gnu"

%pair = type { ptr, i64 }
%unused = type { i8 }

@strlit_1 = private constant [3 x i8] c"hi\00"
@count = internal global i64 0
@slots = private thread_local(localexec) global [4 x ptr] zeroinitializer
@table = constant [1 x ptr] [ptr @"f_m/first"]

declare void @puts(ptr) #0

define internal i64 @"f_m/first"(%pair %0) #1 {
entry:
  call void @puts(ptr @strlit_1) #0
  %n = load i64, ptr @count, align 8
  ret i64 %n
}

define internal void @second() #1 {
entry:
  %s = load ptr, ptr @slots, align 8
  %r = call i64 @"f_m/first"(%pair zeroinitializer)
  ret void
}

define i32 @main() #1 {
entry:
  call void @second()
  ret i32 0
}

attributes #0 = { nounwind }
attributes #1 = { "frame-pointer"="non-leaf" }
"#;

  #[test]
  fn a_module_is_cut_into_a_piece_for_each_function() {
    let pieces = cut(MODULE).expect("cut");
    let names: Vec<&str> = pieces.functions.iter().map(|(n, _)| n.as_str()).collect();
    assert_eq!(names, ["\"f_m/first\"", "second"]);
    assert_eq!(
      pieces.functions[0].1,
      r#"target triple = "x86_64-pc-linux-gnu"
%pair = type { ptr, i64 }
@strlit_1 = linkonce_odr hidden constant [3 x i8] c"hi\00"
@count = external hidden global i64
declare void @puts(ptr) nounwind
define hidden i64 @"f_m/first"(%pair %0) "frame-pointer"="non-leaf" {
entry:
  call void @puts(ptr @strlit_1) nounwind
  %n = load i64, ptr @count, align 8
  ret i64 %n
}
"#
    );
    assert_eq!(
      pieces.functions[1].1,
      r#"target triple = "x86_64-pc-linux-gnu"
%pair = type { ptr, i64 }
@slots = external hidden thread_local(localexec) global [4 x ptr]
declare hidden i64 @"f_m/first"(%pair %0) "frame-pointer"="non-leaf"
define hidden void @second() "frame-pointer"="non-leaf" {
entry:
  %s = load ptr, ptr @slots, align 8
  %r = call i64 @"f_m/first"(%pair zeroinitializer)
  ret void
}
"#
    );
    assert_eq!(
      pieces.rest,
      r#"target triple = "x86_64-pc-linux-gnu"
%pair = type { ptr, i64 }
@count = hidden global i64 0
@slots = hidden thread_local(localexec) global [4 x ptr] zeroinitializer
@table = constant [1 x ptr] [ptr @"f_m/first"]
declare hidden i64 @"f_m/first"(%pair %0) "frame-pointer"="non-leaf"
declare hidden void @second() "frame-pointer"="non-leaf"
define i32 @main() "frame-pointer"="non-leaf" {
entry:
  call void @second()
  ret i32 0
}
"#
    );
  }

  #[test]
  fn a_piece_does_not_depend_on_the_other_functions() {
    let other = "define internal void @other() #1 {\nentry:\n  ret void\n}\n\ndefine i32 @main()";
    let with_other = MODULE.replacen("define i32 @main()", other, 1);
    let (alone, among) = (cut(MODULE).expect("cut"), cut(&with_other).expect("cut"));
    for (name, text) in &alone.functions {
      assert!(
        among.functions.contains(&(name.clone(), text.clone())),
        "{}",
        name
      );
    }
  }

  #[test]
  fn what_is_not_known_leaves_the_module_whole() {
    assert!(cut(&format!(
      "{}!llvm.ident = !{{!0}}\n!0 = !{{i32 1}}\n",
      MODULE
    ))
    .is_none());
    assert!(cut(&MODULE.replace("@second() #1 {", "@second() #1 personality ptr @p {")).is_none());
  }
}
