//! Names in the generated module that say what they name, not when it was first seen: a
//! kind's code (`o3f2a…` in `ds_drop_o3f2a…`) is a hash of what it's made of, and a
//! function that isn't a top-level one is told apart by where it's written. So an edit to
//! one function leaves the names in every other function's code as they were, which a
//! cache of compiled functions can key on.

use std::collections::hash_map::Entry;

use tycheck::typed_hir::FunctionDef;

use super::{Kind, LlvmGenerator};

/// A hash of `parts` that's the same on every run and every machine (FNV-1a, each part
/// with its length ahead of it so no two lists run together into the same bytes).
pub(crate) fn stable_hash(parts: &[&[u8]]) -> u64 {
  let mut h: u64 = 0xcbf2_9ce4_8422_2325;
  let mut eat = |bytes: &[u8]| {
    for b in bytes {
      h ^= u64::from(*b);
      h = h.wrapping_mul(0x0000_0100_0000_01b3);
    }
  };
  for part in parts {
    eat(&(part.len() as u64).to_le_bytes());
    eat(part);
  }
  h
}

/// `hash` written short, for a name: 40 of its bits, as 10 hex digits. Two things that
/// come to the same digits are told apart by a number after them (see `Codes::name`).
pub(crate) fn short(hash: u64) -> String {
  format!("{:010x}", hash >> 24)
}

/// The names given so far, by what they name, and what each name is taken by.
pub(crate) struct Codes<K> {
  by_key: std::collections::HashMap<K, String>,
  taken: std::collections::HashMap<String, K>,
}

impl<K> Default for Codes<K> {
  fn default() -> Self {
    Self {
      by_key: Default::default(),
      taken: Default::default(),
    }
  }
}

impl<K: Copy + Eq + std::hash::Hash> Codes<K> {
  pub(crate) fn get(&self, key: &K) -> Option<&String> {
    self.by_key.get(key)
  }

  /// The name for `key`, `base` unless something else has it already (only when two
  /// hashes meet), then `base_2`, `base_3`, ...
  pub(crate) fn name(&mut self, key: K, base: String) -> String {
    if let Some(name) = self.by_key.get(&key) {
      return name.clone();
    }
    let mut name = base.clone();
    let mut n = 2;
    loop {
      match self.taken.entry(name.clone()) {
        Entry::Vacant(free) => {
          free.insert(key);
          break;
        }
        Entry::Occupied(_) => {
          name = format!("{}_{}", base, n);
          n += 1;
        }
      }
    }
    self.by_key.insert(key, name.clone());
    name
  }
}

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// `kind`'s code, for the names of functions made for it: `n`, `s`, ... for the kinds
  /// that are one thing, and for the rest a letter and a hash of what it's made of
  /// (`o…` for an object, `a…` for an array).
  ///
  /// In what's written for wider processors, one with a vector somewhere that those have in other registers says so: a
  /// function that's given it there isn't the one for any processor (`cpu::widen_helpers`).
  pub(crate) fn code(&self, kind: Kind) -> String {
    let code = self.code_for_any(kind);
    match self.written_for.get() {
      Some(wide) if self.reaches_wide_vector(kind) => code + super::cpu::mark(wide),
      _ => code,
    }
  }

  fn code_for_any(&self, kind: Kind) -> String {
    match kind {
      Kind::Number => "n".to_string(),
      Kind::Num(t) => t.name().to_string(),
      Kind::Bool => "b".to_string(),
      Kind::Str => "s".to_string(),
      Kind::Bytes => "y".to_string(),
      Kind::Int => "i".to_string(),
      Kind::Vector(num, count) => tycheck::vectors::vector_name((num, count)),
      Kind::Mask(count) => tycheck::vectors::mask_name(count),
      other => self
        .codes
        .borrow()
        .get(&other)
        .cloned()
        .expect("a kind is named when it's registered"),
    }
  }

  /// Name `kind`, just registered, after `description`: what it's made of, written with
  /// the codes of the kinds in it.
  pub(crate) fn name_kind(&self, kind: Kind, description: &str) {
    let letter = match kind {
      Kind::Object(_) => "o",
      Kind::Func(_) => "c",
      Kind::Array(_) => "a",
      Kind::Map(_) => "m",
      Kind::Union(_) => "u",
      Kind::Task(_) => "t",
      Kind::Boxed(_) => "x",
      Kind::Channel(_) => "h",
      _ => return,
    };
    let base = format!(
      "{}{}",
      letter,
      short(stable_hash(&[letter.as_bytes(), description.as_bytes()]))
    );
    self.codes.borrow_mut().name(kind, base);
  }

  /// What tells `def` apart from other functions of its name: a hash of the module it's
  /// in and where in that it's written (`ast::expr::Function::place`).
  /// Two checked copies of one function (the checker checks some again for a call) get
  /// a number after it, in the order they're first asked for.
  pub(crate) fn site_label(&self, def: &FunctionDef) -> String {
    if let Some(label) = self.site_labels.borrow().get(&def.body) {
      return label.clone();
    }
    let hir = &self.tycheck.hir_db;
    let functions = self
      .functions_by_body
      .get_or_init(|| hir.functions_by_body());
    let place = functions
      .get(&def.body_hir)
      .and_then(|f| match hir.get_expr(f) {
        hir::Expr::Function { ast, .. } => Some(ast.place()),
        _ => None,
      })
      .unwrap_or_else(|| def.name.clone().unwrap_or_default());
    let module = hir.module_of(def.body_hir).unwrap_or("");
    let hash = stable_hash(&[module.as_bytes(), place.as_bytes()]);
    self.site_labels.borrow_mut().name(def.body, short(hash))
  }
}
