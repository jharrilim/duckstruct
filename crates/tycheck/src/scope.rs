use data_structures::FxIndexMap;

use crate::typed_db::TypedDatabaseIdx;

/// A frame is created whenever a new scope is entered. This happens for things
/// like blocks, functions, and loops.
#[derive(Debug, Default, Clone)]
pub struct Frame {
  /// Optionally defined for functions to allow for recursion detection.
  name: Option<String>,
  #[allow(unused)]
  debug_name: String,
  id: usize,
  #[allow(unused)]
  imports: FxIndexMap<String, TypedDatabaseIdx>,
  defs: FxIndexMap<String, TypedDatabaseIdx>,
  args: FxIndexMap<String, TypedDatabaseIdx>,
  /// used for identifying anonymous functions
  anon_counter: usize,
  /// A function's body (named or not), as opposed to a block or loop.
  function: bool,
  /// Functions this block defines further down, not checked yet, with their definitions:
  /// callable from function bodies inside the block before their definitions are reached.
  /// With each, the structs and values the block defines before it, which checking it
  /// ahead defines first (when they haven't been reached either).
  pending: FxIndexMap<String, (hir::stmt::Stmt, Vec<hir::stmt::Stmt>)>,
  /// Names this frame's definitions go by in the typed program, where that isn't the name
  /// written: a top-level `let` that redefines a name gets a hidden one of its own, so the
  /// earlier definition (which code above it, and functions defined before it, still use)
  /// keeps its name.
  renamed: FxIndexMap<String, String>,
  /// The definition each hidden name (in `renamed`, now or before) is of.
  hidden: FxIndexMap<String, TypedDatabaseIdx>,
  /// For a name this frame renamed, the definition it had here before, which the name
  /// written still refers to (a `let` defining it again goes by a hidden name).
  plain: FxIndexMap<String, TypedDatabaseIdx>,
  /// The definitions here that are `let`s, as opposed to functions, loop or pattern
  /// bindings and narrowed names.
  lets: std::collections::HashSet<String>,
}

impl Frame {
  pub fn global() -> Frame {
    Frame {
      debug_name: "global".to_string(),
      ..Default::default()
    }
  }
}

/// A scope is a stack of frames. The top frame is the current scope. We can use
/// this to resolve variables and functions in the current scope, and in the
/// correct order.
#[derive(Debug, Clone)]
pub struct Scope {
  frames: Vec<Frame>,
}

impl Default for Scope {
  fn default() -> Self {
    Self {
      frames: vec![Frame::global()],
    }
  }
}

impl Scope {
  pub fn current_frame(&self) -> &Frame {
    self.frames.last().unwrap()
  }
  pub fn current_frame_mut(&mut self) -> &mut Frame {
    self.frames.last_mut().unwrap()
  }

  pub fn push_frame(&mut self) {
    self.frames.push(self.new_frame());
  }

  /// Creates a new frame with a name. This is used for named functions.
  pub fn push_named_frame(&mut self, name: String) {
    let mut frame = self.new_named_frame(name);
    frame.function = true;
    self.frames.push(frame);
  }

  /// A frame for the body of a function without a name.
  pub fn push_function_frame(&mut self) {
    let mut frame = self.new_frame();
    frame.function = true;
    self.frames.push(frame);
  }

  /// Functions the current block defines further down (see [`Frame::pending`]).
  pub fn declare_pending(
    &mut self,
    defs: impl IntoIterator<Item = (String, hir::stmt::Stmt, Vec<hir::stmt::Stmt>)>,
  ) {
    let pending = &mut self.current_frame_mut().pending;
    for (name, stmt, before) in defs {
      // A name defined twice is the first definition until it's reached.
      pending.entry(name).or_insert((stmt, before));
    }
  }

  /// A function defined further down an enclosing block, as [`Scope::pending`] finds it:
  /// its definition, and this scope as it stands in that block (its frames up to that
  /// one), where the definition can be checked ahead of being reached.
  ///
  /// Also the block's depth (its frame's place in this scope).
  pub fn pending_def(
    &self,
    name: &str,
  ) -> Option<(hir::stmt::Stmt, Vec<hir::stmt::Stmt>, Scope, usize)> {
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        return None;
      }
      if let Some((stmt, before)) = frame.pending.get(name) {
        let scope = Scope {
          frames: self.frames[..=i].to_vec(),
        };
        return Some((stmt.clone(), before.clone(), scope, i));
      }
    }
    None
  }

  /// Where `name` stands as a function defined further down an enclosing block: `None`
  /// if it isn't one (it's defined, or not declared at all); `Some(true)` from inside a
  /// function body within that block, where it may be called; `Some(false)` from code
  /// that runs before its definition.
  pub fn pending(&self, name: &str) -> Option<bool> {
    let mut in_function = false;
    for frame in self.frames.iter().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        return None;
      }
      if frame.pending.contains_key(name) {
        return Some(in_function);
      }
      in_function |= frame.function;
    }
    None
  }

  pub fn new_named_frame(&self, name: String) -> Frame {
    Frame {
      name: Some(name),
      debug_name: format!(
        "{}#{}",
        self.current_frame().debug_name,
        self.frames.len() - 1
      ),
      id: self.frames.len() - 1,
      ..Default::default()
    }
  }

  fn new_frame(&self) -> Frame {
    Frame {
      debug_name: format!("frame {}", self.frames.len() - 1),
      id: self.frames.len() - 1,
      ..Frame::default()
    }
  }

  /// How many frames deep this scope is.
  pub fn depth(&self) -> usize {
    self.frames.len()
  }

  pub fn pop_frame(&mut self) -> Option<Frame> {
    self.frames.pop()
  }

  /// This scope's frames with `other`'s on top, so names `other` defines take precedence.
  ///
  /// Each frame is added once. (Adding `other`'s frames twice, as this used to, doubled the
  /// frame count at every level of an inlined recursive call, so type-checking recursion
  /// 20 calls deep took tens of seconds, and 100 deep ran out of memory.)
  pub fn extend_frames(&self, other: &Scope) -> Scope {
    let mut scope = self.clone();
    scope.frames.extend(other.frames.iter().cloned());
    scope
  }

  pub fn anonymous_function_name(&mut self) -> String {
    let frame = self.current_frame();
    // Starting this with a special symbol prevents collisions with user-defined
    // functions since they can't use those symbols.
    let name = format!("<>__anon__<{},{}>", frame.id, frame.anon_counter);
    self.current_frame_mut().anon_counter += 1;
    name
  }

  /// True when `name` resolves to a definition (a `let`, function or loop binding) rather
  /// than to a call's argument.
  pub fn is_definition(&self, name: &str) -> bool {
    self
      .frames
      .iter()
      .rev()
      .find_map(|frame| {
        if frame.defs.contains_key(name) {
          Some(true)
        } else if frame.args.contains_key(name) {
          Some(false)
        } else {
          None
        }
      })
      .unwrap_or(false)
  }

  pub fn define(&mut self, name: String, idx: TypedDatabaseIdx) {
    let frame = self.current_frame_mut();
    frame.pending.shift_remove(&name);
    frame.lets.remove(&name);
    frame.defs.insert(name, idx);
  }

  /// Defines `name` as a `let` (see [`Scope::is_let`]).
  pub fn define_let(&mut self, name: String, idx: TypedDatabaseIdx) {
    self.define(name.clone(), idx);
    self.current_frame_mut().lets.insert(name);
  }

  /// True when `name` resolves to a `let` binding.
  pub fn is_let(&self, name: &str) -> bool {
    self
      .frames
      .iter()
      .rev()
      .find_map(|frame| {
        if frame.defs.contains_key(name) {
          Some(frame.lets.contains(name))
        } else if frame.args.contains_key(name) {
          Some(false)
        } else {
          None
        }
      })
      .unwrap_or(false)
  }

  /// Has the current frame's definition of `name` go by `binding` (see [`Frame::renamed`]).
  /// `before`: what `name` was defined as in this frame before, if anything.
  pub fn rename(&mut self, name: String, binding: String, before: Option<TypedDatabaseIdx>) {
    let frame = self.current_frame_mut();
    if let Some(def) = frame.defs.get(&name) {
      frame.hidden.insert(binding.clone(), *def);
    }
    if !frame.renamed.contains_key(&name) {
      if let Some(before) = before {
        frame.plain.insert(name.clone(), before);
      }
    }
    frame.renamed.insert(name, binding);
  }

  /// What `name` was defined as in the current frame, if anything.
  pub fn frame_def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    self.current_frame().defs.get(name).copied()
  }

  /// The name the definition `name` refers to here goes by in the typed program: `name`
  /// itself unless that definition was given a hidden one.
  pub fn binding_name(&self, name: &str) -> String {
    for frame in self.frames.iter().rev() {
      if frame.defs.contains_key(name) {
        return frame.renamed.get(name).cloned().unwrap_or(name.to_string());
      }
      if frame.args.contains_key(name) {
        break;
      }
    }
    name.to_string()
  }

  /// The definition a hidden name (see [`Frame::renamed`]) is of, while it's in scope.
  pub fn renamed_def(&self, binding: &str) -> Option<TypedDatabaseIdx> {
    self
      .frames
      .iter()
      .rev()
      .find_map(|frame| frame.hidden.get(binding).copied())
  }

  /// The definition `name`, as written in the typed program, refers to: as [`Scope::def`],
  /// except where a `let` defined it again under a hidden name, when it's the one before.
  pub fn plain_def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    for frame in self.frames.iter().rev() {
      if frame.renamed.contains_key(name) {
        match frame.plain.get(name) {
          Some(def) => return Some(*def),
          // Defined around this frame before (or a parameter here).
          None => {
            if let Some(arg) = frame.args.get(name) {
              return Some(*arg);
            }
            continue;
          }
        }
      }
      if let Some(d) = frame.defs.get(name).or_else(|| frame.args.get(name)) {
        return Some(*d);
      }
    }
    None
  }

  /// Defines variables for the current frame in scope.
  pub fn define_all(&mut self, defs: &FxIndexMap<String, TypedDatabaseIdx>) {
    self.current_frame_mut().defs.extend(defs.clone());
  }

  pub fn define_args(&mut self, args: &FxIndexMap<String, TypedDatabaseIdx>) {
    self.current_frame_mut().args.extend(args.clone());
  }

  pub fn is_late_binding(&self, name: &str) -> bool {
    // Unless something inside it is named so too: a parameter, or a `let`.
    for frame in self.frames.iter().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        return false;
      }
      if frame.name.as_deref() == Some(name) {
        return true;
      }
    }
    false
  }

  /// Looks up a definition to see if it's in scope. Definitions are anything defined by "let",
  /// or function parameters.
  pub fn def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    let d = self
      .frames
      .iter()
      .rev()
      .find_map(|frame| frame.defs.get(name).or_else(|| frame.args.get(name)));
    d.copied()
  }

  /// Return a new function scope with all of the frames flattened into one.
  /// Any args defined in the non-topmost frame will become defs in the new
  /// scope's topmost frame. This is useful for closure capture.
  pub fn flatten(&self) -> Scope {
    let mut scope = Scope::default();
    let mut args = FxIndexMap::default();
    let mut defs = FxIndexMap::default();
    let mut renamed: FxIndexMap<String, String> = FxIndexMap::default();
    let mut hidden = FxIndexMap::default();
    let mut plain: FxIndexMap<String, TypedDatabaseIdx> = FxIndexMap::default();
    let mut lets = std::collections::HashSet::new();
    for frame in self.frames.iter() {
      for name in frame.defs.keys().chain(frame.args.keys()) {
        lets.remove(name);
      }
      lets.extend(frame.lets.iter().cloned());
      args.extend(frame.args.clone());
      defs.extend(frame.defs.clone());
      hidden.extend(frame.hidden.clone());
      // What a name renamed here stood for before; one renamed further out but defined
      // here stands for this.
      for name in frame.defs.keys().chain(frame.args.keys()) {
        if !frame.renamed.contains_key(name) {
          plain.shift_remove(name);
        }
      }
      for (name, def) in &frame.plain {
        plain.entry(name.clone()).or_insert(*def);
      }
      // A name defined again further in goes by its own name, unless renamed there too.
      for name in frame.defs.keys().chain(frame.args.keys()) {
        renamed.shift_remove(name);
      }
      renamed.extend(frame.renamed.clone());
    }
    let frame = scope.current_frame_mut();
    frame.defs = defs;
    frame.args = args;
    frame.renamed = renamed;
    frame.hidden = hidden;
    frame.plain = plain;
    frame.lets = lets;
    scope
  }

  /// Tries to find a function parameter in the current scope based on its name.
  pub fn param(&self, name: &str) -> Option<TypedDatabaseIdx> {
    self
      .frames
      .iter()
      .rev()
      .find_map(|frame| frame.args.get(name))
      .copied()
  }

  pub fn is_param(&self, idx: TypedDatabaseIdx) -> bool {
    self.current_frame().args.iter().any(|(_, &v)| v == idx)
  }

  pub fn def_name_similar_to(&self, name: &str) -> Option<String> {
    self.frames.iter().rev().find_map(|frame| {
      frame
        .defs
        .iter()
        .chain(frame.args.iter())
        .find(|(def_name, _)| distance::levenshtein(name, def_name) < 3)
        .map(|(s, _)| s.to_string())
    })
  }
}

#[cfg(test)]
mod tests {
  use data_structures::index_map;

  use crate::{typed_db::TypedDatabase, typed_hir::TypedExpr};

  use super::*;

  fn mock_ty_db() -> TypedDatabase {
    TypedDatabase::default()
  }

  impl TypedDatabase {
    fn mock_ty(&mut self) -> TypedDatabaseIdx {
      self.alloc(TypedExpr::Unresolved)
    }
  }

  #[test]
  pub fn test_scope() {
    Scope::default();
  }

  #[test]
  pub fn test_scope_with_definition() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();

    scope.define("x".to_string(), mock_ty);

    assert_eq!(scope.def("x"), Some(mock_ty));
  }

  #[test]
  pub fn test_scope_with_arg() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();

    scope.define_args(&index_map!("x".to_string() => mock_ty));

    assert_eq!(scope.def("x"), Some(mock_ty));
  }

  #[test]
  pub fn test_scope_with_definition_shadowing() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();
    let mock_ty2 = ty_db.mock_ty();

    scope.define("x".to_string(), mock_ty);
    scope.push_frame();
    scope.define("x".to_string(), mock_ty2);

    assert_eq!(scope.def("x"), Some(mock_ty2));
  }

  #[test]
  pub fn test_scope_def_shadowing_arg_in_same_frame() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();
    let mock_ty2 = ty_db.mock_ty();

    scope.define("x".to_string(), mock_ty);
    scope.define_args(&index_map!("x".to_string() => mock_ty2));

    assert_eq!(scope.def("x"), Some(mock_ty));
  }

  #[test]
  pub fn test_scope_flattened_uses_shadowed_definition() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();
    let mock_ty2 = ty_db.mock_ty();

    scope.define("x".to_string(), mock_ty);
    scope.push_frame();
    scope.define("x".to_string(), mock_ty2);

    let flattened = scope.flatten();

    assert_eq!(flattened.def("x"), Some(mock_ty2));
  }
}
