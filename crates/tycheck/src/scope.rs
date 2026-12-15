use std::cell::{Cell, RefCell};
use std::rc::Rc;

use data_structures::FxIndexMap;

use crate::typed_db::TypedDatabaseIdx;

/// What's in every hidden name given to a `let` that shadows another (see
/// [`Frame::renamed`]).
pub const HIDDEN: &str = "__ds_";

/// A function defined further down its block, not checked yet, with the structs and values
/// the block defines before it, which checking it ahead defines first (when they haven't
/// been reached either).
#[derive(Debug)]
pub struct PendingDef {
  pub stmt: hir::stmt::Stmt,
  pub before: Vec<Rc<hir::stmt::Stmt>>,
}

/// What names stand for. The names are shared, as a closure has a copy of every name it
/// can see.
type Names<T> = FxIndexMap<Rc<str>, T>;

/// A frame is created whenever a new scope is entered. This happens for things
/// like blocks, functions, and loops.
#[derive(Debug, Default, Clone)]
pub struct Frame {
  /// Optionally defined for functions to allow for recursion detection.
  name: Option<String>,
  id: usize,
  defs: Names<TypedDatabaseIdx>,
  args: Names<TypedDatabaseIdx>,
  /// used for identifying anonymous functions
  anon_counter: usize,
  /// A function's body (named or not), as opposed to a block or loop.
  function: bool,
  /// Functions this block defines further down, not checked yet, with their definitions:
  /// callable from function bodies inside the block before their definitions are reached.
  pending: Names<Rc<PendingDef>>,
  /// Names this frame's definitions go by in the typed program, where that isn't the name
  /// written: a top-level `let` that redefines a name gets a hidden one of its own, so the
  /// earlier definition (which code above it, and functions defined before it, still use)
  /// keeps its name.
  renamed: Names<Rc<str>>,
  /// The definition each hidden name (in `renamed`, now or before) is of.
  hidden: Names<TypedDatabaseIdx>,
  /// For a name this frame renamed, the definition it had here before, which the name
  /// written still refers to (a `let` defining it again goes by a hidden name).
  plain: Names<TypedDatabaseIdx>,
  /// The definitions here that are `let`s, as opposed to functions, loop or pattern
  /// bindings and narrowed names.
  lets: Names<()>,
  /// For a closure's captured names (see [`Scope::flatten`]) taken while a called function's
  /// body was being watched: which of them came from outside that body.
  taken: Option<Rc<Taken>>,
}

/// What a called function's body (being checked for that call) looks up beyond itself: the
/// names its closure doesn't have, which are the caller's to say. The check can stand for
/// another call only where they mean the same (see `inference/repeats.rs`).
#[derive(Debug)]
pub struct Watch {
  /// The caller's frames are the ones below this one.
  base: usize,
  /// The watch on the body the call is in, if any.
  outer: Option<Rc<Watch>>,
  /// Each with the outermost frame it was looked up in (0 when none has it).
  names: RefCell<Names<(Needs, usize)>>,
  /// The outermost frame where one of them was a function still being checked, or not
  /// reached yet, if any was: what it is changes.
  unsettled: Cell<Option<usize>>,
}

/// What a watched body needs to be the same of a name in its caller's scope.
#[derive(Debug, Clone, Copy, Default, PartialEq)]
struct Needs {
  /// What it means.
  meaning: bool,
  /// Whether it's there at all: a `let` in the body goes by a hidden name if it is.
  presence: bool,
}

const MEANING: Needs = Needs {
  meaning: true,
  presence: false,
};
const PRESENCE: Needs = Needs {
  meaning: false,
  presence: true,
};

impl Watch {
  /// Notes that the body needs `needs` of `name`, which is in frame `at` (or nowhere: 0),
  /// if that's outside it. The bodies around it are told when it's done
  /// ([`Watch::done`]), as calls can be followed very deep.
  fn note(&self, name: &str, at: usize, needs: Needs) {
    if at >= self.base {
      return;
    }
    let mut names = self.names.borrow_mut();
    if !names.contains_key(name) {
      names.insert(Rc::from(name), (Needs::default(), at));
    }
    let (known, outermost) = &mut names[name];
    known.meaning |= needs.meaning;
    known.presence |= needs.presence;
    *outermost = at.min(*outermost);
  }

  fn note_unsettled(&self, at: usize) {
    if at < self.base {
      let outermost = self.unsettled.get().map_or(at, |other| at.min(other));
      self.unsettled.set(Some(outermost));
    }
  }

  /// Tells the watch on the body the call is in what this one's body looked up, now that
  /// it's been checked: what's outside that one too is needed by both.
  pub fn done(&self) {
    let Some(outer) = &self.outer else {
      return;
    };
    for (name, (needs, at)) in self.names.borrow().iter() {
      outer.note(name, *at, *needs);
    }
    if let Some(at) = self.unsettled.get() {
      outer.note_unsettled(at);
    }
  }
}

/// What a body checked for a call took from its caller's scope ([`Scope::taken_by`]).
#[derive(Debug)]
pub struct FromCaller(Vec<(Rc<str>, Needed)>);

/// What was needed of one name, as it was.
#[derive(Debug)]
struct Needed {
  meaning: Option<Meaning>,
  present: Option<bool>,
}

impl FromCaller {
  /// The definitions it has.
  pub fn definitions(&self) -> impl Iterator<Item = TypedDatabaseIdx> + '_ {
    self
      .0
      .iter()
      .filter_map(|(_, needed)| needed.meaning.as_ref()?.def)
  }
}

/// Which of a closure's captured names are from the watched body it was made in: the
/// others came from the caller's scope, so using one is looking it up there.
#[derive(Debug)]
struct Taken {
  watch: Rc<Watch>,
  /// Names the body itself defines, and its parameters.
  own: Names<()>,
}

/// What code that uses a name refers to.
#[derive(Debug, PartialEq)]
pub enum Reference<'a> {
  /// A function without a definition yet, which can be called all the same: the one being
  /// checked, or one defined further down.
  Unfinished,
  /// A `let`, a function, a loop or pattern's binding, or a narrowed name, and the name it
  /// goes by in the typed program where that's a hidden one ([`Frame::renamed`]).
  Definition {
    def: TypedDatabaseIdx,
    is_let: bool,
    renamed: Option<&'a str>,
  },
  Argument(TypedDatabaseIdx),
  Missing,
}

/// What a name refers to somewhere: everything a lookup there can give.
#[derive(Debug, Clone, PartialEq)]
struct Meaning {
  def: Option<TypedDatabaseIdx>,
  definition: bool,
  is_let: bool,
  renamed: Option<Rc<str>>,
  plain: Option<TypedDatabaseIdx>,
  hidden: Option<TypedDatabaseIdx>,
}

impl Frame {
  pub fn global() -> Frame {
    Frame::default()
  }

  /// What `name`, as written in the typed program, refers to in this frame (see
  /// [`Scope::plain_def`]).
  fn plain_def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    let def = if self.renamed.contains_key(name) {
      // With neither, it was defined around this frame before.
      self.plain.get(name).or_else(|| self.args.get(name))
    } else {
      self.defs.get(name).or_else(|| self.args.get(name))
    };
    def.copied()
  }

  /// Forgets what `name` means, for a frame further in to say (see [`Scope::flatten`]).
  fn forget(&mut self, name: &str) {
    self.defs.shift_remove(name);
    self.args.shift_remove(name);
    self.lets.shift_remove(name);
    self.plain.shift_remove(name);
    self.renamed.shift_remove(name);
  }
}

/// A scope is a stack of frames. The top frame is the current scope. We can use
/// this to resolve variables and functions in the current scope, and in the
/// correct order.
///
/// Scopes are copied often (for each call checked, among others), so copies share their
/// frames: one is copied only when a scope that shares it changes it.
#[derive(Debug, Clone)]
pub struct Scope {
  frames: Vec<Rc<Frame>>,
  /// Set while this is the scope of a called function's body.
  watch: Option<Rc<Watch>>,
}

impl Default for Scope {
  fn default() -> Self {
    Self {
      frames: vec![Rc::new(Frame::global())],
      watch: None,
    }
  }
}

impl Scope {
  pub fn current_frame(&self) -> &Frame {
    self.frames.last().unwrap()
  }
  pub fn current_frame_mut(&mut self) -> &mut Frame {
    Rc::make_mut(self.frames.last_mut().unwrap())
  }

  pub fn push_frame(&mut self) {
    self.frames.push(Rc::new(self.new_frame()));
  }

  /// Creates a new frame with a name. This is used for named functions.
  pub fn push_named_frame(&mut self, name: String) {
    let mut frame = self.new_named_frame(name);
    frame.function = true;
    self.frames.push(Rc::new(frame));
  }

  /// A frame for the body of a function without a name.
  pub fn push_function_frame(&mut self) {
    let mut frame = self.new_frame();
    frame.function = true;
    self.frames.push(Rc::new(frame));
  }

  /// Functions the current block defines further down (see [`Frame::pending`]).
  pub fn declare_pending(&mut self, defs: impl IntoIterator<Item = (String, PendingDef)>) {
    let pending = &mut self.current_frame_mut().pending;
    for (name, def) in defs {
      // A name defined twice is the first definition until it's reached.
      pending.entry(name.into()).or_insert_with(|| Rc::new(def));
    }
  }

  /// A function defined further down an enclosing block, as [`Scope::pending`] finds it,
  /// and the block's depth (its frame's place in this scope).
  pub fn pending_def(&self, name: &str) -> Option<(Rc<PendingDef>, usize)> {
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        self.note(name, i);
        return None;
      }
      if let Some(def) = frame.pending.get(name) {
        self.note_unsettled(i);
        return Some((Rc::clone(def), i));
      }
    }
    self.note(name, 0);
    None
  }

  /// This scope with `closure`'s frames on top, for checking the body of a function called
  /// from here: what it looks up here, rather than in them, is noted in the watch.
  pub fn called(&self, closure: &Scope) -> (Scope, Rc<Watch>) {
    let mut scope = self.extend_frames(closure);
    let watch = Rc::new(Watch {
      base: self.frames.len(),
      outer: self.watch.clone(),
      names: RefCell::default(),
      unsettled: Cell::new(None),
    });
    scope.watch = Some(Rc::clone(&watch));
    (scope, watch)
  }

  /// Notes looking `name` up, which frame `at` has (0 when none does), for the watched
  /// bodies that frame is outside of.
  fn note(&self, name: &str, at: usize) {
    if let Some(watch) = &self.watch {
      watch.note(name, at, MEANING);
    }
    if let Some(taken) = self.frames[at].taken.as_deref() {
      taken.note(name);
    }
  }

  /// As [`Scope::note`], of a function still being checked, or one not reached yet.
  fn note_unsettled(&self, at: usize) {
    if let Some(watch) = &self.watch {
      watch.note_unsettled(at);
    }
  }

  /// Everything looking `name` up here can give, or `None` while it's a function still
  /// being checked, or one not reached yet.
  fn meaning(&self, name: &str) -> Option<Meaning> {
    let (frame, unfinished) = self.look_up(name);
    if unfinished.is_some() {
      return None;
    }
    let definition = frame.and_then(|f| f.defs.get(name)).copied();
    Some(Meaning {
      def: definition.or_else(|| frame?.args.get(name).copied()),
      definition: definition.is_some(),
      is_let: definition.is_some() && frame.is_some_and(|f| f.lets.contains_key(name)),
      renamed: definition
        .and(frame)
        .and_then(|f| f.renamed.get(name).cloned()),
      plain: self.plain_def(name),
      hidden: self.renamed_def(name),
    })
  }

  /// What code here that uses `name` refers to.
  pub fn reference(&self, name: &str) -> Reference<'_> {
    let (frame, unfinished) = self.look_up(name);
    if unfinished == Some(true) {
      return Reference::Unfinished;
    }
    let Some(frame) = frame else {
      return Reference::Missing;
    };
    match frame.defs.get(name) {
      Some(def) => Reference::Definition {
        def: *def,
        is_let: frame.lets.contains_key(name),
        renamed: frame.renamed.get(name).map(|binding| &**binding),
      },
      None => Reference::Argument(frame.args[name]),
    }
  }

  /// The innermost frame that defines `name` or has an argument called that, and whether,
  /// before that, it's a function without a definition yet: `Some(true)` for one being
  /// checked ([`Scope::is_late_binding`]), or defined further down where it may be called
  /// ([`Scope::pending`]), `Some(false)` where it may not.
  fn look_up(&self, name: &str) -> (Option<&Frame>, Option<bool>) {
    let mut in_function = false;
    let mut unfinished = None;
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        self.note(name, i);
        return (Some(frame), unfinished);
      }
      if frame.name.as_deref() == Some(name) {
        self.note_unsettled(i);
        unfinished = Some(true);
      } else if unfinished.is_none() && frame.pending.contains_key(name) {
        self.note_unsettled(i);
        unfinished = Some(in_function);
      }
      in_function |= frame.function;
    }
    self.note(name, 0);
    (None, unfinished)
  }

  /// Whether `name` is a definition or an argument here, whatever it is.
  pub fn is_present(&self, name: &str) -> bool {
    let at = self.find(name);
    if let Some(watch) = &self.watch {
      watch.note(name, at.unwrap_or(0), PRESENCE);
    }
    if let Some(taken) = self.frames[at.unwrap_or(0)].taken.as_deref() {
      taken.note(name);
    }
    at.is_some()
  }

  /// What a body called from here, checked just now under `watch`, took from this scope:
  /// `None` when that isn't settled.
  pub fn taken_by(&self, watch: &Watch) -> Option<FromCaller> {
    if watch.unsettled.get().is_some() {
      return None;
    }
    let names = watch.names.borrow();
    let mut taken = Vec::with_capacity(names.len());
    for (name, (needs, _)) in names.iter() {
      let needed = Needed {
        meaning: match needs.meaning {
          true => Some(self.meaning(name)?),
          false => None,
        },
        present: needs.presence.then(|| self.is_present(name)),
      };
      taken.push((name.clone(), needed));
    }
    Some(FromCaller(taken))
  }

  /// Whether a body called from here would take the same from this scope.
  pub fn gives(&self, taken: &FromCaller) -> bool {
    taken.0.iter().all(|(name, needed)| {
      needed.present.is_none_or(|p| self.is_present(name) == p)
        && (needed.meaning.is_none() || self.meaning(name) == needed.meaning)
    })
  }

  /// This scope as it stands in the block `depth` deep: its frames up to that one, where
  /// a function [`Scope::pending_def`] finds can be checked ahead of being reached.
  pub fn up_to(&self, depth: usize) -> Scope {
    Scope {
      frames: self.frames[..=depth].to_vec(),
      watch: self.watch.clone(),
    }
  }

  /// Where `name` stands as a function defined further down an enclosing block: `None`
  /// if it isn't one (it's defined, or not declared at all); `Some(true)` from inside a
  /// function body within that block, where it may be called; `Some(false)` from code
  /// that runs before its definition.
  pub fn pending(&self, name: &str) -> Option<bool> {
    let mut in_function = false;
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        self.note(name, i);
        return None;
      }
      if frame.pending.contains_key(name) {
        self.note_unsettled(i);
        return Some(in_function);
      }
      in_function |= frame.function;
    }
    self.note(name, 0);
    None
  }

  pub fn new_named_frame(&self, name: String) -> Frame {
    Frame {
      name: Some(name),
      id: self.frames.len() - 1,
      ..Default::default()
    }
  }

  fn new_frame(&self) -> Frame {
    Frame {
      id: self.frames.len() - 1,
      ..Frame::default()
    }
  }

  /// How many frames deep this scope is.
  pub fn depth(&self) -> usize {
    self.frames.len()
  }

  pub fn pop_frame(&mut self) {
    self.frames.pop();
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
      .found(name)
      .is_some_and(|frame| frame.defs.contains_key(name))
  }

  /// The innermost frame with a definition or an argument called `name`.
  fn found(&self, name: &str) -> Option<&Frame> {
    let at = self.find(name);
    self.note(name, at.unwrap_or(0));
    at.map(|i| &*self.frames[i])
  }

  fn find(&self, name: &str) -> Option<usize> {
    self
      .frames
      .iter()
      .rposition(|f| f.defs.contains_key(name) || f.args.contains_key(name))
  }

  pub fn define(&mut self, name: String, idx: TypedDatabaseIdx) {
    let frame = self.current_frame_mut();
    frame.pending.shift_remove(&*name);
    frame.lets.swap_remove(&*name);
    frame.defs.insert(name.into(), idx);
  }

  /// Defines `name` as a `let` (see [`Scope::is_let`]).
  pub fn define_let(&mut self, name: String, idx: TypedDatabaseIdx) {
    self.define(name.clone(), idx);
    self.current_frame_mut().lets.insert(name.into(), ());
  }

  /// True when `name` resolves to a `let` binding.
  pub fn is_let(&self, name: &str) -> bool {
    self
      .found(name)
      .is_some_and(|frame| frame.defs.contains_key(name) && frame.lets.contains_key(name))
  }

  /// Has the current frame's definition of `name` go by `binding` (see [`Frame::renamed`]).
  /// `before`: what `name` was defined as in this frame before, if anything.
  pub fn rename(&mut self, name: String, binding: String, before: Option<TypedDatabaseIdx>) {
    let (name, binding): (Rc<str>, Rc<str>) = (name.into(), binding.into());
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

  /// The definition a hidden name (see [`Frame::renamed`]) is of, while it's in scope.
  pub fn renamed_def(&self, binding: &str) -> Option<TypedDatabaseIdx> {
    // Most names asked about are written ones, which no frame has here.
    if !binding.contains(HIDDEN) {
      return None;
    }
    let at = self
      .frames
      .iter()
      .rposition(|frame| frame.hidden.contains_key(binding));
    self.note(binding, at.unwrap_or(0));
    self.frames[at?].hidden.get(binding).copied()
  }

  /// The definition `name`, as written in the typed program, refers to: as [`Scope::def`],
  /// except where a `let` defined it again under a hidden name, when it's the one before.
  pub fn plain_def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if let Some(def) = frame.plain_def(name) {
        self.note(name, i);
        return Some(def);
      }
    }
    self.note(name, 0);
    None
  }

  /// Defines variables for the current frame in scope.
  pub fn define_all(&mut self, defs: &FxIndexMap<String, TypedDatabaseIdx>) {
    let defs = defs.iter().map(|(name, def)| (name.as_str().into(), *def));
    self.current_frame_mut().defs.extend(defs);
  }

  pub fn define_args(&mut self, args: &FxIndexMap<String, TypedDatabaseIdx>) {
    let args = args.iter().map(|(name, arg)| (name.as_str().into(), *arg));
    self.current_frame_mut().args.extend(args);
  }

  pub fn is_late_binding(&self, name: &str) -> bool {
    // Unless something inside it is named so too: a parameter, or a `let`.
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.defs.contains_key(name) || frame.args.contains_key(name) {
        self.note(name, i);
        return false;
      }
      if frame.name.as_deref() == Some(name) {
        self.note_unsettled(i);
        return true;
      }
    }
    self.note(name, 0);
    false
  }

  /// Looks up a definition to see if it's in scope. Definitions are anything defined by "let",
  /// or function parameters.
  pub fn def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    let frame = self.found(name)?;
    frame
      .defs
      .get(name)
      .or_else(|| frame.args.get(name))
      .copied()
  }

  /// This scope with all of its frames flattened into one, for a closure to capture. Every
  /// name means there what it does here: the innermost frame that gives it says, whether
  /// that's by a definition or a parameter.
  pub fn flatten(&self) -> Scope {
    let mut frames = self.frames.iter();
    // The outermost has the most names, and is as it will be: the others' go over it.
    let mut flat = match frames.next() {
      Some(outermost) => Frame {
        defs: outermost.defs.clone(),
        args: outermost.args.clone(),
        renamed: outermost.renamed.clone(),
        hidden: outermost.hidden.clone(),
        plain: outermost.plain.clone(),
        lets: outermost.lets.clone(),
        ..Frame::global()
      },
      None => Frame::global(),
    };
    for frame in frames {
      for (name, arg) in &frame.args {
        flat.forget(name);
        flat.args.insert(Rc::clone(name), *arg);
      }
      for (name, def) in &frame.defs {
        // What the name written still refers to, if this goes by a hidden one.
        let plain = frame.renamed.contains_key(name).then(|| {
          let here = frame.plain.get(name).or_else(|| frame.args.get(name));
          here.copied().or_else(|| flat.plain_def(name))
        });
        flat.forget(name);
        flat.defs.insert(Rc::clone(name), *def);
        if let Some(Some(plain)) = plain {
          flat.plain.insert(Rc::clone(name), plain);
        }
      }
      flat
        .lets
        .extend(frame.lets.keys().map(|n| (Rc::clone(n), ())));
      let hidden = frame.hidden.iter();
      flat
        .hidden
        .extend(hidden.map(|(n, def)| (Rc::clone(n), *def)));
      let renamed = frame.renamed.iter();
      flat
        .renamed
        .extend(renamed.map(|(n, binding)| (Rc::clone(n), Rc::clone(binding))));
    }
    flat.taken = self.watch.as_ref().map(|watch| {
      Rc::new(Taken {
        watch: Rc::clone(watch),
        own: self.own_names(watch.base),
      })
    });
    Scope {
      frames: vec![Rc::new(flat)],
      watch: None,
    }
  }

  /// The names the frames from `base` on give themselves: those they define, and
  /// parameters.
  fn own_names(&self, base: usize) -> Names<()> {
    let mut own: Names<()> = FxIndexMap::default();
    for frame in self.frames.iter().skip(base) {
      for name in frame.args.keys().chain(frame.defs.keys()) {
        // A closure's are those it had from the body it was made in.
        let given = match &frame.taken {
          Some(taken) => taken.own.contains_key(name),
          None => true,
        };
        // What the name written means, where it's another definition than the one that goes
        // by a hidden name here, may still be the caller's to say.
        let plain_is_outside = frame.renamed.contains_key(name)
          && !frame.plain.contains_key(name)
          && !frame.args.contains_key(name)
          && !own.contains_key(name);
        if given && !plain_is_outside {
          own.insert(name.clone(), ());
        } else {
          own.shift_remove(name);
        }
      }
    }
    own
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

impl Taken {
  /// Notes that a captured `name` was looked up.
  fn note(&self, name: &str) {
    if self.own.contains_key(name) {
      return;
    }
    // The body it was made in may be done, though one around it isn't.
    let mut watch = Some(&self.watch);
    while let Some(w) = watch {
      w.note(name, 0, MEANING);
      watch = w.outer.as_ref();
    }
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

  /// Copies share frames, but a definition in one isn't seen in the other.
  #[test]
  pub fn test_copied_scopes_change_on_their_own() {
    let mut ty_db = mock_ty_db();
    let mut scope = Scope::default();
    let mock_ty = ty_db.mock_ty();
    let mock_ty2 = ty_db.mock_ty();
    scope.define("x".to_string(), mock_ty);

    let mut copy = scope.clone();
    assert!(Rc::ptr_eq(&scope.frames[0], &copy.frames[0]));
    copy.define("x".to_string(), mock_ty2);
    scope.define("y".to_string(), mock_ty);

    assert_eq!(scope.def("x"), Some(mock_ty));
    assert_eq!(copy.def("x"), Some(mock_ty2));
    assert_eq!(copy.def("y"), None);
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

  /// Flattened, every name means what it did, by a definition or a parameter.
  #[test]
  pub fn test_flattened_scope_has_the_innermost_of_each_name() {
    let mut ty_db = mock_ty_db();
    let (outer, inner) = (ty_db.mock_ty(), ty_db.mock_ty());
    let arg = |name: &str, idx| index_map!(name.to_string() => idx);

    let mut scope = Scope::default();
    scope.define_let("arg_in_let".to_string(), outer);
    scope.define_args(&arg("let_in_arg", outer));
    scope.push_frame();
    scope.define_args(&arg("arg_in_let", inner));
    scope.define_let("let_in_arg".to_string(), inner);

    let flattened = scope.flatten();
    for scope in [&scope, &flattened] {
      assert_eq!(scope.reference("arg_in_let"), Reference::Argument(inner));
      assert!(!scope.is_let("arg_in_let"));
      assert_eq!(scope.def("let_in_arg"), Some(inner));
      assert!(scope.is_let("let_in_arg"));
    }
  }

  /// A `let` under a hidden name leaves the name written to what's around it, flattened
  /// or not.
  #[test]
  pub fn test_flattened_scope_keeps_what_a_renamed_let_shadows() {
    let mut ty_db = mock_ty_db();
    let (one, two, three) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    scope.define_let("x".to_string(), one);
    scope.push_frame();
    scope.define_args(&index_map!("x".to_string() => two));
    scope.push_frame();
    scope.define_let("x".to_string(), three);
    scope.rename("x".to_string(), "x__ds_local1".to_string(), None);

    let flattened = scope.flatten();
    for scope in [&scope, &flattened] {
      assert_eq!(scope.def("x"), Some(three));
      assert_eq!(scope.plain_def("x"), Some(two));
      assert_eq!(scope.renamed_def("x__ds_local1"), Some(three));
    }
  }

  /// A call's body, checked from one scope, stands for a call from another only when the
  /// names it took from the first mean the same there.
  #[test]
  pub fn test_what_a_called_body_takes_from_its_caller() {
    let mut ty_db = mock_ty_db();
    let (one, two, inner) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut caller = Scope::default();
    caller.define("taken".to_string(), one);
    caller.define("own".to_string(), one);
    caller.define("unused".to_string(), one);

    let (mut body, watch) = caller.called(&Scope::default());
    body.push_frame();
    body.define("own".to_string(), inner);
    assert_eq!(body.def("own"), Some(inner));
    assert_eq!(body.def("taken"), Some(one));
    assert!(!body.is_present("missing"));
    let taken = caller.taken_by(&watch).expect("settled");
    assert_eq!(taken.definitions().collect::<Vec<_>>(), [one]);

    assert!(caller.gives(&taken));
    let mut other = caller.clone();
    other.define("own".to_string(), two);
    other.define("unused".to_string(), two);
    assert!(other.gives(&taken));
    let mut with_missing = caller.clone();
    with_missing.define("missing".to_string(), two);
    assert!(!with_missing.gives(&taken));
    let mut with_other = caller.clone();
    with_other.define("taken".to_string(), two);
    assert!(!with_other.gives(&taken));
  }

  /// What a body takes from outside the body it's called in, that one takes too.
  #[test]
  pub fn test_a_body_takes_what_the_bodies_it_calls_do() {
    let mut ty_db = mock_ty_db();
    let (one, two) = (ty_db.mock_ty(), ty_db.mock_ty());
    let mut caller = Scope::default();
    caller.define("outside".to_string(), one);
    let (mut outer, outer_watch) = caller.called(&Scope::default());
    outer.push_frame();
    outer.define("between".to_string(), two);
    let (inner, inner_watch) = outer.called(&Scope::default());
    assert_eq!(inner.def("outside"), Some(one));
    assert_eq!(inner.def("between"), Some(two));
    inner_watch.done();

    let taken = caller.taken_by(&outer_watch).expect("settled");
    assert_eq!(taken.definitions().collect::<Vec<_>>(), [one]);
    let taken = outer.taken_by(&inner_watch).expect("settled");
    assert_eq!(taken.definitions().collect::<Vec<_>>(), [one, two]);
  }

  /// A function still being checked isn't what it will be.
  #[test]
  pub fn test_a_body_that_takes_an_unfinished_function_is_unsettled() {
    let mut caller = Scope::default();
    caller.push_named_frame("g".to_string());
    let (body, watch) = caller.called(&Scope::default());
    assert_eq!(body.reference("g"), Reference::Unfinished);
    assert!(caller.taken_by(&watch).is_none());
  }

  /// A closure made in a called body has the caller's names as its own: looking one of
  /// those up there is still taking it from the caller.
  #[test]
  pub fn test_a_closure_takes_names_from_the_caller_of_the_body_it_is_made_in() {
    let mut ty_db = mock_ty_db();
    let (one, two, inner) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut caller = Scope::default();
    caller.define("taken".to_string(), one);
    let (mut body, watch) = caller.called(&Scope::default());
    body.push_frame();
    body.define("own".to_string(), inner);
    body.define_args(&index_map!("argument".to_string() => inner));
    let closure = body.flatten();

    let (called, _) = body.called(&closure);
    assert_eq!(called.def("own"), Some(inner));
    let nothing = caller.taken_by(&watch).expect("settled");
    assert_eq!(nothing.definitions().count(), 0);

    assert_eq!(called.def("taken"), Some(one));
    assert_eq!(called.def("argument"), Some(inner));
    let taken = caller.taken_by(&watch).expect("settled");
    assert!(caller.gives(&taken));
    let mut other = caller.clone();
    other.define("taken".to_string(), two);
    assert!(!other.gives(&taken));
    // The body's own parameter is its own in a closure, whatever is named so around it.
    let mut other = caller.clone();
    other.define("argument".to_string(), two);
    assert!(other.gives(&taken));
  }
}
