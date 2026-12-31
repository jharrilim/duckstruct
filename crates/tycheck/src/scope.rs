use std::cell::{Cell, OnceCell, RefCell};
use std::rc::Rc;

use data_structures::FxIndexMap;

use crate::typed_db::TypedDatabaseIdx;
use crate::typed_hir::Ty;

mod names;
use names::Names;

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

/// A function that code inside it, or above it in its block, can name before it's defined.
/// The closures of that code share this, as what they mean by the name is this function
/// wherever they're called from, and whenever: once it's defined, its definition.
#[derive(Debug)]
pub struct Later {
  name: Rc<str>,
  /// For one its block defines further down; otherwise only its own body can name it.
  pub pending: Option<PendingDef>,
  /// The hidden name its definition will go by (see [`Frame::renamed`]), if it's to.
  pub hidden: Option<Rc<str>>,
  def: Cell<Option<Reached>>,
  /// What a call to it gives, from its declared result, while its body is being checked: a
  /// call from inside (a recursive one, perhaps through others) gives that.
  declared: RefCell<Option<Ty>>,
  /// Whether a call to it from inside its body was met while the body was checked (see
  /// `TyCheck::infer_function`, which checks the body again with a guess for what it gives).
  called_inside: Cell<bool>,
}

/// The definition a [`Later`] function has now.
#[derive(Debug, Clone, Copy)]
struct Reached {
  def: TypedDatabaseIdx,
  is_let: bool,
}

impl Later {
  /// The function named `name` that's about to be checked, which no block has further
  /// down, and the hidden name it'll go by, if it will.
  pub fn own(name: &str, hidden: Option<Rc<str>>) -> Rc<Later> {
    Rc::new(Later {
      name: name.into(),
      pending: None,
      hidden,
      def: Cell::new(None),
      declared: RefCell::new(None),
      called_inside: Cell::new(false),
    })
  }

  /// Says what a call to it gives while its body is being checked (see `declared`).
  pub fn declare(&self, ty: Option<Ty>) {
    *self.declared.borrow_mut() = ty;
  }

  /// What a call to it gives while its body is being checked, if it declares that (or, for
  /// one that doesn't, the guess its body is being checked with).
  pub fn declared(&self) -> Option<Ty> {
    self.declared.borrow().clone()
  }

  /// A call to it from inside its body, while the body is being checked: what the call
  /// gives, if that's known (see `declared`).
  pub fn called_inside(&self) -> Option<Ty> {
    self.called_inside.set(true);
    self.declared()
  }

  /// Says whether a call to it from inside its body was met (see `take_called_inside`).
  pub fn set_called_inside(&self, called: bool) {
    self.called_inside.set(called);
  }

  /// Whether a call to it from inside its body was met since this was last asked.
  pub fn take_called_inside(&self) -> bool {
    self.called_inside.replace(false)
  }

  /// Says what it's defined as, for one no block has further down: that one says itself.
  pub fn reach(&self, def: TypedDatabaseIdx) {
    if self.pending.is_none() {
      self.def.set(Some(Reached { def, is_let: false }));
    }
  }
}

/// What names stand for, outside of a frame (see [`Names`] for a frame's). The names are
/// shared, as a closure has a copy of every name it can see.
type NameMap<T> = FxIndexMap<Rc<str>, T>;

/// A frame is created whenever a new scope is entered. This happens for things
/// like blocks, functions, and loops.
#[derive(Debug, Default, Clone)]
pub struct Frame {
  /// The function this is the body of, for one that can name itself.
  own: Option<Rc<Later>>,
  id: usize,
  defs: Names<TypedDatabaseIdx>,
  args: Names<TypedDatabaseIdx>,
  /// used for identifying anonymous functions
  anon_counter: usize,
  /// A function's body (named or not), as opposed to a block or loop.
  function: bool,
  /// Functions this block defines further down, not checked yet, with their definitions:
  /// callable from function bodies inside the block before their definitions are reached.
  pending: Names<Rc<Later>>,
  /// Those whose definitions have been reached since.
  reached: Names<Rc<Later>>,
  /// The `let` whose value is being checked, when the name in there is still what's
  /// around this block, though it's one of `pending`.
  valuing: Option<Rc<str>>,
  /// A copy of a block, for checking one of `pending` before it's reached: what's defined
  /// here isn't so for closures made in the block itself.
  ahead: bool,
  /// For a closure's captured names (see [`Scope::flatten`]): the functions without a
  /// definition yet where it was made. A name is in only one of these, `defs` and `args`.
  captured: Names<Rc<Later>>,
  /// For a closure's captured names: the functions the outermost frame where it was made
  /// had further down, as they were. Those are captured too, unless the outermost frame
  /// gave the name by a definition or a parameter, or a frame further in had it: they're
  /// kept apart from `captured` so taking them is a copy of the outermost frame's, not one
  /// as long as it has functions (see [`Frame::captured`]).
  captured_pending: Names<Rc<Later>>,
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
  /// For a closure's captured names: the same, where that's a function without a definition yet.
  plain_later: Names<Rc<Later>>,
  /// The definitions here that are `let`s, as opposed to functions, loop or pattern
  /// bindings and narrowed names.
  lets: Names<()>,
  /// For a closure's captured names (see [`Scope::flatten`]) taken while a called function's
  /// body was being watched: which of them came from outside that body.
  taken: Option<Rc<Taken>>,
  /// Whether this has a closure's captured names.
  is_closure: bool,
  /// For a closure's captured names: the same of the bodies around the one it was made in, innermost
  /// first. A name that this has nothing for means what it does in the first that does. There can be
  /// thousands of names in each, nearly all the same, so they're kept apart, not laid over each other.
  under: Vec<Rc<Frame>>,
}

/// What a name still refers to where it's written, when a definition goes by a hidden one instead.
#[derive(Debug, Clone)]
enum Plain {
  Def(TypedDatabaseIdx),
  /// A function that has no definition yet.
  Later(Rc<Later>),
}

impl Plain {
  fn def(&self) -> Option<TypedDatabaseIdx> {
    match self {
      Plain::Def(def) => Some(*def),
      Plain::Later(later) => later.def.get().map(|reached| reached.def),
    }
  }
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
  names: RefCell<NameMap<(Needs, usize)>>,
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
  /// The body's own frames, as they were (see [`Taken::own`]).
  frames: Vec<Rc<Frame>>,
}

/// What code that uses a name refers to.
#[derive(Debug)]
pub enum Reference<'a> {
  /// A function without a definition yet, which can be called all the same: the one being
  /// checked, or one defined further down.
  Unfinished(Rc<Later>),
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

/// Where a function without a definition yet stands.
#[derive(Debug, Clone)]
pub struct Unfinished {
  pub function: Rc<Later>,
  /// The depth (the frame's place in the scope) of the block that defines it further
  /// down: `None` when it's being checked.
  pub block: Option<usize>,
}

/// What a [`Later`] function is for a call made from somewhere (see [`Scope::standing`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Standing {
  /// Defined, for good.
  Defined(TypedDatabaseIdx),
  /// Defined in this copy of its block, which is checked ahead.
  Ahead(TypedDatabaseIdx),
  /// Not defined yet, but by the time that the call is made: it's in a function's body.
  Later,
  /// Not defined yet when the call is made.
  TooEarly,
}

/// What looking a name up finds: the innermost thing called that.
#[derive(Debug)]
enum Found<'a> {
  /// A definition or an argument of this frame.
  Given(&'a Frame),
  /// A function that had no definition where the closure was made, and has one now.
  Reached(&'a Later, Reached),
  /// A function without a definition yet, where it may be called.
  Unfinished(Unfinished),
  /// One its block defines further down, named by code that runs before that.
  TooEarly(&'a Rc<Later>),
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

/// Whether `name` in the typed program is the name `written` in the source, or a hidden one
/// for it.
pub fn is_name_for(name: &str, written: &str) -> bool {
  let rest = name.strip_prefix(written);
  rest.is_some_and(|rest| rest.is_empty() || rest.starts_with(HIDDEN))
}

/// The name in the source that `name`, in the typed program, is for.
/// A function's name as a program calls it: [`written_name`], and a module type's function
/// (`time/DateTime::parse`) as `Type::name`, without its module.
pub fn called_name(name: &str) -> String {
  let name = written_name(name);
  // (A module's own names are `module/name` here.)
  match name.rsplit_once('/') {
    Some((_, own)) if own.contains("::") => own.to_string(),
    _ => name.to_string(),
  }
}

pub fn written_name(name: &str) -> &str {
  // Names the compiler makes up start so.
  match name.find(HIDDEN) {
    Some(at) if at > 0 => &name[..at],
    _ => name,
  }
}

impl Frame {
  pub fn global() -> Frame {
    Frame::default()
  }

  /// What `name`, as written in the typed program, refers to in this frame (see
  /// [`Scope::plain_def`]).
  fn plain(&self, name: &str) -> Option<Plain> {
    // The first that has it says, but for one that goes by another name with nothing kept of what
    // it was before: that was defined further out.
    self.layers().find_map(|layer| layer.plain_here(name))
  }

  /// The same of this layer.
  fn plain_here(&self, name: &str) -> Option<Plain> {
    if let Some(later) = self.plain_later.get(name) {
      return Some(Plain::Later(Rc::clone(later)));
    }
    let def = if let Some(later) = self.captured(name) {
      if later.hidden.is_none() {
        return Some(Plain::Later(Rc::clone(later)));
      }
      self.plain.get(name)
    } else if self.renamed.contains_key(name) {
      self.plain.get(name).or_else(|| self.args.get(name))
    } else {
      self.defs.get(name).or_else(|| self.args.get(name))
    };
    def.copied().map(Plain::Def)
  }

  /// This, and those [`under`](Frame::under) it.
  fn layers(&self) -> impl Iterator<Item = &Frame> {
    std::iter::once(self).chain(self.under.iter().map(|under| &**under))
  }

  /// The layer that says what `name` is: the first that has it, if any does.
  fn layer_of(&self, name: &str) -> &Frame {
    match self.under.is_empty() {
      true => self,
      false => self
        .layers()
        .find(|layer| layer.has_here(name))
        .unwrap_or(self),
    }
  }

  /// This on top of `under`, for a closure's captured names (see [`Frame::under`]).
  fn over(&self, under: Frame) -> Frame {
    let mut all = self.under.clone();
    let further = under.under.clone();
    let under = Rc::new(Frame {
      under: Vec::new(),
      ..under
    });
    for frame in std::iter::once(under).chain(further) {
      if !all.iter().any(|other| Rc::ptr_eq(other, &frame)) {
        all.push(frame);
      }
    }
    Frame {
      under: all,
      ..self.clone()
    }
  }

  /// This with all of its layers laid over each other.
  fn merged(&self) -> Frame {
    let mut layers = self.layers().collect::<Vec<_>>().into_iter().rev();
    let mut merged = layers.next().cloned().unwrap_or_default();
    merged.under = Vec::new();
    for layer in layers {
      merged.lay_over(layer, false);
    }
    merged
  }

  /// Forgets what `name` means, for a frame further in to say (see [`Scope::flatten`]).
  fn forget(&mut self, name: &str) {
    self.defs.remove(name);
    self.args.remove(name);
    self.captured.remove(name);
    self.captured_pending.remove(name);
    self.lets.remove(name);
    self.plain.remove(name);
    self.plain_later.remove(name);
    self.renamed.remove(name);
  }

  /// Whether `name`, which is in one of `defs`, `args` and `captured`, means that and nothing else.
  fn is_plain(&self, name: &str) -> bool {
    !self.captured_pending.contains_key(name)
      && !self.plain.contains_key(name)
      && !self.plain_later.contains_key(name)
      && !self.renamed.contains_key(name)
  }

  /// The function without a definition yet that `name` is, for a closure's captured names
  /// (see [`Scope::flatten`]).
  fn captured(&self, name: &str) -> Option<&Rc<Later>> {
    match self.captured_pending.get(name) {
      Some(later) if !self.gives(name) => Some(later),
      _ => self.captured.get(name),
    }
  }

  /// Every name in [`Frame::captured`] that's `wanted`, with the function it is.
  fn all_captured_if(
    &self,
    wanted: impl Fn(&Rc<str>, &Rc<Later>) -> bool,
  ) -> Vec<(&Rc<str>, &Rc<Later>)> {
    let here = |name: &Rc<str>| !self.captured_pending.contains_key(name) || self.gives(name);
    let captured = self.captured.iter_if(|n, l| here(n) && wanted(n, l));
    let pending = self
      .captured_pending
      .iter_if(|n, l| !self.gives(n) && wanted(n, l));
    captured.chain(pending).collect()
  }

  fn gives(&self, name: &str) -> bool {
    self.defs.contains_key(name) || self.args.contains_key(name)
  }

  /// Whether it has anything called `name`, defined yet or not.
  fn has(&self, name: &str) -> bool {
    self.layers().any(|layer| layer.has_here(name))
  }

  /// The same of this layer.
  fn has_here(&self, name: &str) -> bool {
    self.gives(name)
      || self.captured(name).is_some()
      || self.pending.contains_key(name)
      || self.own.as_ref().is_some_and(|own| *own.name == *name)
  }

  /// That `other`, the same scope flattened frame by frame, has the same names for the same things.
  #[cfg(debug_assertions)]
  fn assert_same_names(&self, other: &Frame) {
    fn same<T: Clone>(what: &str, ours: &Names<T>, theirs: &Names<T>, eq: impl Fn(&T, &T) -> bool) {
      let known = |names: &Names<T>, name: &str| match names.contains_key(name) {
        true => "has",
        false => "hasn't",
      };
      for name in ours.keys().chain(theirs.keys()) {
        let is_same = match (ours.get(name), theirs.get(name)) {
          (Some(ours), Some(theirs)) => eq(ours, theirs),
          _ => false,
        };
        assert!(
          is_same,
          "`{name}` isn't the same in `{what}`: this {} it, and flattened frame by frame it {} it",
          known(ours, name),
          known(theirs, name),
        );
      }
    }
    same("defs", &self.defs, &other.defs, PartialEq::eq);
    same("args", &self.args, &other.args, PartialEq::eq);
    same("captured", &self.captured, &other.captured, Rc::ptr_eq);
    let (ours, theirs) = (&self.captured_pending, &other.captured_pending);
    same("captured_pending", ours, theirs, Rc::ptr_eq);
    same("renamed", &self.renamed, &other.renamed, PartialEq::eq);
    same("hidden", &self.hidden, &other.hidden, PartialEq::eq);
    same("plain", &self.plain, &other.plain, PartialEq::eq);
    let (ours, theirs) = (&self.plain_later, &other.plain_later);
    same("plain_later", ours, theirs, Rc::ptr_eq);
    same("lets", &self.lets, &other.lets, |_, _| true);
  }

  /// That each name `other`, which has a single layer, has something for means the same here.
  #[cfg(debug_assertions)]
  fn assert_means_the_same(&self, other: &Frame) {
    let names = other.defs.keys().chain(other.args.keys());
    let captured = other.captured.keys().chain(other.captured_pending.keys());
    for name in names.chain(captured) {
      let layer = self.layer_of(name);
      let as_ptr = |later: Option<&Rc<Later>>| later.map(Rc::as_ptr);
      let plain = |frame: &Frame| match frame.plain(name) {
        Some(Plain::Def(def)) => (Some(def), None),
        Some(Plain::Later(later)) => (None, Some(Rc::as_ptr(&later))),
        None => (None, None),
      };
      let is_same = layer.defs.get(name) == other.defs.get(name)
        && layer.args.get(name) == other.args.get(name)
        && as_ptr(layer.captured(name)) == as_ptr(other.captured(name))
        && layer.lets.contains_key(name) == other.lets.contains_key(name)
        && layer.renamed.get(name) == other.renamed.get(name)
        && plain(self) == plain(other);
      assert!(
        is_same,
        "`{name}` doesn't mean the same in layers as flattened frame by frame"
      );
    }
  }

  /// Flattens `frame`, the next one in, over this flattened one. A name that means the same in both
  /// already is left alone, and keeps its place in the order: unless `every` one is to be laid over, to
  /// check that.
  fn lay_over(&mut self, frame: &Frame, every: bool) {
    // Which names are left alone is found out before the others are put in order: there can be
    // hundreds, and few change. A flattened frame has a name in only one of `defs`, `args` and `captured`.
    let flat = self;
    // What isn't defined yet gives way to what is, in the same frame.
    let valued = |name: &&Rc<str>| frame.valuing.as_ref() != Some(*name);
    let pending = frame.pending.iter().filter(|(name, _)| valued(name));
    let own = frame.own.iter().map(|own| (&own.name, own));
    for (name, later) in pending.chain(own).filter(|(name, _)| !frame.gives(name)) {
      let plain = later.hidden.as_ref().and_then(|_| flat.plain(name));
      flat.capture(name, later, plain, every);
    }
    let new = |name: &Rc<str>, later: &Rc<Later>| {
      every || later.hidden.is_some() || !flat.is_captured(name, later)
    };
    for (name, later) in frame.all_captured_if(new) {
      let hidden = later.hidden.as_ref();
      let plain = hidden.and_then(|_| frame.plain_here(name).or_else(|| flat.plain(name)));
      flat.capture(name, later, plain, every);
    }
    let new = |name: &Rc<str>, arg: &TypedDatabaseIdx| {
      let same =
        flat.args.get(name) == Some(arg) && !flat.lets.contains_key(name) && flat.is_plain(name);
      every || !same
    };
    let args: Vec<_> = frame.args.iter_if(new).collect();
    for (name, arg) in args {
      flat.forget(name);
      flat.args.insert(Rc::clone(name), *arg);
    }
    let new = |name: &Rc<str>, def: &TypedDatabaseIdx| {
      let same = flat.defs.get(name) == Some(def)
        && !frame.renamed.contains_key(name)
        && (!flat.lets.contains_key(name) || frame.lets.contains_key(name))
        && flat.is_plain(name);
      every || !same
    };
    let defs: Vec<_> = frame.defs.iter_if(new).collect();
    for (name, def) in defs {
      // What the name written still refers to, if this goes by a hidden one.
      let is_renamed = frame.renamed.contains_key(name);
      let plain = is_renamed.then(|| frame.plain_here(name).or_else(|| flat.plain(name)));
      flat.forget(name);
      flat.defs.insert(Rc::clone(name), *def);
      flat.keep_plain(name, plain.flatten());
    }
    let lets = frame.lets.iter_if(|n, _| !flat.lets.contains_key(n));
    let lets: Vec<_> = lets.map(|(n, _)| n).collect();
    flat
      .lets
      .extend(lets.into_iter().map(|n| (Rc::clone(n), ())));
    let hidden = frame.hidden.iter();
    flat
      .hidden
      .extend(hidden.map(|(n, def)| (Rc::clone(n), *def)));
    let renamed = frame.renamed.iter();
    flat
      .renamed
      .extend(renamed.map(|(n, binding)| (Rc::clone(n), Rc::clone(binding))));
  }

  /// Keeps what `name` still refers to where it's written, if that's anything.
  fn keep_plain(&mut self, name: &Rc<str>, plain: Option<Plain>) {
    match plain {
      Some(Plain::Def(def)) => self.plain.insert(Rc::clone(name), def),
      Some(Plain::Later(later)) => self.plain_later.insert(Rc::clone(name), later),
      None => {}
    }
  }

  /// Whether this flattened frame has `name` mean `later`, and nothing else.
  fn is_captured(&self, name: &str, later: &Rc<Later>) -> bool {
    let is_it = |l: &Rc<Later>| Rc::ptr_eq(l, later);
    self.captured.get(name).is_some_and(is_it)
      && !self.gives(name)
      && !self.lets.contains_key(name)
      && self.is_plain(name)
  }

  /// Has `name` mean a function without a definition yet in this flattened frame, given
  /// what the name written still refers to where that goes by a hidden one. (For `every`, see
  /// [`Frame::lay_over`].)
  fn capture(&mut self, name: &Rc<str>, later: &Rc<Later>, plain: Option<Plain>, every: bool) {
    if plain.is_none() && !every && self.is_captured(name, later) {
      return;
    }
    self.forget(name);
    self.keep_plain(name, plain);
    self.captured.insert(Rc::clone(name), Rc::clone(later));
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
  /// Likewise: the frames under the body's own, flattened once for all its closures.
  below: Option<Rc<Below>>,
}

/// The frames under a called function's body, which stay as they are while it's checked:
/// its caller's, and its closure's.
#[derive(Debug)]
struct Below {
  /// How many there are.
  frames: usize,
  /// Them, flattened, once a closure needed them.
  flat: OnceCell<Frame>,
  /// The same for the body the call is in.
  outer: Option<Rc<Below>>,
}

impl Below {
  /// `below`, or the one around it that's of `frames` frames or fewer.
  fn within(below: Option<&Rc<Below>>, frames: usize) -> Option<Rc<Below>> {
    let mut below = below;
    while let Some(b) = below.filter(|b| b.frames > frames) {
      below = b.outer.as_ref();
    }
    below.cloned()
  }
}

impl Default for Scope {
  fn default() -> Self {
    Self {
      frames: vec![Rc::new(Frame::global())],
      watch: None,
      below: None,
    }
  }
}

/// Whether `Scope::flatten` checks what it gives against the whole scope flattened again, frame by
/// frame. That's on every closure capture, and most of the time a debug build takes to check a large
/// program, so it's only for this crate's own tests and for who sets `DS_CHECK_SCOPES`.
#[cfg(debug_assertions)]
fn checks_flattening() -> bool {
  static ASKED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
  cfg!(test)
    || *ASKED.get_or_init(|| {
      std::env::var_os("DS_CHECK_SCOPES").is_some_and(|v| !v.is_empty() && v != "0")
    })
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

  /// The function `name` that the current block defines next, going by `hidden` if that's
  /// given. One the block had further down is the same to the closures that have it already.
  pub fn next_function(&self, name: &str, hidden: Option<Rc<str>>) -> Rc<Later> {
    match self.current_frame().pending.get(name) {
      Some(pending) => Rc::clone(pending),
      None => Later::own(name, hidden),
    }
  }

  /// A frame for the body of `function`, which can name itself.
  pub fn push_named_frame(&mut self, function: &Rc<Later>) {
    self.push_function_frame();
    self.current_frame_mut().own = Some(Rc::clone(function));
  }

  /// A frame for the body of a function without a name.
  pub fn push_function_frame(&mut self) {
    let mut frame = self.new_frame();
    frame.function = true;
    self.frames.push(Rc::new(frame));
  }

  /// Functions the current block defines further down (see [`Frame::pending`]), each with
  /// the hidden name it'll go by, if it will.
  pub fn declare_pending(
    &mut self,
    defs: impl IntoIterator<Item = (String, PendingDef, Option<String>)>,
  ) {
    let pending = &mut self.current_frame_mut().pending;
    for (name, def, hidden) in defs {
      let name: Rc<str> = name.into();
      // A name defined twice is the first definition until it's reached.
      if !pending.contains_key(&name) {
        let later = Rc::new(Later {
          name: Rc::clone(&name),
          pending: Some(def),
          hidden: hidden.map(Into::into),
          def: Cell::new(None),
          declared: RefCell::new(None),
          called_inside: Cell::new(false),
        });
        pending.insert(name, later);
      }
    }
  }

  /// Whether the current block has a function called `name` that isn't reached yet.
  pub fn is_pending_here(&self, name: &str) -> bool {
    self.current_frame().pending.contains_key(name)
  }

  /// The hidden name it will go by, if it was given one.
  pub fn reserved_name(&self, name: &str) -> Option<Rc<str>> {
    self.current_frame().pending.get(name)?.hidden.clone()
  }

  /// Notes that the value of the current block's `let name` is being checked next: in it,
  /// the name is still what it shadows, if it shadows anything.
  pub fn start_let(&mut self, name: &str) {
    if self.reserved_name(name).is_some() && self.is_shadowed(name) {
      self.current_frame_mut().valuing = Some(name.into());
    }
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
    scope.below = Some(Rc::new(Below {
      frames: scope.frames.len(),
      flat: OnceCell::new(),
      outer: self.below.clone(),
    }));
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
    let (def, definition, is_let, renamed) = match self.find(name) {
      Found::Unfinished(_) | Found::TooEarly(_) => return None,
      Found::Missing => (None, false, false, None),
      Found::Reached(later, reached) => {
        let hidden = later.hidden.clone();
        (Some(reached.def), true, reached.is_let, hidden)
      }
      Found::Given(frame) => match frame.defs.get(name) {
        Some(def) => {
          let renamed = frame.renamed.get(name).cloned();
          (Some(*def), true, frame.lets.contains_key(name), renamed)
        }
        None => (frame.args.get(name).copied(), false, false, None),
      },
    };
    Some(Meaning {
      def,
      definition,
      is_let,
      renamed,
      plain: self.plain_def(name),
      hidden: self.renamed_def(name),
    })
  }

  /// What code here that uses `name` refers to.
  pub fn reference(&self, name: &str) -> Reference<'_> {
    let frame = match self.find(name) {
      Found::Unfinished(unfinished) => return Reference::Unfinished(unfinished.function),
      Found::TooEarly(_) | Found::Missing => return Reference::Missing,
      Found::Reached(later, Reached { def, is_let }) => {
        return Reference::Definition {
          def,
          is_let,
          renamed: later.hidden.as_deref(),
        }
      }
      Found::Given(frame) => frame,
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

  /// The frames, innermost first, with where each is. One with a closure's captured names is as many as it
  /// has layers.
  fn layers(&self) -> impl Iterator<Item = (usize, &Frame)> {
    let frames = self.frames.iter().enumerate().rev();
    frames.flat_map(|(i, frame)| frame.layers().map(move |layer| (i, layer)))
  }

  /// The innermost thing called `name`. Code that runs before its block defines a function
  /// called that can still mean something around the block.
  fn find(&self, name: &str) -> Found<'_> {
    let mut in_function = false;
    let mut too_early = None;
    for (i, frame) in self.layers() {
      if frame.gives(name) {
        self.note(name, i);
        return Found::Given(frame);
      }
      if let Some(later) = frame.captured(name) {
        if later.def.get().is_some() {
          self.note(name, i);
        }
        return self.stands(later);
      }
      if let Some(own) = frame.own.as_ref().filter(|own| *own.name == *name) {
        self.note_unsettled(i);
        return Found::Unfinished(Unfinished {
          function: Rc::clone(own),
          block: None,
        });
      }
      if let Some(later) = frame.pending.get(name) {
        if frame.valuing.as_deref() != Some(name) {
          self.note_unsettled(i);
          if in_function {
            return Found::Unfinished(Unfinished {
              function: Rc::clone(later),
              block: Some(i),
            });
          }
          too_early = too_early.or(Some(later));
        }
      }
      in_function |= frame.function;
    }
    self.note(name, 0);
    too_early.map_or(Found::Missing, Found::TooEarly)
  }

  /// What `later` is by now, for code called from here: its definition, or where the code
  /// that's yet to define it stands.
  fn stands<'a>(&self, later: &'a Rc<Later>) -> Found<'a> {
    if let Some(reached) = later.def.get() {
      return Found::Reached(later, reached);
    }
    let is_it = |other: &Rc<Later>| Rc::ptr_eq(other, later);
    let unfinished = |block| {
      Found::Unfinished(Unfinished {
        function: Rc::clone(later),
        block,
      })
    };
    let mut in_function = false;
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if frame.own.as_ref().is_some_and(is_it) {
        self.note_unsettled(i);
        return unfinished(None);
      }
      if frame.pending.get(&later.name).is_some_and(is_it) {
        self.note_unsettled(i);
        return match in_function {
          true => unfinished(Some(i)),
          false => Found::TooEarly(later),
        };
      }
      // Checked ahead, which only this copy of its block knows.
      if frame.reached.get(&later.name).is_some_and(is_it) {
        self.note_unsettled(i);
        if let Some(def) = frame.defs.get(&later.name) {
          let is_let = frame.lets.contains_key(&later.name);
          return Found::Reached(later, Reached { def: *def, is_let });
        }
      }
      in_function |= frame.function;
    }
    self.note_unsettled(0);
    unfinished(None)
  }

  /// The definition `later` has by now, for code called from here.
  pub fn definition_of(&self, later: &Rc<Later>) -> Option<TypedDatabaseIdx> {
    match self.stands(later) {
      Found::Reached(_, reached) => Some(reached.def),
      _ => None,
    }
  }

  /// What `later` is for something called from here that calls it.
  pub fn standing(&self, later: &Rc<Later>) -> Standing {
    match self.stands(later) {
      Found::Reached(_, reached) => match later.def.get() {
        Some(_) => Standing::Defined(reached.def),
        None => Standing::Ahead(reached.def),
      },
      Found::Unfinished(Unfinished { block: Some(_), .. }) => Standing::Later,
      // Its own body is being checked, or nothing here knows it.
      _ => {
        let own = |frame: &Frame| frame.own.as_ref().is_some_and(|own| Rc::ptr_eq(own, later));
        match self.frames.iter().any(|frame| own(frame)) {
          true => Standing::Later,
          false => Standing::TooEarly,
        }
      }
    }
  }

  /// Whether a block that this is in, or a function whose body this is in, has yet to define `later`.
  pub fn has_yet_to_define(&self, later: &Rc<Later>) -> bool {
    let is_it = |other: &Rc<Later>| Rc::ptr_eq(other, later);
    let has = |frame: &Frame| {
      let pending = frame.pending.get(&later.name);
      frame.own.iter().chain(pending).any(is_it)
    };
    self.definition_of(later).is_none() && self.frames.iter().any(|frame| has(frame))
  }

  /// Where `later` stands, if it has no definition yet and can be called from here.
  pub fn unfinished(&self, later: &Rc<Later>) -> Option<Unfinished> {
    match self.stands(later) {
      Found::Unfinished(unfinished) => Some(unfinished),
      _ => None,
    }
  }

  /// The function without a definition yet that `name` refers to, if it does, even from
  /// code that can't call it as it runs before its definition.
  pub fn without_definition(&self, name: &str) -> Option<Rc<Later>> {
    match self.find(name) {
      Found::TooEarly(later) => Some(Rc::clone(later)),
      Found::Unfinished(unfinished) => Some(unfinished.function),
      _ => None,
    }
  }

  /// Whether `name` is anything here: a definition, an argument or a function that's yet
  /// to be defined.
  pub fn is_present(&self, name: &str) -> bool {
    let at = self.frames.iter().rposition(|f| f.has(name));
    if let Some(watch) = &self.watch {
      watch.note(name, at.unwrap_or(0), PRESENCE);
    }
    if let Some(taken) = self.frames[at.unwrap_or(0)].taken.as_deref() {
      taken.note(name);
    }
    at.is_some()
  }

  /// Whether the body being checked, or where it was defined, has anything called `name`:
  /// what a `let` or function in it would shadow. What only its callers have doesn't count,
  /// as the body can't name it, so one check of it can stand for calls from any of them.
  pub fn is_present_in_body(&self, name: &str) -> bool {
    let base = self
      .watch
      .as_ref()
      .map_or(0, |w| w.base)
      .min(self.frames.len() - 1);
    self.frames[base..].iter().any(|frame| frame.has(name))
  }

  /// Whether `name` is anything around the current block where it's written, whatever the
  /// callers of the function it's in have.
  fn is_shadowed(&self, name: &str) -> bool {
    let block = self.frames.len() - 1;
    // The body this block is in: not one called from further in, when it's checked ahead.
    let mut watch = self.watch.as_ref();
    while let Some(called) = watch.filter(|watch| watch.base > block) {
      watch = called.outer.as_ref();
    }
    let around = &self.frames[watch.map_or(0, |watch| watch.base)..block];
    around.iter().any(|frame| match &frame.taken {
      Some(taken) => taken.own(name).is_some(),
      None => frame.has(name),
    })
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
  /// a function the block defines further down ([`Unfinished`]) can be checked ahead of
  /// being reached.
  pub fn up_to(&self, depth: usize) -> Scope {
    let mut scope = Scope {
      frames: self.frames[..=depth].to_vec(),
      watch: self.watch.clone(),
      // (The block's own frame changes here.)
      below: Below::within(self.below.as_ref(), depth),
    };
    let block = scope.current_frame_mut();
    block.ahead = true;
    block.valuing = None;
    scope
  }

  /// Whether `name` is a function its block defines further down, used by code that runs
  /// before that.
  pub fn is_too_early(&self, name: &str) -> bool {
    matches!(self.find(name), Found::TooEarly(_))
  }

  fn new_frame(&self) -> Frame {
    Frame {
      id: self.frames.len() - 1,
      ..Frame::default()
    }
  }

  /// Whether something inside the top level has anything called `name`.
  pub fn is_in_block(&self, name: &str) -> bool {
    self.frames[1..].iter().any(|frame| frame.has(name))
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
    match self.find(name) {
      Found::Given(frame) => frame.defs.contains_key(name),
      Found::Reached(..) => true,
      _ => false,
    }
  }

  pub fn define(&mut self, name: String, idx: TypedDatabaseIdx) {
    self.define_as(name.into(), idx, false);
  }

  /// Defines `name` as a `let` (see [`Scope::is_let`]).
  pub fn define_let(&mut self, name: String, idx: TypedDatabaseIdx) {
    self.define_as(name.into(), idx, true);
  }

  fn define_as(&mut self, name: Rc<str>, idx: TypedDatabaseIdx, is_let: bool) {
    let frame = self.current_frame_mut();
    frame.valuing = None;
    if let Some(later) = frame.pending.remove(&name) {
      if !frame.ahead {
        later.def.set(Some(Reached { def: idx, is_let }));
      }
      frame.reached.insert(Rc::clone(&name), later);
    }
    if is_let {
      frame.lets.insert(Rc::clone(&name), ());
    } else {
      frame.lets.remove(&name);
    }
    frame.defs.insert(name, idx);
  }

  /// True when `name` resolves to a `let` binding.
  pub fn is_let(&self, name: &str) -> bool {
    match self.find(name) {
      Found::Given(frame) => frame.defs.contains_key(name) && frame.lets.contains_key(name),
      Found::Reached(_, reached) => reached.is_let,
      _ => false,
    }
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
    let written = &binding[..binding.find(HIDDEN)?];
    let captured = |frame: &Frame| {
      let later = frame.layer_of(written).captured(written)?;
      later
        .hidden
        .as_deref()
        .filter(|hidden| *hidden == binding)?;
      later.def.get().map(|reached| reached.def)
    };
    let found = self.frames.iter().enumerate().rev().find_map(|(i, frame)| {
      let mut hidden = frame.layers().filter_map(|layer| layer.hidden.get(binding));
      let def = hidden.next().copied();
      def.or_else(|| captured(frame)).map(|def| (i, def))
    });
    self.note(binding, found.map_or(0, |(i, _)| i));
    found.map(|(_, def)| def)
  }

  /// The definition `name`, as written in the typed program, refers to: as [`Scope::def`],
  /// except where a `let` defined it again under a hidden name, when it's the one before.
  pub fn plain_def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    for (i, frame) in self.frames.iter().enumerate().rev() {
      if let Some(def) = frame.plain(name).and_then(|plain| plain.def()) {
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

  /// Looks up a definition to see if it's in scope. Definitions are anything defined by "let",
  /// or function parameters.
  pub fn def(&self, name: &str) -> Option<TypedDatabaseIdx> {
    match self.find(name) {
      Found::Given(frame) => frame
        .defs
        .get(name)
        .or_else(|| frame.args.get(name))
        .copied(),
      Found::Reached(_, reached) => Some(reached.def),
      _ => None,
    }
  }

  /// This scope with all of its frames flattened into one, for a closure to capture. Every
  /// name means there what it does here: the innermost frame that gives it says, whether
  /// that's by a definition or a parameter, or it's a function without a definition yet.
  pub fn flatten(&self) -> Scope {
    let (mut flat, from) = match self.flat_below(self.below.as_ref()) {
      Some((flat, from)) => (flat.clone(), from),
      None => (self.flat_outermost(), 1),
    };
    for frame in &self.frames[from..] {
      match frame.is_closure {
        true => flat = frame.over(flat),
        false => flat.lay_over(frame, false),
      }
    }
    #[cfg(debug_assertions)]
    if checks_flattening() {
      for every in [false, true] {
        let mut whole = self.flat_outermost();
        for frame in &self.frames[1..] {
          whole.lay_over(&frame.merged(), every);
        }
        flat.merged().assert_same_names(&whole);
        flat.assert_means_the_same(&whole);
      }
    }
    flat.is_closure = true;
    flat.taken = self.watch.as_ref().map(|watch| {
      Rc::new(Taken {
        watch: Rc::clone(watch),
        frames: self.frames.iter().skip(watch.base).cloned().collect(),
      })
    });
    Scope {
      frames: vec![Rc::new(flat)],
      watch: None,
      below: None,
    }
  }

  /// The frames `below` is of, flattened, and how many they are: or those the body around
  /// that has, and so on.
  fn flat_below<'a>(&self, below: Option<&'a Rc<Below>>) -> Option<(&'a Frame, usize)> {
    let below = below?;
    if below.frames > self.frames.len() {
      return self.flat_below(below.outer.as_ref());
    }
    let flat = below.flat.get_or_init(|| {
      let (mut flat, from) = match self.flat_below(below.outer.as_ref()) {
        Some((flat, from)) => (flat.clone(), from),
        None => (self.flat_outermost(), 1),
      };
      for frame in &self.frames[from..below.frames] {
        match frame.is_closure {
          true => flat = frame.over(flat),
          false => flat.lay_over(frame, false),
        }
      }
      flat
    });
    Some((flat, below.frames))
  }

  /// The outermost frame, to flatten the others over.
  fn flat_outermost(&self) -> Frame {
    // The outermost has the most names, and is as it will be: the others' go over it. Its
    // tables are shared, not copied (see [`Names`]).
    let outermost = &self.frames[0];
    let mut flat = Frame {
      defs: outermost.defs.clone(),
      args: outermost.args.clone(),
      captured: outermost.captured.clone(),
      captured_pending: outermost.captured_pending.clone(),
      renamed: outermost.renamed.clone(),
      hidden: outermost.hidden.clone(),
      plain: outermost.plain.clone(),
      plain_later: outermost.plain_later.clone(),
      lets: outermost.lets.clone(),
      under: outermost.under.clone(),
      ..Frame::global()
    };
    // The functions it has further down, none of which it has anything else for: the
    // names it gives are left out when they're looked up ([`Frame::captured`]). What isn't
    // defined yet gives way to what is, in the same frame.
    let valuing = outermost.valuing.as_deref();
    if flat.captured_pending.is_empty() {
      flat.captured_pending = outermost.pending.clone();
      if let Some(valuing) = valuing.filter(|v| outermost.pending.contains_key(v)) {
        flat.captured_pending.remove(valuing);
      }
    } else {
      let pending = outermost
        .pending
        .iter()
        .filter(|(n, _)| valuing != Some(&n[..]));
      flat
        .captured_pending
        .extend(pending.map(|(n, later)| (Rc::clone(n), Rc::clone(later))));
    }
    if let Some(own) = &outermost.own {
      flat
        .captured_pending
        .insert(Rc::clone(&own.name), Rc::clone(own));
    }
    flat
  }

  /// Tries to find a function parameter in the current scope based on its name.
  pub fn param(&self, name: &str) -> Option<TypedDatabaseIdx> {
    self
      .frames
      .iter()
      .rev()
      .find_map(|frame| frame.layer_of(name).args.get(name))
      .copied()
  }

  pub fn is_param(&self, idx: TypedDatabaseIdx) -> bool {
    self.current_frame().args.iter().any(|(_, &v)| v == idx)
  }

  pub fn def_name_similar_to(&self, name: &str) -> Option<String> {
    self.frames.iter().rev().find_map(|frame| {
      let frame = frame.merged();
      let mut names = frame.defs.iter().chain(frame.args.iter());
      let similar = names.find(|(def_name, _)| distance::levenshtein(name, def_name) < 3);
      similar.map(|(s, _)| s.to_string())
    })
  }
}

impl Taken {
  /// Whether `name` is something the body itself defines (or will), or a parameter of its own, and
  /// if so, whether that's all the name means: where the definition goes by a hidden name,
  /// what the name written refers to may still be the caller's to say.
  fn own(&self, name: &str) -> Option<bool> {
    let mut own = None;
    for frame in &self.frames {
      let (taken, whole) = (&frame.taken, frame);
      let frame = frame.layer_of(name);
      let captured = frame.captured(name);
      let pending = frame.pending.get(name);
      let is_own = frame.own.as_ref().is_some_and(|own| *own.name == *name);
      if captured.is_none() && pending.is_none() && !is_own && !frame.gives(name) {
        continue;
      }
      // A closure's are those it had from the body it was made in.
      let given = match taken {
        Some(taken) => taken.own(name),
        None => Some(true),
      };
      let hidden = |later: &Rc<Later>| later.hidden.is_some();
      let goes_by_another = frame.renamed.contains_key(name)
        || captured.is_some_and(hidden)
        || pending.is_some_and(hidden);
      let is_plain_here = frame.plain.contains_key(name)
        || frame.plain_later.contains_key(name)
        || frame.args.contains_key(name)
        || (!whole.under.is_empty() && whole.plain(name).is_some());
      let plain_is_outside = goes_by_another && !is_plain_here && own != Some(true);
      own = given.map(|all| all && !plain_is_outside);
    }
    own
  }

  /// Notes that a captured `name` was looked up.
  fn note(&self, name: &str) {
    if self.own(name) == Some(true) {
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
      assert!(matches!(
        scope.reference("arg_in_let"),
        Reference::Argument(arg) if arg == inner
      ));
      assert!(!scope.is_let("arg_in_let"));
      assert_eq!(scope.def("let_in_arg"), Some(inner));
      assert!(scope.is_let("let_in_arg"));
    }
  }

  /// A name that means the same further in keeps its place among the others. One that's the same
  /// definition, but no longer a `let` or now a parameter, is what it is further in.
  #[test]
  pub fn test_flattened_scope_leaves_alone_what_means_the_same() {
    let mut ty_db = mock_ty_db();
    let (one, two) = (ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    for name in ["same", "narrowed", "passed"] {
      scope.define_let(name.to_string(), one);
    }
    scope.define("last".to_string(), two);
    scope.push_frame();
    scope.define_let("same".to_string(), one);
    scope.define("narrowed".to_string(), one);
    scope.define_args(&index_map!("passed".to_string() => one));

    let flattened = scope.flatten();
    assert!(flattened.is_let("same"));
    assert!(!flattened.is_let("narrowed"));
    assert!(matches!(
      flattened.reference("passed"),
      Reference::Argument(_)
    ));
    let names: Vec<&str> = flattened
      .current_frame()
      .defs
      .keys()
      .map(|n| &**n)
      .collect();
    assert_eq!(names, ["same", "last", "narrowed"]);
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

  /// A `let` in a called body with the name of something only its caller has shadows
  /// nothing, so the check doesn't depend on whether the caller has it.
  #[test]
  pub fn test_a_callers_names_are_not_shadowed_in_a_called_body() {
    let mut ty_db = mock_ty_db();
    let (top, callers) = (ty_db.mock_ty(), ty_db.mock_ty());
    let mut closure = Scope::default();
    closure.define("top".to_string(), top);
    let mut caller = closure.clone();
    caller.push_frame();
    caller.define_let("local".to_string(), callers);

    let (mut body, watch) = caller.called(&closure);
    body.push_frame();
    assert!(!body.is_present_in_body("local"));
    assert!(body.is_present_in_body("top"));
    let taken = caller.taken_by(&watch).expect("settled");
    assert!(closure.gives(&taken));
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
    caller.push_named_frame(&Later::own("g", None));
    let (body, watch) = caller.called(&Scope::default());
    assert!(matches!(body.reference("g"), Reference::Unfinished(_)));
    assert!(caller.taken_by(&watch).is_none());
  }

  fn pending(name: &str) -> (String, PendingDef, Option<String>) {
    let def = PendingDef {
      stmt: hir::stmt::Stmt::Use {
        path: Vec::new(),
        items: Vec::new(),
      },
      before: Vec::new(),
    };
    (name.to_string(), def, None)
  }

  /// A closure made in a function's body has that body's names, then the ones where the function was made,
  /// then its caller's: these are kept under each other, once each.
  #[test]
  pub fn test_a_closures_names_come_before_its_callers() {
    let mut ty_db = mock_ty_db();
    let (made, body, callers) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut around = Scope::default();
    around.define("a".to_string(), made);
    around.define("b".to_string(), made);
    let function = around.flatten();

    let mut caller = Scope::default();
    for name in ["a", "b", "c"] {
      caller.define_let(name.to_string(), callers);
    }
    let (mut called, _) = caller.called(&function);
    called.push_function_frame();
    called.define("a".to_string(), body);
    let closure = called.flatten();
    let is = |scope: &Scope| ["a", "b", "c", "d"].map(|name| scope.def(name));
    assert_eq!(is(&closure), [Some(body), Some(made), Some(callers), None]);
    assert_eq!(
      ["a", "b", "c"].map(|n| closure.is_let(n)),
      [false, false, true]
    );
    assert_eq!(closure.frames.len(), 1);
    assert_eq!(closure.frames[0].under.len(), 1);

    // Called there, and with a closure made in it: nothing is there twice.
    let mut inner = called.called(&closure).0;
    inner.push_function_frame();
    let within = inner.flatten();
    assert_eq!(is(&within), is(&closure));
    let mut further = inner.called(&within).0;
    further.push_function_frame();
    let depth = further.flatten().frames[0].under.len();
    assert!(depth <= 4, "{}", depth);
  }

  /// What a name was before a `let` in a called body hid it is what it means there, which may be a function
  /// that isn't defined yet, and never something of the caller's.
  #[test]
  pub fn test_a_name_that_is_hidden_was_the_bodys() {
    let mut ty_db = mock_ty_db();
    let (hiding, later, callers) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    scope.push_frame();
    scope.declare_pending([pending("at")]);
    scope.push_function_frame();
    let function = scope.flatten();
    scope.pop_frame();

    let mut caller = Scope::default();
    caller.define("at".to_string(), callers);
    let (mut called, _) = caller.called(&function);
    called.push_function_frame();
    called.define_let("at".to_string(), hiding);
    called.rename("at".to_string(), "at__ds_local1".to_string(), None);
    let closure = called.flatten();
    assert_eq!(closure.def("at"), Some(hiding));
    assert_eq!(closure.plain_def("at"), None);
    scope.define("at".to_string(), later);
    assert_eq!(closure.plain_def("at"), Some(later));
  }

  /// A closure made before a function is defined has that one, not one further out or the
  /// caller's, and its definition once there is one, wherever it's called from.
  #[test]
  pub fn test_a_closure_has_functions_defined_after_it() {
    let mut ty_db = mock_ty_db();
    let (outer, later, callers) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    scope.define("later".to_string(), outer);
    scope.push_frame();
    scope.declare_pending([pending("later")]);
    scope.push_function_frame();
    let closure = scope.flatten();
    scope.pop_frame();

    // Code in the block runs before the definition; a function in it, after.
    let (called, _) = scope.called(&closure);
    assert!(called.is_too_early("later"));
    assert_eq!(called.def("later"), None);
    scope.push_function_frame();
    let (called, watch) = scope.called(&closure);
    assert!(matches!(
      called.reference("later"),
      Reference::Unfinished(_)
    ));
    assert!(scope.taken_by(&watch).is_none());
    scope.pop_frame();

    // Checked ahead, it's defined only in that copy of the block.
    let mut ahead = scope.up_to(1);
    ahead.define("later".to_string(), callers);
    assert_eq!(ahead.called(&closure).0.def("later"), Some(callers));
    assert!(scope.called(&closure).0.is_too_early("later"));

    scope.define("later".to_string(), later);
    let mut caller = Scope::default();
    caller.define_let("later".to_string(), callers);
    let (called, watch) = caller.called(&closure);
    assert_eq!(called.def("later"), Some(later));
    let taken = caller.taken_by(&watch).expect("settled");
    assert_eq!(taken.definitions().count(), 0);
  }

  /// Functions the top level defines further down are a closure's captured names, unless
  /// the top level already gives the name, or it's the `let` whose value is being checked.
  #[test]
  pub fn test_a_closure_has_functions_the_top_level_defines_after_it() {
    let mut ty_db = mock_ty_db();
    let (given, later, inner) = (ty_db.mock_ty(), ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    scope.define("given".to_string(), given);
    scope.declare_pending([pending("later"), pending("given"), pending("valued")]);
    scope.current_frame_mut().valuing = Some("valued".into());
    scope.push_function_frame();
    let closure = scope.flatten();
    scope.pop_frame();

    let flat = &closure.frames[0];
    assert!(flat.captured("later").is_some());
    assert!(flat.captured("given").is_none());
    assert!(flat.captured("valued").is_none());
    let captured: Vec<_> = flat
      .all_captured_if(|_, _| true)
      .into_iter()
      .map(|(n, _)| &**n)
      .collect();
    assert_eq!(captured, ["later"]);
    assert_eq!(closure.def("given"), Some(given));

    // A frame further in that has the name says what it is.
    scope.push_function_frame();
    scope.define_args(&index_map!("later".to_string() => inner));
    let closure = scope.flatten();
    scope.pop_frame();
    assert!(closure.frames[0].captured("later").is_none());
    assert!(matches!(closure.reference("later"), Reference::Argument(a) if a == inner));

    // Once defined, it's its definition, for the closure made before that.
    let closure = {
      scope.push_function_frame();
      let closure = scope.flatten();
      scope.pop_frame();
      closure
    };
    scope.define("later".to_string(), later);
    assert_eq!(
      Scope::default().called(&closure).0.def("later"),
      Some(later)
    );
  }

  /// A function's closure has the function itself, over anything else of its name.
  #[test]
  pub fn test_a_closure_has_the_function_it_is_of() {
    let mut ty_db = mock_ty_db();
    let (outer, itself) = (ty_db.mock_ty(), ty_db.mock_ty());
    let mut scope = Scope::default();
    scope.define("g".to_string(), outer);
    let own = Later::own("g", None);
    scope.push_named_frame(&own);
    let closure = scope.flatten();
    scope.pop_frame();
    own.reach(itself);
    assert_eq!(scope.called(&closure).0.def("g"), Some(itself));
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

  /// The frames under a called body are flattened once for the closures made in it, but not
  /// while a name in them waits for a function that isn't defined yet.
  #[test]
  pub fn test_closures_of_a_called_body_see_a_function_defined_since() {
    let mut ty_db = mock_ty_db();
    let (shadow, itself) = (ty_db.mock_ty(), ty_db.mock_ty());
    let mut caller = Scope::default();
    let own = Later::own("g", None);
    caller.push_named_frame(&own);
    caller.push_frame();
    caller.define_let("g".to_string(), shadow);
    caller.rename("g".to_string(), "g__ds_local1".to_string(), None);

    let (mut body, _) = caller.called(&Scope::default());
    body.push_frame();
    assert_eq!(body.flatten().plain_def("g"), None);
    own.reach(itself);
    assert_eq!(body.flatten().plain_def("g"), Some(itself));
    assert_eq!(body.flatten().def("g"), Some(shadow));
  }

  /// A block further out changes when a function it has further down is checked ahead of being
  /// reached, so what was flattened with it in isn't used there.
  #[test]
  pub fn test_a_closure_made_ahead_has_what_its_block_has_since() {
    let mut ty_db = mock_ty_db();
    let (before, since) = (ty_db.mock_ty(), ty_db.mock_ty());
    let (mut body, _) = Scope::default().called(&Scope::default());
    body.push_frame();
    body.define("own".to_string(), before);
    assert_eq!(body.flatten().def("own"), Some(before));

    let mut ahead = body.up_to(1);
    ahead.define("since".to_string(), since);
    ahead.push_frame();
    let closure = ahead.flatten();
    assert_eq!(closure.def("since"), Some(since));
    assert_eq!(closure.def("own"), None);
  }
}
