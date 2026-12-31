//! Calls checked before. A call is checked by checking its function's body again with the
//! call's arguments, and the calls in that body the same way, so one call high up in a
//! program checks everything below it, however often the same functions are called with
//! the same types of arguments on the way: most bodies a program checks are repeats.
//!
//! So what checking a body found is kept, and stands for the next call that would find
//! the same. That's only so when everything the check can depend on is the same:
//!
//! - the function, and what's known of each argument ([`TyCheck::arguments_key`]): its
//!   type, values included, and whatever else of the expression the body can tell apart;
//! - what an array or a map that's an argument, or that a method is called on, may hold
//!   ([`super::held`]);
//! - what the names mean that the body takes from its caller's scope, as its closure
//!   doesn't have them ([`Watch`]). It has itself and the functions defined after it: what
//!   those are is settled once they're defined, and a body that comes to one before that
//!   isn't kept;
//! - the types of the expressions it can refer to, which learning a parameter's type from
//!   its uses changes ([`crate::typed_db::TypedDatabase::changed`]);
//! - what's defined of the types the body looked at, whether it's defined yet or not: a
//!   struct's definition, and the impls for a type (defining one anew forgets the checks
//!   that looked at that type: [`TyCheck::note_type`]); and the traits defined so far
//!   (defining one other than as it was known up front forgets everything kept);
//! - which functions are being checked around the call, as that decides whether a
//!   recursive one is followed, and how much is left of the statement's budget of bodies.
//!
//! A check that reports an error isn't kept, nor is one whose result has a function in it
//! (which is called by looking into the body that made it, with this call's arguments).
//! The rest of what a check does besides finding a type (counting bodies, numbering hidden
//! names) is done again for the call it stands for, so a program
//! is checked to the same result as without this.

use std::cell::RefCell;

use super::*;
use crate::scope::{FromCaller, Watch};

/// The most checks kept for one function and key, which differ in what the caller's scope
/// means by the names the body takes from it.
const MOST_KEPT: usize = 4;

/// What checking a call's body found.
#[derive(Debug)]
struct Checked {
  body: TypedDatabaseIdx,
  ty: Ty,
  /// What the body takes from its caller's scope.
  from_caller: FromCaller,
  /// The functions it called, or would have.
  followed: Vec<Followed>,
  /// The expressions before this one are those the body can refer to: a change to the type
  /// of one, after the first `changes` changes, makes this out of date.
  refers_before: u32,
  changes: usize,
  /// How many bodies it checked (itself included), and hidden names it gave.
  bodies: usize,
  /// Whether it worked out a loop element by element, which it does again only if that
  /// still fits in the statement's [`MAX_UNROLLED_BODIES`].
  unrolls: bool,
  /// If it came to a loop too big to work out element by element: how many bodies the
  /// statement would have had with it, past those it had when the check began (the fewest,
  /// of several). It's too big again only if that still doesn't fit.
  refused: Option<usize>,
  shadows: usize,
  arguments_before: usize,
  /// The types whose definitions or impls it looked at, in order of their names, each
  /// once.
  types: Vec<String>,
  /// The place of the last file it goes by (see [`TyCheck::note_place`]).
  last_place: usize,
}

/// A function called while checking a body, and what following the call depended on.
#[derive(Debug, Clone)]
struct Followed {
  function: TypedDatabaseIdx,
  /// Whether an argument wasn't known, when it's followed only if it isn't already being
  /// checked around the call; otherwise, only if it's not too deep.
  unknown: bool,
  /// How many checks of the function there were around it, at the most.
  depth: usize,
  /// How much around it may not run (see `TyCheck::undecided`): in a check of the function around the
  /// call, it's then as if an argument wasn't known.
  undecided: usize,
}

/// The bodies checked before, and what's been done since the outermost body being checked
/// now began, for noting what each did.
#[derive(Debug, Default)]
pub(super) struct Repeats {
  kept: FxHashMap<(TypedDatabaseIdx, Vec<u8>), Vec<Rc<Checked>>>,
  /// Counts the times everything kept was forgotten.
  forgotten: usize,
  /// How many bodies are being checked.
  within: usize,
  followed: Vec<Followed>,
  /// The first expression made since the innermost body began to be checked.
  pub(super) body_from: u32,
  /// The types whose definitions or impls were looked at (see [`TyCheck::note_type`]),
  /// which is noted where only a shared borrow of the checker is at hand.
  types: RefCell<Vec<String>>,
  /// Counts what was found in a way that can't be repeated (see
  /// [`Repeats::note_one_off`]).
  one_offs: usize,
  /// Counts the loops worked out element by element (see [`TyCheck::unrolls`]).
  unrolls: usize,
  /// For each loop not worked out element by element (see [`TyCheck::unrolls`]), how many
  /// bodies the statement would have had with it.
  refused: Vec<usize>,
  /// Counts the functions checked ahead that changed the type of something around them,
  /// which they do only the first time, as their types are kept.
  ahead_changes: usize,
}

impl Repeats {
  /// Forgets every check kept: a trait it could depend on was defined.
  pub(super) fn forget(&mut self) {
    self.kept.clear();
    self.forgotten += 1;
  }

  /// Forgets the checks kept that looked at any of the types `names`: a struct defined
  /// anew, or one with a new impl. A check still going on can't be kept either, as it may
  /// have looked before.
  pub(super) fn forget_types(&mut self, names: &[String]) {
    let looked =
      |checked: &Rc<Checked>| names.iter().any(|n| checked.types.binary_search(n).is_ok());
    self.kept.retain(|_, kept| {
      kept.retain(|checked| !looked(checked));
      !kept.is_empty()
    });
    self.forgotten += 1;
  }

  /// Notes that the bodies being checked depend on something their checks aren't kept by:
  /// the check can't stand for another call.
  pub(super) fn note_one_off(&mut self) {
    self.one_offs += 1;
  }
}

impl TyCheck {
  /// Whether a loop over `elements` known elements is worked out element by element: only
  /// while that keeps the statement within [`MAX_UNROLLED_BODIES`], as each element is a
  /// body checked, which is counted. Whether one is depends on how many bodies the
  /// statement has checked so far, which only grows: a check in which one was can stand
  /// for another only as long as it would still fit ([`Checked::unrolls`]); one in which a
  /// loop wasn't, only within the statement.
  pub(super) fn unrolls(&mut self, elements: usize) -> bool {
    if self.inlined_bodies + elements > MAX_UNROLLED_BODIES {
      if self.repeats.within > 0 {
        self.repeats.refused.push(self.inlined_bodies + elements);
      }
      return false;
    }
    self.inlined_bodies += elements;
    self.repeats.unrolls += 1;
    true
  }

  /// Whether a check that unrolled a loop if `unrolls`, checking `bodies` bodies, would do
  /// the same from here: everything it unrolled came within its `bodies`, so it fits.
  fn would_unroll(&self, unrolls: bool, bodies: usize) -> bool {
    !unrolls || self.inlined_bodies + bodies <= MAX_UNROLLED_BODIES
  }

  /// Whether a loop that a check didn't work out element by element, as it would have come to
  /// `refused` bodies more than it began with, wouldn't be from here either.
  fn would_refuse(&self, refused: Option<usize>) -> bool {
    refused.is_none_or(|more| self.inlined_bodies + more > MAX_UNROLLED_BODIES)
  }
}

/// Where everything a check is noted by stood when it began.
pub(super) struct Start {
  expr: u32,
  changes: usize,
  forgotten: usize,
  errors: usize,
  one_offs: usize,
  unrolls: usize,
  ahead_changes: usize,
  bodies: usize,
  shadows: usize,
  arguments_before: usize,
  followed: usize,
  types: usize,
  refused: usize,
}

impl TyCheck {
  /// The body `body_hir` of `function`, called from `scope` with its parameters standing
  /// for `bindings`: checked with them, or what checking it for an earlier call found, when
  /// that would be the same. Its typed body and result type.
  pub(super) fn check_called_body(
    &mut self,
    scope: &Scope,
    function: TypedDatabaseIdx,
    closure_scope: &Scope,
    bindings: &FxIndexMap<String, TypedDatabaseIdx>,
    body_hir: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, Ty) {
    // A body checked afresh is its own, naming its parameters: not one checked before for
    // other arguments, which names those.
    let fresh = std::mem::take(&mut self.fresh_body);
    let mut given = std::mem::take(&mut self.held.given);
    if !fresh {
      if let Some(gives) = self.gives_as_written(scope, &function, bindings, module_map) {
        self.check_in(self.origin.clone());
        // There's no body to look into, as for a call that a function makes of itself. (Not the
        // definition's: what's learned of a call's body is of that call.)
        return (self.ty_db.alloc(TypedExpr::Unresolved), gives);
      }
    }
    self.give_type_params(&function, bindings, &mut given);
    let (mut key, refers_before) = self.arguments_key(scope, function, bindings);
    for (at, holds) in &given {
      key.push(5);
      key.extend((*at as u32).to_le_bytes());
      write_ty(&mut key, holds);
    }
    let key = (function, key);
    if let Some(checked) = self.checked_before(scope, &key).filter(|_| !fresh) {
      self.repeat(&checked);
      // Where the checker is, as checking the body leaves it.
      let origin = self.origin.clone();
      self.check_in(origin);
      return (checked.body, checked.ty.clone());
    }
    let start = self.start_check();
    let last_place = self.last_place.replace(0);
    self.repeats.within += 1;
    let around_from = std::mem::replace(&mut self.repeats.body_from, self.ty_db.next_expr());
    // The body sees what was in scope where it was defined, functions its block defines
    // further down and the function itself included, and only for names it didn't see there
    // what's in scope here: a name defined again since then still means the earlier
    // definition in it.
    let (mut called, watch) = scope.called(closure_scope);
    called.push_frame();
    called.define_args(bindings);
    self.inlining.push(function);
    self.undecided_at.push(self.undecided);
    let given_types = bindings.values().map(|a| self.ty_db.expr(a).ty());
    self.inlining_given.push(given_types.collect());
    self.inlined_bodies += 1;
    // Warnings come from checking the definition, not this call's version of it.
    self.diagnostics.quiet_warnings += 1;
    let own = given.into_iter();
    let own = own.filter_map(|(at, holds)| Some((*bindings.get_index(at)?.1, holds)));
    let own = own.collect();
    let around = self.held.start_called(own);
    let type_params = self.type_params_given(&function, bindings);
    // A version's body is in the output. Another is only looked at.
    let follows_call = std::mem::replace(&mut self.follows_call, !fresh);
    let (body, ty) = self.infer_body_with(&type_params, &mut called, body_hir, module_map);
    self.follows_call = follows_call;
    self.held.end_called(around);
    self.repeats.body_from = around_from;
    self.diagnostics.quiet_warnings -= 1;
    self.inlining.pop();
    self.undecided_at.pop();
    self.inlining_given.pop();
    watch.done();
    let checked = self.checked_now(scope, &watch, &start, refers_before, function, body, &ty);
    self.note_place(last_place);
    if let Some(checked) = checked.filter(|_| !fresh) {
      let kept = self.repeats.kept.entry(key).or_default();
      if kept.len() == MOST_KEPT {
        kept.remove(0);
      }
      kept.push(Rc::new(checked));
    }
    self.repeats.within -= 1;
    if self.repeats.within == 0 {
      self.repeats.followed.clear();
      self.repeats.refused.clear();
      self.repeats.types.get_mut().clear();
    }
    (body, ty)
  }

  /// Whether `args` are of the types the innermost body being checked was given, when that's
  /// `function`'s. One whose value is known doesn't count, unless it's the same value: a
  /// branch may have been left out of the body for it.
  pub(super) fn is_given_the_same(
    &self,
    function: &TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
  ) -> bool {
    self.inlining.last() == Some(function)
      && self.inlining_given.last().is_some_and(|given| {
        given.len() == args.len()
          && given.iter().zip(args).all(|(given, arg)| {
            let arg = self.ty_db.expr(arg).ty();
            *given == arg || *given == arg.deconst()
          })
      })
  }

  /// Whether `expr` is only the function whose body it's in, called again with the same types
  /// (`self.recv().await` in a channel's `recv`). What that gives is what the function's other
  /// branches do.
  pub(super) fn gives_what_its_function_does(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(expr) {
      TypedExpr::FunctionCall { .. } => self.same_again.contains(expr),
      TypedExpr::DynamicMethodCall { .. } => self.own_calls.get(expr) == Some(&false),
      TypedExpr::Await { expr, .. } => {
        self.own_calls.get(expr) == Some(&true) || self.gives_what_its_function_does(expr)
      }
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(value)) => self.gives_what_its_function_does(value),
        _ => false,
      },
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        self.gives_what_its_function_does(then_branch)
          && self.gives_what_its_function_does(else_branch)
      }
      _ => false,
    }
  }

  /// Where things stand, before a check that may be kept or stand for the next.
  pub(super) fn start_check(&self) -> Start {
    Start {
      expr: self.ty_db.next_expr(),
      changes: self.ty_db.changed().len(),
      forgotten: self.repeats.forgotten,
      errors: self.diagnostics.errors_found,
      one_offs: self.repeats.one_offs,
      unrolls: self.repeats.unrolls,
      ahead_changes: self.repeats.ahead_changes,
      bodies: self.inlined_bodies,
      shadows: self.local_shadows,
      arguments_before: self.arguments_before,
      followed: self.repeats.followed.len(),
      types: self.repeats.types.borrow().len(),
      refused: self.repeats.refused.len(),
    }
  }

  /// Whether the check that began at `start`, and ended just now, would find the same made
  /// again right after, so it can stand for that check: it changed nothing it could
  /// depend on. If so, the bodies that check would count are counted.
  pub(super) fn stands_for_next(&mut self, start: &Start) -> bool {
    let bodies = self.inlined_bodies - start.bodies;
    let same = !self.changed_since(start)
      && self.repeats.ahead_changes == start.ahead_changes
      // The next one's hidden arguments would have names of their own.
      && self.arguments_before == start.arguments_before
      && self.inlined_bodies + bodies < MAX_INLINED_BODIES
      && self.would_unroll(self.repeats.unrolls != start.unrolls, bodies);
    if same {
      self.inlined_bodies += bodies;
    }
    same
  }

  /// Notes that a function was checked ahead from `start` until now.
  pub(super) fn note_ahead(&mut self, start: &Start) {
    if self.changed_since(start) {
      self.repeats.ahead_changes += 1;
    }
  }

  /// Whether anything in place at `start` that a check can depend on has changed: the type
  /// of an expression, or the structs, traits and impls defined.
  fn changed_since(&self, start: &Start) -> bool {
    self.repeats.forgotten != start.forgotten
      || self.ty_db.changed()[start.changes..]
        .iter()
        .any(|idx| u32::from(idx.into_raw()) < start.expr)
  }

  /// Notes that a call to `function` was come to, with an argument not known if `unknown`:
  /// whether it's followed depends on the checks of it around the call, of which there are
  /// `depth`.
  pub(super) fn note_followed(&mut self, function: TypedDatabaseIdx, unknown: bool, depth: usize) {
    if self.repeats.within > 0 {
      self.repeats.followed.push(Followed {
        function,
        unknown,
        depth,
        undecided: self.undecided,
      });
    }
  }

  /// Notes that what's defined of the type `name` (a struct's name, or a type key such as
  /// `number`: see [`TyCheck::receiver_type_key`]) was looked at, whether anything is yet
  /// or not: the checks going on depend on it. Everything that looks at the fields, field
  /// defaults or opaqueness a struct definition gives does so through
  /// [`TyCheck::declared_fields`], [`TyCheck::declared_defaults`] or
  /// [`TyCheck::is_opaque`], and everything that looks at the impls for a type notes it.
  pub(super) fn note_type(&self, name: &str) {
    if self.repeats.within == 0 {
      return;
    }
    let mut types = self.repeats.types.borrow_mut();
    if types.last().map(String::as_str) != Some(name) {
      types.push(name.to_string());
    }
  }

  /// The fields the struct `name` is declared with in the code being checked.
  pub(super) fn declared_fields(&self, name: &str) -> Option<&Vec<(String, Ty)>> {
    self.note_type(name);
    self.struct_fields.get(name)
  }

  /// The fields of the struct `name` that have defaults, with the functions giving them.
  pub(super) fn declared_defaults(&self, name: &str) -> Option<&FxIndexMap<String, String>> {
    self.note_type(name);
    self.struct_defaults.get(name)
  }

  /// Whether the struct `name` is an `opaque struct`.
  pub(super) fn is_opaque(&self, name: &str) -> bool {
    self.note_type(name);
    self.opaque_structs.contains(name)
  }

  /// The check kept for `key` that a call from `scope` would repeat, if there is one.
  fn checked_before(
    &self,
    scope: &Scope,
    key: &(TypedDatabaseIdx, Vec<u8>),
  ) -> Option<Rc<Checked>> {
    let kept = self.repeats.kept.get(key)?;
    let found = kept.iter().rev().find(|c| self.would_repeat(scope, c))?;
    Some(Rc::clone(found))
  }

  fn would_repeat(&self, scope: &Scope, checked: &Checked) -> bool {
    self.inlined_bodies + checked.bodies < MAX_INLINED_BODIES
      && self.would_unroll(checked.unrolls, checked.bodies)
      && self.would_refuse(checked.refused)
      && checked.followed.iter().all(|f| {
        let around = self.times_inlining(f.function);
        if f.unknown {
          around == 0
        } else {
          around + f.depth < MAX_CONSTANT_INLINE_DEPTH && !self.is_undecided_in(f.function)
        }
      })
      && self.ty_db.changed()[checked.changes..]
        .iter()
        .all(|idx| u32::from(idx.into_raw()) >= checked.refers_before)
      && scope.gives(&checked.from_caller)
  }

  /// Whether the body of `function` is being checked for a call, and what's checked now may not run in that.
  pub(super) fn is_undecided_in(&self, function: TypedDatabaseIdx) -> bool {
    let at = self.inlining.iter().rposition(|f| *f == function);
    at.is_some_and(|at| self.undecided > self.undecided_at[at])
  }

  fn times_inlining(&self, function: TypedDatabaseIdx) -> usize {
    self.inlining.iter().filter(|f| **f == function).count()
  }

  /// Does what `checked` did besides finding a type.
  fn repeat(&mut self, checked: &Checked) {
    if let Some(more) = checked.refused.filter(|_| self.repeats.within > 0) {
      self.repeats.refused.push(self.inlined_bodies + more);
    }
    self.inlined_bodies += checked.bodies;
    self.repeats.unrolls += usize::from(checked.unrolls);
    self.local_shadows += checked.shadows;
    self.arguments_before += checked.arguments_before;
    self.note_place(checked.last_place);
    if self.repeats.within > 0 {
      for f in &checked.followed {
        let depth = f.depth + self.times_inlining(f.function);
        let undecided = self.undecided;
        self.repeats.followed.push(Followed {
          depth,
          undecided,
          ..f.clone()
        });
      }
      let types = checked.types.iter().cloned();
      self.repeats.types.get_mut().extend(types);
    }
  }

  /// What the check of `function`'s body that began at `start` found, for keeping: `None`
  /// if it can't stand for another call.
  #[allow(clippy::too_many_arguments)]
  fn checked_now(
    &self,
    scope: &Scope,
    watch: &Watch,
    start: &Start,
    refers_before: u32,
    function: TypedDatabaseIdx,
    body: TypedDatabaseIdx,
    ty: &Ty,
  ) -> Option<Checked> {
    if self.diagnostics.errors_found != start.errors
      || self.changed_since(start)
      || self.repeats.one_offs != start.one_offs
      || self.inlined_bodies >= MAX_INLINED_BODIES
      || !is_data(ty)
    {
      return None;
    }
    let mut followed: Vec<Followed> = Vec::new();
    let mut seen: FxHashMap<(TypedDatabaseIdx, bool), usize> = FxHashMap::default();
    for f in &self.repeats.followed[start.followed..] {
      let unknown = f.unknown || f.undecided > self.undecided;
      let f = Followed {
        unknown,
        ..f.clone()
      };
      match seen.get(&(f.function, f.unknown)) {
        Some(at) => followed[*at].depth = followed[*at].depth.max(f.depth),
        None => {
          seen.insert((f.function, f.unknown), followed.len());
          followed.push(f);
        }
      }
    }
    for f in &mut followed {
      let around = self.times_inlining(f.function);
      if if f.unknown {
        around > 0
      } else {
        f.depth >= MAX_CONSTANT_INLINE_DEPTH
      } {
        return None;
      }
      f.depth -= around;
    }
    let from_caller = scope.taken_by(watch)?;
    // A function refers to nothing made after it, but the functions it calls may have been.
    let refers_before = from_caller
      .definitions()
      .chain(followed.iter().map(|f| f.function))
      .chain([function])
      .map(|idx| u32::from(idx.into_raw()) + 1)
      .fold(refers_before, u32::max);
    let mut types = self.repeats.types.borrow()[start.types..].to_vec();
    types.sort_unstable();
    types.dedup();
    Some(Checked {
      body,
      ty: ty.clone(),
      from_caller,
      followed,
      refers_before,
      changes: self.ty_db.changed().len(),
      bodies: self.inlined_bodies - start.bodies,
      unrolls: self.repeats.unrolls != start.unrolls,
      refused: self.repeats.refused[start.refused..]
        .iter()
        .min()
        .map(|reached| reached - start.bodies),
      shadows: self.local_shadows - start.shadows,
      arguments_before: self.arguments_before - start.arguments_before,
      types,
      last_place: self.last_place.get(),
    })
  }

  /// What checking a body can tell of `bindings`, its parameters and the expressions they
  /// stand for at a call from `scope`, written out so that two calls with the same key
  /// are checked alike. Also one past the last expression the key stands for by its index
  /// rather than by what it is.
  fn arguments_key(
    &self,
    scope: &Scope,
    function: TypedDatabaseIdx,
    bindings: &FxIndexMap<String, TypedDatabaseIdx>,
  ) -> (Vec<u8>, u32) {
    let mut key = Vec::with_capacity(64);
    let mut refers_before = 0;
    let params = match self.ty_db.expr(&function) {
      TypedExpr::FunctionDef(def) => Some(&def.params),
      _ => None,
    };
    for (name, arg) in bindings {
      // Its own parameter, standing for an argument that isn't known.
      if params.and_then(|params| params.get(name)) == Some(arg) {
        key.push(0);
        continue;
      }
      let expr = self.ty_db.expr(arg);
      let ty = expr.ty();
      let flags = u8::from(self.annotated_params.contains(arg))
        | u8::from(self.learned_elements.contains(arg)) << 1
        | u8::from(self.imported_refs.contains(arg)) << 2
        | u8::from(self.ty_db.contains_await(arg)) << 3
        | u8::from(self.is_pure(arg)) << 4;
      match expr {
        // Of plain data, only the type matters, and for some messages and checks what kind
        // of expression gives it.
        _ if is_plain(&ty, true) && self.gives_its_own(scope, *arg) => {
          key.extend([1, flags, kind(expr)]);
          if let TypedExpr::FunctionParameter { name, .. } = expr {
            write_text(&mut key, name);
          }
          // `?` takes an error type that isn't known from what the function declares.
          if let TypedExpr::FunctionCall { def, .. } = expr {
            match self.declared_ret_types.get(def) {
              Some(declared) if matches!(ty, Ty::Instance(..) | Ty::Union(_)) => {
                key.push(1);
                write_ty(&mut key, declared);
              }
              _ => key.push(0),
            }
          }
        }
        // Any other variable is followed by its name.
        TypedExpr::VariableRef { var, .. } => {
          key.extend([2, flags]);
          write_text(&mut key, var);
          match self.refers.get(arg) {
            Some(Refers::To(def)) => {
              let raw = u32::from(def.into_raw());
              refers_before = refers_before.max(raw + 1);
              key.extend([1, u8::from(def == arg)]);
              key.extend(raw.to_le_bytes());
            }
            // These are kept as long as the checker is, so no other is ever there.
            Some(Refers::Later(function)) => {
              let reached = scope.definition_of(function);
              key.extend([2, u8::from(reached.is_some())]);
              key.extend((Rc::as_ptr(function) as usize).to_le_bytes());
              if let Some(def) = reached {
                let raw = u32::from(def.into_raw());
                refers_before = refers_before.max(raw + 1);
                key.extend(raw.to_le_bytes());
              }
            }
            None => {
              let itself = scope.def(var) == Some(*arg) || scope.plain_def(var) == Some(*arg);
              key.extend([0, u8::from(itself)]);
            }
          }
        }
        // Anything else may be looked into.
        _ => {
          let raw = u32::from(arg.into_raw());
          refers_before = refers_before.max(raw + 1);
          key.push(3);
          key.extend(raw.to_le_bytes());
        }
      }
      write_ty(&mut key, &ty);
      if let Some(may) = self.may_hold(scope, *arg) {
        key.push(6);
        write_ty(&mut key, &may);
      }
    }
    // Type parameters in scope here can be named in the body's annotations.
    for name in &self.type_param_scope {
      key.push(4);
      write_text(&mut key, name);
    }
    (key, refers_before)
  }

  /// Whether all there is to know of `arg` is its type, and that's the one `param` is
  /// declared with. The body is then checked with the parameter itself, once for all the
  /// calls that give it something like this. `holds_more`: whether the caller knows
  /// something of what it holds (see `held.rs`).
  pub(super) fn is_only_its_type(
    &self,
    scope: &Scope,
    param: TypedDatabaseIdx,
    arg: TypedDatabaseIdx,
    holds_more: bool,
  ) -> bool {
    if holds_more || !self.annotated_params.contains(&param) {
      return false;
    }
    let declared = self.ty_db.expr(&param).ty();
    is_plain(&declared, true)
      && self.ty_db.expr(&arg).ty() == declared
      && self.may_hold(scope, arg).is_none()
  }

  /// Whether reading a field of `idx`, plain data, teaches nothing: a field read is
  /// followed into a call's body, to the expression that gave the value, which may be a
  /// variable whose type isn't known there. Not of an object a built-in gave
  /// (`made_by_signature`), whose fields are what its signature says.
  fn gives_its_own(&self, scope: &Scope, idx: TypedDatabaseIdx) -> bool {
    let mut at = idx;
    loop {
      at = match self.ty_db.expr(&at) {
        // A call of a function defined further down gives the type checking it ahead
        // found: its body isn't followed (see `infer_function_call_impl`).
        TypedExpr::FunctionCall { def, ret, .. } if self.is_call_ahead(def, ret) => return true,
        TypedExpr::FunctionCall { ret, .. } => *ret,
        TypedExpr::Block { stmts, .. } => match stmts.last() {
          Some(last) => *last.value(),
          None => return true,
        },
        TypedExpr::ObjectFieldAccess { object, .. } => {
          return !matches!(
            self.ty_db.expr(object).ty(),
            Ty::Object(_) | Ty::Tuple(_) | Ty::Generic
          ) || self.made_by_signature(scope, *object)
        }
        e @ (TypedExpr::VariableRef { .. } | TypedExpr::FunctionParameter { .. }) => {
          return is_plain(&e.ty(), true)
        }
        _ => return true,
      }
    }
  }

  /// Whether a call with this `def` and `ret` is of a function its block defines further
  /// down, whose value is only a type: `ret` is then a reference to that function, made
  /// for the call, with no type of its own.
  fn is_call_ahead(&self, def: &TypedDatabaseIdx, ret: &TypedDatabaseIdx) -> bool {
    let (
      TypedExpr::VariableRef { var: called, .. },
      TypedExpr::VariableRef {
        var: placeholder,
        ty: Ty::Generic,
      },
    ) = (self.ty_db.expr(def), self.ty_db.expr(ret))
    else {
      return false;
    };
    called == placeholder && matches!(self.refers.get(def), Some(Refers::Later(_)))
  }

  /// Whether `idx` is the value of a call of a built-in (`__net_read(...)`, perhaps
  /// awaited, or a variable holding that): a function with no body, whose value is only
  /// what its signature says. A use of its field has nothing to follow it back to.
  fn made_by_signature(&self, scope: &Scope, idx: TypedDatabaseIdx) -> bool {
    let mut at = idx;
    // Each step goes to an expression made earlier; the limit is for safety's sake.
    for _ in 0..16 {
      at = match self.ty_db.expr(&at) {
        TypedExpr::Await { expr, .. } => *expr,
        TypedExpr::Block { stmts, .. } => match stmts.last() {
          Some(last) => *last.value(),
          None => return false,
        },
        TypedExpr::VariableRef { .. } => match self.referent(scope, at) {
          Some(def) if def != at => def,
          _ => return false,
        },
        TypedExpr::FunctionCall { def, ret, .. } => match self.ty_db.expr(def) {
          // A built-in is a reference that stands for itself (see `infer_with_modules`).
          TypedExpr::VariableRef { .. } => return self.referent(scope, *def) == Some(*def),
          _ => *ret,
        },
        _ => return false,
      }
    }
    false
  }
}

/// Whether a value of type `ty` is plain data: numbers, text, and structs and arrays of
/// them, all known (a struct's type arguments aside), so nothing is learned from using it
/// and there's nothing in it to call. `outermost`: whether this is the
/// value's own type, rather than part of it.
pub(super) fn is_plain(ty: &Ty, outermost: bool) -> bool {
  match ty {
    Ty::Number(..) | Ty::String(_) | Ty::Bytes(_) | Ty::Boolean(_) => true,
    // Each element of an array literal is an expression the body can come to.
    Ty::Array(ArrayTy::Elements(elements)) => outermost && elements.iter().all(is_scalar),
    Ty::Array(ArrayTy::Of(element)) => matches!(**element, Ty::Generic) || is_plain(element, false),
    Ty::Instance(_, args, _) => args.iter().all(is_argument),
    Ty::Union(members) => members.iter().all(|m| is_plain(m, false)),
    Ty::Trait(_) | Ty::Host(_) => true,
    Ty::Task(value) => is_plain(value, false),
    Ty::Map(key, value) => is_plain(key, false) && is_plain(value, false),
    _ => false,
  }
}

fn is_scalar(ty: &Ty) -> bool {
  matches!(
    ty,
    Ty::Number(..) | Ty::String(_) | Ty::Bytes(_) | Ty::Boolean(_)
  )
}

/// Whether `ty` is plain as a struct's type argument, which may not be known.
fn is_argument(ty: &Ty) -> bool {
  matches!(ty, Ty::Generic) || is_plain(ty, false)
}

/// Whether a result of type `ty` has no function in it, and nothing unknown that could be
/// one.
fn is_data(ty: &Ty) -> bool {
  match ty {
    Ty::Void | Ty::Never => true,
    Ty::Array(ArrayTy::Elements(elements)) => elements.iter().all(is_data),
    Ty::Array(ArrayTy::Of(element)) => matches!(**element, Ty::Generic) || is_data(element),
    Ty::Object(Some(fields)) => fields.values().all(is_data),
    Ty::Tuple(elements) => elements.iter().all(is_data),
    Ty::Union(members) => members.iter().all(is_data),
    Ty::Task(value) => is_data(value),
    Ty::Map(key, value) => is_data(key) && is_data(value),
    other => is_plain(other, false),
  }
}

/// What kind of expression `expr` is.
fn kind(expr: &TypedExpr) -> u8 {
  match expr {
    TypedExpr::Match { .. } => 0,
    TypedExpr::Is { .. } => 1,
    TypedExpr::Number { .. } => 2,
    TypedExpr::String { .. } => 3,
    TypedExpr::Bytes { .. } => 4,
    TypedExpr::Boolean { .. } => 5,
    TypedExpr::Array { .. } => 6,
    TypedExpr::Binary { .. } => 7,
    TypedExpr::Unary { .. } => 8,
    TypedExpr::VariableRef { .. } => 9,
    TypedExpr::Block { .. } => 10,
    TypedExpr::FunctionDef(_) => 11,
    TypedExpr::FunctionCall { .. } => 12,
    TypedExpr::FunctionParameter { .. } => 13,
    TypedExpr::Conditional { .. } => 14,
    TypedExpr::Object { .. } => 15,
    TypedExpr::ObjectFieldAccess { .. } => 16,
    TypedExpr::DynamicMethodCall { .. } => 17,
    TypedExpr::For { .. } => 18,
    TypedExpr::While { .. } => 19,
    TypedExpr::StructConstructor { .. } => 20,
    TypedExpr::Interpolated { .. } => 21,
    TypedExpr::Range { .. } => 22,
    TypedExpr::Index { .. } => 23,
    TypedExpr::ArrayElement { .. } => 24,
    TypedExpr::ArrayElementFromEnd { .. } => 25,
    TypedExpr::ArrayRest { .. } => 26,
    TypedExpr::Await { .. } => 27,
    TypedExpr::Sync { .. } => 28,
    TypedExpr::Try { .. } => 29,
    TypedExpr::Break { .. } => 30,
    TypedExpr::StructInstance { .. } => 31,
    TypedExpr::Unresolved => 32,
    TypedExpr::Error => 33,
    TypedExpr::Closing { .. } => 34,
    TypedExpr::Map { .. } => 35,
    TypedExpr::Cast { .. } => 36,
    TypedExpr::Tuple { .. } => 37,
    TypedExpr::Foreign { .. } => 38,
    TypedExpr::Unsafe { .. } => 39,
    TypedExpr::CMemory { .. } => 40,
    TypedExpr::OpenObject { .. } => 41,
    TypedExpr::Host { .. } => 42,
  }
}

fn write_text(out: &mut Vec<u8>, text: &str) {
  out.extend((text.len() as u32).to_le_bytes());
  out.extend(text.as_bytes());
}

fn write_tys(out: &mut Vec<u8>, tys: &[Ty]) {
  out.extend((tys.len() as u32).to_le_bytes());
  tys.iter().for_each(|ty| write_ty(out, ty));
}

/// Writes `ty` so that no two types are written alike, known values included (a number by
/// its bits: `0` and `-0` are equal, but not the same value).
fn write_ty(out: &mut Vec<u8>, ty: &Ty) {
  match ty {
    Ty::Number(t, None) => {
      out.push(0);
      out.push(*t as u8);
    }
    Ty::Number(t, Some(n)) => {
      out.push(1);
      out.push(*t as u8);
      match n {
        crate::typed_hir::Num::Int(i) => out.extend(i.to_le_bytes()),
        crate::typed_hir::Num::Float(f) => out.extend(f.to_bits().to_le_bytes()),
      }
    }
    Ty::String(None) => out.push(2),
    Ty::String(Some(text)) => {
      out.push(3);
      write_text(out, text);
    }
    Ty::Bytes(None) => out.push(4),
    Ty::Bytes(Some(bytes)) => {
      out.push(5);
      out.extend((bytes.len() as u32).to_le_bytes());
      out.extend(bytes);
    }
    Ty::Boolean(None) => out.push(6),
    Ty::Boolean(Some(b)) => out.extend([7, u8::from(*b)]),
    Ty::Array(ArrayTy::Elements(elements)) => {
      out.push(8);
      write_tys(out, elements);
    }
    Ty::Array(ArrayTy::Of(element)) => {
      out.push(9);
      write_ty(out, element);
    }
    Ty::Object(None) => out.push(10),
    Ty::Object(Some(fields)) => {
      out.push(11);
      out.extend((fields.len() as u32).to_le_bytes());
      for (name, ty) in fields {
        write_text(out, name);
        write_ty(out, ty);
      }
    }
    Ty::Function { params, ret } => {
      out.push(12);
      write_tys(out, params);
      match ret {
        Some(ret) => write_ty(out, ret),
        None => out.push(255),
      }
    }
    Ty::Instance(name, args, known) => {
      out.push(13);
      write_text(out, name);
      write_tys(out, args);
      // What's known of its fields: an instance with other values is another argument.
      match known {
        Some(fields) => {
          out.push(1);
          out.extend((fields.len() as u32).to_le_bytes());
          for (name, ty) in fields.iter() {
            write_text(out, name);
            write_ty(out, ty);
          }
        }
        None => out.push(0),
      }
    }
    Ty::Param(name) => {
      out.push(14);
      write_text(out, name);
    }
    Ty::Trait(name) => {
      out.push(15);
      write_text(out, name);
    }
    Ty::Union(members) => {
      out.push(16);
      write_tys(out, members);
    }
    Ty::Task(value) => {
      out.push(17);
      write_ty(out, value);
    }
    Ty::Void => out.push(18),
    Ty::Never => out.push(19),
    Ty::Generic => out.push(20),
    Ty::Error => out.push(21),
    Ty::Map(key, value) => {
      out.push(22);
      write_ty(out, key);
      write_ty(out, value);
    }
    Ty::Tuple(elements) => {
      out.push(23);
      write_tys(out, elements);
    }
    Ty::Channel(value) => {
      out.push(24);
      write_ty(out, value);
    }
    Ty::Host(lineage) => {
      out.push(25);
      write_text(out, &lineage[0]);
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  fn check(source: &str) -> TyCheck {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let root = ast::Root::cast(parse.syntax()).expect("root");
    let mut tycheck = TyCheck::new(hir::lower(root));
    tycheck.infer();
    tycheck
  }

  /// The body checked for the call that `let name` is.
  fn body_of(tycheck: &TyCheck, name: &str) -> TypedDatabaseIdx {
    match tycheck.ty_db.definition_expr(name) {
      Some(TypedExpr::FunctionCall { ret, .. }) => *ret,
      other => panic!("`{}` isn't a call: {:?}", name, other),
    }
  }

  /// Whether the calls that `let a` and `let b` of `source` are share one check.
  fn shares(source: &str) -> bool {
    let tycheck = check(source);
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    body_of(&tycheck, "a") == body_of(&tycheck, "b")
  }

  /// The bodies checked for the calls that the `let`s of function `name` are.
  fn calls_of(tycheck: &TyCheck, name: &str) -> Vec<TypedDatabaseIdx> {
    let Some(TypedExpr::FunctionDef(def)) = tycheck.ty_db.definition_expr(name) else {
      panic!("`{}` isn't a function", name);
    };
    let TypedExpr::Block { stmts, .. } = tycheck.ty_db.expr(&def.body) else {
      panic!("`{}`'s body isn't a block", name);
    };
    let values = stmts.iter().filter_map(|s| match s {
      TypedStmt::VariableDef { value, .. } => Some(tycheck.ty_db.expr(value)),
      _ => None,
    });
    values
      .map(|value| match value {
        TypedExpr::FunctionCall { ret, .. } => *ret,
        other => panic!("not a call: {:?}", other),
      })
      .collect()
  }

  fn ty_of(tycheck: &TyCheck, name: &str) -> Ty {
    let expr = tycheck.ty_db.definition_expr(name);
    expr.expect("a definition").ty()
  }

  #[test]
  fn a_call_like_one_before_is_not_checked_again() {
    assert!(shares("f g(x) = x + 1\nlet a = g(2)\nlet b = g(2)"));
    assert!(shares(
      "struct P { x: number }\nf g(p) = p.x\nlet a = g(P { x: 1 })\nlet b = g(P { x: 1 })"
    ));
    // What's known of a struct's fields is part of the argument.
    assert!(!shares(
      "struct P { x: number }\nf g(p) = p.x\nlet a = g(P { x: 1 })\nlet b = g(P { x: 2 })"
    ));
  }

  /// The value of a call of a function defined further down is only the type that checking
  /// it ahead found: there's no body behind it to follow.
  #[test]
  fn a_call_of_a_later_function_is_an_argument_like_its_type() {
    let source = "f g(x) = x + 1\nf h() = g(later())\nf k() = g(later())\nf later() = 2";
    let tycheck = check(source);
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    // The body checked for the call of `g` in each definition, checked before `later`'s.
    let inner = |name: &str| {
      let Some(TypedExpr::FunctionDef(def)) = tycheck.ty_db.definition_expr(name) else {
        panic!("`{}` isn't a function", name);
      };
      match tycheck.ty_db.expr(&def.body) {
        TypedExpr::FunctionCall { ret, .. } => *ret,
        other => panic!("`{}`'s body isn't a call: {:?}", name, other),
      }
    };
    assert_eq!(inner("h"), inner("k"));
  }

  /// `__outcome` is a built-in: its value is what its signature says.
  fn check_with_outcome(source: &str) -> TyCheck {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "parse errors: {:?}", parse.errors);
    let root = ast::Root::cast(parse.syntax()).expect("root");
    let mut tycheck = TyCheck::new(hir::lower(root));
    let mut fields = FxIndexMap::default();
    fields.insert("text".to_string(), Ty::String(None));
    let outcome = Ty::Function {
      params: Vec::new(),
      ret: Some(Box::new(Ty::Object(Some(fields)))),
    };
    tycheck.infer_with_modules(
      None,
      None,
      Some(&[("__outcome".to_string(), outcome)]),
      None,
    );
    assert!(
      !tycheck.diagnostics.has_errors(),
      "{:?}",
      tycheck.diagnostics.items()
    );
    tycheck
  }

  /// A field of what a built-in gives is only its type; a field of an object literal is
  /// followed back to the value written there.
  #[test]
  fn a_field_of_a_built_ins_value_is_an_argument_like_its_type() {
    let tycheck = check_with_outcome(
      "f g(s) = s + \"!\"\nlet r = __outcome()\nlet a = g(r.text)\nlet b = g(r.text)",
    );
    assert_eq!(body_of(&tycheck, "a"), body_of(&tycheck, "b"));
    let tycheck = check_with_outcome(
      "f g(s) = s + \"!\"\nf pick(): string = \"x\"\nlet r = { text: pick() }\nlet a = g(r.text)\nlet b = g(r.text)",
    );
    assert_ne!(body_of(&tycheck, "a"), body_of(&tycheck, "b"));
  }

  /// A known value is part of an argument's type, down to a zero's sign.
  #[test]
  fn arguments_of_other_types_are_checked_apart() {
    assert!(!shares("f g(x) = x + 1\nlet a = g(2)\nlet b = g(3)"));
    assert!(!shares("f g(x) = x\nlet a = g(2)\nlet b = g(\"2\")"));
    assert!(!shares("f g(x) = x * 1\nlet a = g(0)\nlet b = g(-0)"));
  }

  /// The body of `g(noisy())` has the call in it, so it isn't one to fold away.
  #[test]
  fn an_argument_that_does_something_is_checked_apart() {
    let source = "f noisy() { print(1); 2 }\nf g(x) = x + 1\nlet a = g(noisy())\nlet b = g(2)";
    let tycheck = check(source);
    assert_ne!(body_of(&tycheck, "a"), body_of(&tycheck, "b"));
    let pure = |name: &str| {
      let value = tycheck
        .ty_db
        .definition(name)
        .expect("a definition")
        .value();
      tycheck.is_pure(value)
    };
    assert!(!pure("a"));
    assert!(pure("b"));
  }

  /// A closure's own calls are followed into the body that made it, with its arguments.
  #[test]
  fn a_result_with_a_function_in_it_is_checked_apart() {
    assert!(!shares(
      "f add(x) = f(y) = x + y\nlet a = add(1)\nlet b = add(1)"
    ));
  }

  #[test]
  fn an_impl_defined_in_between_is_seen() {
    let source = "trait Size { f size(self): number; }\n\
      struct P { x: number }\n\
      f big(v) = v is Size\n\
      let a = big(P { x: 1 })\n\
      impl Size for P { f size(self) = self.x }\n\
      let b = big(P { x: 1 })";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::Boolean(Some(false)));
    assert_eq!(ty_of(&tycheck, "b"), Ty::Boolean(Some(true)));
  }

  /// What `g` calls `later` isn't in its closure, so it's the caller's to say.
  #[test]
  fn a_name_the_caller_gives_is_part_of_what_is_repeated() {
    let source = "f outer(n) {\n\
      f g(x) = later(x)\n\
      f later(x) = x + n\n\
      g(1)\n\
      }\n\
      let a = outer(1)\nlet b = outer(2)\nlet c = outer(1)";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::int(2));
    assert_eq!(ty_of(&tycheck, "b"), Ty::int(3));
    assert_eq!(ty_of(&tycheck, "c"), Ty::int(2));
  }

  /// `g`'s closure has `g`'s own parameter, whatever its callers name so.
  #[test]
  fn a_callers_name_like_a_parameter_is_not_part_of_what_is_repeated() {
    let g = "f g(x) {\nlet h = f() = x\nh()\n}\n";
    let source = format!("{g}let a = g(1)\nlet x = 5\nlet b = g(1)");
    assert!(shares(&source));
    let source = format!("{g}f other() {{\nlet x = 5\ng(1)\n}}\nlet a = g(1)\nlet b = other()");
    let tycheck = check(&source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::int(1));
    assert_eq!(ty_of(&tycheck, "b"), Ty::int(1));
  }

  /// So are the functions defined after `g`, and `g` itself.
  #[test]
  fn a_callers_name_like_a_later_function_is_not_part_of_what_is_repeated() {
    let g = "f g(x) = if x == 0 { later(x) } else { g(x - 1) }\nf later(x) = x + 1\n";
    let other = "f other() {\nlet later = 5\ng(1)\n}\nf another(g) = other()\n";
    let source = format!("{g}{other}let a = g(1)\nlet b = another(2)\nlet c = g(1)");
    let tycheck = check(&source);
    assert!(!tycheck.diagnostics.has_errors());
    for name in ["a", "b", "c"] {
      assert_eq!(ty_of(&tycheck, name), Ty::int(1));
    }
    assert_eq!(body_of(&tycheck, "a"), body_of(&tycheck, "c"));
  }

  /// A function that calls one defined again still calls the first.
  #[test]
  fn a_call_of_a_redefined_function_is_to_the_first() {
    let source = "f g() {\nf a() = later()\nf later() = 1\nlet x = a()\n\
      f later() = 2\nx * 10 + a()\n}\nlet r = g()";
    assert_eq!(ty_of(&check(source), "r"), Ty::int(11));
  }

  /// Two functions of the same name are different arguments.
  #[test]
  fn a_function_argument_is_told_apart_by_what_it_is() {
    let source = "f ap(h) = h(1)\n\
      f one() {\nf k(x) = x + 1\nap(k)\n}\n\
      f two() {\nf k(x) = x + 2\nap(k)\n}\n\
      let a = one()\nlet b = two()";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::int(2));
    assert_eq!(ty_of(&tycheck, "b"), Ty::int(3));
  }

  #[test]
  fn a_mistake_is_reported_for_each_call_that_makes_it() {
    let source = "f g(x) = x.y\nf h(p) = g(p)\nlet a = h(1)\nlet b = h(1)";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::Error);
    assert_eq!(ty_of(&tycheck, "b"), Ty::Error);
    let errors = tycheck.diagnostics.errors().count();
    let twice = check("f g(x) = x.y\nf h(p) = g(p)\nlet a = h(1)\nlet b = h(2)");
    assert_eq!(errors, twice.diagnostics.errors().count());
  }

  /// Bodies count towards the budget of one statement whether or not they're repeats, so
  /// which calls are worked out doesn't depend on what's been checked before.
  #[test]
  fn repeats_count_towards_the_budget() {
    let calls = |source: &str| check(source).inlined_bodies;
    let fib = "f fib(n) { if n < 2 { n } else { fib(n - 1) + fib(n - 2) } }\n";
    // fib(10) is 177 calls.
    assert_eq!(calls(&format!("{fib}fib(10)")), 177);
    assert_eq!(calls(&format!("{fib}fib(10)\nfib(10) + fib(10)")), 354);
    let tycheck = check(&format!("{fib}let a = fib(10)\nlet b = fib(30)"));
    assert_eq!(ty_of(&tycheck, "a"), Ty::int(55));
    assert_eq!(ty_of(&tycheck, "b"), Ty::number());
  }

  /// A fold that starts from one variant is checked until its type settles, and the check
  /// that settles it is the one kept: checking each loop twice would take 2^12 checks of
  /// the innermost body here.
  #[test]
  fn nested_loops_are_not_checked_twice_each() {
    let nested = |depth: usize| {
      let mut body = "Option::Some(1)".to_string();
      for i in 0..depth {
        body = format!("for x{i} in xs |Option::None| |acc{i}| {body}");
      }
      let tycheck = check(&format!("f g(xs: [number]) = {body}"));
      assert!(!tycheck.diagnostics.has_errors());
      tycheck.ty_db.next_expr()
    };
    let (six, twelve) = (nested(6), nested(12));
    assert!(twelve < six * 100, "{six} then {twelve}");
  }

  /// Each element of a loop worked out element by element is a check of its body, with
  /// the calls in it checked again: loops in loops, in a function called for a few known
  /// arrays, would be tens of thousands for one statement, each going through all of
  /// those arrays. Past [`MAX_UNROLLED_BODIES`], a loop's type is the one its body gives
  /// for any element.
  #[test]
  fn loops_over_known_elements_count_towards_their_budget() {
    let ranks = "f before(a, b) = a.x < b.x\n\
      f ranks(xs, length) = for i in 0..length {\n\
        for j in 0..length |0| |n| if before(xs[j], xs[i]) { n + 1 } else { n }\n\
      }\n";
    // `seed` isn't known, so neither is any rank.
    let bodies = |counts: &str| {
      let tycheck = check(&format!(
        "{ranks}f run(seed: number) = for count in [{counts}] {{\n\
           let xs = for i in 0..count {{ {{ x: seed + i, i }} }}\n\
           [ranks(xs, count), ranks(xs, count)]\n\
         }}"
      ));
      assert!(
        !tycheck.diagnostics.has_errors(),
        "{:?}",
        tycheck.diagnostics.items()
      );
      tycheck.inlined_bodies
    };
    let few = bodies("8");
    assert!(few < MAX_UNROLLED_BODIES, "{few}");
    let many = bodies("8, 32, 48, 64, 64");
    assert!(many < 2 * MAX_UNROLLED_BODIES, "{many}");

    // The elements' own, while it fits; then, the body's for any element.
    let tycheck = check("let a = for i in 0..64 { for j in 0..64 { i + j } }");
    let Ty::Array(ArrayTy::Elements(rows)) = ty_of(&tycheck, "a") else {
      panic!("{:?}", ty_of(&tycheck, "a"));
    };
    assert_eq!(rows.len(), 64);
    let Ty::Array(ArrayTy::Elements(first)) = &rows[0] else {
      panic!("{:?}", rows[0]);
    };
    assert_eq!(first[5], Ty::i32_value(5));
    assert_eq!(rows[63], Ty::array_of(Ty::i32()));
  }

  /// Nothing is known of either argument but the type the parameter is declared with, so
  /// which expression gave it makes no difference.
  #[test]
  fn arguments_known_only_by_the_declared_type_share_a_check() {
    let twice = |g: &str, given: &str, a: &str, b: &str| {
      let tycheck = check(&format!(
        "struct P {{ n: i32 }}\n{g}\nf run({given}) {{\nlet a = g({a})\nlet b = g({b})\n0\n}}"
      ));
      assert!(
        !tycheck.diagnostics.has_errors(),
        "{:?}",
        tycheck.diagnostics.items()
      );
      let bodies = calls_of(&tycheck, "run");
      assert_eq!(bodies.len(), 2);
      bodies[0] == bodies[1]
    };
    let g = "f g(x: i32) = x + 1";
    assert!(twice(g, "n: i32, m: i32", "n", "m"));
    assert!(twice(
      g,
      "n: i32, m: i32",
      "n * m",
      "if n > m { n } else { m }"
    ));
    assert!(twice("f g(p: P) = p.n", "p: P, q: P", "p", "q"));
    // A known value is worked with.
    assert!(!twice(g, "n: i32", "n", "2"));
    assert!(!twice("f g(p: P) = p.n", "p: P", "p", "P { n: 2 }"));
    // Nothing says what this one takes.
    assert!(!twice(
      "f g(x) = x.n",
      "p: P, q: P",
      "p",
      "if true { q } else { p }"
    ));
  }

  /// The value is still followed into a body where there's one.
  #[test]
  fn a_known_value_goes_into_a_declared_parameter() {
    let source = "f g(x: i32) = x + 1\nf h(n: i32) = g(n)\nlet a = g(2)\nlet b = h(3)";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::i32_value(3));
    assert_eq!(ty_of(&tycheck, "b"), Ty::i32_value(4));
  }

  /// A check that came to a loop too big for what the statement had left stands for the
  /// next, which has no more left, but not for one in a statement that has.
  #[test]
  fn a_loop_too_big_to_work_out_is_repeated_while_it_is() {
    // Leaves too little for another loop in its statement.
    let full = "for i in 0..64 { for j in 0..64 { i + j } }";
    let g = "f g(n) = for i in 0..n { i * 2 + 1 }";
    let size = |calls: usize| {
      let calls = vec!["g(40)"; calls].join(", ");
      let tycheck = check(&format!("{g}\nlet a = [{full}, {calls}]"));
      assert!(!tycheck.diagnostics.has_errors());
      tycheck.ty_db.next_expr()
    };
    let (two, three) = (size(2), size(3));
    // The third is the call and its argument.
    assert!(three - two < 5, "{two} then {three}");

    let tycheck = check(&format!("{g}\nlet a = [{full}, g(40)]\nlet b = g(40)"));
    let Ty::Array(ArrayTy::Elements(both)) = ty_of(&tycheck, "a") else {
      panic!("{:?}", ty_of(&tycheck, "a"));
    };
    assert_eq!(both[1], Ty::array_of(Ty::i32()));
    let b = ty_of(&tycheck, "b");
    assert!(
      matches!(&b, Ty::Array(ArrayTy::Elements(e)) if e.len() == 40),
      "{b:?}"
    );
  }

  /// A method of what the body made is the same method in each check of it. One of what
  /// was there before depends on what that is.
  #[test]
  fn a_method_of_a_bodys_own_value_does_not_keep_it_from_being_repeated() {
    let g = "f g(x) {\nlet o = { m: f(y) = y + 1 }\no.m(x)\n}\n";
    assert!(shares(&format!("{g}let a = g(1)\nlet b = g(1)")));
    let source = "f g(o) = o.m(1)\nlet p = { m: f(y) = y + 1 }\nlet q = { m: f(y) = y + 2 }\n\
      let a = g(p)\nlet b = g(q)";
    let tycheck = check(source);
    assert_eq!(ty_of(&tycheck, "a"), Ty::int(2));
    assert_eq!(ty_of(&tycheck, "b"), Ty::int(3));
  }
}
