//! What an array or a map may be given, where more is known of what's in it. A call's body is
//! checked again for its arguments, whose types can be narrower than the parameters': in `f
//! add(all: [J], j: J) = all.push(j)`, called with `[J::Null]`, `all` is known to hold only
//! that. It's a `[J]` still, so any `J` can be pushed: an array may be given what the check of
//! the definition, by what's written, said it may hold.
//!
//! So that check notes the type of each array and map a method is called on
//! ([`TyCheck::note_receiver`]), by where the call is written, which serves whatever it is: a
//! parameter, a field of one, an element, or what another method gave. A method that isn't
//! built in (the prelude's `update`) has nothing written about its `self`: its body goes by
//! what the array it's called on may hold.
//!
//! A `let`'s value keeps its own type too, whatever it's declared (`let all: [J] =
//! [J::Null]`), and so does a call's, whatever its function is declared to return. What
//! they're declared is found from the expression ([`TyCheck::may_be`]).
//!
//! An array of an enum's variants that nothing says more of may be given its others
//! (`[J::Null].push(J::Num { n: 1 })`): they're one type.
//!
//! A generic struct holds others too: a `Set<J>` has what's in it in a field, a map of `J`s,
//! which may hold what a set of its own type does. And a function that says nothing of a
//! parameter (`other`, in `s.intersect(other)`) goes by what it's given may hold
//! ([`TyCheck::note_arguments`]).

use super::*;

/// What each expression that `may_be` has been through may be.
type MayBe = FxHashMap<TypedDatabaseIdx, Option<Ty>>;

#[derive(Debug, Default)]
pub(super) struct Held {
  /// The type of the array or map each method call is on, by the call's callee, as the check
  /// of the definition the call is in found it. (And of one that's indexed, by itself, and of
  /// the one a fold starts from, by its body.)
  noted: FxHashMap<DatabaseIdx, Ty>,
  /// For the method calls in bodies checked again, by their typed callee, the type noted.
  written: FxHashMap<TypedDatabaseIdx, Ty>,
  /// What the value of each `let` that says so is declared to be, if that's an array or a map.
  declared: FxHashMap<TypedDatabaseIdx, Ty>,
  /// The functions (by their bodies) whose definitions have been checked, or are being.
  defined: FxHashSet<DatabaseIdx>,
  /// Whether what's being checked was before: a body, for a call of its function.
  pub(super) following: bool,
  /// The arrays and maps given to the function whose body is being checked (the one its
  /// method is called on, and its other arguments) that may hold more than they're known to,
  /// and the type of each by that.
  own: Vec<(TypedDatabaseIdx, Ty)>,
  /// The latter, for the function about to be called.
  pub(super) given: Given,
  /// Those of the arguments of the call being checked.
  arguments: Vec<(TypedDatabaseIdx, Ty)>,
}

/// The types, by what they may hold, of some of a call's arguments, by their positions.
pub(super) type Given = Vec<(usize, Ty)>;

/// What [`Held::start_called`] changed, to put back.
pub(super) type Around = (bool, Vec<(TypedDatabaseIdx, Ty)>);

impl Held {
  /// The function whose body is `body` is being defined: for the first time, unless a body
  /// it's in is being checked again. Returns `following` as it was, to put back.
  pub(super) fn start_definition(&mut self, body: DatabaseIdx) -> bool {
    let again = !self.defined.insert(body);
    let following = self.following;
    self.following = following && again;
    following
  }

  pub(super) fn start_called(&mut self, mut own: Vec<(TypedDatabaseIdx, Ty)>) -> Around {
    // (What a function written in a body uses of that body's is still known.)
    own.extend(self.own.iter().cloned());
    (
      std::mem::replace(&mut self.following, true),
      std::mem::replace(&mut self.own, own),
    )
  }

  pub(super) fn end_called(&mut self, (following, own): Around) {
    self.following = following;
    self.own = own;
  }
}

impl TyCheck {
  /// Notes the type of the array or map that the method `callee` (written at `callee_hir`) is
  /// called on, or, in a body checked again, finds what was noted.
  pub(super) fn note_receiver(
    &mut self,
    scope: &Scope,
    callee_hir: &DatabaseIdx,
    callee: TypedDatabaseIdx,
  ) {
    if self.held.following {
      if let Some(ty) = self.held.noted.get(callee_hir) {
        self.held.written.insert(callee, ty.clone());
      }
      return;
    }
    if let TypedExpr::ObjectFieldAccess { object, .. } = self.ty_db.expr(&callee) {
      self.note_container(scope, *callee_hir, *object);
    }
  }

  /// Notes what each of `args`, a call's arguments (written at `hirs`), may hold, or, in a
  /// body checked again, finds what was noted. The function about to be called goes by that
  /// where it says nothing itself (the `other` of `s.intersect(other)`).
  pub(super) fn note_arguments(
    &mut self,
    scope: &Scope,
    hirs: &[DatabaseIdx],
    args: &[TypedDatabaseIdx],
  ) {
    self.held.arguments.clear();
    for (at, arg) in hirs.iter().zip(args) {
      let known = self.ty_db.expr(arg).ty();
      if !is_holder(&known) {
        continue;
      }
      if !self.held.following {
        self.note_container(scope, *at, *arg);
      } else if let Some(noted) = self.held.noted.get(at) {
        if let Some(may) = self.more_than(noted, &known) {
          self.held.arguments.push((*arg, may));
        }
      }
    }
  }

  /// What's to be known, in the body of the function about to be called with `args`, of what
  /// they may hold: of the one its method is called on, those [`TyCheck::note_arguments`]
  /// found.
  pub(super) fn take_given(&mut self, args: &[TypedDatabaseIdx]) -> Given {
    let mut given = std::mem::take(&mut self.held.given);
    let noted = std::mem::take(&mut self.held.arguments);
    for (i, arg) in args.iter().enumerate() {
      let found = noted.iter().find(|(a, _)| a == arg);
      if let Some((_, may)) = found.filter(|_| given.iter().all(|(at, _)| *at != i)) {
        given.push((i, may.clone()));
      }
    }
    given
  }

  /// Adds to `given`, for a call of the generic `function` with `args`, what those its parameters say are
  /// some of a type parameter may be: what that stands for at the call. In `f go<T>(x: T, step: f(T): T)`,
  /// called with `E::Z` and an `f(E): E`, `x` is known to be `E::Z`, and may be any `E`.
  pub(super) fn give_type_params(
    &self,
    function: &TypedDatabaseIdx,
    args: &FxIndexMap<String, TypedDatabaseIdx>,
    given: &mut Given,
  ) {
    let TypedExpr::FunctionDef(FunctionDef { params, .. }) = self.ty_db.expr(function) else {
      return;
    };
    let formals: Vec<TypedDatabaseIdx> = params.values().copied().collect();
    let args: Vec<TypedDatabaseIdx> = args.values().copied().collect();
    if formals.len() < 2
      || !formals
        .iter()
        .any(|f| self.generic_param_types.contains_key(f))
    {
      return;
    }
    let stand_for = self.call_bindings(&formals, &args);
    for (i, (formal, arg)) in formals.iter().zip(&args).enumerate() {
      let Some(written) = self.generic_param_types.get(formal) else {
        continue;
      };
      if given.iter().any(|(at, _)| *at == i) {
        continue;
      }
      let known = self.ty_db.expr(arg).ty().deconst();
      if let Some(may) = self.more_than(&Self::substitute(written, &stand_for), &known) {
        given.push((i, may));
      }
    }
  }

  /// Notes what the array or map `container`, at `at` in what's being checked for the first
  /// time, may hold.
  fn note_container(&mut self, scope: &Scope, at: DatabaseIdx, container: TypedDatabaseIdx) {
    let ty = self.ty_db.expr(&container).ty();
    let ty = match ty {
      _ if has_holder(&ty) => self.may_be(scope, container).unwrap_or(ty),
      _ => ty,
    };
    match self.what_it_says(&ty) {
      Some(ty) => self.held.noted.insert(at, ty.deconst()),
      None => self.held.noted.remove(&at),
    };
  }

  /// `ty`, if it says what it holds ([`TyCheck::says_what_it_holds`]), or if it's a tuple or
  /// an object with a part that does: then with the others not known.
  fn what_it_says(&self, ty: &Ty) -> Option<Ty> {
    let part = |t: &Ty| self.what_it_says(t).unwrap_or(Ty::Generic);
    let says = match ty {
      Ty::Tuple(es) => Ty::Tuple(es.iter().map(part).collect()),
      Ty::Object(Some(fields)) => Ty::Object(Some(
        fields.iter().map(|(k, t)| (k.clone(), part(t))).collect(),
      )),
      // (An `object`: of any fields, whatever those of the one it's given are.)
      Ty::Object(None) => return Some(ty.clone()),
      Ty::Union(_) => return self.is_one_of(ty).then(|| ty.clone()),
      _ => return self.says_what_it_holds(ty).then(|| ty.clone()),
    };
    has_holder(&says).then_some(says)
  }

  /// Whether `ty` is any of several types that are all known (an enum's variants are).
  fn is_one_of(&self, ty: &Ty) -> bool {
    matches!(ty, Ty::Union(_))
      && !ty.has_unknown()
      && !names_param(ty)
      && !Self::mentions_trait_anywhere(ty)
  }

  /// Whether `ty`, which a `let` is declared to be, is all there is to say of a value that nothing
  /// else is known of. (Not a number, or a function: a call gives those as they are.)
  pub(super) fn says_it_all(&self, ty: &Ty) -> bool {
    let is_one = |m: &Ty| {
      matches!(
        m,
        Ty::Instance(..) | Ty::Array(_) | Ty::Map(..) | Ty::Tuple(_) | Ty::String(_) | Ty::Bytes(_)
      )
    };
    ty.each().iter().all(is_one)
      && !ty.has_unknown()
      && !names_param(ty)
      && !Self::mentions_trait_anywhere(ty)
      && !crate::typed_hir::holds_any_number(ty)
  }

  /// Whether `ty`, in what's being checked, is an array or a map of something it names.
  fn says_what_it_holds(&self, ty: &Ty) -> bool {
    // (A type parameter with a bound is that trait here, but one type at a call.)
    let says = |holds: &Ty| {
      !matches!(holds, Ty::Generic)
        && !names_param(holds)
        && (self.type_param_scope.is_empty() || !Self::mentions_trait_anywhere(holds))
    };
    match ty {
      Ty::Array(a) => says(&a.element()),
      Ty::Map(key, value) => says(key) && says(value),
      Ty::Instance(_, args, _) if is_holder(ty) => args.iter().all(says),
      _ => false,
    }
  }

  /// The value of a `let` declared to be a `declared` is `value`: what stands for it from now
  /// on, which is another expression where `value` is one that's already something else's.
  pub(super) fn declare_held(
    &mut self,
    value: TypedDatabaseIdx,
    declared: &Ty,
    is_new: bool,
  ) -> TypedDatabaseIdx {
    let known = self.ty_db.expr(&value).ty();
    // (One of several types, as an enum's variants are, may be another in what's made of it:
    // `[x]` is of what `x` is declared.)
    let may_be_another = known != *declared && self.is_one_of(declared);
    if !may_be_another && (!is_holder(&known) || !self.says_what_it_holds(declared)) {
      return value;
    }
    let value = match self.ty_db.expr(&value) {
      _ if is_new => value,
      // Another variable (a loop's element): a reference to it of the `let`'s own.
      reference @ TypedExpr::VariableRef { .. } => {
        let reference = reference.clone();
        let refers = match self.refers.get(&value) {
          Some(refers) => refers.clone(),
          None => return value,
        };
        let own = self.ty_db.alloc(reference);
        self.refers.insert(own, refers);
        own
      }
      // A parameter, in its function's definition.
      TypedExpr::FunctionParameter { name, ty } if !self.held.following => {
        let reference = TypedExpr::VariableRef {
          var: name.clone(),
          ty: ty.clone(),
        };
        let own = self.ty_db.alloc(reference);
        self.refers.insert(own, Refers::To(value));
        own
      }
      // An argument, in a body checked again: what's noted of the definition says it.
      _ => return value,
    };
    self.held.declared.insert(value, declared.deconst());
    value
  }

  /// `state`, what a loop's body knows its state as, may hold what `init` may, which it
  /// starts as.
  pub(super) fn state_held(
    &mut self,
    scope: &Scope,
    state: TypedDatabaseIdx,
    init: TypedDatabaseIdx,
  ) {
    let may = match self.ty_db.expr(&init).ty() {
      known if is_holder(&known) => self.own_held(scope, init),
      _ => self.parts_held(scope, init),
    };
    if let Some(may) = may {
      self.held_as(state, &may);
    }
  }

  /// What `value`, which isn't an array or a map itself, may be by what it's declared (or a
  /// part of it is, in a tuple or an object), when that's more than what's known.
  fn parts_held(&self, scope: &Scope, value: TypedDatabaseIdx) -> Option<Ty> {
    self.more_than(&self.may_be(scope, value)?, &self.ty_db.expr(&value).ty())
  }

  /// `value` may be a `may`, or if that's an array or a map, hold what one does.
  pub(super) fn held_as(&mut self, value: TypedDatabaseIdx, may: &Ty) {
    self.held.declared.insert(value, may.clone());
  }

  /// The type of `init`, that a loop with the body `body` starts from, by what it may be or
  /// hold: when that's known to be more than what it is or does, which the steps may give.
  pub(super) fn start_held(
    &mut self,
    scope: &Scope,
    body: &DatabaseIdx,
    init: TypedDatabaseIdx,
  ) -> Option<Ty> {
    let known = self.ty_db.expr(&init).ty();
    // One of nothing yet holds what the steps add to it.
    let is_open = known.is_empty_array() || known.has_open_map();
    if !self.held.following {
      self.note_container(scope, *body, init);
    } else if let Some(noted) = self.held.noted.get(body) {
      let may = self.more_than(noted, &known);
      return may
        .or_else(|| self.of_whole_enums(&known))
        .filter(|_| !is_open);
    }
    if is_open {
      return None;
    }
    if is_holder(&known) {
      let may = self.own_held(scope, init);
      may.or_else(|| self.of_whole_enums(&known))
    } else {
      self.parts_held(scope, init)
    }
  }

  /// What the array or map `object`, which the method `callee` is called on, may hold, when
  /// that's known to be more than what it's known to: its type by that.
  pub(super) fn held_by(
    &self,
    scope: &Scope,
    callee: &TypedDatabaseIdx,
    object: TypedDatabaseIdx,
  ) -> Option<Ty> {
    match self.held.written.get(callee) {
      Some(may) => self.more_than(may, &self.ty_db.expr(&object).ty()),
      None => self.own_held(scope, object),
    }
  }

  /// [`TyCheck::held_by`], for the array or map `indexed` (written at `at`).
  pub(super) fn indexed_held(
    &mut self,
    scope: &Scope,
    at: &DatabaseIdx,
    indexed: TypedDatabaseIdx,
  ) -> Option<Ty> {
    if !self.held.following {
      self.note_container(scope, *at, indexed);
    } else if let Some(noted) = self.held.noted.get(at) {
      return self.more_than(noted, &self.ty_db.expr(&indexed).ty());
    }
    self.own_held(scope, indexed)
  }

  /// What `object` may hold where nothing is noted of it: the array or map a method's called
  /// on, in its body, or one that's declared to.
  pub(super) fn own_held(&self, scope: &Scope, object: TypedDatabaseIdx) -> Option<Ty> {
    let mut own = self.held.own.iter();
    match own.find(|(own, _)| self.is_made_from(object, *own)) {
      Some((_, holds)) => self.more_than(holds, &self.ty_db.expr(&object).ty()),
      None => self.may_hold(scope, object),
    }
  }

  /// What the array or map `at` may hold, by what it's declared: its type by that, when it's
  /// more than what it's known to hold.
  pub(super) fn may_hold(&self, scope: &Scope, at: TypedDatabaseIdx) -> Option<Ty> {
    let known = self.ty_db.expr(&at).ty_ref();
    if !is_holder(known.as_ref()) {
      return None;
    }
    self.more_than(&self.may_be(scope, at)?, known.as_ref())
  }

  /// The type that `at` is declared to be, if it's a variable, a call, or a part of one, that
  /// is. Its own can be narrower.
  pub(super) fn may_be(&self, scope: &Scope, at: TypedDatabaseIdx) -> Option<Ty> {
    self.may_be_in(scope, at, &mut MayBe::default())
  }

  /// `may_be`, with what's been worked out on the way there: a step of a loop that's worked
  /// out one by one reads the last step's state many times, each of which reads the one's
  /// before it.
  fn may_be_in(&self, scope: &Scope, at: TypedDatabaseIdx, seen: &mut MayBe) -> Option<Ty> {
    if let Some(may) = seen.get(&at) {
      return may.clone();
    }
    let may = self.worked_out_may_be(scope, at, seen);
    seen.insert(at, may.clone());
    may
  }

  fn worked_out_may_be(&self, scope: &Scope, at: TypedDatabaseIdx, seen: &mut MayBe) -> Option<Ty> {
    let own = self.held.own.iter().find(|(own, _)| *own == at);
    if let Some(may) = own.map(|(_, may)| may).or(self.held.declared.get(&at)) {
      return Some(may.clone());
    }
    match self.ty_db.expr(&at) {
      // A field of a generic struct (what a `Set` keeps its elements in).
      TypedExpr::ObjectFieldAccess { object, field, .. } => {
        let of = self.may_be_in(scope, *object, seen)?;
        match &of {
          Ty::Instance(name, args, _) if is_holder(&of) => {
            self.instance_field(name, args, field, None)
          }
          Ty::Tuple(es) => es.get(field.parse::<usize>().ok()?).cloned(),
          Ty::Object(Some(fields)) => fields.get(field).cloned(),
          _ => None,
        }
      }
      TypedExpr::VariableRef { .. } => {
        let def = self.referent(scope, at).filter(|def| *def != at)?;
        self.may_be_in(scope, def, seen)
      }
      // What's written with values in it: of what each may be.
      TypedExpr::Array {
        vals: Some(vals), ..
      } => Some(Ty::array_of(self.either_may_be(scope, vals, seen)?)),
      TypedExpr::Tuple { vals, .. } => {
        Some(Ty::Tuple(self.each_may_be(scope, vals.iter(), seen)?))
      }
      TypedExpr::Object { fields, .. } => {
        let tys = self.each_may_be(scope, fields.values(), seen)?;
        Some(Ty::Object(Some(fields.keys().cloned().zip(tys).collect())))
      }
      TypedExpr::FunctionCall { def, args, .. } => match self.ty_db.expr(def) {
        // A built-in method: what it gives of one that holds all that.
        TypedExpr::ObjectFieldAccess { object, field, .. } => {
          let may = self.may_be_in(scope, *object, seen)?;
          let method = self.lookup_primitive_descriptor(&may, field)?;
          match (method.signature)(&may) {
            Some(Ty::Function { ret, .. }) => ret.map(|ret| *ret),
            _ => None,
          }
        }
        // The prelude's own that give some of the same elements, or all in another order.
        TypedExpr::FunctionDef(FunctionDef {
          name: Some(name),
          body_hir,
          ..
        }) if self.hir_db.is_from_prelude(*body_hir) => {
          let same = matches!(
            name.as_str(),
            "slice"
              | "reverse"
              | "sort"
              | "sort_by"
              | "update"
              | "swap"
              | "distinct"
              | "filter"
              | "take_while"
              | "skip_while"
              // (A set's.)
              | "add"
              | "remove"
              | "union"
              | "intersect"
              | "difference"
          );
          let of = args.first().filter(|_| same)?;
          self.may_be_in(scope, *of, seen)
        }
        TypedExpr::VariableRef { .. } => self.returns(self.referent(scope, *def)?),
        _ => self.returns(*def),
      },
      TypedExpr::Await { expr, .. } => match self.may_be_in(scope, *expr, seen)? {
        Ty::Task(ty) => Some(*ty),
        ty => Some(ty),
      },
      TypedExpr::Index { array, .. }
      | TypedExpr::ArrayElement { array, .. }
      | TypedExpr::ArrayElementFromEnd { array, .. } => {
        match self.may_be_in(scope, *array, seen)? {
          Ty::Array(a) => Some(a.element()),
          Ty::Map(_, value) => Some(*value),
          _ => None,
        }
      }
      TypedExpr::ArrayRest { array, .. } => self.may_be_in(scope, *array, seen),
      TypedExpr::Cast { ty, .. } => Some(ty.clone()),
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(last)) => self.may_be_in(scope, *last, seen),
        _ => None,
      },
      TypedExpr::Unsafe { body, .. } | TypedExpr::Closing { body, .. } => {
        self.may_be_in(scope, *body, seen)
      }
      // Either's: what one is declared, and the other known, to hold.
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => self.either_may_be(scope, &[*then_branch, *else_branch], seen),
      TypedExpr::Match { cases, .. } => {
        let bodies: Vec<_> = cases.iter().map(|c| c.body).collect();
        self.either_may_be(scope, &bodies, seen)
      }
      // The type a loop's state starts as is the one it has.
      TypedExpr::For {
        fold_acc: Some(_),
        acc_init: Some(init),
        ..
      }
      | TypedExpr::While {
        init: Some(init), ..
      } => self.may_be_in(scope, *init, seen),
      _ => None,
    }
  }

  /// What each of `values` may be, or is known to be where nothing says more. `None` if
  /// that's all of them.
  fn each_may_be<'v>(
    &self,
    scope: &Scope,
    values: impl Iterator<Item = &'v TypedDatabaseIdx> + Clone,
    seen: &mut MayBe,
  ) -> Option<Vec<Ty>> {
    let declared: Vec<Option<Ty>> = values
      .clone()
      .map(|v| self.may_be_in(scope, *v, seen))
      .collect();
    if declared.iter().all(Option::is_none) {
      return None;
    }
    let each = declared.into_iter().zip(values);
    Some(
      each
        .map(|(declared, v)| declared.unwrap_or_else(|| self.ty_db.expr(v).ty().deconst()))
        .collect(),
    )
  }

  fn either_may_be(
    &self,
    scope: &Scope,
    values: &[TypedDatabaseIdx],
    seen: &mut MayBe,
  ) -> Option<Ty> {
    Some(Ty::union(self.each_may_be(scope, values.iter(), seen)?))
  }

  /// What the function `def` is declared to return.
  fn returns(&self, def: TypedDatabaseIdx) -> Option<Ty> {
    let declared = self.declared_ret_types.get(&def)?;
    // (As for a type parameter's bound in `says_what_it_holds`.)
    let is_bound = self.generic_ret_types.contains_key(&def)
      && (names_param(declared) || Self::mentions_trait_anywhere(declared));
    (!is_bound).then(|| declared.clone())
  }

  /// What `function`, which the block `depth` deep defines further down, is declared to
  /// return, once it's been checked ahead.
  pub(super) fn returns_ahead(&self, function: &Later, depth: usize) -> Option<Ty> {
    let (Stmt::FunctionDef { value, .. } | Stmt::VariableDef { value, .. }) =
      &function.pending.as_ref()?.stmt
    else {
      return None;
    };
    self.returns(*self.ahead_defs.get(&(*value, depth))?)
  }

  /// `may`, the type of an array or a map by what it may hold, if that's more than what it's
  /// `known` to.
  pub(super) fn more_than(&self, may: &Ty, known: &Ty) -> Option<Ty> {
    // Each part of a tuple or an object that may hold more, and the others as they are.
    let part = |may: &Ty, known: &Ty| self.more_than(may, known).ok_or_else(|| known.clone());
    let wider = match (may, known) {
      (Ty::Tuple(may), Ty::Tuple(known)) if may.len() == known.len() => {
        let parts: Vec<_> = may.iter().zip(known).map(|(m, k)| part(m, k)).collect();
        return parts
          .iter()
          .any(Result::is_ok)
          .then(|| Ty::Tuple(parts.into_iter().map(|p| p.unwrap_or_else(|k| k)).collect()));
      }
      (Ty::Object(None), Ty::Object(Some(_))) => return Some(may.clone()),
      (Ty::Union(_), _) => {
        let (all, known) = (may.members(), known.members());
        let is_more = known.len() < all.len()
          && known.iter().all(|k| all.iter().any(|m| m.type_eq(k)))
          && self.is_one_of(may);
        return is_more.then(|| may.clone());
      }
      (Ty::Object(Some(may)), Ty::Object(Some(known))) => {
        let parts: Vec<_> = known
          .iter()
          .map(|(name, k)| {
            let may = may.get(name).unwrap_or(&Ty::Generic);
            (name.clone(), part(may, k))
          })
          .collect();
        return parts.iter().any(|(_, p)| p.is_ok()).then(|| {
          Ty::Object(Some(
            parts
              .into_iter()
              .map(|(name, p)| (name, p.unwrap_or_else(|k| k)))
              .collect(),
          ))
        });
      }
      (Ty::Array(may), Ty::Array(known)) => {
        Ty::array_of(self.filled(may.element(), &known.element())?)
      }
      (Ty::Map(key, value), Ty::Map(known_key, known_value)) => Ty::Map(
        Box::new(self.filled((**key).clone(), known_key)?),
        Box::new(self.filled((**value).clone(), known_value)?),
      ),
      (Ty::Instance(name, args, _), Ty::Instance(known_name, known_args, _))
        if name == known_name && args.len() == known_args.len() && is_holder(may) =>
      {
        let args = args.iter().zip(known_args);
        let args: Option<Vec<Ty>> = args.map(|(m, k)| self.filled(m.clone(), k)).collect();
        Ty::Instance(*name, args?, None)
      }
      _ => return None,
    };
    let same = match (&wider, known) {
      (Ty::Array(wider), Ty::Array(known)) => wider.element() == known.element(),
      (Ty::Instance(_, wider, _), Ty::Instance(_, known, _)) => wider == known,
      _ => wider == *known,
    };
    (!same).then_some(wider)
  }

  /// `may`, what an array or a map may hold, with what it doesn't say from what's `known` to
  /// be there. `None` if that doesn't.
  fn filled(&self, may: Ty, known: &Ty) -> Option<Ty> {
    // What a type parameter stands for (`[Option<T>]`) isn't written, but what's there may say.
    if !may.has_unknown() {
      Some(may)
    } else if Self::variants_of(&may, known) {
      Some(self.enum_like(&may, known))
    } else {
      None
    }
  }

  /// Whether `array` is `own`, or what methods that change an array gave for it.
  fn is_made_from(&self, array: TypedDatabaseIdx, own: TypedDatabaseIdx) -> bool {
    let mut at = array;
    while at != own {
      let TypedExpr::FunctionCall { def, .. } = self.ty_db.expr(&at) else {
        return false;
      };
      at = match self.ty_db.expr(def) {
        TypedExpr::ObjectFieldAccess { object, field, .. }
          if matches!(field.as_str(), "push" | "set" | "__emptied") =>
        {
          *object
        }
        _ => return false,
      };
    }
    true
  }

  /// The type of the array or map `known`, which nothing says more of, where the variants in it
  /// may be any of their enums': `[Shape::Dot]` may be given a `Shape::Circle`. `None` when
  /// there are none.
  pub(super) fn of_whole_enums(&self, known: &Ty) -> Option<Ty> {
    let whole = match known {
      Ty::Array(array) => Ty::array_of(self.whole_enums(&array.element())),
      Ty::Map(key, value) => Ty::map_of(&self.whole_enums(key), &self.whole_enums(value)),
      _ => return None,
    };
    (whole != known.deconst()).then_some(whole)
  }

  pub(super) fn whole_enums(&self, ty: &Ty) -> Ty {
    let whole = |ty: &Ty| self.whole_enums(ty);
    match ty {
      Ty::Union(members) => Ty::union(members.iter().map(whole)),
      Ty::Tuple(elements) => Ty::Tuple(elements.iter().map(whole).collect()),
      Ty::Object(Some(fields)) => {
        let fields = fields.iter().map(|(name, ty)| (name.clone(), whole(ty)));
        Ty::Object(Some(fields.collect()))
      }
      ty => self.fold_start(&ty.deconst()),
    }
  }

  /// The parameters of the built-in `method`, called on `object` with `args`: `params`, by
  /// what the array or map is known to hold, unless an argument is something else it may hold
  /// (by what's declared, or another variant of an enum).
  /// Then also the type of the one that holds the arguments too.
  #[allow(clippy::too_many_arguments)]
  pub(super) fn params_held(
    &self,
    scope: &Scope,
    callee: &TypedDatabaseIdx,
    object: TypedDatabaseIdx,
    method: &str,
    params: Vec<Ty>,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> (Vec<Ty>, Option<Ty>) {
    let tys: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let misfits = |params: &[Ty]| -> Vec<usize> {
      (0..tys.len())
        .filter(|i| !self.conforms(&tys[*i], &params[*i], module_map))
        .collect()
    };
    let others = misfits(&params);
    if others.is_empty() {
      return (params, None);
    }
    let known = self.ty_db.expr(&object).ty();
    let held = self.held_by(scope, callee, object);
    let Some(may) = held.or_else(|| self.of_whole_enums(&known)) else {
      return (params, None);
    };
    let wider = self
      .lookup_primitive_descriptor(&known, method)
      .and_then(|d| (d.signature)(&may));
    let Some(Ty::Function { params: wider, .. }) = wider else {
      return (params, None);
    };
    let given = |i: usize| match others.contains(&i) {
      true => tys[i].deconst(),
      false => Ty::Never,
    };
    let holding = match &known {
      // Each element is known still, and so is the one after them.
      Ty::Array(ArrayTy::Elements(_)) if method == "push" => known,
      Ty::Array(known) => Ty::array_of(
        others
          .iter()
          .fold(known.element(), |holds, i| holds_either(&holds, &given(*i))),
      ),
      // (A map's methods take a key, and then a value.)
      Ty::Map(key, value) => Ty::map_of(
        &holds_either(key, &given(0)),
        &holds_either(value, &given(1)),
      ),
      _ => return (params, None),
    };
    (wider, Some(holding))
  }
}

/// A type for both a `known` and a `given`, put with it: for two of the same struct (sets of
/// different things), one that holds what either does, rather than one or the other.
fn holds_either(known: &Ty, given: &Ty) -> Ty {
  match (known, given) {
    (Ty::Instance(name, a, _), Ty::Instance(other, b, _))
      if name == other && a.len() == b.len() && is_holder(known) =>
    {
      let args = a.iter().zip(b).map(|(a, b)| holds_either(a, b)).collect();
      Ty::Instance(*name, args, None)
    }
    _ => known.union_of(given),
  }
}

/// Which of `a` and `b`, two of the same generic struct, holds all that the other does and
/// something else: `Set<number | string>`, of that and a `Set<number>`.
pub(super) fn the_wider(a: &Ty, b: &Ty) -> Option<Ty> {
  let (Ty::Instance(name, x, _), Ty::Instance(other, y, _)) = (a, b) else {
    return None;
  };
  if name != other || x == y || x.len() != y.len() || !is_holder(a) {
    return None;
  }
  let all_in = |x: &[Ty], y: &[Ty]| {
    let mut each = x.iter().zip(y);
    each.all(|(x, y)| x.each().iter().all(|t| y.each().contains(t)))
  };
  if all_in(x, y) {
    Some(b.deconst())
  } else if all_in(y, x) {
    Some(a.deconst())
  } else {
    None
  }
}

/// Whether `ty` is of what holds others, whose own type can say less than it may hold: an
/// array, a map, or a generic struct (a `Set`). Not a variant of an enum.
fn is_holder(ty: &Ty) -> bool {
  match ty {
    Ty::Array(_) | Ty::Map(..) => true,
    Ty::Instance(name, args, _) => !args.is_empty() && !name.contains("::"),
    _ => false,
  }
}

/// Whether `ty` is a holder ([`is_holder`]), an `object` or one of several types, or a tuple
/// or an object with one of those in it: what a value can be known to be less than.
fn has_holder(ty: &Ty) -> bool {
  match ty {
    Ty::Tuple(es) => es.iter().any(has_holder),
    Ty::Object(Some(fields)) => fields.values().any(has_holder),
    Ty::Object(None) | Ty::Union(_) => true,
    _ => is_holder(ty),
  }
}

/// Whether `ty` names a type parameter: in a tuple, where it isn't made what it stands for.
pub(super) fn names_param(ty: &Ty) -> bool {
  match ty {
    Ty::Param(_) => true,
    Ty::Tuple(tys) | Ty::Instance(_, tys, _) => tys.iter().any(names_param),
    Ty::Union(tys) => tys.iter().any(names_param),
    Ty::Array(a) => names_param(&a.element()),
    Ty::Object(Some(fields)) => fields.values().any(names_param),
    Ty::Map(k, v) => names_param(k) || names_param(v),
    Ty::Task(t) | Ty::Channel(t) => names_param(t),
    Ty::Function { params, ret } => {
      params.iter().any(names_param) || ret.as_deref().is_some_and(names_param)
    }
    _ => false,
  }
}
