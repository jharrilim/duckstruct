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

use super::*;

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
  /// The array or map the method whose body is being checked is called on, and its type by
  /// what it may hold.
  own: Option<(TypedDatabaseIdx, Ty)>,
  /// The latter, for the method about to be called.
  pub(super) receiver: Option<Ty>,
}

/// What [`Held::start_called`] changed, to put back.
pub(super) type Around = (bool, Option<(TypedDatabaseIdx, Ty)>);

impl Held {
  /// The function whose body is `body` is being defined: for the first time, unless a body
  /// it's in is being checked again. Returns `following` as it was, to put back.
  pub(super) fn start_definition(&mut self, body: DatabaseIdx) -> bool {
    let again = !self.defined.insert(body);
    let following = self.following;
    self.following = following && again;
    following
  }

  pub(super) fn start_called(&mut self, own: Option<(TypedDatabaseIdx, Ty)>) -> Around {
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

  /// Notes what the array or map `container`, at `at` in what's being checked for the first
  /// time, may hold.
  fn note_container(&mut self, scope: &Scope, at: DatabaseIdx, container: TypedDatabaseIdx) {
    let ty = self.ty_db.expr(&container).ty();
    let ty = match ty {
      Ty::Array(_) | Ty::Map(..) => self.may_be(scope, container).unwrap_or(ty),
      _ => ty,
    };
    if self.says_what_it_holds(&ty) {
      self.held.noted.insert(at, ty.deconst());
    } else {
      self.held.noted.remove(&at);
    }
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
    if !matches!(known, Ty::Array(_) | Ty::Map(..)) || !self.says_what_it_holds(declared) {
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
    if let Some(may) = self.may_hold(scope, init) {
      self.held_as(state, &may);
    }
  }

  /// `value` may be a `may`, or if that's an array or a map, hold what one does.
  pub(super) fn held_as(&mut self, value: TypedDatabaseIdx, may: &Ty) {
    self.held.declared.insert(value, may.clone());
  }

  /// The type of the array or map `init`, that a fold with the body `body` starts from, by
  /// what it may hold: when that's known to be more than what it does, which the steps may
  /// add to it.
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
      return self.more_than(noted, &known).filter(|_| !is_open);
    }
    if is_open {
      return None;
    }
    self.may_hold(scope, init)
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
  fn own_held(&self, scope: &Scope, object: TypedDatabaseIdx) -> Option<Ty> {
    match &self.held.own {
      Some((own, holds)) if self.is_made_from(object, *own) => {
        self.more_than(holds, &self.ty_db.expr(&object).ty())
      }
      _ => self.may_hold(scope, object),
    }
  }

  /// What the array or map `at` may hold, by what it's declared: its type by that, when it's
  /// more than what it's known to hold.
  pub(super) fn may_hold(&self, scope: &Scope, at: TypedDatabaseIdx) -> Option<Ty> {
    let known = self.ty_db.expr(&at).ty_ref();
    if !matches!(known.as_ref(), Ty::Array(_) | Ty::Map(..)) {
      return None;
    }
    self.more_than(&self.may_be(scope, at)?, known.as_ref())
  }

  /// The type that `at` is declared to be, if it's a variable, a call, or a part of one, that
  /// is. Its own can be narrower.
  fn may_be(&self, scope: &Scope, at: TypedDatabaseIdx) -> Option<Ty> {
    if let Some(declared) = self.held.declared.get(&at) {
      return Some(declared.clone());
    }
    match self.ty_db.expr(&at) {
      TypedExpr::VariableRef { .. } => {
        let def = self.referent(scope, at).filter(|def| *def != at)?;
        self.may_be(scope, def)
      }
      TypedExpr::FunctionCall { def, args, .. } => match self.ty_db.expr(def) {
        // A built-in method: what it gives of one that holds all that.
        TypedExpr::ObjectFieldAccess { object, field, .. } => {
          let may = self.may_be(scope, *object)?;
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
          );
          let of = args.first().filter(|_| same)?;
          self.may_be(scope, *of)
        }
        TypedExpr::VariableRef { .. } => self.returns(self.referent(scope, *def)?),
        _ => self.returns(*def),
      },
      TypedExpr::Await { expr, .. } => match self.may_be(scope, *expr)? {
        Ty::Task(ty) => Some(*ty),
        ty => Some(ty),
      },
      TypedExpr::Index { array, .. }
      | TypedExpr::ArrayElement { array, .. }
      | TypedExpr::ArrayElementFromEnd { array, .. } => match self.may_be(scope, *array)? {
        Ty::Array(a) => Some(a.element()),
        Ty::Map(_, value) => Some(*value),
        _ => None,
      },
      TypedExpr::ArrayRest { array, .. } => self.may_be(scope, *array),
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(last)) => self.may_be(scope, *last),
        _ => None,
      },
      TypedExpr::Unsafe { body, .. } | TypedExpr::Closing { body, .. } => self.may_be(scope, *body),
      // Either's: what one is declared, and the other known, to hold.
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => self.either_may_be(scope, &[*then_branch, *else_branch]),
      TypedExpr::Match { cases, .. } => {
        let bodies: Vec<_> = cases.iter().map(|c| c.body).collect();
        self.either_may_be(scope, &bodies)
      }
      // The type a loop's state starts as is the one it has.
      TypedExpr::For {
        fold_acc: Some(_),
        acc_init: Some(init),
        ..
      }
      | TypedExpr::While {
        init: Some(init), ..
      } => self.may_be(scope, *init),
      _ => None,
    }
  }

  fn either_may_be(&self, scope: &Scope, values: &[TypedDatabaseIdx]) -> Option<Ty> {
    let declared: Vec<Option<Ty>> = values.iter().map(|v| self.may_be(scope, *v)).collect();
    if declared.iter().all(Option::is_none) {
      return None;
    }
    let each = declared.into_iter().zip(values);
    Some(Ty::union(each.map(|(declared, value)| {
      declared.unwrap_or_else(|| self.ty_db.expr(value).ty().deconst())
    })))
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
  fn more_than(&self, may: &Ty, known: &Ty) -> Option<Ty> {
    let wider = match (may, known) {
      (Ty::Array(may), Ty::Array(known)) => {
        Ty::array_of(self.filled(may.element(), &known.element())?)
      }
      (Ty::Map(key, value), Ty::Map(known_key, known_value)) => Ty::Map(
        Box::new(self.filled((**key).clone(), known_key)?),
        Box::new(self.filled((**value).clone(), known_value)?),
      ),
      _ => return None,
    };
    let same = match (&wider, known) {
      (Ty::Array(wider), Ty::Array(known)) => wider.element() == known.element(),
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

  /// The parameters of the built-in `method`, called on `object` with `args`: `params`, by
  /// what the array or map is known to hold, unless an argument is something else it may hold.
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
    let Some(may) = self.held_by(scope, callee, object) else {
      return (params, None);
    };
    let known = self.ty_db.expr(&object).ty();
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
          .fold(known.element(), |holds, i| holds.union_of(&given(*i))),
      ),
      // (A map's methods take a key, and then a value.)
      Ty::Map(key, value) => Ty::map_of(&key.union_of(&given(0)), &value.union_of(&given(1))),
      _ => return (params, None),
    };
    (wider, Some(holding))
  }
}

/// Whether `ty` names a type parameter: in a tuple, where it isn't made what it stands for.
fn names_param(ty: &Ty) -> bool {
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
