//! What an array may be given, where more is known of what's in it. A call's body is checked
//! again for its arguments, whose types can be narrower than the parameters': in `f add(all:
//! [J], j: J) = all.push(j)`, called with `[J::Null]`, `all` is known to hold only that. It's
//! a `[J]` still, so any `J` can be pushed: an array may be given what the check of the
//! definition, by what's written, said it may hold.
//!
//! So that check notes the type of each array a method is called on ([`TyCheck::note_receiver`]),
//! by where the call is written, which serves whatever the array is: a parameter, a field of
//! one, an element, or what another method gave. A method that isn't built in (the prelude's
//! `update`) has nothing written about its `self`: its body goes by what the array it's
//! called on may hold.

use super::*;

#[derive(Debug, Default)]
pub(super) struct Held {
  /// The type of the array each method call is on, by the call's callee, as the check of the
  /// definition the call is in found it.
  noted: FxHashMap<DatabaseIdx, Ty>,
  /// For the method calls in bodies checked again, by their typed callee, the type noted.
  written: FxHashMap<TypedDatabaseIdx, Ty>,
  /// The functions (by their bodies) whose definitions have been checked, or are being.
  defined: FxHashSet<DatabaseIdx>,
  /// Whether what's being checked was before: a body, for a call of its function.
  pub(super) following: bool,
  /// The array the method whose body is being checked is called on, and what it may hold.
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
  /// Notes the type of the array that the method `callee` (written at `callee_hir`) is called
  /// on, or, in a body checked again, finds what was noted.
  pub(super) fn note_receiver(&mut self, callee_hir: &DatabaseIdx, callee: TypedDatabaseIdx) {
    if self.held.following {
      if let Some(ty) = self.held.noted.get(callee_hir) {
        self.held.written.insert(callee, ty.clone());
      }
      return;
    }
    let TypedExpr::ObjectFieldAccess { object, .. } = self.ty_db.expr(&callee) else {
      return;
    };
    let ty = self.ty_db.expr(object).ty();
    self.note_array(*callee_hir, &ty);
  }

  /// Notes that the array at `at`, in a definition being checked, is a `ty`.
  fn note_array(&mut self, at: DatabaseIdx, ty: &Ty) {
    let says = match ty {
      Ty::Array(a) => {
        let holds = a.element();
        // (A type parameter with a bound is that trait here, but one type at a call.)
        !matches!(holds, Ty::Generic)
          && !names_param(&holds)
          && (self.type_param_scope.is_empty() || !Self::mentions_trait_anywhere(&holds))
      }
      _ => false,
    };
    if says {
      self.held.noted.insert(at, ty.deconst());
    } else {
      self.held.noted.remove(&at);
    }
  }

  /// The type of the array that a fold with the body `body` starts from, of type `start`,
  /// by what it may hold: when that's known to be more than what it does, which the steps
  /// may add to it.
  pub(super) fn start_held(&mut self, body: &DatabaseIdx, start: &Ty) -> Option<Ty> {
    if !self.held.following {
      self.note_array(*body, start);
      return None;
    }
    match (start, self.held.noted.get(body)) {
      (Ty::Array(known), Some(Ty::Array(may))) => {
        let may = self.more_than(may.element(), &known.element())?;
        Some(Ty::array_of(may))
      }
      _ => None,
    }
  }

  /// What the array `object`, which the method `callee` is called on, may hold, when that's
  /// known to be more than what it's known to.
  pub(super) fn held_by(&self, callee: &TypedDatabaseIdx, object: TypedDatabaseIdx) -> Option<Ty> {
    let Ty::Array(known) = self.ty_db.expr(&object).ty() else {
      return None;
    };
    let may = match self.held.written.get(callee) {
      Some(Ty::Array(a)) => a.element(),
      _ => match &self.held.own {
        Some((own, holds)) if self.is_made_from(object, *own) => holds.clone(),
        _ => return None,
      },
    };
    self.more_than(may, &known.element())
  }

  /// `may`, what an array may hold, if that's more than what it's `known` to.
  fn more_than(&self, may: Ty, known: &Ty) -> Option<Ty> {
    // What a type parameter stands for (`[Option<T>]`) isn't written, but what's there may say.
    let may = if !may.has_unknown() {
      may
    } else if Self::variants_of(&may, known) {
      self.enum_like(&may, known)
    } else {
      return None;
    };
    (may != *known).then_some(may)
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
  /// what the array is known to hold, unless an argument is something else it may hold. Then
  /// also the type of the array that holds the arguments too.
  pub(super) fn params_held(
    &self,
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
    let Some(may) = self.held_by(callee, object) else {
      return (params, None);
    };
    let array = self.ty_db.expr(&object).ty();
    let wider = self
      .lookup_primitive_descriptor(&array, method)
      .and_then(|d| (d.signature)(&Ty::array_of(may)));
    let (Some(Ty::Function { params: wider, .. }), Ty::Array(known)) = (wider, &array) else {
      return (params, None);
    };
    let holding = match known {
      // Each element is known still, and so is the one after them.
      ArrayTy::Elements(_) if method == "push" => array,
      _ => Ty::array_of(others.iter().fold(known.element(), |holds, i| {
        holds.union_of(&tys[*i].deconst())
      })),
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
