//! Number types: operators on two numbers, `as`, and a flexible number (a literal without
//! a suffix) becoming the type of what it meets. See `docs/design/numeric-types.md`.

use super::*;
use crate::typed_hir::{Arith, BinaryOp, Num, NumError, NumTy};

/// Whether a value of type `t` may hold a number that isn't an `f64` (or any number):
/// what a function's body, checked without its arguments' types, wouldn't work on right.
pub(super) fn holds_exact_number(t: &Ty) -> bool {
  match t {
    Ty::Number(n, v) => !matches!(crate::typed_hir::settle(*n, *v), NumTy::F64 | NumTy::Any),
    Ty::Array(ArrayTy::Elements(elts)) => elts.iter().any(holds_exact_number),
    Ty::Tuple(parts) => parts.iter().any(holds_exact_number),
    Ty::Array(ArrayTy::Of(t)) | Ty::Task(t) => holds_exact_number(t),
    Ty::Object(Some(fields)) => fields.values().any(holds_exact_number),
    Ty::Instance(_, args, fields) => {
      args.iter().any(holds_exact_number)
        || fields
          .as_ref()
          .is_some_and(|f| f.values().any(holds_exact_number))
    }
    Ty::Union(members) => members.iter().any(holds_exact_number),
    Ty::Map(k, v) => holds_exact_number(k) || holds_exact_number(v),
    // (Nor would a body checked for any type know a browser object's names for what it has.)
    Ty::Host(_) => true,
    _ => false,
  }
}

/// In a path, the elements of an array.
const ARRAY: &str = "[]";

/// The numbers at one place in an array's elements.
#[derive(Default)]
struct NumbersAt {
  /// The values of the whole literals.
  whole: Vec<Num>,
  /// Whether there's a decimal literal.
  decimal: bool,
  /// The types of those that have one already.
  typed: Vec<NumTy>,
  /// Whether something there isn't known yet.
  unknown: bool,
}

/// The numbers in an array's elements by their place in them: `""` for an element itself,
/// `"/0"` for the first part of a tuple, `"/a/[]"` for the elements of a field `a`.
type Places = FxIndexMap<String, NumbersAt>;
type Targets = FxHashMap<String, Target>;

/// What the flexible numbers at a place become.
enum Target {
  /// Whole literals that settle on this together.
  Together(NumTy),
  /// Decimals, as one of them is.
  Decimal,
  /// The first of these types that a literal can be.
  Typed(Vec<NumTy>),
}

impl Target {
  /// What a flexible number of type `from` becomes, if it does.
  fn of(&self, from: NumTy) -> Option<NumTy> {
    match self {
      Target::Together(to) => Some(*to),
      Target::Decimal => Some(NumTy::Float),
      Target::Typed(tys) if tys.contains(&NumTy::Any) => Some(NumTy::Any),
      Target::Typed(tys) => tys.iter().copied().find(|t| t.takes(from)),
    }
  }
}

impl NumbersAt {
  /// `element`: they're the array's own elements.
  fn target(self, element: bool) -> Option<Target> {
    if self.whole.is_empty() && !self.decimal {
      return None;
    }
    if self.unknown || element && (self.decimal || !self.typed.is_empty()) {
      return None;
    }
    if !self.typed.is_empty() {
      return Some(Target::Typed(self.typed));
    }
    if self.decimal {
      return (!self.whole.is_empty()).then_some(Target::Decimal);
    }
    let alone = |v: &Num| crate::typed_hir::settle(NumTy::Int, Some(*v));
    if self.whole.windows(2).all(|w| alone(&w[0]) == alone(&w[1])) {
      return None;
    }
    Some(Target::Together(crate::typed_hir::settle_together(
      self.whole,
    )))
  }
}

fn place<'p>(places: &'p mut Places, path: &str) -> &'p mut NumbersAt {
  if !places.contains_key(path) {
    places.insert(path.to_string(), NumbersAt::default());
  }
  &mut places[path]
}

/// `then` with `path` at the part `name` of what's there.
fn at<T>(path: &mut String, name: &str, then: impl FnOnce(&mut String) -> T) -> T {
  let len = path.len();
  path.push('/');
  path.push_str(name);
  let result = then(path);
  path.truncate(len);
  result
}

/// Notes the numbers a value of type `ty` has. Its literals can only be made another type if
/// it's `readable` part by part; otherwise they're what they settled on.
fn numbers_of(ty: &Ty, readable: bool, path: &mut String, places: &mut Places) {
  match ty {
    Ty::Number(NumTy::Int, Some(value)) if readable => place(places, path).whole.push(*value),
    Ty::Number(NumTy::Float, _) if readable || path.is_empty() => {
      place(places, path).decimal = true
    }
    Ty::Number(t, v) => {
      let t = crate::typed_hir::settle(*t, *v);
      let numbers = place(places, path);
      if !numbers.typed.contains(&t) {
        numbers.typed.push(t);
      }
    }
    Ty::Tuple(tys) => {
      for (i, t) in tys.iter().enumerate() {
        at(path, &i.to_string(), |path| {
          numbers_of(t, readable, path, places)
        });
      }
    }
    Ty::Object(Some(fields)) => {
      for (name, t) in fields {
        at(path, name, |path| numbers_of(t, readable, path, places));
      }
    }
    Ty::Array(ArrayTy::Elements(tys)) => at(path, ARRAY, |path| {
      tys.iter().for_each(|t| numbers_of(t, false, path, places))
    }),
    Ty::Array(ArrayTy::Of(t)) => at(path, ARRAY, |path| numbers_of(t, false, path, places)),
    Ty::Union(tys) => tys.iter().for_each(|t| numbers_of(t, false, path, places)),
    Ty::Generic | Ty::Error => place(places, path).unknown = true,
    // (What an `Option::None` is one of isn't said by it.)
    Ty::Instance(name, args, _) => {
      for (i, t) in args.iter().enumerate() {
        if !matches!(t, Ty::Generic | Ty::Never) {
          at(path, &argument(name, i), |path| {
            numbers_of(t, false, path, places)
          });
        }
      }
    }
    _ => {}
  }
}

/// In a path, the type argument `i` of the struct or the enum that `name`, one or a variant, is of.
fn argument(name: &str, i: usize) -> String {
  let of = name.rsplit_once("::").map_or(name, |(of, _)| of);
  format!("{of}<{i}>")
}

/// Calls `found` with each flexible number in a tuple or object of type `ty`, and its place.
fn any_flexible(ty: &Ty, path: &mut String, found: &mut impl FnMut(&str, NumTy, Option<Num>)) {
  match ty {
    Ty::Number(t, v) if t.is_flexible() => found(path, *t, *v),
    Ty::Tuple(tys) => {
      for (i, t) in tys.iter().enumerate() {
        at(path, &i.to_string(), |path| any_flexible(t, path, found));
      }
    }
    Ty::Object(Some(fields)) => {
      for (name, t) in fields {
        at(path, name, |path| any_flexible(t, path, found));
      }
    }
    _ => {}
  }
}

/// Whether a value of type `ty` has a number in it that was written in the program without a
/// type, which can still be made another.
pub(super) fn holds_flexible(ty: &Ty) -> bool {
  match ty {
    Ty::Number(t, _) => t.is_flexible(),
    Ty::Array(ArrayTy::Elements(of)) => of.iter().any(holds_flexible),
    Ty::Tuple(of) => of.iter().any(holds_flexible),
    Ty::Object(Some(fields)) => fields.values().any(holds_flexible),
    Ty::Instance(_, args, Some(known)) if !args.is_empty() => known.values().any(holds_flexible),
    _ => false,
  }
}

/// Whether a value of type `own` has a flexible number where `required` has a number type it
/// wouldn't settle on by itself (`1`, or `(1, "a")`, where there's an `i64`). Not where that's
/// any `number`, which may be all that's known of what's an `i32`.
fn has_literal_to_convert(own: &Ty, required: &Ty) -> bool {
  required.each().iter().any(|r| match (own, r) {
    (Ty::Number(from, v), Ty::Number(to, _)) => {
      from.is_flexible()
        && !matches!(to, NumTy::Any)
        && !to.is_flexible()
        && to.takes(*from)
        && crate::typed_hir::settle(*from, *v) != *to
    }
    (Ty::Tuple(own), Ty::Tuple(r)) => {
      own.len() == r.len() && own.iter().zip(r).any(|(o, r)| has_literal_to_convert(o, r))
    }
    (Ty::Object(Some(own)), Ty::Object(Some(r))) => own
      .iter()
      .any(|(k, o)| r.get(k).is_some_and(|r| has_literal_to_convert(o, r))),
    (Ty::Array(ArrayTy::Elements(own)), Ty::Array(r)) => {
      let r = r.element();
      own.iter().any(|o| has_literal_to_convert(o, &r))
    }
    _ => false,
  })
}

/// `ty` with the first number in it that was written without a type made a `to`, or what it settles
/// on by itself. An array's elements are all made it. `None` if it can't be.
fn first_literal_as(ty: &Ty, to: Option<NumTy>) -> Option<Ty> {
  let first = |of: &[Ty]| {
    let at = of.iter().position(holds_flexible)?;
    let mut of = of.to_vec();
    of[at] = first_literal_as(&of[at], to)?;
    Some(of)
  };
  let first_field = |fields: &FxIndexMap<String, Ty>| {
    let at = fields.values().position(holds_flexible)?;
    let mut fields = fields.clone();
    fields[at] = first_literal_as(&fields[at], to)?;
    Some(fields)
  };
  match ty {
    Ty::Number(from, value) => match to {
      None => Some(ty.deconst()),
      Some(to) => {
        let fits = to.takes(*from) && value.is_none_or(|v| v.fit(to).is_some());
        fits.then(|| Ty::num(to))
      }
    },
    Ty::Array(ArrayTy::Elements(of)) => {
      let settled = ty.deconst();
      match (to, &settled) {
        (None, _) => Some(settled),
        (Some(to), Ty::Array(_)) => {
          let made = of.iter().map(|t| match holds_flexible(t) {
            true => first_literal_as(t, Some(to)),
            false => Some(t.clone()),
          });
          Some(Ty::array_elements(made.collect::<Option<Vec<_>>>()?))
        }
        _ => None,
      }
    }
    Ty::Tuple(of) => first(of).map(Ty::Tuple),
    Ty::Object(Some(fields)) => first_field(fields).map(|fields| Ty::Object(Some(fields))),
    // Its type argument says what the field is, where there's one it can be.
    Ty::Instance(name, args, Some(_)) => {
      let mut numbers = (0..args.len()).filter(|i| args[*i].num_ty().is_some());
      let (Some(at), None) = (numbers.next(), numbers.next()) else {
        return to.is_none().then(|| ty.deconst());
      };
      let mut args = args.clone();
      if let Some(to) = to {
        args[at] = Ty::num(to);
      }
      Some(Ty::Instance(*name, args, None))
    }
    _ => None,
  }
}

/// Adds to `into` the types of the numbers in a value of type `ty` that are said to be of one.
fn exact_numbers(ty: &Ty, into: &mut Vec<NumTy>) {
  match ty {
    Ty::Number(t, _) if !t.is_flexible() && *t != NumTy::Any && !into.contains(t) => into.push(*t),
    Ty::Array(of) => exact_numbers(&of.element(), into),
    Ty::Map(k, v) => [k, v].into_iter().for_each(|t| exact_numbers(t, into)),
    Ty::Tuple(of) | Ty::Instance(_, of, _) => of.iter().for_each(|t| exact_numbers(t, into)),
    Ty::Union(of) => of.iter().for_each(|t| exact_numbers(t, into)),
    Ty::Object(Some(fields)) => fields.values().for_each(|t| exact_numbers(t, into)),
    _ => {}
  }
}

/// What a function is called with, for a version of it.
struct Given<'a> {
  call: TypedDatabaseIdx,
  def: TypedDatabaseIdx,
  held: &'a [Option<Ty>],
  functions: &'a [Option<TypedDatabaseIdx>],
}

/// A version of a function, for some types of arguments.
enum Version {
  /// Its body.
  Body(TypedDatabaseIdx),
  /// Its body is being checked: the call is in it.
  Begun,
  /// There's none, and the function's own body does.
  None,
  /// Its body can't be checked with them.
  Fails,
}

impl TyCheck {
  /// Records, for `call` of the function `def` with `args`, its body checked for the
  /// arguments' types (without their values) where one of them holds a number that isn't
  /// an `f64`, or a type with operators of its own: see `number_versions`. Checked once for each
  /// function and argument types.
  pub(super) fn number_version(
    &mut self,
    scope: &Scope,
    call: TypedDatabaseIdx,
    def: TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let own: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let tys: Vec<Ty> = own.iter().map(Ty::deconst).collect();
    let functions = self.functions_given(scope, def, args);
    let own_types = |s: &Self| s.has_exact_fields(def, &tys) || s.has_operators(def, &tys);
    if !tys.iter().any(holds_exact_number)
      && !own_types(self)
      && functions.iter().all(Option::is_none)
    {
      return;
    }
    let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
    if self.number_version_of(scope, call, def, tys.clone(), &held, &functions, module_map) {
      return;
    }
    // A literal settled on its own doesn't fit what the body does with it (`s.has(1)`, `s` a
    // `Set<i64>`): a version for this literal, which is the type it meets there.
    if own.iter().any(holds_flexible) {
      let given = Given {
        call,
        def,
        held: &held,
        functions: &functions,
      };
      if self.settle_arguments(scope, &given, args, module_map) {
        return;
      }
      let tys = own
        .into_iter()
        .zip(tys)
        .map(|(own, ty)| if holds_flexible(&own) { own } else { ty })
        .collect();
      self.number_version_of(scope, call, def, tys, &held, &functions, module_map);
    }
  }

  /// Makes the literals in `args`, which don't fit as what each settles on by itself, the types that
  /// they meet in the function's body (`add(1, big)`, of `f add(a, b) = a + b` and `big` an `i64`):
  /// for each, the first it can be checked with. `false` if one isn't of one type there, and the
  /// call is as it was.
  fn settle_arguments(
    &mut self,
    scope: &Scope,
    given: &Given<'_>,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let own: Vec<Ty> = args.iter().map(|a| self.ty_db.expr(a).ty()).collect();
    let as_literals = |ty: &Ty| match holds_flexible(ty) {
      true => ty.clone(),
      false => ty.deconst(),
    };
    let mut tys: Vec<Ty> = own.iter().map(as_literals).collect();
    let version = |checker: &mut Self, tys: &[Ty]| {
      let (held, functions) = (given.held, given.functions);
      checker.version_body(scope, given.def, tys.to_vec(), held, functions, module_map)
    };
    let Some(body) = version(self, &tys) else {
      return false;
    };
    let mut met = Vec::new();
    self.literals_made(&body, &mut met, &mut FxHashSet::default());
    // (A branch that isn't taken for this literal says nothing: what it's given with may.)
    own.iter().for_each(|ty| exact_numbers(ty, &mut met));
    for i in 0..tys.len() {
      while holds_flexible(&tys[i]) {
        let to = std::iter::once(None).chain(met.iter().copied().map(Some));
        let made = to
          .filter_map(|to| first_literal_as(&tys[i], to))
          .find(|made| {
            let mut tried = tys.clone();
            tried[i] = made.clone();
            version(self, &tried).is_some()
          });
        match made {
          Some(made) => tys[i] = made,
          None => return false,
        }
      }
    }
    let converted: Vec<TypedDatabaseIdx> = args
      .iter()
      .zip(&own)
      .zip(&tys)
      .map(|((arg, own), ty)| match holds_flexible(own) {
        true => self.convert_to(*arg, ty, TextRange::default()),
        false => *arg,
      })
      .collect();
    let tys: Vec<Ty> = tys.iter().map(Ty::deconst).collect();
    let is_made = |(arg, ty): (&TypedDatabaseIdx, &Ty)| self.ty_db.expr(arg).ty().deconst() == *ty;
    if !converted.iter().zip(&tys).all(is_made) {
      return false;
    }
    match self.ty_db.expr_mut(&given.call) {
      TypedExpr::FunctionCall { args: of, .. } if of.as_slice() == args => *of = converted,
      _ => return false,
    }
    let (held, functions) = (given.held, given.functions);
    let made = self.number_version_of(
      scope, given.call, given.def, tys, held, functions, module_map,
    );
    // (It may give one of them back.)
    if made && holds_flexible(&self.ty_db.expr(&given.call).ty()) {
      self.gives_as_its_version(given.call);
    }
    made
  }

  /// Adds to `into` the types that numbers written without one are made in `expr`.
  fn literals_made(
    &self,
    expr: &TypedDatabaseIdx,
    into: &mut Vec<NumTy>,
    seen: &mut FxHashSet<TypedDatabaseIdx>,
  ) {
    if !seen.insert(*expr) {
      return;
    }
    let node = self.ty_db.expr(expr);
    if let TypedExpr::Cast {
      expr,
      ty: Ty::Number(to, _),
    } = node
    {
      let from = self.ty_db.expr(expr).ty().num_ty();
      if from.is_some_and(NumTy::is_flexible) && !to.is_flexible() && !into.contains(to) {
        into.push(*to);
      }
    }
    if let TypedExpr::FunctionDef(f) = node {
      self.literals_made(&f.body, into, seen);
    }
    for part in node.children() {
      self.literals_made(&part, into, seen);
    }
  }

  /// For each of `args`, what `def` is called with, the function it is, if that's known: the
  /// version for them is then for that one, as a call of it gives what it does. Not where the
  /// call is some way into `def` already, which may make another to give itself each time.
  fn functions_given(
    &self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
  ) -> Vec<Option<TypedDatabaseIdx>> {
    let within = self.inlining.iter().filter(|f| **f == def).count();
    if within > MAX_FUNCTIONS_GIVEN || !self.versions_values {
      return vec![None; args.len()];
    }
    args
      .iter()
      .map(|a| self.function_given(scope, *a))
      .collect()
  }

  /// Whether `def` is given a struct (or an enum's variant), of the types `tys` of its arguments, that
  /// declares a field with a number that isn't an `f64`, for a parameter that doesn't say so: a
  /// method's `self`, whose `self.cents / 2` is an integer's division.
  fn has_exact_fields(&self, def: TypedDatabaseIdx, tys: &[Ty]) -> bool {
    let mut seen = FxHashSet::default();
    self.any_unsaid(def, tys, |ty| self.declares_exact_number(ty, &mut seen))
  }

  /// Whether `def` is given a value of a type that has operators of its own (see `operators.rs`),
  /// for a parameter that doesn't say so: `a * 2` is a call of its `mul`, where the 2 is what that takes.
  fn has_operators(&self, def: TypedDatabaseIdx, tys: &[Ty]) -> bool {
    self.any_unsaid(def, tys, |ty| self.has_own_operator(ty))
  }

  /// Whether `is` one of the types `tys` of arguments given to `def`, whose parameter doesn't say
  /// its type.
  fn any_unsaid(&self, def: TypedDatabaseIdx, tys: &[Ty], mut is: impl FnMut(&Ty) -> bool) -> bool {
    let TypedExpr::FunctionDef(FunctionDef { params, .. }) = self.ty_db.expr(&def) else {
      return false;
    };
    let mut given = params.values().zip(tys);
    given.any(|(param, ty)| !self.annotated_params.contains(param) && is(ty))
  }

  pub(super) fn declares_exact_number(&self, ty: &Ty, seen: &mut FxHashSet<String>) -> bool {
    match ty {
      Ty::Array(ArrayTy::Elements(of)) => of.iter().any(|t| self.declares_exact_number(t, seen)),
      Ty::Tuple(of) => of.iter().any(|t| self.declares_exact_number(t, seen)),
      Ty::Union(of) => of.iter().any(|t| self.declares_exact_number(t, seen)),
      Ty::Array(ArrayTy::Of(t)) => self.declares_exact_number(t, seen),
      Ty::Map(k, v) => self.declares_exact_number(k, seen) || self.declares_exact_number(v, seen),
      Ty::Instance(name, ..) => {
        seen.insert(name.to_string())
          && self.struct_fields.get(name.as_str()).is_some_and(|fields| {
            fields
              .iter()
              .any(|(_, t)| holds_exact_number(t) || self.declares_exact_number(t, seen))
          })
      }
      _ => false,
    }
  }

  /// [`TyCheck::number_version`] for a call past the budget of bodies to inline. If what it
  /// gives is `unknown`, that's what its body checked for the arguments' types does, whether or
  /// not any is a number.
  pub(super) fn version_past_budget(
    &mut self,
    scope: &Scope,
    call: TypedDatabaseIdx,
    def: TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    unknown: bool,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    if !unknown {
      self.number_version(scope, call, def, args, module_map);
      return;
    }
    let tys: Vec<Ty> = args
      .iter()
      .map(|a| self.ty_db.expr(a).ty().deconst())
      .collect();
    if tys.iter().any(holds_exact_number) {
      self.number_version(scope, call, def, args, module_map);
    } else {
      let held: Vec<Option<Ty>> = args.iter().map(|a| self.may_hold(scope, *a)).collect();
      let functions = self.functions_given(scope, def, args);
      self.number_version_of(scope, call, def, tys, &held, &functions, module_map);
    }
    self.gives_as_its_version(call);
  }

  /// Makes `call`'s type the one that its version's body gives, if it has one.
  pub(super) fn gives_as_its_version(&mut self, call: TypedDatabaseIdx) {
    let version = self.number_versions.get(&call);
    let gives = version.map(|body| self.ty_db.expr(body).ty());
    let is_async = match self.ty_db.expr(&call) {
      TypedExpr::FunctionCall { def, .. } => self.is_async(def),
      _ => return,
    };
    if let (Some(gives), TypedExpr::FunctionCall { ty, .. }) = (gives, self.ty_db.expr_mut(&call)) {
      let gives = gives.deconst();
      *ty = match is_async {
        true => Ty::Task(Box::new(gives)),
        false => gives,
      };
    }
  }

  /// Whether `def` is a function whose body awaits, so a call of it gives a task.
  pub(super) fn is_async(&self, def: &TypedDatabaseIdx) -> bool {
    matches!(self.ty_db.expr(def), TypedExpr::FunctionDef(f) if self.ty_db.contains_await(&f.body))
  }

  /// [`TyCheck::number_version`] for arguments of types `tys`, which may hold what `held` says
  /// (see `held.rs`), and are the `functions`. `false` if the body can't be checked with them.
  #[allow(clippy::too_many_arguments)]
  fn number_version_of(
    &mut self,
    scope: &Scope,
    call: TypedDatabaseIdx,
    def: TypedDatabaseIdx,
    tys: Vec<Ty>,
    held: &[Option<Ty>],
    functions: &[Option<TypedDatabaseIdx>],
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let (key, version) = self.version_for(scope, def, tys, held, functions, module_map);
    match version {
      Version::Body(body) => {
        self.number_versions.insert(call, body);
      }
      Version::Begun => self.version_callers.entry(key).or_default().push(call),
      Version::None => {}
      Version::Fails => return false,
    }
    true
  }

  /// The body of that version, if there's one.
  pub(super) fn version_body(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    tys: Vec<Ty>,
    held: &[Option<Ty>],
    functions: &[Option<TypedDatabaseIdx>],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<TypedDatabaseIdx> {
    match self
      .version_for(scope, def, tys, held, functions, module_map)
      .1
    {
      Version::Body(body) => Some(body),
      _ => None,
    }
  }

  fn version_for(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    tys: Vec<Ty>,
    held: &[Option<Ty>],
    functions: &[Option<TypedDatabaseIdx>],
    module_map: Option<&ModuleMap<'_>>,
  ) -> ((TypedDatabaseIdx, String), Version) {
    let given = std::mem::take(&mut self.held.given);
    let mut key = format!("{:?} {:?} {:?}", tys, held, given);
    for function in functions {
      match function {
        Some(f) => key.push_str(&format!(" {}", u32::from(f.into_raw()))),
        None => key.push_str(" -"),
      }
    }
    let key = (def, key);
    if self.failed_versions.contains(&key) {
      return (key, Version::Fails);
    }
    match self.version_bodies.get(&key) {
      Some(Some(body)) => return (key, Version::Body(*body)),
      Some(None) => return (key, Version::Begun),
      None => {}
    }
    let TypedExpr::FunctionDef(FunctionDef {
      params,
      body_hir,
      closure_scope,
      ..
    }) = self.ty_db.expr(&def).clone()
    else {
      return (key, Version::None);
    };
    if params.len() != tys.len() {
      return (key, Version::None);
    }
    if self.endless.contains_key(&def) {
      return (key, Version::None);
    }
    if self.inlining.iter().filter(|f| **f == def).count() > MAX_VERSION_DEPTH {
      self.endless.insert(def, false);
      return (key, Version::None);
    }
    self.version_bodies.insert(key.clone(), None);
    let bindings: FxIndexMap<String, TypedDatabaseIdx> = params
      .iter()
      .zip(tys.into_iter().zip(held).zip(functions))
      .map(|((name, param), ((ty, held), function))| {
        let arg = if let Some(function) = function {
          let arg = self.ty_db.alloc(TypedExpr::VariableRef {
            var: name.clone(),
            ty,
          });
          self.refers.insert(arg, Refers::To(*function));
          arg
        } else if matches!(ty, Ty::Generic) && self.annotated_params.contains(param) {
          *param
        } else {
          // (It stands for itself: another of its name may be what it's given to.)
          let arg = self.alloc_binding(name, ty);
          if let Some(held) = held {
            self.held_as(arg, held);
          }
          arg
        };
        (name.clone(), arg)
      })
      .collect();
    // What goes wrong in it was reported for the call, which knows more.
    let reported = self.diagnostics.bundle.items.len();
    let errors = self.diagnostics.errors_found;
    let shadows = self.local_shadows;
    // It doesn't count towards the budget: which calls are worked out is the same with or
    // without it.
    let inlined = self.inlined_bodies;
    self.fresh_body = true;
    self.held.given = given;
    let (mut body, _) =
      self.check_called_body(scope, def, &closure_scope, &bindings, &body_hir, module_map);
    self.inlined_bodies = inlined;
    if let Some(declared) = self.declared_open(&def).cloned() {
      body = self.convert_to(body, &declared, TextRange::default());
    }
    // (Those in a module's code that aren't recorded, too, and those reported before.)
    let failed = self.diagnostics.errors_found > errors || self.ty_db.contains_error(&body);
    self.diagnostics.bundle.items.truncate(reported);
    // (Nor is it a mistake in what this is called in, which has its own version for this call.)
    self.diagnostics.errors_found = errors;
    self.local_shadows = shadows;
    let callers = self.version_callers.remove(&key).unwrap_or_default();
    if failed {
      self.failed_versions.insert(key.clone());
      return (key, Version::Fails);
    }
    self.version_bodies.insert(key.clone(), Some(body));
    for caller in callers {
      self.number_versions.insert(caller, body);
    }
    (key, Version::Body(body))
  }

  /// Reports the functions found, while checking `call`, to call themselves with a new type
  /// each time.
  pub(super) fn report_endless(&mut self, call: &ast::expr::FunctionCall) {
    let mut names = Vec::new();
    for (def, reported) in &mut self.endless {
      if !std::mem::replace(reported, true) {
        names.push(match self.ty_db.expr(def) {
          TypedExpr::FunctionDef(FunctionDef { name: Some(n), .. }) => {
            format!("`{}`", crate::scope::called_name(n))
          }
          _ => "this function".to_string(),
        });
      }
    }
    names.sort();
    for name in names {
      self.diagnostics.push(
        Diagnostic::error(
          "type::endless_type",
          format!("{} calls itself with a new type each time", name),
          call.span(),
        )
        .with_primary_label("called here, its types have no end".to_string())
        .with_help(
          "each type a function is given is compiled by itself, so there can only be so many: pass what it calls itself with as the same type"
            .to_string(),
        ),
      );
    }
  }

  /// The type of `lhs <op> rhs` for two numbers (not `&&`, `||`), each a type and its value
  /// when known. A flexible side has already been made the other's type where it met one.
  pub(super) fn number_binary_ty(
    &mut self,
    op: &hir::BinaryOp,
    (a, va): (NumTy, Option<Num>),
    (b, vb): (NumTy, Option<Num>),
    ast: &ast::expr::BinaryExpr,
  ) -> Ty {
    // Members of a union that don't mix: reported for the whole expression, if at all.
    if matches!(op, hir::BinaryOp::Shl | hir::BinaryOp::Shr) {
      return self.shift_ty(op, (a, va), (b, vb), ast);
    }
    let Some(t) = a.meet(b) else {
      return Ty::Error;
    };
    let arith = match op {
      hir::BinaryOp::Add => Some(Arith::Add),
      hir::BinaryOp::Sub => Some(Arith::Sub),
      hir::BinaryOp::Mul => Some(Arith::Mul),
      hir::BinaryOp::Div => Some(Arith::Div),
      hir::BinaryOp::Rem => Some(Arith::Rem),
      hir::BinaryOp::BitAnd => Some(Arith::BitAnd),
      hir::BinaryOp::BitOr => Some(Arith::BitOr),
      hir::BinaryOp::BitXor => Some(Arith::BitXor),
      _ => None,
    };
    if arith.is_some_and(Arith::is_bitwise) && !t.is_int() {
      self.push_not_integer(&super::ops::hir_op_text(op), t, ast.span());
      return Ty::Error;
    }
    if let Some(arith) = arith {
      let (Some(x), Some(y)) = (va, vb) else {
        // An integer divided by a known zero stops whatever the other side is.
        if matches!(arith, Arith::Div | Arith::Rem) && t.is_int() && vb == Some(Num::Int(0)) {
          self.push_divide_by_zero(ast.span());
          return Ty::Error;
        }
        return Ty::num(crate::typed_hir::settled(t));
      };
      return match x.arith(arith, y, t) {
        Ok(v) => Ty::Number(t, Some(v)),
        Err(NumError::Overflow) => {
          self.push_overflow(t, ast.span());
          Ty::Error
        }
        Err(NumError::DivideByZero) => {
          self.push_divide_by_zero(ast.span());
          Ty::Error
        }
        Err(NumError::ShiftAmount | NumError::NotInteger) => Ty::Error,
      };
    }
    let (Some(x), Some(y)) = (va, vb) else {
      return Ty::Boolean(None);
    };
    let ordering = match (x, y) {
      (Num::Int(x), Num::Int(y)) => x.partial_cmp(&y),
      (x, y) => x.as_f64().partial_cmp(&y.as_f64()),
    };
    use std::cmp::Ordering::*;
    let result = match op {
      hir::BinaryOp::Eq => ordering == Some(Equal),
      hir::BinaryOp::Neq => ordering != Some(Equal),
      hir::BinaryOp::Lt => ordering == Some(Less),
      hir::BinaryOp::Lte => matches!(ordering, Some(Less | Equal)),
      hir::BinaryOp::Gt => ordering == Some(Greater),
      hir::BinaryOp::Gte => matches!(ordering, Some(Greater | Equal)),
      _ => return Ty::Boolean(None),
    };
    Ty::Boolean(Some(result))
  }

  /// `expr`, made a number of type `to` when it's a flexible one (`2`, where an `f64` is
  /// needed): the conversion, with the value as `to` holds it. A value `to` can't hold
  /// (`300` for a `u8`) is reported at `span`. Anything else is `expr` as it is.
  pub(super) fn convert_number(
    &mut self,
    expr: TypedDatabaseIdx,
    to: NumTy,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let Ty::Number(from, value) = self.ty_db.expr(&expr).ty() else {
      return expr;
    };
    if from == to || !from.is_flexible() || to.is_flexible() {
      return expr;
    }
    let value = match value {
      Some(v) => match v.fit(to) {
        Some(v) => Some(v.cast(to)),
        None => {
          self.push_out_of_range(v, to, span);
          return self.ty_db.alloc(TypedExpr::Error);
        }
      },
      None => None,
    };
    self.ty_db.alloc(TypedExpr::Cast {
      expr,
      ty: Ty::Number(to, value),
    })
  }

  /// `expr` made the number type `required` asks for, when it's a flexible number and
  /// `required` is (or is a union with) a number type it can be: what an annotated `let`,
  /// a parameter's written type, a struct field's or a declared result does to a literal.
  pub(super) fn convert_to(
    &mut self,
    expr: TypedDatabaseIdx,
    required: &Ty,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    // `channel()`'s, which carries what it's given to carry.
    self.settle_channel(&expr, required);
    // An array literal (`[1, 2]`) given for an array of a number type: its elements.
    if let TypedExpr::Array {
      vals: Some(vals), ..
    } = self.ty_db.expr(&expr)
    {
      let elem = required.each().iter().find_map(|m| match m {
        Ty::Array(a) => Some(a.element()),
        _ => None,
      });
      let Some(elem) = elem else {
        return expr;
      };
      let vals = vals.clone();
      let converted: Vec<TypedDatabaseIdx> = vals
        .iter()
        .map(|v| self.convert_to(*v, &elem, span))
        .collect();
      if converted == vals {
        return expr;
      }
      let tys = converted.iter().map(|v| self.ty_db.expr(v).ty()).collect();
      return self.ty_db.alloc(TypedExpr::Array {
        vals: Some(converted),
        ty: Ty::array_elements(tys),
      });
    }
    // A tuple (`(1, 2)`) or an object given for one with number types in it: its parts.
    let own = self.ty_db.expr(&expr).ty();
    if matches!(own, Ty::Tuple(_) | Ty::Object(Some(_))) {
      let alike = |m: &&Ty| match (&own, m) {
        (Ty::Tuple(own), Ty::Tuple(m)) => own.len() == m.len(),
        (Ty::Object(Some(own)), Ty::Object(Some(m))) => m.keys().all(|k| own.contains_key(k)),
        _ => false,
      };
      let members = required.each();
      let Some(member) = members
        .iter()
        .find(|m| alike(m) && Ty::assignable_from(&own, m))
        .or_else(|| members.iter().find(alike))
      else {
        return expr;
      };
      let written = matches!(
        self.ty_db.expr(&expr),
        TypedExpr::Tuple { .. } | TypedExpr::Object { .. }
      );
      if !written && !has_literal_to_convert(&own, member) {
        return expr;
      }
      return self.with_parts(expr, |checker, name, part| {
        let wanted = match member {
          Ty::Tuple(tys) => name.parse().ok().and_then(|i: usize| tys.get(i)),
          Ty::Object(Some(fields)) => fields.get(name),
          _ => None,
        };
        match wanted {
          Some(ty) => checker.convert_to(part, ty, span),
          None => part,
        }
      });
    }
    // A generic struct or a variant written here (`Option::Some(1)`): its fields.
    if let TypedExpr::StructInstance { name, args, .. } = self.ty_db.expr(&expr) {
      let (name, own) = (*name, args.clone());
      let wanted = required.each().iter().find_map(|m| match m {
        Ty::Instance(n, args, _) if *n == name && args.len() == own.len() && *args != own => {
          Some(args.clone())
        }
        _ => None,
      });
      return match wanted {
        Some(args) => self.with_type_args(expr, args, span),
        None => expr,
      };
    }
    // An array literal that's here by a name (a parameter it was given for): its elements.
    if let Ty::Array(ArrayTy::Elements(tys)) = &own {
      if !has_literal_to_convert(&own, required) || !self.is_readable_twice(&expr) {
        return expr;
      }
      let written = self.elements_of(expr, tys);
      return self.convert_to(written, required, span);
    }
    // An array's literal, settled with those beside it, can still be what's asked for.
    if let Some(literal) = self.settled_literals.get(&expr).copied() {
      let converted = self.convert_to(literal, required, span);
      return if converted == literal {
        expr
      } else {
        converted
      };
    }
    let Some(from) = self.ty_db.expr(&expr).ty_ref().num_ty() else {
      return expr;
    };
    if !from.is_flexible() {
      return expr;
    }
    // `number` (any number) holds one as an `f64` does, and keeps its value.
    let members = required.each();
    let target = if members.iter().any(|m| m.num_ty() == Some(NumTy::Any)) {
      Some(NumTy::Any)
    } else {
      members.iter().find_map(|m| match m {
        Ty::Number(t, _) if !t.is_flexible() && t.takes(from) => Some(*t),
        _ => None,
      })
    };
    match target {
      Some(t) => self.convert_number(expr, t, span),
      None => expr,
    }
  }

  /// `expr`, given to a built-in method (or as a map's index) that takes a `required`: a
  /// flexible number is that number type where it wouldn't settle on it by itself
  /// (`xs.push(3)`, `m.has(1)`, `m[1]` with `i64`s). It stays flexible where it would
  /// (`[1, 2].push(3)`, as the elements are), and where `required` is any `number`, which
  /// may be all that's known of what holds `i32`s. One that doesn't fit is left to be
  /// reported as an argument.
  pub(super) fn convert_element(
    &mut self,
    expr: TypedDatabaseIdx,
    required: &Ty,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let own = self.ty_db.expr(&expr).ty();
    if has_literal_to_convert(&own, required) && Ty::assignable_from(&own, required) {
      return self.convert_to(expr, required, span);
    }
    expr
  }

  /// For `object.dot(other)`, whose callee is `callee`: the two again, with the decimals written
  /// in `object` made the type `other` holds (`[0.5, 1.5].dot(v)`, `v` an `[f32]`), as they are
  /// in arithmetic. `None`, and it's reported, if their lengths are known not to be the same.
  pub(super) fn check_dot(
    &mut self,
    object: TypedDatabaseIdx,
    callee: TypedDatabaseIdx,
    other: &TypedDatabaseIdx,
    ast: &ast::expr::FunctionCall,
  ) -> Option<(TypedDatabaseIdx, TypedDatabaseIdx)> {
    let (own, other) = (self.ty_db.expr(&object).ty(), self.ty_db.expr(other).ty());
    if let (Ty::Array(ArrayTy::Elements(a)), Ty::Array(ArrayTy::Elements(b))) = (&own, &other) {
      if a.len() != b.len() {
        self.diagnostics.push(
          Diagnostic::error(
            "type::dot_lengths",
            format!(
              "`dot` takes arrays of the same length, not of {} and {}",
              a.len(),
              b.len()
            ),
            ast.span(),
          )
          .with_primary_label("each element is multiplied by the one at its index".to_string()),
        );
        return None;
      }
    }
    let converted = match &other {
      Ty::Array(of) if of.element().num_ty().is_some_and(|t| t.is_float()) => {
        self.convert_element(object, &other.deconst(), ast.span())
      }
      _ => object,
    };
    if converted == object {
      return Some((object, callee));
    }
    let mut method = self.ty_db.expr(&callee).clone();
    if let TypedExpr::ObjectFieldAccess { object, .. } = &mut method {
      *object = converted;
    }
    Some((converted, self.ty_db.alloc(method)))
  }

  /// The elements `vals`, of types `tys`, of an array literal (or a map's keys, or its
  /// values), with the flexible numbers among them the type the elements make: another
  /// element's (`[x, 0]` with `x` an `f64`), or one that holds them all.
  pub(super) fn one_number_type(
    &mut self,
    vals: Vec<TypedDatabaseIdx>,
    tys: Vec<Ty>,
    spans: &[TextRange],
  ) -> (Vec<TypedDatabaseIdx>, Vec<Ty>) {
    let (given, tys) = (vals, tys);
    let vals = self.all_decimals(&given, &tys);
    let tys = match vals == given {
      true => tys,
      false => vals.iter().map(|v| self.ty_db.expr(v).ty()).collect(),
    };
    let mut made = self.settle_elements(vals.clone(), spans);
    let flexible = |t: &Ty| t.num_ty().is_some_and(|n| n.is_flexible());
    let has_type = |t: &Ty| t.num_ty().is_some_and(|n| !n.is_flexible());
    if made == vals
      && tys.iter().any(flexible)
      && !tys.iter().all(flexible)
      && tys.windows(2).any(|w| w[0].num_ty() != w[1].num_ty())
    {
      let elem = Ty::union(tys.iter().cloned());
      let any_typed = tys.iter().any(has_type);
      made = Vec::with_capacity(vals.len());
      for ((v, ty), span) in vals.iter().zip(&tys).zip(spans) {
        // (What's in another element settles with a number that has a type, if there's one.)
        if !any_typed && !flexible(ty) {
          made.push(*v);
          continue;
        }
        let settled = self.convert_to(*v, &elem, *span);
        // Beside a string, say, it can still be made what the array is given for.
        if !any_typed && settled != *v && !matches!(self.ty_db.expr(&settled), TypedExpr::Error) {
          self.settled_literals.insert(settled, *v);
        }
        made.push(settled);
      }
    }
    if made == vals {
      return (vals, tys);
    }
    let tys = made.iter().map(|v| self.ty_db.expr(v).ty()).collect();
    (made, tys)
  }

  /// `vals`, of types `tys`, with the whole literals decimals if there's a decimal one: `[0, 2.5]`
  /// is, as `0 + 2.5` is.
  fn all_decimals(&mut self, vals: &[TypedDatabaseIdx], tys: &[Ty]) -> Vec<TypedDatabaseIdx> {
    let has = |t: NumTy| tys.iter().any(|ty| ty.num_ty() == Some(t));
    if !has(NumTy::Int) || !has(NumTy::Float) {
      return vals.to_vec();
    }
    let decimal = |(v, ty): (&TypedDatabaseIdx, &Ty)| match ty {
      Ty::Number(NumTy::Int, value) => self.ty_db.alloc(TypedExpr::Cast {
        expr: *v,
        ty: Ty::Number(NumTy::Float, value.map(|n| Num::Float(n.as_f64()))),
      }),
      _ => *v,
    };
    vals.iter().zip(tys).map(decimal).collect()
  }

  /// The elements `vals` of an array literal, with the literals at each place in them one
  /// type when they'd settle on different ones by themselves: every element of
  /// `[1, 9007199254740993]` is an `i64`, and so is the first part of both tuples of
  /// `[(1, 2), (9007199254740993, 3)]`. Inside its elements, that's what a number of a
  /// written type there makes them too (an element itself is left to `one_number_type`).
  fn settle_elements(
    &mut self,
    vals: Vec<TypedDatabaseIdx>,
    spans: &[TextRange],
  ) -> Vec<TypedDatabaseIdx> {
    let mut places = Places::default();
    let mut path = String::new();
    for v in &vals {
      self.numbers_in(v, &mut path, &mut places);
    }
    let targets: Targets = places
      .into_iter()
      .filter_map(|(path, numbers)| {
        let target = numbers.target(path.is_empty())?;
        Some((path, target))
      })
      .collect();
    if targets.is_empty() {
      return vals;
    }
    vals
      .iter()
      .zip(spans)
      .map(|(v, span)| self.settle_literals(*v, &mut path, &targets, *span))
      .collect()
  }

  /// The two sides of a `+` that puts arrays together, with the literals among their elements what they'd be in one array:
  /// `[0] + ys` has an `i64` first where `ys` has those, as `[0, ys[0]]` does.
  pub(super) fn settle_joined(
    &mut self,
    sides: [TypedDatabaseIdx; 2],
    spans: [TextRange; 2],
  ) -> [TypedDatabaseIdx; 2] {
    let written = sides.map(|side| self.with_elements_written(side));
    let settled = self.settle_elements(written.to_vec(), &spans);
    // (One that stays as it was is still read as a whole.)
    std::array::from_fn(|i| match settled[i] == written[i] {
      true => sides[i],
      false => settled[i],
    })
  }

  /// An array that's here by a name, with literals in it, as one of its elements. In what `+` makes of those, each.
  fn with_elements_written(&mut self, expr: TypedDatabaseIdx) -> TypedDatabaseIdx {
    if let Some((lhs, rhs)) = self.joined(&expr) {
      let sides = [lhs, rhs].map(|side| self.with_elements_written(side));
      return match sides == [lhs, rhs] {
        true => expr,
        false => self.join(sides),
      };
    }
    let own = self.ty_db.expr(&expr).ty();
    if !holds_flexible(&own) || !self.is_readable_twice(&expr) {
      return expr;
    }
    match &own {
      Ty::Array(ArrayTy::Elements(tys)) => self.elements_of(expr, tys),
      _ => expr,
    }
  }

  /// `array`, of elements of types `tys`, as one written with each of them read from it.
  fn elements_of(&mut self, array: TypedDatabaseIdx, tys: &[Ty]) -> TypedDatabaseIdx {
    let element = |(index, ty): (usize, &Ty)| {
      self.ty_db.alloc(TypedExpr::ArrayElement {
        array,
        index,
        ty: ty.clone(),
      })
    };
    let parts = tys.iter().enumerate().map(element).collect();
    self.array_of_values(parts)
  }

  /// The sides of a `+` of two arrays.
  fn joined(&self, expr: &TypedDatabaseIdx) -> Option<(TypedDatabaseIdx, TypedDatabaseIdx)> {
    match self.ty_db.expr(expr) {
      TypedExpr::Binary {
        op: BinaryOp::Add,
        lhs,
        rhs,
        ty: Ty::Array(_),
      } => Some((*lhs, *rhs)),
      _ => None,
    }
  }

  /// Two arrays put together.
  fn join(&mut self, [lhs, rhs]: [TypedDatabaseIdx; 2]) -> TypedDatabaseIdx {
    let ty = Self::joined_ty(self.ty_db.expr(&lhs).ty(), self.ty_db.expr(&rhs).ty());
    self.ty_db.alloc(TypedExpr::Binary {
      op: BinaryOp::Add,
      lhs,
      rhs,
      ty,
    })
  }

  /// The type of what `+` makes of two arrays.
  pub(super) fn joined_ty(lhs: Ty, rhs: Ty) -> Ty {
    match (lhs, rhs) {
      (Ty::Array(ArrayTy::Elements(lhs)), Ty::Array(ArrayTy::Elements(rhs))) => {
        Ty::array_elements([lhs, rhs].concat())
      }
      (Ty::Array(lhs), Ty::Array(rhs)) => {
        let (lhs, rhs) = (lhs.element(), rhs.element());
        // Of anything, if what's in one of them isn't known.
        match lhs.join(&rhs) {
          Some(both) => Ty::array_of(both),
          None if lhs.has_unknown() || rhs.has_unknown() => Ty::array_of(Ty::Generic),
          None => Ty::array_of(Ty::union([lhs, rhs])),
        }
      }
      _ => Ty::Generic,
    }
  }

  /// The literal `expr` is, if it's a whole one without a suffix, or was before it settled.
  fn whole_literal(&self, expr: &TypedDatabaseIdx) -> Option<(TypedDatabaseIdx, Num)> {
    let literal = self.settled_literals.get(expr).unwrap_or(expr);
    match *self.ty_db.expr(literal).ty_ref() {
      Ty::Number(NumTy::Int, Some(value)) => Some((*literal, value)),
      _ => None,
    }
  }

  /// Notes the numbers in `expr`, an element of an array, by their place in it.
  fn numbers_in(&self, expr: &TypedDatabaseIdx, path: &mut String, places: &mut Places) {
    if let Some((lhs, rhs)) = self.joined(expr) {
      self.numbers_in(&lhs, path, places);
      return self.numbers_in(&rhs, path, places);
    }
    match self.ty_db.expr(expr) {
      TypedExpr::Array {
        vals: Some(vals), ..
      } => at(path, ARRAY, |path| {
        vals.iter().for_each(|v| self.numbers_in(v, path, places))
      }),
      TypedExpr::Tuple { vals, .. } => {
        for (i, v) in vals.iter().enumerate() {
          at(path, &i.to_string(), |path| {
            self.numbers_in(v, path, places)
          });
        }
      }
      TypedExpr::Object { fields, .. } => {
        for (name, v) in fields {
          at(path, name, |path| self.numbers_in(v, path, places));
        }
      }
      TypedExpr::StructInstance { name, fields, .. } if !self.param_fields(name).is_empty() => {
        for (field, i) in self.param_fields(name) {
          if let Some(value) = fields.get(&field) {
            at(path, &argument(name, i), |path| {
              self.numbers_in(value, path, places)
            });
          }
        }
      }
      _ => match self.whole_literal(expr) {
        Some((_, value)) => place(places, path).whole.push(value),
        None => {
          let readable = self.is_readable_twice(expr);
          numbers_of(&self.ty_db.expr(expr).ty_ref(), readable, path, places)
        }
      },
    }
  }

  /// The fields of `name`, a generic struct or a variant of a generic enum, that are of one of its
  /// type parameters (`Option::Some`'s `value`), each with which of them.
  fn param_fields(&self, name: &str) -> Vec<(String, usize)> {
    let of = name.rsplit_once("::").map_or(name, |(of, _)| of);
    let params = self.struct_params.get(name);
    let params = params.or_else(|| self.struct_params.get(of));
    let (Some(params), Some(declared)) = (params, self.struct_fields.get(name)) else {
      return Vec::new();
    };
    let of_param = |(field, ty): &(String, Ty)| {
      let Ty::Param(param) = ty else { return None };
      let i = params.iter().position(|p| p.as_str() == &**param)?;
      Some((field.clone(), i))
    };
    declared.iter().filter_map(of_param).collect()
  }

  /// Whether `expr`, an array, a tuple or the like, is written with a number in it that has no type
  /// of its own.
  pub(super) fn has_literals(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(expr) {
      TypedExpr::Array {
        vals: Some(vals), ..
      }
      | TypedExpr::Tuple { vals, .. } => vals.iter().any(|v| self.has_literals(v)),
      TypedExpr::Object { fields, .. } => fields.values().any(|v| self.has_literals(v)),
      TypedExpr::StructInstance { name, fields, .. } => self
        .param_fields(name)
        .iter()
        .any(|(field, _)| fields.get(field).is_some_and(|v| self.has_literals(v))),
      _ => self.is_untyped_literal(expr),
    }
  }

  /// The values that come together some other way than in an array (what branches give), with the
  /// literals inside them settled as in one: those they are themselves aren't.
  pub(super) fn settle_parts(
    &mut self,
    vals: Vec<TypedDatabaseIdx>,
    span: TextRange,
  ) -> Vec<TypedDatabaseIdx> {
    let spans = vec![span; vals.len()];
    self.settle_elements(vals, &spans)
  }

  /// `expr`, an element of an array, with its literals the types `targets` has for their places.
  fn settle_literals(
    &mut self,
    expr: TypedDatabaseIdx,
    path: &mut String,
    targets: &Targets,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    if let Some((lhs, rhs)) = self.joined(&expr) {
      let settled = [lhs, rhs].map(|side| self.settle_literals(side, path, targets, span));
      return match settled == [lhs, rhs] {
        true => expr,
        false => self.join(settled),
      };
    }
    if let TypedExpr::Array {
      vals: Some(vals), ..
    } = self.ty_db.expr(&expr)
    {
      let vals = vals.clone();
      let settled: Vec<TypedDatabaseIdx> = at(path, ARRAY, |path| {
        vals
          .iter()
          .map(|v| self.settle_literals(*v, path, targets, span))
          .collect()
      });
      if settled == vals {
        return expr;
      }
      return self.array_of_values(settled);
    }
    if let TypedExpr::StructInstance {
      name, fields, args, ..
    } = self.ty_db.expr(&expr)
    {
      let (name, fields, mut args) = (*name, fields.clone(), args.clone());
      let mut settles = false;
      for (field, i) in self.param_fields(&name) {
        let (Some(value), true) = (fields.get(&field), i < args.len()) else {
          continue;
        };
        let settled = at(path, &argument(&name, i), |path| {
          self.settle_literals(*value, path, targets, span)
        });
        if settled != *value {
          settles = true;
          args[i] = self.ty_db.expr(&settled).ty().deconst();
        }
      }
      return match settles {
        true => self.with_type_args(expr, args, span),
        false => expr,
      };
    }
    let own = self.ty_db.expr(&expr).ty();
    if matches!(own, Ty::Tuple(_) | Ty::Object(Some(_))) {
      let mut settles = false;
      any_flexible(&own, path, &mut |path, t, v| {
        settles |= targets.get(path).is_some_and(|to| {
          to.of(t)
            .is_some_and(|to| crate::typed_hir::settle(t, v) != to)
        });
      });
      // (Literals settled already are of another type now, which `whole_literal` sees.)
      let written = matches!(
        self.ty_db.expr(&expr),
        TypedExpr::Tuple { .. } | TypedExpr::Object { .. }
      );
      if !settles && !written {
        return expr;
      }
      return self.with_parts(expr, |checker, name, part| {
        at(path, name, |path| {
          checker.settle_literals(part, path, targets, span)
        })
      });
    }
    let Some(target) = targets.get(path.as_str()) else {
      return expr;
    };
    if let Target::Together(to) = target {
      let Some((literal, _)) = self.whole_literal(&expr) else {
        return expr;
      };
      let settled = self.convert_number(literal, *to, span);
      // (Not if it's one the type can't hold, which was reported.)
      if !matches!(self.ty_db.expr(&settled), TypedExpr::Error) {
        self.settled_literals.insert(settled, literal);
      }
      return settled;
    }
    let (literal, own) = match self.whole_literal(&expr) {
      Some((literal, _)) => (literal, self.ty_db.expr(&literal).ty()),
      None => (expr, own),
    };
    let Ty::Number(from, value) = own else {
      return expr;
    };
    match target.of(from) {
      // Beside a decimal: one too, as flexible.
      Some(NumTy::Float) if from == NumTy::Int => self.ty_db.alloc(TypedExpr::Cast {
        expr: literal,
        ty: Ty::Number(NumTy::Float, value.map(|n| Num::Float(n.as_f64()))),
      }),
      Some(to) if from.is_flexible() && crate::typed_hir::settle(from, value) != to => {
        self.convert_number(literal, to, span)
      }
      _ => expr,
    }
  }

  pub(super) fn array_of_values(&mut self, vals: Vec<TypedDatabaseIdx>) -> TypedDatabaseIdx {
    let tys = vals.iter().map(|v| self.ty_db.expr(v).ty()).collect();
    self.ty_db.alloc(TypedExpr::Array {
      vals: Some(vals),
      ty: Ty::array_elements(tys),
    })
  }

  /// Whether reading `expr` again gives the same and does nothing else: a variable, or a
  /// part of one.
  fn is_readable_twice(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(expr) {
      TypedExpr::VariableRef { .. } => true,
      TypedExpr::ObjectFieldAccess { object, .. } => self.is_readable_twice(object),
      _ => false,
    }
  }

  /// `value`, declared in a generic function's body to be `written`, which is `declared` as far as it's
  /// known: a number in it that's written in the program, where that's a type parameter which nothing
  /// gives yet, is any `T`. Taken for an `i32`, so would be all that's worked out from it.
  pub(super) fn numbers_of_params(
    &mut self,
    value: TypedDatabaseIdx,
    written: &Ty,
    declared: &Ty,
  ) -> TypedDatabaseIdx {
    if let (
      TypedExpr::Array {
        vals: Some(vals), ..
      },
      Ty::Array(of),
      Ty::Array(known),
    ) = (self.ty_db.expr(&value), written, declared)
    {
      let (vals, of, known) = (vals.clone(), of.element(), known.element());
      let made: Vec<TypedDatabaseIdx> = vals
        .iter()
        .map(|v| self.numbers_of_params(*v, &of, &known))
        .collect();
      if made == vals {
        return value;
      }
      let tys = made.iter().map(|v| self.ty_db.expr(v).ty()).collect();
      return self.ty_db.alloc(TypedExpr::Array {
        vals: Some(made),
        ty: Ty::array_elements(tys),
      });
    }
    match (self.ty_db.expr(&value).ty(), written, declared) {
      (Ty::Number(t, _), Ty::Param(_), Ty::Generic) if t.is_flexible() => {
        let any = self.ty_db.alloc(TypedExpr::Cast {
          expr: value,
          ty: Ty::Generic,
        });
        self.lets_of_params.insert(any, written.clone());
        any
      }
      (Ty::Tuple(_), Ty::Tuple(of), Ty::Tuple(known)) => {
        self.with_parts(value, |checker, name, part| {
          let at = name.parse::<usize>().ok();
          match at.and_then(|i| Some((of.get(i)?, known.get(i)?))) {
            Some((of, known)) => checker.numbers_of_params(part, of, known),
            None => part,
          }
        })
      }
      _ => value,
    }
  }

  /// The tuple or object `expr` with each of its parts what `part` gives for it (called with
  /// the part's name): written out again if one is another, from a variable's parts when
  /// that's what it is. As it is if it's neither, or something that can't be read twice.
  fn with_parts(
    &mut self,
    expr: TypedDatabaseIdx,
    mut part: impl FnMut(&mut Self, &str, TypedDatabaseIdx) -> TypedDatabaseIdx,
  ) -> TypedDatabaseIdx {
    let is_tuple = matches!(self.ty_db.expr(&expr).ty_ref().as_ref(), Ty::Tuple(_));
    let parts: Vec<(String, TypedDatabaseIdx)> = match self.ty_db.expr(&expr) {
      TypedExpr::Tuple { vals, .. } => vals
        .iter()
        .enumerate()
        .map(|(i, v)| (i.to_string(), *v))
        .collect(),
      TypedExpr::Object { fields, .. } => fields.iter().map(|(k, v)| (k.clone(), *v)).collect(),
      _ if !self.is_readable_twice(&expr) => return expr,
      _ => {
        let tys: Vec<(String, Ty)> = match self.ty_db.expr(&expr).ty() {
          Ty::Tuple(tys) => tys
            .into_iter()
            .enumerate()
            .map(|(i, t)| (i.to_string(), t))
            .collect(),
          Ty::Object(Some(fields)) => fields.into_iter().collect(),
          _ => return expr,
        };
        tys
          .into_iter()
          .map(|(field, ty)| {
            let read = self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
              object: expr,
              field: field.clone(),
              ty,
            });
            (field, read)
          })
          .collect()
      }
    };
    let made: Vec<(String, TypedDatabaseIdx)> = parts
      .iter()
      .map(|(name, v)| (name.clone(), part(self, name, *v)))
      .collect();
    if made == parts {
      return expr;
    }
    if is_tuple {
      let vals: Vec<TypedDatabaseIdx> = made.into_iter().map(|(_, v)| v).collect();
      let ty = Ty::Tuple(vals.iter().map(|v| self.ty_db.expr(v).ty()).collect());
      return self.ty_db.alloc(TypedExpr::Tuple { vals, ty });
    }
    let fields: FxIndexMap<String, TypedDatabaseIdx> = made.into_iter().collect();
    let tys = fields
      .iter()
      .map(|(k, v)| (k.clone(), self.ty_db.expr(v).ty()))
      .collect();
    self.ty_db.alloc(TypedExpr::Object {
      fields,
      ty: Ty::Object(Some(tys)),
    })
  }

  /// `expr`, a generic struct's or variant's literal, as one with the type arguments `args`, where
  /// its fields' values can be of those types: `expr` itself where they can't.
  fn with_type_args(
    &mut self,
    expr: TypedDatabaseIdx,
    args: Vec<Ty>,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let TypedExpr::StructInstance {
      name,
      fields,
      args: own,
      ..
    } = self.ty_db.expr(&expr).clone()
    else {
      return expr;
    };
    let of = name.rsplit_once("::").map_or(&*name, |(of, _)| of);
    let params = self.struct_params.get(&*name);
    let params = params.or_else(|| self.struct_params.get(of));
    let (Some(params), Some(declared)) = (params, self.struct_fields.get(&*name)) else {
      return expr;
    };
    let bindings: FxIndexMap<String, Ty> = params.iter().cloned().zip(args.clone()).collect();
    let wanted: Vec<(String, Ty)> = declared
      .iter()
      .map(|(field, ty)| (field.clone(), Self::substitute(ty, &bindings)))
      .collect();
    let mut made = fields.clone();
    for (field, ty) in &wanted {
      if let Some(value) = made.get_mut(field) {
        let written = *self.settled_literals.get(value).unwrap_or(value);
        let converted = self.convert_to(written, ty, span);
        if converted != written {
          *value = converted;
        }
        if !Ty::assignable_from(&self.ty_db.expr(value).ty(), ty) {
          return expr;
        }
      }
    }
    if made == fields {
      return expr;
    }
    // (What isn't said is what it was: the `_` of a `(_, i32)`.)
    let args = args.iter().zip(&own).map(|(a, own)| a.told(own)).collect();
    self.ty_db.alloc(TypedExpr::StructInstance {
      name,
      fields: made,
      args,
      known: None,
    })
  }

  /// `value as ty`: a number converted to another number type.
  pub(super) fn infer_cast(
    &mut self,
    scope: &mut Scope,
    value: &DatabaseIdx,
    ty: &hir::ty::TypeExpr,
    ast: &ast::expr::CastExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let expr = self.infer_value(scope, value, module_map);
    let target = self.resolve_type(ty, module_map);
    if let Some(of) = crate::vectors::vector_of(&target) {
      return self.infer_vector_cast(expr, target, of, ast);
    }
    let to = match target {
      Ty::Number(t, _) if t != NumTy::Any => t,
      Ty::Error => return self.ty_db.alloc(TypedExpr::Error),
      other => {
        let mut d = Diagnostic::error(
          "type::cast",
          format!("cannot convert to `{}` with `as`", other.written()),
          ast.span(),
        )
        .with_primary_label("`as` converts a number to a number type".to_string());
        if other.num_ty() == Some(NumTy::Any) {
          d = d.with_help("name the type to convert to, like `as f64`".to_string());
        }
        self.diagnostics.push(d);
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    let value_ty = match self.ty_db.expr(&expr).ty() {
      Ty::Number(_, v) => Ty::Number(to, v.map(|v| v.cast(to))),
      Ty::Generic => Ty::num(to),
      // One of several number types: each is converted.
      Ty::Union(of) if of.iter().all(|m| matches!(m, Ty::Number(..))) => Ty::num(to),
      Ty::Error => return expr,
      other => {
        let mut d = Diagnostic::error(
          "type::cast",
          format!(
            "cannot convert {} to `{}`",
            crate::english::a(other.written()),
            to
          ),
          ast.span(),
        )
        .with_primary_label("`as` converts a number to another number type".to_string());
        // (There's none of some: 4 `u8`s are too few to be one.)
        let count = crate::vectors::vector_of(&other).map(|(_, count)| count);
        if let Some(count) = count.filter(|count| to.bits() * count >= 128) {
          d = d.with_help(format!(
            "a vector is converted to one of as many numbers: `as {}`",
            crate::vectors::vector_name((to, count))
          ));
        }
        self.diagnostics.push(d);
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    let cast = self.ty_db.alloc(TypedExpr::Cast { expr, ty: value_ty });
    self.kept_casts.insert(cast);
    cast
  }

  /// Whether `expr` is a number written with no type (`1`), whichever the checker made it for
  /// what it met.
  pub fn is_untyped_literal(&self, expr: &TypedDatabaseIdx) -> bool {
    match self.ty_db.expr(expr) {
      TypedExpr::Cast { expr: of, .. } => {
        !self.kept_casts.contains(expr) && self.is_untyped_literal(of)
      }
      expr => expr.ty().is_untyped_number(),
    }
  }

  /// `value as f32x8`: a vector of as many numbers, each made another type.
  fn infer_vector_cast(
    &mut self,
    expr: TypedDatabaseIdx,
    target: Ty,
    (num, count): (NumTy, u32),
    ast: &ast::expr::CastExpr,
  ) -> TypedDatabaseIdx {
    use crate::vectors::{vector_name, vector_of};
    let from = self.ty_db.expr(&expr).ty();
    let label = match (&from, vector_of(&from)) {
      (Ty::Error, _) => return expr,
      (Ty::Generic, _) => return self.ty_db.alloc(TypedExpr::Cast { expr, ty: target }),
      (_, Some((_, have))) if have == count => {
        return self.ty_db.alloc(TypedExpr::Cast { expr, ty: target });
      }
      (_, Some((_, have))) => format!(
        "one has {} numbers and the other {}: `as` keeps how many there are",
        have, count
      ),
      _ => "`as` converts a vector to one of as many numbers".to_string(),
    };
    let title = format!(
      "cannot convert {} to `{}`",
      crate::english::a(from.written()),
      target.written()
    );
    let mut d = Diagnostic::error("type::cast", title, ast.span()).with_primary_label(label);
    match (&from, vector_of(&from)) {
      (_, Some((_, have))) if have > count => {
        d = d.with_help("`low()` and `high()` give the halves of a vector".to_string());
      }
      (_, Some(_)) => {
        d = d.with_help("`a.join(b)` makes one vector of two".to_string());
      }
      (Ty::Number(..), _) => {
        d = d.with_help(format!(
          "make a vector of the number: `{}::splat(...)`",
          vector_name((num, count))
        ));
      }
      _ => {}
    }
    self.diagnostics.push(d);
    self.ty_db.alloc(TypedExpr::Error)
  }

  /// Numbers of types that don't mix (`i32 + f64`).
  pub(super) fn push_number_mismatch(&mut self, a: NumTy, b: NumTy, ast: &ast::expr::BinaryExpr) {
    let name = |t: NumTy| crate::typed_hir::settled(t).name();
    self.diagnostics.push(
      Diagnostic::error(
        "type::number_mismatch",
        format!("`{}` and `{}` don't mix", name(a), name(b)),
        ast.span(),
      )
      .with_primary_label(format!(
        "{} and {}",
        crate::english::a(name(a)),
        crate::english::a(name(b))
      ))
      .with_help(format!(
        "convert one side with `as`, like `x as {}`",
        name(if b.is_float() || a.is_flexible() {
          b
        } else {
          a
        })
      )),
    );
  }

  /// `lhs << rhs` or `lhs >> rhs` for two numbers: the left side's type, the amount any
  /// integer type. An amount known to be out of range is reported.
  fn shift_ty(
    &mut self,
    op: &hir::BinaryOp,
    (a, va): (NumTy, Option<Num>),
    (b, vb): (NumTy, Option<Num>),
    ast: &ast::expr::BinaryExpr,
  ) -> Ty {
    let sym = super::ops::hir_op_text(op);
    for t in [a, b] {
      if !t.is_int() {
        self.push_not_integer(&sym, t, ast.span());
        return Ty::Error;
      }
    }
    let arith = if matches!(op, hir::BinaryOp::Shl) {
      Arith::Shl
    } else {
      Arith::Shr
    };
    let amount_span = ast.rhs().map(|e| e.span()).unwrap_or_else(|| ast.span());
    if let Some(Num::Int(n)) = vb {
      if !(0..crate::typed_hir::shift_limit(a)).contains(&n) {
        self.push_shift_amount(a, n, amount_span);
        return Ty::Error;
      }
    }
    let (Some(x), Some(y)) = (va, vb) else {
      return Ty::num(crate::typed_hir::settled(a));
    };
    match x.arith(arith, y, a) {
      Ok(v) => Ty::Number(a, Some(v)),
      Err(NumError::Overflow) => {
        self.push_overflow(a, ast.span());
        Ty::Error
      }
      Err(_) => Ty::Error,
    }
  }

  /// A bitwise operator (`sym`) on a number of type `t` that isn't an integer.
  pub(super) fn push_not_integer(&mut self, sym: &str, t: NumTy, span: TextRange) {
    let (label, help) = if t == NumTy::Any {
      (
        "a `number` may be a float".to_string(),
        "convert it to an integer type first, like `x as u32`".to_string(),
      )
    } else {
      (
        format!(
          "this is {}",
          crate::english::a(crate::typed_hir::settled(t).name())
        ),
        "convert it to an integer type first, like `x as i64`".to_string(),
      )
    };
    self.diagnostics.push(
      Diagnostic::error("type::operand", format!("`{}` needs integers", sym), span)
        .with_primary_label(label)
        .with_help(help),
    );
  }

  /// A shift by `n`, which a value of type `t` can't be shifted by.
  pub(super) fn push_shift_amount(&mut self, t: NumTy, n: i128, span: TextRange) {
    let limit = crate::typed_hir::shift_limit(t);
    let what = if t == NumTy::Int {
      "a whole number".to_string()
    } else {
      crate::english::a(t.name())
    };
    self.diagnostics.push(
      Diagnostic::error("type::shift_amount", format!("cannot shift by {}", n), span)
        .with_primary_label(format!("{} shifts by 0 to {}", what, limit - 1)),
    );
  }

  pub(super) fn push_overflow(&mut self, t: NumTy, span: TextRange) {
    let label = if t.is_flexible() {
      "too large for any number type".to_string()
    } else {
      let (lo, hi) = t.int_range();
      format!("{} holds {} to {}", crate::english::a(t.name()), lo, hi)
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::overflow",
        format!("this overflows `{}`", crate::typed_hir::settled(t)),
        span,
      )
      .with_primary_label(label)
      .with_help("use a wider type, like `i64`, with `as`".to_string()),
    );
  }

  pub(super) fn push_divide_by_zero(&mut self, span: TextRange) {
    self.diagnostics.push(
      Diagnostic::error(
        "type::divide_by_zero",
        "this divides an integer by zero".to_string(),
        span,
      )
      .with_primary_label("dividing by zero stops the program".to_string()),
    );
  }

  pub(super) fn push_out_of_range(&mut self, v: Num, t: NumTy, span: TextRange) {
    let label = if t.is_int() {
      let (lo, hi) = t.int_range();
      match v {
        Num::Float(_) => format!("{} holds whole numbers", crate::english::a(t.name())),
        Num::Int(_) => format!("{} holds {} to {}", crate::english::a(t.name()), lo, hi),
      }
    } else {
      format!("{} holds floats", crate::english::a(t.name()))
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::number_range",
        format!(
          "`{}` doesn't fit in {}",
          v.text(),
          crate::english::a(t.name())
        ),
        span,
      )
      .with_primary_label(label),
    );
  }
}
