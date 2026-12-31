//! Calls that go by the types a function is written with (docs/design/written-types.md).
//!
//! A call is checked by checking its function's body with what it's given. If all of the
//! function's types are written, that finds what they say already, so once its definition is
//! found to give what's written, a call of it only looks at the types.
//!
//! Unless everything given is known: the call is then followed, to work out what it gives.

use super::*;
use crate::scope::Standing;

/// Whether calls are all followed, whatever is written (`DS_FOLLOW_ALL=1`): what's compiled should
/// do the same with it.
fn follows_all() -> bool {
  static ALL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
  *ALL.get_or_init(|| {
    std::env::var_os("DS_FOLLOW_ALL").is_some_and(|all| !all.is_empty() && all != "0")
  })
}

/// Something that a function's body uses before it has a definition.
#[derive(Debug, Clone)]
pub(super) enum Need {
  /// A function further down, or one whose body this is in.
  Function(Rc<Later>),
  /// A method of an impl that's being checked: its trait, the type it's for, and its name.
  Method(String, String, String),
}

impl Need {
  fn is(&self, other: &Need) -> bool {
    match (self, other) {
      (Need::Function(a), Need::Function(b)) => Rc::ptr_eq(a, b),
      (Need::Method(a, b, c), Need::Method(d, e, f)) => a == d && b == e && c == f,
      _ => false,
    }
  }
}

/// A function whose body is being checked, and what's noted of it.
#[derive(Debug, Default)]
pub(super) struct Checking {
  /// What it's named by before it has a definition, if it has a name.
  own: Option<Rc<Later>>,
  params: Vec<TypedDatabaseIdx>,
  /// Whether all of those say their types. If not, what isn't known in it may be when it's called.
  is_typed: bool,
  needs: Vec<Need>,
  /// Whether something's used in it that isn't known until that has a definition, so that it may be wrong
  /// though nothing was said of it: `f a(n: i32): i32 = if a > n { 1 } else { 2 }`.
  unsure: bool,
}

impl TyCheck {
  /// Whether the types that a function with these `params` is written with, and the result `ret`
  /// it's declared to give, are all there is to know for a call of it.
  pub(super) fn is_all_written(
    &self,
    params: &FxIndexMap<String, TypedDatabaseIdx>,
    ret: &Ty,
  ) -> bool {
    let written = params.iter().all(|(name, param)| {
      // (An `impl` says what its `self` is.)
      (self.annotated_params.contains(param) || name == "self")
        && !self.generic_param_types.contains_key(param)
        && self.says_all(&self.ty_db.expr(param).ty())
        && Self::is_looked_into(&self.ty_db.expr(param).ty())
    });
    written && self.is_result_written(ret)
  }

  /// Whether the written type `ret` is all there is to know of what's given back. A shape says what a value
  /// has at least, so that may have more. And a function that's given back is looked into where it's called.
  fn is_result_written(&self, ret: &Ty) -> bool {
    let more = |part: &Ty| matches!(part, Ty::Object(_) | Ty::Function { .. });
    self.says_all(ret) && !ret.any_part(&more)
  }

  /// What a call, with `args`, of a function further down gives (a task, for an async one), if it goes by the
  /// types that the function `value` is written with. It isn't checked ahead then, but where it's defined: what
  /// calls it needs it, so if it isn't sure to give that, neither is what does.
  ///
  /// Where checking it ahead for this call may find something wrong, it doesn't.
  pub(super) fn gives_as_written_ahead(
    &mut self,
    value: &DatabaseIdx,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let hir_db = Rc::clone(&self.hir_db);
    let Expr::Function {
      param_types,
      type_params,
      ret: Some(ret),
      ..
    } = hir_db.get_expr(value)
    else {
      return None;
    };
    let looks_ahead = self.looks_ahead || follows_all();
    if !type_params.is_empty() || param_types.len() != args.len() || looks_ahead {
      return None;
    }
    let is_known = |arg: &TypedDatabaseIdx| self.is_all_known(&self.ty_db.expr(arg).ty_ref());
    if !args.is_empty() && args.iter().all(is_known) {
      return None;
    }
    // (What's wrong with a type is said where it's written.)
    let reported = self.diagnostics.bundle.items.len();
    let mut written = |ty: &hir::ty::TypeExpr| self.resolve_type(ty, module_map);
    let params: Option<Vec<Ty>> = (param_types.iter())
      .map(|ty| ty.as_ref().map(&mut written))
      .collect();
    let gives = written(ret);
    self.diagnostics.bundle.items.truncate(reported);
    let params = params?;
    let holds_function = |ty: &Ty| ty.any_part(&|part| matches!(part, Ty::Function { .. }));
    let says_all = |ty: &Ty| self.says_all(ty) && !holds_function(ty);
    let fit = |(param, arg): (&Ty, &TypedDatabaseIdx)| {
      let given = self.ty_db.expr(arg).ty();
      let is_known = !given.has_unknown() || self.tells_all(&given);
      is_known && self.conforms(&given, param, module_map)
    };
    let goes = params.iter().all(says_all)
      && self.is_result_written(&gives)
      && params.iter().zip(args).all(fit);
    self.went_ahead += usize::from(goes);
    goes.then_some(gives)
  }

  /// Checks `body`, of a function that's written to give `ret`. If there's something wrong with it, and calls in
  /// it went by the written types of functions further down, that may be why: one that never gives anything
  /// isn't as it's written. So it's then checked again, with those checked ahead.
  pub(super) fn infer_body_with_ahead(
    &mut self,
    type_params: &FxIndexMap<String, Ty>,
    scope: &mut Scope,
    body: &DatabaseIdx,
    ret: Option<&hir::ty::TypeExpr>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, Ty) {
    let went_ahead = self.went_ahead;
    let reported = self.diagnostics.bundle.items.len();
    let errors = self.diagnostics.errors_found;
    let (shadows, logged) = (self.local_shadows, self.ahead_log.len());
    let checked = self.infer_body_with(type_params, scope, body, module_map);
    if self.went_ahead == went_ahead {
      return checked;
    }
    // (Those that were said: some checks are only to see.)
    let said = &self.diagnostics.bundle.items[reported..];
    let is_wrong = said.iter().any(|d| d.is_error()) || {
      let reported = self.diagnostics.bundle.items.len();
      let before = self.diagnostics.errors_found;
      let written = ret.map(|ret| self.resolve_type(ret, module_map));
      self.diagnostics.bundle.items.truncate(reported);
      self.diagnostics.errors_found = before;
      let is_async = self.ty_db.contains_await(&checked.0);
      written.is_some_and(|written| {
        let written = match written {
          Ty::Task(value) if is_async => *value,
          written => written,
        };
        !Self::mentions_param(&written) && !self.conforms(&checked.1, &written, module_map)
      })
    };
    if !is_wrong {
      return checked;
    }
    self.diagnostics.bundle.items.truncate(reported);
    self.diagnostics.errors_found = errors;
    self.local_shadows = shadows;
    self.forget_ahead_since(logged);
    let looks_ahead = std::mem::replace(&mut self.looks_ahead, true);
    let checked = self.infer_body_with(type_params, scope, body, module_map);
    self.looks_ahead = looks_ahead;
    checked
  }

  /// Whether `given_do` looks into each function that a parameter of the type `ty` is given. It does into one
  /// that's the whole parameter, and not into one inside another value (`{ by: f(i32): i32 }`, `[f(i32): i32]`),
  /// or one that such a function is called with (`f(f(i32): i32): i32`).
  fn is_looked_into(ty: &Ty) -> bool {
    let holds_one = |ty: &Ty| ty.any_part(&|part| matches!(part, Ty::Function { .. }));
    match ty {
      Ty::Function { params, .. } => !params.iter().any(holds_one),
      ty => !holds_one(ty),
    }
  }

  /// Whether the written type `ty` leaves nothing out. `number` does: it's any number type, and what's
  /// given back is the one that was given. So does a function's type that doesn't say what it gives.
  fn says_all(&self, ty: &Ty) -> bool {
    !ty.any_part(&|part| match part {
      Ty::Number(num, _) => *num == NumTy::Any,
      Ty::Instance(name, args, _) => !self.has_all_args(name, args),
      Ty::Function { ret: None, .. } => true,
      Ty::Object(None) | Ty::Param(_) | Ty::Generic | Ty::Error => true,
      _ => false,
    })
  }

  /// Whether `args` are given for each type parameter of the struct `name`.
  fn has_all_args(&self, name: &str, args: &[Ty]) -> bool {
    args.len() == self.struct_params.get(name).map_or(0, Vec::len)
  }

  /// Whether the type `ty` that a body was found to give says what every part of the value is. A part
  /// that isn't there needn't be: a `Result::Ok<i32, _>` has no error.
  pub(super) fn tells_all(&self, ty: &Ty) -> bool {
    let all = |ty: &Ty| self.tells_all(ty);
    match ty {
      Ty::Instance(name, args, _) => {
        let params = self.struct_params.get(&**name).into_iter().flatten();
        let mut params = params.enumerate();
        params.all(|(at, param)| {
          // (A variant that holds nothing may leave them out: `Option::None`.)
          args.get(at).is_some_and(all) || !self.holds_a(name, param)
        })
      }
      Ty::Array(ArrayTy::Of(element)) => all(element),
      Ty::Array(ArrayTy::Elements(elements)) => elements.iter().all(all),
      Ty::Object(Some(fields)) => fields.values().all(all),
      Ty::Tuple(elements) => elements.iter().all(all),
      Ty::Union(members) => members.iter().all(all),
      Ty::Task(value) | Ty::Channel(value) => all(value),
      Ty::Map(key, value) => all(key) && all(value),
      Ty::Object(None) | Ty::Function { .. } | Ty::Param(_) | Ty::Generic | Ty::Error => false,
      Ty::Number(..) | Ty::String(_) | Ty::Bytes(_) | Ty::Boolean(_) => true,
      Ty::Trait(_) | Ty::Host(_) | Ty::Void | Ty::Never => true,
    }
  }

  /// Whether a field of the struct `name` is of its type parameter `param`, or of something of that.
  fn holds_a(&self, name: &str, param: &str) -> bool {
    self.declared_fields(name).is_none_or(|fields| {
      let is_param = |part: &Ty| matches!(part, Ty::Param(name) if **name == *param);
      fields.iter().any(|(_, ty)| ty.any_part(&is_param))
    })
  }

  /// What a call of `function` with these `args` gives (for an async one, the value), if it goes by
  /// what's written.
  pub(super) fn gives_as_written(
    &mut self,
    scope: &Scope,
    function: &TypedDatabaseIdx,
    args: &FxIndexMap<String, TypedDatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Ty> {
    let gives = self.written_results.get(function)?.clone();
    let is_known = |arg: &TypedDatabaseIdx| {
      let ty = self.ty_db.expr(arg).ty_ref();
      match &*ty {
        Ty::Function { .. } => self.function_defs_of(scope, *arg, 0).is_some(),
        ty => self.is_all_known(ty),
      }
    };
    if args.values().all(is_known) || follows_all() {
      return None;
    }
    let goes = self.is_ready(scope, function) && self.given_do(scope, function, args, module_map);
    goes.then_some(gives)
  }

  /// Whether each function in `args`, given to `function`, is sure to do for the type its parameter is
  /// written with. It's checked for the arguments which that says it's called with, in place of the calls of it
  /// in the body of `function`: that notes what it needs. If anything's wrong with it, so that `function` is
  /// followed, that's what says so.
  fn given_do(
    &mut self,
    scope: &Scope,
    function: &TypedDatabaseIdx,
    args: &FxIndexMap<String, TypedDatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let TypedExpr::FunctionDef(FunctionDef { params, .. }) = self.ty_db.expr(function) else {
      return true;
    };
    let mut given = Vec::new();
    for (name, arg) in args {
      let Some(param) = params.get(name).filter(|param| *param != arg) else {
        continue;
      };
      if let Ty::Function { params, ret } = self.ty_db.expr(param).ty() {
        given.push((*arg, params, ret));
      }
    }
    given.into_iter().all(|(arg, params, ret)| {
      let wanted = ret.as_deref().unwrap_or(&Ty::Generic);
      let does = |checker: &Self, gives: &Ty| {
        checker.tells_all(gives) && checker.conforms(gives, wanted, module_map)
      };
      match self.function_defs_of(scope, arg, 0) {
        Some(defs) => defs.into_iter().all(|def| {
          let gives = self.result_for(scope, def, &params, module_map);
          gives.is_some_and(|gives| does(self, &gives))
        }),
        // A parameter, which nothing here can look into, is what its written type says. The type of any other
        // (`pick(by)`) was worked out, without looking into all that it may do.
        None if self.is_written_param(scope, arg) => match &*self.ty_db.expr(&arg).ty_ref() {
          Ty::Function { ret: Some(ret), .. } => does(self, ret),
          _ => false,
        },
        None => false,
      }
    })
  }

  /// Whether `arg` is a parameter whose type is written, or a name for one.
  fn is_written_param(&self, scope: &Scope, arg: TypedDatabaseIdx) -> bool {
    let is_param = |idx| self.annotated_params.contains(&idx);
    is_param(arg) || self.referent_of(scope, arg).is_some_and(is_param)
  }

  /// Whether all of a value of type `ty` is known: each number, string and boolean in it, and each field
  /// and element. ([`Ty::has_value`] is so for an array of a known length whose elements aren't.)
  fn is_all_known(&self, ty: &Ty) -> bool {
    let all = |ty: &Ty| self.is_all_known(ty);
    match ty {
      Ty::Number(_, value) => value.is_some(),
      Ty::String(value) => value.is_some(),
      Ty::Bytes(value) => value.is_some(),
      Ty::Boolean(value) => value.is_some(),
      Ty::Array(ArrayTy::Elements(elements)) => elements.iter().all(all),
      Ty::Tuple(elements) => elements.iter().all(all),
      Ty::Object(Some(fields)) => fields.values().all(all),
      Ty::Instance(_, _, Some(fields)) => fields.values().all(all),
      // One without fields (`Option::None`) is what its type says.
      Ty::Instance(name, _, None) => self.declared_fields(name).is_some_and(Vec::is_empty),
      _ => false,
    }
  }

  /// Whether all that `function` needs is defined when it's called from `scope`, and nothing's unsure of it
  /// or those. If not, it may use a `let` that has no value yet:
  ///
  /// ```text
  /// f twice(n: i32): i32 = more(n) * 2
  /// print(twice(input.n))
  /// let by = input.n
  /// f more(n: i32): i32 = n + by
  /// ```
  ///
  /// The call is followed then, which finds what's used too early, or wrongly.
  fn is_ready(&mut self, scope: &Scope, function: &TypedDatabaseIdx) -> bool {
    if !self.needs.contains_key(function) {
      return true;
    }
    let mut looked_at = vec![*function];
    let (mut at, mut later, mut for_good) = (0, Vec::new(), true);
    while let Some(function) = looked_at.get(at) {
      at += 1;
      for need in self.needs.get(function).into_iter().flatten() {
        let standing = match need {
          Need::Function(function) => scope.standing(function),
          Need::Method(of, name, method) => {
            let key = (of.clone(), name.clone(), method.clone());
            match self.trait_impl_methods.get(&key) {
              Some(def) => Standing::Defined(*def),
              None if self.checking.is_empty() => Standing::TooEarly,
              None => Standing::Later,
            }
          }
        };
        let def = match standing {
          Standing::Defined(def) => def,
          Standing::Ahead(def) => {
            for_good = false;
            def
          }
          Standing::Later => {
            later.push(need.clone());
            continue;
          }
          Standing::TooEarly => return false,
        };
        if self.unsure.contains(&def) || self.isnt_as_written(&def) {
          return false;
        }
        if self.needs.contains_key(&def) && !looked_at.contains(&def) {
          looked_at.push(def);
        }
      }
    }
    if later.is_empty() && for_good {
      for function in &looked_at {
        self.needs.remove(function);
      }
    }
    for need in later {
      self.note_needed(need);
    }
    true
  }

  /// Whether calls of the function `def` from above it may have gone by its written types, and it isn't sure
  /// to give what's written.
  fn isnt_as_written(&self, def: &TypedDatabaseIdx) -> bool {
    let TypedExpr::FunctionDef(FunctionDef { params, ty, .. }) = self.ty_db.expr(def) else {
      return false;
    };
    let never = |ty: &Ty| matches!(ty, Ty::Never);
    let never_gives = matches!(ty, Ty::Function { ret: Some(ret), .. } if ret.any_part(&never));
    let declared = self.declared_ret_types.get(def);
    !self.written_results.contains_key(def)
      && !never_gives
      && declared.is_some_and(|ret| self.is_all_written(params, ret))
  }

  /// Starts noting what's found of a function while its body is checked, until [`TyCheck::end_checking`].
  pub(super) fn start_checking(
    &mut self,
    own: Option<Rc<Later>>,
    params: &FxIndexMap<String, TypedDatabaseIdx>,
  ) {
    let is_typed =
      |(name, param): (&String, _)| name == "self" || self.annotated_params.contains(param);
    self.checking.push(Checking {
      own,
      params: params.values().copied().collect(),
      is_typed: params.iter().all(is_typed),
      ..Checking::default()
    });
    // (It may never be called.)
    self.undecided += 1;
  }

  /// Keeps what was noted of the function `idx`, whose body has been checked in `scope`. Whether nothing's
  /// unsure of it.
  pub(super) fn end_checking(&mut self, scope: &Scope, idx: TypedDatabaseIdx) -> bool {
    self.undecided -= 1;
    let Some(Checking {
      mut needs, unsure, ..
    }) = self.checking.pop()
    else {
      return true;
    };
    // (Its own functions have a definition, or nothing here knows them.)
    needs.retain(|need| match need {
      Need::Function(later) => scope.has_yet_to_define(later),
      Need::Method(..) => true,
    });
    // The function it's in may call it.
    for need in &needs {
      self.note_needed(need.clone());
    }
    if !needs.is_empty() {
      self.needs.insert(idx, needs);
    }
    if unsure {
      self.note_unsure();
      self.unsure.insert(idx);
    }
    !unsure
  }

  /// Whether something's used in `idx` whose type isn't known, so that what's wrong with how it is may not
  /// have been found. (Not in a function made there: that's followed where it's given its arguments.)
  pub(super) fn uses_unknown(&self, idx: &TypedDatabaseIdx) -> bool {
    let is_known = |ty: &Ty| !ty.has_unknown() || self.tells_all(ty);
    let mut seen = FxHashSet::default();
    // With whether what it gives is used.
    let mut next = vec![(*idx, true)];
    while let Some((idx, is_used)) = next.pop() {
      if !seen.insert(idx) {
        continue;
      }
      let expr = self.ty_db.expr(&idx);
      let is_known = match expr {
        TypedExpr::FunctionDef(_) => continue,
        // What these give is what a part of them does.
        TypedExpr::Block { .. } | TypedExpr::Conditional { .. } | TypedExpr::Match { .. } => true,
        // `Result::Err(why)?` never gives anything.
        TypedExpr::Try { expr, fails, .. } => {
          let is_failure =
            |ty: &Ty| matches!(ty, Ty::Instance(variant, ..) if **variant == **fails);
          let tried = self.ty_db.expr(expr).ty();
          tried.each().iter().all(is_failure) || is_known(&self.ty_db.expr(&idx).ty_ref())
        }
        // A function is looked into where it's called, or given.
        expr if matches!(&*expr.ty_ref(), Ty::Function { .. }) => true,
        _ => is_known(&expr.ty_ref()),
      };
      if is_used && !is_known {
        return true;
      }
      match expr {
        // (What's called is a function. Of a method's, what it's called on counts.)
        TypedExpr::FunctionCall { args, def, .. } => {
          next.extend(args.iter().map(|arg| (*arg, true)));
          if let TypedExpr::ObjectFieldAccess { object, .. } = self.ty_db.expr(def) {
            next.push((*object, true));
          }
        }
        TypedExpr::Block { stmts, .. } => {
          let last = stmts.len().saturating_sub(1);
          next.extend(
            stmts
              .iter()
              .enumerate()
              .filter_map(|(at, stmt)| match stmt {
                TypedStmt::Expr(value) => Some((*value, is_used && at == last)),
                TypedStmt::VariableDef { value, .. } => Some((*value, true)),
                _ => None,
              }),
          );
        }
        expr => next.extend(expr.children().into_iter().map(|part| (part, true))),
      }
    }
    false
  }

  /// Has `check` check another function than the one that's being checked: what's noted meanwhile isn't of
  /// that.
  pub(super) fn beside_checking<T>(&mut self, check: impl FnOnce(&mut Self) -> T) -> T {
    self.checking.push(Checking::default());
    let checked = check(self);
    self.checking.pop();
    checked
  }

  /// Notes that the function being checked, if any, uses `need`, which has no definition yet.
  pub(super) fn note_needed(&mut self, need: Need) {
    if let Some(Checking { needs, .. }) = self.checking.last_mut() {
      if !needs.iter().any(|other| other.is(&need)) {
        needs.push(need);
      }
    }
  }

  /// Notes that something in the function being checked, if any, is only known at a call.
  pub(super) fn note_unsure(&mut self) {
    if let Some(checking) = self.checking.last_mut() {
      checking.unsure = true;
    }
  }

  /// Notes a call, with `args`, of a function whose body is being checked. What it's given is only looked at
  /// once it has a definition, so if that isn't sure to fit, the one that calls it is unsure.
  pub(super) fn note_call_inside(
    &mut self,
    function: &Rc<Later>,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let is_own = |checking: &&Checking| checking.own.iter().any(|own| Rc::ptr_eq(own, function));
    let called = self.checking.iter().rev().find(is_own);
    // (One that leaves out its types is followed.)
    let Some(called) = called.filter(|called| called.is_typed) else {
      return;
    };
    let params = called.params.iter().map(|p| self.ty_db.expr(p).ty());
    let params: Vec<Ty> = params.collect();
    if !self.may_fit(&params, args, module_map) {
      self.note_unsure();
    }
  }

  /// The same for a call of `method`, which has no definition yet or is picked when the program runs, of
  /// `object`: `declared` in an impl that's being checked, if it is.
  pub(super) fn note_call_beside(
    &mut self,
    object: TypedDatabaseIdx,
    method: &str,
    declared: Option<&DeclaredMethod>,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    if self.checking.is_empty() {
      return;
    }
    let object = self.ty_db.expr(&object).ty();
    let types: Vec<Name> = (object.each().iter())
      .filter_map(|ty| match ty {
        Ty::Instance(name, ..) => Some(*name),
        _ => None,
      })
      .collect();
    let Some(declared) = declared else {
      // (Of a value that isn't known at all, nor is what's wrong with it.)
      if !types.is_empty() {
        self.note_unsure();
      }
      return;
    };
    let mut making = self.impls_making.iter().rev();
    let of = making.find(|(_, of, methods)| {
      methods.contains_key(method) && types.iter().all(|t| of.iter().any(|of| **of == **t))
    });
    if let Some((of, all, _)) = of {
      // (A generic struct's `self` has no type yet: it's any of those.)
      let types = match types.is_empty() {
        true => all.clone(),
        false => types.iter().map(|t| t.to_string()).collect(),
      };
      let needs = types
        .into_iter()
        .map(|name| Need::Method(of.clone(), name, method.to_string()));
      for need in needs.collect::<Vec<_>>() {
        self.note_needed(need);
      }
    }
    // (What's wrong with a type is said where the method is defined.)
    let reported = self.diagnostics.bundle.items.len();
    let params = (declared.params.iter().skip(1)).map(|ty| match ty {
      Some(ty) => self.resolve_type(ty, module_map),
      None => Ty::Generic,
    });
    let params: Vec<Ty> = params.collect();
    self.diagnostics.bundle.items.truncate(reported);
    if !self.may_fit(&params, args, module_map) {
      self.note_unsure();
    }
  }

  /// Whether `args` fit parameters of the types `params`, as far as can be told: what isn't known is no
  /// reason to be unsure of a function that's followed for what it's given.
  fn may_fit(
    &self,
    params: &[Ty],
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) -> bool {
    let is_typed = self.checking.last().is_some_and(|d| d.is_typed);
    params.len() == args.len()
      && params.iter().zip(args).all(|(param, arg)| {
        let given = self.ty_db.expr(arg).ty();
        let known = !given.has_unknown() || self.tells_all(&given);
        self.conforms(&given, param, module_map) && (known || !is_typed)
      })
  }

  /// Whether a call of `function` with the body `ret` went by the types the function is written with.
  pub(crate) fn is_by_types(&self, function: &TypedDatabaseIdx, ret: &TypedDatabaseIdx) -> bool {
    self.written_results.contains_key(function)
      && matches!(self.ty_db.expr(ret), TypedExpr::Unresolved)
  }
}
