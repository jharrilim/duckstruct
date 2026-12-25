//! What a channel in a generic function's result carries (docs/design/http-threads.md). `f
//! shared<T>(value: T): Shared<T>` puts `value` in a channel, and what's sent through that later
//! may be another `T`: so `T` can't be only what's known of the first one. In `let s:
//! Shared<[string]> = shared([])` it's what the `let` says, and in `shared(State::Idle)`, any
//! `State`. The argument is given that type before the function's body is checked with it.

use super::held::names_param;
use super::*;

/// Where a value is wanted to be of a type: calls by where they're written, and that type.
pub(super) type WantedResults = FxHashMap<DatabaseIdx, Ty>;

impl TyCheck {
  /// `value` is written where a `ty` is wanted: notes it for the call that gives it, if it's one.
  /// Those noted are added to `noted`.
  pub(super) fn want_result(&mut self, value: &DatabaseIdx, ty: &Ty, noted: &mut Vec<DatabaseIdx>) {
    let hir_db = Rc::clone(&self.hir_db);
    match hir_db.get_expr(value) {
      Expr::FunctionCall { .. } => {
        self.wanted_results.insert(*value, ty.clone());
        noted.push(*value);
      }
      Expr::Array { vals, .. } => {
        if let Ty::Array(array) = ty {
          let element = array.element();
          vals
            .iter()
            .for_each(|v| self.want_result(v, &element, noted));
        }
      }
      Expr::Tuple { vals, .. } => {
        if let Ty::Tuple(tys) = ty {
          let each = vals.iter().zip(tys);
          each.for_each(|(v, ty)| self.want_result(v, ty, noted));
        }
      }
      Expr::Conditional {
        then_branch,
        else_branch,
        ..
      } => {
        self.want_result(then_branch, ty, noted);
        self.want_result(else_branch, ty, noted);
      }
      Expr::Match { cases, .. } => {
        for case in cases {
          self.want_result(&case.body, ty, noted);
        }
      }
      Expr::Block { stmts, .. } => {
        if let Some(Stmt::Expr(last)) = stmts.last() {
          self.want_result(last, ty, noted);
        }
      }
      Expr::Unsafe { body, .. } => self.want_result(body, ty, noted),
      _ => {}
    }
  }

  /// Whether a channel in a `ty` carries something: whether [`TyCheck::want_result`] is of use.
  pub(super) fn has_channel(&self, ty: &Ty, module_map: Option<&ModuleMap<'_>>) -> bool {
    match ty {
      Ty::Array(array) => self.has_channel(&array.element(), module_map),
      Ty::Tuple(tys) => tys.iter().any(|t| self.has_channel(t, module_map)),
      Ty::Instance(name, args, _) if !args.is_empty() => !self
        .carried_of(name, module_map, &mut Vec::new())
        .is_empty(),
      _ => false,
    }
  }

  /// The type parameters of the struct `name` that a channel in it carries, by position.
  fn carried_of(
    &self,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
    within: &mut Vec<String>,
  ) -> Vec<usize> {
    if within.iter().any(|n| n == name) {
      return Vec::new();
    }
    within.push(name.to_string());
    let mut carried = Vec::new();
    for (_, ty) in self.struct_fields_of(name, module_map).unwrap_or_default() {
      self.carried_in(&ty, false, module_map, within, &mut carried);
    }
    within.pop();
    let params = self.params_of(name, module_map);
    (0..params.len())
      .filter(|i| carried.contains(&params[*i]))
      .collect()
  }

  /// The type parameters that a channel in a `ty` carries, or is of, are added to `carried`. `ty`
  /// is itself carried by one, if `is_carried`.
  fn carried_in(
    &self,
    ty: &Ty,
    is_carried: bool,
    module_map: Option<&ModuleMap<'_>>,
    within: &mut Vec<String>,
    carried: &mut Vec<String>,
  ) {
    match ty {
      Ty::Param(name) if is_carried => carried.push(name.to_string()),
      Ty::Channel(ty) => self.carried_in(ty, true, module_map, within, carried),
      Ty::Array(array) => {
        self.carried_in(&array.element(), is_carried, module_map, within, carried)
      }
      Ty::Map(key, value) => {
        self.carried_in(key, is_carried, module_map, within, carried);
        self.carried_in(value, is_carried, module_map, within, carried);
      }
      Ty::Task(ty) => self.carried_in(ty, is_carried, module_map, within, carried),
      Ty::Tuple(_) | Ty::Union(_) => {
        for ty in parts(ty) {
          self.carried_in(ty, is_carried, module_map, within, carried);
        }
      }
      Ty::Instance(name, args, _) => {
        let of_its_own = match is_carried {
          true => Vec::new(),
          false => self.carried_of(name, module_map, within),
        };
        for (i, ty) in args.iter().enumerate() {
          let is_carried = is_carried || of_its_own.contains(&i);
          self.carried_in(ty, is_carried, module_map, within, carried);
        }
      }
      _ => {}
    }
  }

  /// `args`, of the call at `call` (and written at `hirs`) of `callee`, each of the type that a
  /// channel in the result is to carry, where the function says that's the argument's.
  pub(super) fn as_carried(
    &mut self,
    scope: &Scope,
    call: Option<DatabaseIdx>,
    callee: TypedDatabaseIdx,
    hirs: &[DatabaseIdx],
    args: Vec<TypedDatabaseIdx>,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<TypedDatabaseIdx> {
    let wanted = call.and_then(|call| self.wanted_results.get(&call).cloned());
    let function = self.referent_of(scope, callee).unwrap_or(callee);
    let Some((written, _)) = self.generic_ret_types.get(&function).cloned() else {
      return args;
    };
    let TypedExpr::FunctionDef(FunctionDef { params, .. }) = self.ty_db.expr(&function) else {
      return args;
    };
    let formals: Vec<TypedDatabaseIdx> = params.values().copied().collect();
    let mut carried = Vec::new();
    self.carried_in(&written, false, module_map, &mut Vec::new(), &mut carried);
    if carried.is_empty() || formals.len() != args.len() {
      return args;
    }
    let mut bindings = FxIndexMap::default();
    if let Some(wanted) = wanted.filter(|w| !w.has_unknown() && !names_param(w)) {
      Self::bind_params(&written, &wanted, &mut bindings);
    }
    let mut typed = Vec::with_capacity(args.len());
    for ((formal, arg), at) in formals.iter().zip(args).zip(hirs) {
      let param = match self.generic_param_types.get(formal) {
        Some(Ty::Param(name)) if carried.iter().any(|c| c == name.as_str()) => name.to_string(),
        _ => {
          typed.push(arg);
          continue;
        }
      };
      let known = self.ty_db.expr(&arg).ty().deconst();
      let ty = match bindings.get(&param) {
        Some(ty) => ty.clone(),
        None => self.any_like(scope, at, arg, &known, module_map),
      };
      typed.push(self.as_any(arg, *at, known, ty));
    }
    typed
  }

  /// What another value like `arg` (written at `at`) may be, which is `known` to be more: what it's
  /// declared, or any variant of its enum. In a body that's checked again for a call, what it was
  /// when the function's definition was.
  fn any_like(
    &mut self,
    scope: &Scope,
    at: &DatabaseIdx,
    arg: TypedDatabaseIdx,
    known: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Ty {
    let says = |ty: &Ty| {
      !ty.has_unknown() && !is_open(ty) && !names_param(ty) && !Self::mentions_trait_anywhere(ty)
    };
    if self.held.following {
      if let Some(ty) = self.carried.get(at) {
        return ty.clone();
      }
    }
    let ty = match self.may_be(scope, arg).map(|ty| ty.deconst()) {
      Some(declared) if says(&declared) => declared,
      _ => self.any_variant(known, module_map),
    };
    if !self.held.following && says(&ty) {
      self.carried.insert(*at, ty.clone());
    }
    ty
  }

  /// `ty`, with any variant of the same enum wherever it has one.
  fn any_variant(&self, ty: &Ty, module_map: Option<&ModuleMap<'_>>) -> Ty {
    let each = |tys: &[Ty]| {
      let tys = tys.iter().map(|t| self.any_variant(t, module_map));
      tys.collect::<Vec<_>>()
    };
    match ty {
      Ty::Union(tys) => Ty::union(each(tys)),
      Ty::Tuple(tys) => Ty::Tuple(each(tys).into()),
      Ty::Array(array) if !ty.is_empty_array() => {
        Ty::array_of(self.any_variant(&array.element(), module_map))
      }
      Ty::Map(key, value) => Ty::Map(key.clone(), Box::new(self.any_variant(value, module_map))),
      Ty::Instance(name, args, _) => match self.enum_of_variant(ty) {
        Some(of) => {
          // (`Option::None` says nothing of what an `Option` is of.)
          let mut args = each(args);
          args.resize(self.params_of(name, module_map).len(), Ty::Generic);
          self.enum_ty(of, &args)
        }
        None => Ty::Instance(*name, each(args), None),
      },
      _ => ty.clone(),
    }
  }

  /// `arg`, which is `known` to be a type that's part of `ty`, as any `ty`.
  fn as_any(
    &mut self,
    arg: TypedDatabaseIdx,
    at: DatabaseIdx,
    known: Ty,
    ty: Ty,
  ) -> TypedDatabaseIdx {
    let span = self.hir_db.get_expr(&at).span();
    if ty.has_unknown() || is_open(&ty) {
      // (What isn't known at all is a parameter, which a call will say.)
      if ty != Ty::Generic && self.type_param_scope.is_empty() {
        self.diagnostics.push(
          Diagnostic::error(
            "type::channel",
            "this doesn't say what else may take its place".to_string(),
            span,
          )
          .with_primary_label(format!("a `{}` of what?", ty.written()))
          .with_help(
            "say it where it's kept: `let names: Shared<[string]> = shared([])`".to_string(),
          ),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
      return arg;
    }
    let arg = self.convert_to(arg, &ty, span);
    let now = self.ty_db.expr(&arg).ty().deconst();
    // (Even one that's known to be no more than a `ty` here may be, in a version of the function
    // made for a call: a `State` that was given a `State::Idle`.)
    let is_simple = matches!(
      known,
      Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) | Ty::Bytes(_)
    );
    let is_function = matches!(known, Ty::Function { .. });
    if is_function || (is_simple && now == ty) || !Ty::assignable_from(&now, &ty) {
      return arg;
    }
    self.ty_db.alloc(TypedExpr::Cast { expr: arg, ty })
  }
}

/// The types in a tuple's or a union's.
fn parts(ty: &Ty) -> &[Ty] {
  match ty {
    Ty::Tuple(tys) => tys,
    Ty::Union(tys) => tys,
    _ => &[],
  }
}

/// Whether an array or a map in `ty` has nothing in it to say what it's of.
fn is_open(ty: &Ty) -> bool {
  match ty {
    _ if ty.is_empty_array() || ty.has_open_map() => true,
    Ty::Array(array) => is_open(&array.element()),
    Ty::Tuple(_) | Ty::Union(_) => parts(ty).iter().any(is_open),
    Ty::Map(_, value) => is_open(value),
    Ty::Instance(_, args, _) => args.iter().any(is_open),
    Ty::Object(Some(fields)) => fields.values().any(is_open),
    _ => false,
  }
}
