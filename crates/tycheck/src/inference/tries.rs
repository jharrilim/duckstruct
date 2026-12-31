//! `?` (see docs/design/errors.md): `x?` is a `Result`'s `Ok` value (an `Option`'s `Some`
//! value), or else its `Err` (`None`) returned from the function. A function containing
//! `?` gives a `Result<T, E>` (`Option<T>`), its result wrapped in `Ok` (`Some`), where `E`
//! is the union of what its `?`s can return. At the top level, an error's `message()` is
//! printed and the program ends with status 1.

use diagnostics::Diagnostic;

use super::*;
use crate::typed_hir::TryKind;

/// What the `?`s of one function (or of the top level) take apart.
#[derive(Debug, Default)]
pub(crate) struct TryScope {
  kind: Option<TryKind>,
  /// What the `Result` (or `Option`) they're on is called.
  name: String,
  /// What the `?`s can return, for a `Result`.
  errors: Vec<Ty>,
  top_level: bool,
}

impl TryScope {
  pub(crate) fn top_level() -> Self {
    Self {
      top_level: true,
      ..Self::default()
    }
  }
}

impl TyCheck {
  pub(super) fn infer_try(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    ast: &ast::expr::TryExpr,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let inner = self.infer_expr(scope, expr, module_map);
    let inner_ty = self.ty_db.expr(&inner).ty();
    if matches!(inner_ty, Ty::Error) {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let Some((kind, name, value, error)) = self.try_parts(&inner_ty) else {
      let mut d = Diagnostic::error(
        "type::try",
        "`?` needs a `Result` or an `Option`".to_string(),
        self.hir_db.get_expr(expr).span(),
      );
      d = match inner_ty {
        // `x?` where `x` is an unannotated parameter: the function's JavaScript is made
        // from its definition, which must know which it is.
        Ty::Generic => d
          .with_primary_label("its type isn't known here".to_string())
          .with_help("annotate it, for example `r: Result<T, E>`".to_string()),
        Ty::Task(_) => d
          .with_primary_label(format!("this is {}", crate::english::a(inner_ty.written())))
          .with_help("await it first: `x.await?`".to_string()),
        _ => d.with_primary_label(format!("this is {}", crate::english::a(inner_ty.written()))),
      };
      self.diagnostics.push(d);
      return self.ty_db.alloc(TypedExpr::Error);
    };
    // A call worked out at compile time may give just the `Ok` it reached: the error type
    // is the function's declared one.
    let error = match (&error, self.ty_db.expr(&inner)) {
      (Ty::Generic, TypedExpr::FunctionCall { def, .. }) => self
        .declared_ret_types
        .get(def)
        .and_then(|ty| self.try_parts(ty))
        .filter(|(k, n, _, _)| *k == kind && *n == name)
        .map(|(_, _, _, e)| e)
        .unwrap_or(error),
      _ => error,
    };
    let question = ast.question_span();
    let top_level = self.try_scopes.last().is_some_and(|s| s.top_level);
    let Some(try_scope) = self.try_scopes.last_mut() else {
      return self.ty_db.alloc(TypedExpr::Error);
    };
    match try_scope.kind {
      // Each top-level `?` ends the program on its own, so they needn't agree.
      _ if top_level => {}
      Some(k) if k != kind => {
        self.diagnostics.push_labeled(
          "type::try",
          "one function can't use `?` on both a `Result` and an `Option`".to_string(),
          question,
          format!(
            "this `?` is on {}",
            if kind == TryKind::Result {
              "a `Result`"
            } else {
              "an `Option`"
            }
          ),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
      Some(_) if try_scope.name != name => {
        let what = if kind == TryKind::Result {
          "Result"
        } else {
          "Option"
        };
        let whose = |n: &str| {
          if n == self.hir_db.prelude_name(what) {
            "the prelude's"
          } else {
            "a file's own"
          }
        };
        self.diagnostics.push_labeled(
          "type::try",
          format!("one function can't use `?` on two kinds of `{}`", what),
          question,
          format!(
            "this `?` is on {} `{}`, the one before on {}",
            whose(&name),
            what,
            whose(&try_scope.name)
          ),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
      _ => {
        try_scope.kind = Some(kind);
        try_scope.name.clone_from(&name);
      }
    }
    if kind == TryKind::Result {
      try_scope.errors.push(error.clone());
    }
    // At the top level an error is reported: it needs a message.
    if top_level {
      match kind {
        TryKind::Option => {
          self.diagnostics.push_labeled(
            "type::try",
            "`?` on an `Option` at the top level has no error to report".to_string(),
            question,
            "here a `None` would end the program".to_string(),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
        TryKind::Result => {
          let name = self.hir_db.prelude_name("Error");
          let hidden = name != "Error";
          let error_trait = Ty::Trait(name.into());
          if !matches!(error, Ty::Generic) && !self.fits(&error, &error_trait) {
            let (whose, help) = if hidden {
              (
                "the prelude's `Error`",
                "this file's own `Error` hides the prelude's: rename it, then implement \
                 the prelude's for this type"
                  .to_string(),
              )
            } else {
              (
                "`Error`",
                format!(
                  "implement `Error` for it: `impl Error for {} {{ f message(self) = ... }}`",
                  error.written()
                ),
              )
            };
            self.diagnostics.push(
              Diagnostic::error(
                "type::try",
                format!(
                  "`?` at the top level can't report `{}`: it doesn't implement {}",
                  error.written(),
                  whose
                ),
                question,
              )
              .with_primary_label("an error here ends the program with its message".to_string())
              .with_help(help),
            );
            return self.ty_db.alloc(TypedExpr::Error);
          }
        }
      }
    }
    // The failing variant is told apart when the program runs.
    let fails = match kind {
      TryKind::Result => format!("{}::Err", name),
      TryKind::Option => format!("{}::None", name),
    };
    self.tested_structs.insert(fails.clone());
    // What comes after it in the function may not run, then.
    let goes_on = |ty: &Ty| matches!(ty, Ty::Instance(variant, ..) if **variant != *fails);
    self.undecided += usize::from(!inner_ty.each().iter().all(goes_on));
    self.ty_db.alloc(TypedExpr::Try {
      expr: inner,
      fails,
      top_level,
      ty: value,
    })
  }

  /// Which of `Result` and `Option` the enum variant `variant` is of, and what that's
  /// called: the prelude's, or a file's own with the same variants.
  fn try_family<'v>(&self, variant: &'v str) -> Option<(TryKind, &'v str)> {
    let (name, _) = variant.split_once("::")?;
    let kind = match self.hir_db.tried_enum(name)? {
      "Result" => TryKind::Result,
      _ => TryKind::Option,
    };
    Some((kind, name))
  }

  /// A `Result`'s (or `Option`'s) parts, from its type: which it is and what it's called,
  /// the `Ok` (`Some`) value's type, and the `Err`'s error type. `None` if it's neither.
  /// Branches can each give an `Ok` of their own (`Ok<number> | Ok<string>`): any of them.
  fn try_parts(&self, ty: &Ty) -> Option<(TryKind, String, Ty, Ty)> {
    let members = ty.members();
    let mut kind: Option<(TryKind, &str)> = None;
    let mut values = Vec::new();
    let mut errors = Vec::new();
    for m in &members {
      let Ty::Instance(name, args, _) = m else {
        return None;
      };
      let k = self.try_family(name)?;
      if kind.is_some_and(|other| other != k) {
        return None;
      }
      kind = Some(k);
      let known = |arg: Option<&Ty>| arg.filter(|a| !matches!(a, Ty::Generic)).cloned();
      values.extend(known(args.first()));
      errors.extend(known(args.get(1)));
    }
    // (An only one stays as it is.)
    let any_of = |mut types: Vec<Ty>| match types.len() {
      0 | 1 => types.pop().unwrap_or(Ty::Generic),
      _ => Ty::union(types),
    };
    kind.map(|(k, name)| (k, name.to_string(), any_of(values), any_of(errors)))
  }

  /// Whether `found`, a `Result` (or `Option`), holds another that's what was `declared`:
  /// the name of the variant that's around it twice.
  pub(super) fn wrapped_twice(
    &self,
    found: &Ty,
    declared: &Ty,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<&'static str> {
    let (kind, _, value, _) = self.try_parts(found)?;
    self
      .conforms(&value, declared, module_map)
      .then_some(match kind {
        TryKind::Result => "Ok",
        TryKind::Option => "Some",
      })
  }

  /// A function's body (at its definition, or checked again at a call): its typed body
  /// and result type. If it uses `?`, the body is wrapped in `Result::Ok` (`Option::Some`)
  /// and the result is the whole `Result` (`Option`).
  pub(super) fn infer_function_body(
    &mut self,
    scope: &mut Scope,
    body: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, Ty) {
    // A body is checked as the code of the module it's written in: a linked module's
    // function, or the program's own (a function value it passes in).
    let origin = self.hir_db.module_of(*body).map(Rc::from);
    let before = self.check_in(origin);
    let checked = self.infer_function_body_here(scope, body, module_map);
    self.check_in(before);
    checked
  }

  fn infer_function_body_here(
    &mut self,
    scope: &mut Scope,
    body: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> (TypedDatabaseIdx, Ty) {
    self.try_scopes.push(TryScope::default());
    let typed = self.infer_expr(scope, body, module_map);
    let try_scope = self.try_scopes.pop().unwrap_or_default();
    let value = self.ty_db.expr(&typed).ty();
    // A `?` the checker never reached (in a branch it knew wouldn't run) still makes the
    // function give a `Result` (an `Option`), as it's written.
    let kind = try_scope.kind.or_else(|| {
      self.hir_db.try_body(body).map(|option| {
        if option {
          TryKind::Option
        } else {
          TryKind::Result
        }
      })
    });
    let (what, variant, args) = match kind {
      None => return (typed, value),
      Some(TryKind::Result) => (
        "Result",
        "Ok",
        vec![value.deconst(), Ty::union(try_scope.errors)],
      ),
      Some(TryKind::Option) => ("Option", "Some", vec![value.deconst()]),
    };
    let enum_name = if try_scope.name.is_empty() {
      self.hir_db.compilers_enum(self.origin.as_deref(), what)
    } else {
      try_scope.name
    };
    let mut fields = FxIndexMap::default();
    fields.insert(hir::ty::HELD.to_string(), typed);
    let wrapped = self.ty_db.alloc(TypedExpr::StructInstance {
      name: format!("{}::{}", enum_name, variant).into(),
      fields,
      args: args.clone(),
      known: None,
    });
    (wrapped, self.enum_ty(&enum_name, &args))
  }

  /// A statement whose value is a `Result` (or a task of one) that nothing looks at: its
  /// error would go unseen. `let _ = ...` says that's meant.
  pub(super) fn warn_unused_result(&mut self, hir: &DatabaseIdx, stmt: &TypedStmt) {
    let TypedStmt::Expr(value) = stmt else {
      return;
    };
    if self.hir_db.discarded.contains(hir) {
      return;
    }
    let span = self.hir_db.get_expr(hir).span();
    let ty = self.ty_db.expr(value).ty();
    let inner = match &ty {
      Ty::Task(t) => t.as_ref().clone(),
      other => other.clone(),
    };
    let is_result = inner
      .members()
      .iter()
      .all(|m| matches!(m, Ty::Instance(n, _, _) if matches!(self.try_family(n), Some((TryKind::Result, _)))));
    if !is_result || matches!(inner, Ty::Generic | Ty::Error) {
      return;
    }
    let what = if matches!(ty, Ty::Task(_)) {
      "this task's `Result` is never looked at"
    } else {
      "this `Result` is never looked at"
    };
    self.diagnostics.push(
      Diagnostic::warning("type::unused_result", what.to_string(), span)
        .with_primary_label("an error here would go unnoticed".to_string())
        .with_help(
          "handle it with `?` or `match`, or write `let _ = ...` to ignore it".to_string(),
        ),
    );
  }
}
