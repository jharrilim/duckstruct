//! `await` and `sync` (see docs/design/async.md). Calling a function whose body contains
//! `await` gives a `Task` of its value (`infer_function_call_impl`, `infer_function_def`);
//! `await` gives a task's value, and `sync` runs an async call blocking for its value.

use diagnostics::Diagnostic;

use super::*;

impl TyCheck {
  pub(super) fn infer_await(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    ast: &ast::expr::PrefixKeyword,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let inner = self.infer_expr(scope, expr, module_map);
    let inner_ty = self.ty_db.expr(&inner).ty();
    let (ty, has_task) = Self::awaited(&inner_ty);
    if !has_task && !matches!(inner_ty, Ty::Error) {
      self.diagnostics.push(
        Diagnostic::warning(
          "type::not_a_task",
          "this isn't a `Task`; `await` does nothing here".to_string(),
          ast.keyword_span(),
        )
        .with_label(
          self.hir_db.get_expr(expr).span(),
          format!("this is {}", crate::english::a(inner_ty.written())),
        ),
      );
    }
    self.ty_db.alloc(TypedExpr::Await { expr: inner, ty })
  }

  /// What `await` gives for a value of type `ty`: a task's value; for an array or object,
  /// the same with each task replaced by its value. And whether there may be any task in
  /// it (a value of unknown type may be one).
  fn awaited(ty: &Ty) -> (Ty, bool) {
    match ty {
      Ty::Task(t) => ((**t).clone(), true),
      Ty::Generic => (Ty::Generic, true),
      Ty::Array(ArrayTy::Elements(es)) => {
        let (tys, tasks): (Vec<Ty>, Vec<bool>) = es.iter().map(Self::awaited).unzip();
        (Ty::array_elements(tys), tasks.contains(&true))
      }
      Ty::Array(ArrayTy::Of(e)) => {
        let (t, task) = Self::awaited(e);
        (Ty::array_of(t), task)
      }
      Ty::Object(Some(fields)) => {
        let mut any = false;
        let fields = fields
          .iter()
          .map(|(k, v)| {
            let (t, task) = Self::awaited(v);
            any |= task;
            (k.clone(), t)
          })
          .collect();
        (Ty::Object(Some(fields)), any)
      }
      Ty::Union(ms) => {
        let (tys, tasks): (Vec<Ty>, Vec<bool>) = ms.iter().map(Self::awaited).unzip();
        (Ty::union(tys), tasks.contains(&true))
      }
      other => (other.clone(), false),
    }
  }

  pub(super) fn infer_sync(
    &mut self,
    scope: &mut Scope,
    expr: &DatabaseIdx,
    ast: &ast::expr::PrefixKeyword,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let span = self.hir_db.get_expr(expr).span();
    if !matches!(self.hir_db.get_expr(expr), Expr::FunctionCall { .. }) {
      self.diagnostics.push(
        Diagnostic::error("type::sync", "`sync` runs a call".to_string(), span)
          .with_primary_label("this isn't a function call".to_string())
          .with_help("write `sync f(...)` to run an async function blocking".to_string()),
      );
      let inner = self.infer_expr(scope, expr, module_map);
      let _ = inner;
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let inner = self.infer_expr(scope, expr, module_map);
    let ty = match self.ty_db.expr(&inner).ty() {
      Ty::Task(t) => *t,
      Ty::Generic => Ty::Generic,
      Ty::Error => Ty::Error,
      other => {
        self.diagnostics.push(
          Diagnostic::warning(
            "type::not_a_task",
            "this call isn't async; `sync` does nothing here".to_string(),
            ast.keyword_span(),
          )
          .with_label(
            span,
            format!(
              "this gives {}, not a `Task`",
              crate::english::a(other.written())
            ),
          ),
        );
        other
      }
    };
    self.ty_db.alloc(TypedExpr::Sync { expr: inner, ty })
  }
}
