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
    if self.sync_needs_calls {
      self.check_not_running(expr, &inner);
    }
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

  /// An error for each argument of the call `sync` runs that has a task that's already
  /// running in it.
  fn check_not_running(&mut self, call: &DatabaseIdx, typed: &TypedDatabaseIdx) {
    let given = match self.ty_db.expr(typed) {
      TypedExpr::FunctionCall { args, .. } | TypedExpr::DynamicMethodCall { args, .. } => {
        args.clone()
      }
      _ => return,
    };
    let Expr::FunctionCall { args, .. } = self.hir_db.get_expr(call) else {
      return;
    };
    let written: Vec<_> = args
      .iter()
      .map(|a| self.hir_db.get_expr(a).span())
      .collect();
    // A method's receiver comes before the arguments that are written.
    let receivers = given.len().saturating_sub(written.len());
    for (i, arg) in given.iter().enumerate() {
      if !self.has_running_task(arg) {
        continue;
      }
      let span = match i.checked_sub(receivers).and_then(|i| written.get(i)) {
        Some(span) => *span,
        None => self.hir_db.get_expr(call).span(),
      };
      self.diagnostics.push(
        Diagnostic::error(
          "type::sync",
          "`sync` can't wait for a task that's already running".to_string(),
          span,
        )
        .with_primary_label("this has been started already".to_string())
        .with_note(
          "JavaScript can only wait for a running task by pausing; a native build can do this"
            .to_string(),
        )
        .with_help(
          "use `await` instead of `sync`, or make the task in the call: `sync f(g())`".to_string(),
        ),
      );
    }
  }

  /// Whether `idx`'s value has a task in it that something else started: one it reads out of
  /// a variable, rather than makes itself.
  fn has_running_task(&self, idx: &TypedDatabaseIdx) -> bool {
    let mut values = Vec::new();
    self.ty_db.values_of(idx, &mut |v| values.push(v));
    values.iter().any(|v| {
      let expr = self.ty_db.expr(v);
      if !self.holds_task(&expr.ty()) {
        return false;
      }
      match expr {
        TypedExpr::VariableRef { .. } | TypedExpr::FunctionParameter { .. } => true,
        // (Made by the call, unless it's given one.)
        TypedExpr::FunctionCall { args, .. } => args.iter().any(|a| self.has_running_task(a)),
        // Waited for before the call is made.
        TypedExpr::Await { .. } | TypedExpr::Sync { .. } => false,
        other => other.children().iter().any(|c| self.has_running_task(c)),
      }
    })
  }

  /// Whether a value of type `ty` is a task, or has one in an element or a field.
  pub fn holds_task(&self, ty: &Ty) -> bool {
    self.holds_task_in(ty, &mut Vec::new())
  }

  fn holds_task_in(&self, ty: &Ty, inside: &mut Vec<Name>) -> bool {
    match ty {
      Ty::Task(_) => true,
      Ty::Array(ArrayTy::Of(elem)) => self.holds_task_in(elem, inside),
      Ty::Array(ArrayTy::Elements(elems)) => elems.iter().any(|e| self.holds_task_in(e, inside)),
      Ty::Object(Some(fields)) => fields.values().any(|f| self.holds_task_in(f, inside)),
      Ty::Union(members) => members.iter().any(|m| self.holds_task_in(m, inside)),
      Ty::Map(_, value) => self.holds_task_in(value, inside),
      Ty::Instance(name, args, _) => {
        if args.iter().any(|a| self.holds_task_in(a, inside)) {
          return true;
        }
        // (A struct may hold others of itself.)
        if inside.contains(name) {
          return false;
        }
        inside.push(*name);
        let fields = self.declared_fields(name);
        fields.is_some_and(|fs| fs.iter().any(|(_, f)| self.holds_task_in(f, inside)))
      }
      _ => false,
    }
  }
}
