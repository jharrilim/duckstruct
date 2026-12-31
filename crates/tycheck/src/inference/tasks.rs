//! `await` and `sync` (see docs/design/async.md). Calling a function whose body contains
//! `await` gives a `Task` of its value (`infer_function_call_impl`, `infer_function_def`);
//! `await` gives a task's value, and `sync` runs an async call blocking for its value.

use diagnostics::Diagnostic;

use super::*;
use crate::places::SourceFile;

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
    if self.for_js {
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

  /// An error if `call`, of a function given to a `Shared`'s `read` or `change`, waits with
  /// `sync`: whatever else wants the value would wait too. (One that waits with `await` gives a
  /// task, which is an error of its own.) Those two are the calls in `thread` that are given what
  /// a channel holds: in the function's own code, its parameter stands for that too.
  pub(super) fn check_shared_waits(
    &mut self,
    args: &[TypedDatabaseIdx],
    call: &TypedDatabaseIdx,
    span: TextRange,
  ) {
    let [held] = args else {
      return;
    };
    if self.origin.as_deref() != Some("thread") {
      return;
    }
    let TypedExpr::FunctionCall { def, .. } = self.ty_db.expr(held) else {
      return;
    };
    let (method, instead) = match self.ty_db.expr(def) {
      TypedExpr::ObjectFieldAccess { field, .. } if field == "__peek" => (
        "read",
        "`get()` gives the value as it is now, to be used while waiting: `let value = shared.get()`",
      ),
      TypedExpr::ObjectFieldAccess { field, .. } if field == "__take" => (
        "change",
        "wait before the change, and use what that gave in the function given to `change`",
      ),
      _ => return,
    };
    let Some(waits) = self.sync_in(call) else {
      return;
    };
    let message = format!("a function given to a `Shared`'s `{method}` can't wait");
    let label = "this waits, and so would whatever else wants the value".to_string();
    match (self.written_at(&waits), self.entry_call) {
      // In the program's own code: that's the place to change.
      (Some((SourceFile::Program, at)), Some(entry)) => {
        let origin = self.check_in(None);
        self.diagnostics.push(
          Diagnostic::error("type::shared_waits", message, at)
            .with_primary_label(label)
            .with_label(entry, format!("in what's given to this `{method}`"))
            .with_help(instead.to_string()),
        );
        self.check_in(origin);
      }
      (at, _) => {
        let mut error = Diagnostic::error("type::shared_waits", message, span)
          .with_primary_label("this is given the value, and waits".to_string())
          .with_help(instead.to_string());
        if let Some((SourceFile::Module(module), at)) = at {
          error = error.with_label_in(module, at, label);
        }
        self.diagnostics.push(error);
      }
    }
  }

  /// A `sync` that evaluating `idx` runs, if there's one: in it, or in a function it calls.
  /// What's called through a value that's only known when the program runs isn't looked into,
  /// nor is an async function: it's started, and what it does after its first `await` is later.
  fn sync_in(&self, idx: &TypedDatabaseIdx) -> Option<TypedDatabaseIdx> {
    let mut seen = FxHashSet::default();
    let mut next = vec![*idx];
    while let Some(idx) = next.pop() {
      if !seen.insert(idx) {
        continue;
      }
      let expr = self.ty_db.expr(&idx);
      let mut runs = expr.children();
      match expr {
        TypedExpr::Sync { expr, .. }
          if matches!(self.ty_db.expr(expr).ty(), Ty::Task(_) | Ty::Generic) =>
        {
          return Some(idx);
        }
        TypedExpr::FunctionCall { def, ret, args, .. } => {
          // `ret` is the body as this call runs it, where the checker followed it there. If not, it may
          // call the functions it's given.
          let bodies = match self.ty_db.expr(ret) {
            TypedExpr::VariableRef { .. } | TypedExpr::Unresolved => {
              let functions = std::iter::once(def).chain(args);
              functions.flat_map(|f| self.bodies_of(f)).collect()
            }
            _ => vec![*ret],
          };
          runs.extend(bodies.iter().filter(|b| !self.ty_db.contains_await(b)));
        }
        TypedExpr::DynamicMethodCall {
          receiver,
          method,
          trait_name: Some(trait_name),
          ..
        } => {
          for member in self.ty_db.expr(receiver).ty().each() {
            let Ty::Instance(name, ..) = member else {
              continue;
            };
            let key = (trait_name.clone(), name.to_string(), method.clone());
            let bodies = self.trait_impl_methods.get(&key).map(|f| self.bodies_of(f));
            let bodies = bodies.unwrap_or_default();
            runs.extend(bodies.iter().filter(|b| !self.ty_db.contains_await(b)));
          }
        }
        _ => {}
      }
      // The first one written is the one to say.
      next.extend(runs.into_iter().rev());
    }
    None
  }

  /// The bodies of the functions that `function` may be, as far as that's known.
  fn bodies_of(&self, function: &TypedDatabaseIdx) -> Vec<TypedDatabaseIdx> {
    let mut seen = FxHashSet::default();
    let mut next = vec![*function];
    let mut bodies = Vec::new();
    while let Some(function) = next.pop() {
      if !seen.insert(function) {
        continue;
      }
      self.ty_db.values_of(&function, &mut |value| {
        if let TypedExpr::FunctionDef(FunctionDef { body, .. }) = self.ty_db.expr(&value) {
          bodies.push(*body);
        } else if let Some(Refers::To(to)) = self.refers.get(&value) {
          next.push(*to);
        }
      });
    }
    bodies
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
