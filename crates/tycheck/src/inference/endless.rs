//! Functions that give what they themselves give in something more: `f w(n) = if n > 2 { [w(n - 1)] }
//! else { [n] }`. How deep that goes is up to the program when it runs, so the type of it has no end.
//! (One given a new type each time is `report_endless`'s.)

use diagnostics::Diagnostic;

use super::*;

impl Ty {
  /// How many types deep `self` is: 1 for a number, 2 for an array of them.
  pub(super) fn depth(&self) -> usize {
    let deepest = |tys: &mut dyn Iterator<Item = &Ty>| tys.map(Ty::depth).max().unwrap_or(0);
    match self {
      Ty::Array(ArrayTy::Of(of)) | Ty::Task(of) | Ty::Channel(of) => 1 + of.depth(),
      Ty::Array(ArrayTy::Elements(of)) => 1 + deepest(&mut of.iter()),
      Ty::Tuple(of) => 1 + deepest(&mut of.iter()),
      Ty::Instance(_, args, _) => 1 + deepest(&mut args.iter()),
      Ty::Object(Some(fields)) => 1 + deepest(&mut fields.values()),
      Ty::Map(key, value) => 1 + key.depth().max(value.depth()),
      Ty::Union(members) => deepest(&mut members.iter()),
      Ty::Function {
        params,
        ret: Some(ret),
      } => 1 + ret.depth().max(deepest(&mut params.iter())),
      _ => 1,
    }
  }
}

/// A method that's being checked: its name, the types it's for, and whether it's async, so that a
/// call of it which isn't awaited gives a task.
struct Method<'a> {
  name: &'a str,
  types: &'a [String],
  is_async: bool,
}

impl TyCheck {
  /// Reports the function `name`, whose body is `body` (`typed`, as it was checked), as one that gives
  /// itself in something more each time.
  pub(super) fn report_endless_result(
    &mut self,
    name: Option<&str>,
    body: &DatabaseIdx,
    typed: &TypedDatabaseIdx,
    ast: &ast::expr::Function,
    is_method: bool,
  ) {
    let called = name.map(|n| crate::scope::called_name(n).to_string());
    let who = match &called {
      Some(name) => format!("`{}`", name),
      None => "this function".to_string(),
    };
    let span = ast.name().map_or(ast.span(), |token| token.text_range());
    let of = if is_method { "x." } else { "" };
    let call = format!("{}{}(...)", of, called.as_deref().unwrap_or("f"));
    // What wraps it may not be written: a `?` does, and so does an `await`.
    let help = match self.hir_db.try_body(body) {
      Some(is_option) => format!(
        "a function with a `?` gives {}: to give what the call does, end with `{}?`, and say what `{}` returns",
        match is_option {
          true => "an `Option`",
          false => "a `Result`",
        },
        call,
        called.as_deref().unwrap_or("it"),
      ),
      None if self.ty_db.contains_await(typed) => {
        format!("a function that waits gives a task: to give what the call does, end with `{}.await`", call)
      }
      None => "for what nests as deep as it needs to, use an enum that holds itself: `enum Nest { End { value: number }, More { of: Nest } }`".to_string(),
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::endless_type",
        format!("what {} returns has a type with no end", who),
        span,
      )
      .with_primary_label(
        "each time it calls itself, that adds a layer to what it returns".to_string(),
      )
      .with_help(help),
    );
  }

  /// Whether the method `name` of `types`, whose body is `body` (`typed`, as it was checked), gives
  /// what it does itself in something more. (What it gives isn't guessed, as a function's is.)
  pub(super) fn is_endless_method(
    &self,
    name: &str,
    types: &[String],
    body: &DatabaseIdx,
    typed: &TypedDatabaseIdx,
  ) -> bool {
    let method = Method {
      name,
      types,
      is_async: self.ty_db.contains_await(typed),
    };
    // (A `?` wraps what every branch gives.)
    self.gives_itself(&method, typed, self.hir_db.try_body(body).is_some())
  }

  /// Whether what `e`, in `method`'s body, gives has what the method does in it: a call of it on another
  /// of its types, in an array, say (`in_more`).
  fn gives_itself(&self, method: &Method, e: &TypedDatabaseIdx, in_more: bool) -> bool {
    let within = |e: &TypedDatabaseIdx, in_more: bool| self.gives_itself(method, e, in_more);
    match self.ty_db.expr(e) {
      TypedExpr::DynamicMethodCall {
        receiver,
        method: called,
        ty,
        ..
      } => {
        let receiver = self.ty_db.expr(receiver).ty();
        let is_own = |member: &Ty| matches!(member, Ty::Instance(of, ..) if method.types.iter().any(|t| **t == **of));
        (in_more || method.is_async)
          && called == method.name
          && matches!(ty, Ty::Generic)
          && receiver.members().iter().all(is_own)
      }
      TypedExpr::Await { expr, .. } => {
        let own = Method {
          is_async: false,
          ..*method
        };
        self.gives_itself(&own, expr, in_more)
      }
      TypedExpr::Block { stmts, .. } => match stmts.last() {
        Some(TypedStmt::Expr(value)) => within(value, in_more),
        _ => false,
      },
      TypedExpr::Conditional {
        then_branch,
        else_branch,
        ..
      } => within(then_branch, in_more) || within(else_branch, in_more),
      TypedExpr::Match { cases, .. } => cases.iter().any(|case| within(&case.body, in_more)),
      TypedExpr::Array {
        vals: Some(vals), ..
      } => vals.iter().any(|v| within(v, true)),
      TypedExpr::Object { fields, .. } => fields.values().any(|v| within(v, true)),
      TypedExpr::Tuple { vals, .. } => vals.iter().any(|v| within(v, true)),
      // (A field of a type that's written says what's in it: `E::More { of: E }`.)
      TypedExpr::StructInstance {
        name: of, fields, ..
      } => {
        let declared = self.struct_fields.get(of.as_ref());
        fields.iter().any(|(field, value)| {
          let is_open = declared.is_some_and(|declared| {
            let ty = declared.iter().find(|(f, _)| f == field);
            ty.is_some_and(|(_, ty)| Self::mentions_param(ty))
          });
          is_open && within(value, true)
        })
      }
      _ => false,
    }
  }
}
