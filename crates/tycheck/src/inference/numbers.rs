//! Number types: operators on two numbers, `as`, and a flexible number (a literal without
//! a suffix) becoming the type of what it meets. See `docs/design/numeric-types.md`.

use super::*;
use crate::typed_hir::{Arith, Num, NumError, NumTy};

/// Whether a value of type `t` may hold a number that isn't an `f64` (or any number):
/// what a function's body, checked without its arguments' types, wouldn't work on right.
fn holds_exact_number(t: &Ty) -> bool {
  match t {
    Ty::Number(n, v) => !matches!(crate::typed_hir::settle(*n, *v), NumTy::F64 | NumTy::Any),
    Ty::Array(ArrayTy::Elements(elts)) => elts.iter().any(holds_exact_number),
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
    _ => false,
  }
}

impl TyCheck {
  /// Records, for `call` of the function `def` with `args`, its body checked for the
  /// arguments' types (without their values) where one of them holds a number that isn't
  /// an `f64`: see `number_versions`. Checked once for each function and argument types.
  pub(super) fn number_version(
    &mut self,
    scope: &Scope,
    call: TypedDatabaseIdx,
    def: TypedDatabaseIdx,
    args: &[TypedDatabaseIdx],
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let tys: Vec<Ty> = args
      .iter()
      .map(|a| self.ty_db.expr(a).ty().deconst())
      .collect();
    if !tys.iter().any(holds_exact_number) {
      return;
    }
    let key = (def, format!("{:?}", tys));
    if let Some(found) = self.version_bodies.get(&key) {
      match found {
        Some(body) => {
          self.number_versions.insert(call, *body);
        }
        None => self.version_callers.entry(key).or_default().push(call),
      }
      return;
    }
    let TypedExpr::FunctionDef(FunctionDef {
      params,
      body_hir,
      closure_scope,
      ..
    }) = self.ty_db.expr(&def).clone()
    else {
      return;
    };
    if params.len() != tys.len() || self.inlined_bodies >= MAX_INLINED_BODIES {
      return;
    }
    self.version_bodies.insert(key.clone(), None);
    let bindings: FxIndexMap<String, TypedDatabaseIdx> = params
      .iter()
      .zip(tys)
      .map(|((name, param), ty)| {
        let arg = if matches!(ty, Ty::Generic) && self.annotated_params.contains(param) {
          *param
        } else {
          self.ty_db.alloc(TypedExpr::VariableRef {
            var: name.clone(),
            ty,
          })
        };
        (name.clone(), arg)
      })
      .collect();
    // What goes wrong in it was reported for the call, which knows more.
    let reported = self.diagnostics.bundle.items.len();
    let shadows = self.local_shadows;
    // It doesn't count towards the budget: which calls are worked out is the same with or
    // without it.
    let inlined = self.inlined_bodies;
    self.fresh_body = true;
    let (mut body, _) =
      self.check_called_body(scope, def, &closure_scope, &bindings, &body_hir, module_map);
    self.inlined_bodies = inlined;
    if let Some(declared) = self.declared_ret_types.get(&def).cloned() {
      body = self.convert_to(body, &declared, TextRange::default());
    }
    let failed = self.diagnostics.bundle.items[reported..]
      .iter()
      .any(|d| d.is_error());
    self.diagnostics.bundle.items.truncate(reported);
    self.local_shadows = shadows;
    let callers = self.version_callers.remove(&key).unwrap_or_default();
    if failed {
      return;
    }
    self.version_bodies.insert(key, Some(body));
    for caller in callers.into_iter().chain([call]) {
      self.number_versions.insert(caller, body);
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
      Ty::Error => return expr,
      other => {
        self.diagnostics.push(
          Diagnostic::error(
            "type::cast",
            format!(
              "cannot convert {} to `{}`",
              crate::english::a(other.written()),
              to
            ),
            ast.span(),
          )
          .with_primary_label("`as` converts a number to another number type".to_string()),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    self.ty_db.alloc(TypedExpr::Cast { expr, ty: value_ty })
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
  fn push_shift_amount(&mut self, t: NumTy, n: i128, span: TextRange) {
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
