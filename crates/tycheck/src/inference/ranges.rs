//! `a..b` and `a..=b`: arrays of numbers counting up by 1. With both ends known and few
//! enough numbers, the type lists them, as an array literal's does, so loops over the
//! range are worked out when compiling; otherwise it's `[number]`.

use diagnostics::Diagnostic;

use super::*;

/// The most numbers a range with known ends lists in its type. A longer one is a
/// `[number]`: the checker would otherwise go through a loop over it element by element.
const MOST_LISTED: usize = 64;

impl TyCheck {
  pub(super) fn infer_range(
    &mut self,
    scope: &mut Scope,
    start: &DatabaseIdx,
    end: &DatabaseIdx,
    inclusive: bool,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let start_typed = self.infer_expr(scope, start, module_map);
    let end_typed = self.infer_expr(scope, end, module_map);
    let mut bounds = Vec::new();
    for (which, idx, typed) in [("start", start, start_typed), ("end", end, end_typed)] {
      // A missing end is a syntax error, already reported.
      if matches!(self.hir_db.get_expr(idx), hir::Expr::Missing) {
        return self.ty_db.alloc(TypedExpr::Error);
      }
      match self.ty_db.expr(&typed).ty().clone() {
        Ty::Number(n) => bounds.push(n),
        Ty::Generic | Ty::Error => bounds.push(None),
        Ty::Void => {
          self.push_no_value(self.hir_db.get_expr(idx).span());
          return self.ty_db.alloc(TypedExpr::Error);
        }
        other => {
          self.diagnostics.push(
            Diagnostic::error(
              "type::range",
              format!("a range's {} must be a number", which),
              self.hir_db.get_expr(idx).span(),
            )
            .with_primary_label(format!("this is {}", crate::english::a(other.written())))
            .with_help("a range counts numbers: `0..n`, or `1..=n` to include `n`".to_string()),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
      }
    }
    let ty = match (bounds[0], bounds[1]) {
      (Some(a), Some(b)) => match listed(a, b, inclusive) {
        Some(numbers) => Ty::Array(ArrayTy::Elements(
          numbers.into_iter().map(|n| Ty::Number(Some(n))).collect(),
        )),
        None => Ty::Array(ArrayTy::Of(Box::new(Ty::Number(None)))),
      },
      _ => Ty::Array(ArrayTy::Of(Box::new(Ty::Number(None)))),
    };
    self.ty_db.alloc(TypedExpr::Range {
      start: start_typed,
      end: end_typed,
      inclusive,
      ty,
    })
  }
}

/// The numbers from `a` up to `b`, when there are some and no more than [`MOST_LISTED`].
/// An empty range is left a `[number]`, so it still has a type for its elements.
fn listed(a: f64, b: f64, inclusive: bool) -> Option<Vec<f64>> {
  if !a.is_finite() || !b.is_finite() {
    return None;
  }
  let mut out = Vec::new();
  let mut x = a;
  while if inclusive { x <= b } else { x < b } {
    if out.len() == MOST_LISTED {
      return None;
    }
    out.push(x);
    x += 1.0;
  }
  (!out.is_empty()).then_some(out)
}
