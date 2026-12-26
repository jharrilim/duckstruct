//! `"text ${value} text"`: a string with strings, numbers and booleans in it.

use diagnostics::Diagnostic;
use hir::Piece;

use super::*;

impl TyCheck {
  pub(super) fn infer_interpolated(
    &mut self,
    scope: &mut Scope,
    pieces: &[Piece],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let mut parts = Vec::with_capacity(pieces.len());
    // The whole string, while every piece is known text.
    let mut known = Some(String::new());
    let mut failed = false;
    for piece in pieces {
      let idx = match piece {
        Piece::Text(t) => {
          if let Some(k) = known.as_mut() {
            k.push_str(t);
          }
          self.ty_db.alloc(TypedExpr::String {
            val: Some(t.as_str().into()),
          })
        }
        Piece::Value(value) => {
          let typed = self.infer_expr(scope, value, module_map);
          let ty = self.ty_db.expr(&typed).ty().clone();
          // A missing value is a syntax error, already reported.
          if matches!(self.hir_db.get_expr(value), hir::Expr::Missing) {
            failed = true;
          } else if ty == Ty::Void {
            self.push_no_value(self.hir_db.get_expr(value).span());
            failed = true;
          } else if !fits(&ty) {
            self.diagnostics.push(
              Diagnostic::error(
                "type::interpolation",
                format!("cannot put {} in a string", crate::english::a(ty.written())),
                self.hir_db.get_expr(value).span(),
              )
              .with_primary_label(format!("this is {}", crate::english::a(ty.written())))
              .with_help(if matches!(ty, Ty::Bytes(_)) {
                "a string can hold strings, numbers and booleans: write the bytes as text with `.to_text_lossy()`, or as hex with `.to_hex()`"
                  .to_string()
              } else {
                "a string can hold strings, numbers and booleans".to_string()
              }),
            );
            failed = true;
          }
          known = known.zip(ty.known_text()).map(|(k, text)| k + &text);
          typed
        }
      };
      parts.push(idx);
    }
    if failed {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    self.ty_db.alloc(TypedExpr::Interpolated {
      parts,
      ty: Ty::String(known.map(Into::into)),
    })
  }
}

/// Whether a value of this type can go in a string: a string, number or boolean, or a
/// union of them.
fn fits(ty: &Ty) -> bool {
  match ty {
    Ty::String(_) | Ty::Number(..) | Ty::Boolean(_) | Ty::Generic | Ty::Error => true,
    // (Where there's no value, it isn't come to.)
    Ty::Never => true,
    Ty::Union(members) => members.iter().all(fits),
    _ => false,
  }
}
