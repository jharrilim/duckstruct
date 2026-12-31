//! `"text ${value} text"`: a string with strings, numbers and booleans in it, and values of the
//! program's types that implement the prelude's `ToString` (docs/design/to-string.md).
//!
//! What's written is decided by the value, in `print` too: the checked program has only the value, and
//! code generators call the `to_string` its type has.

use diagnostics::Diagnostic;
use hir::Piece;

use super::*;

/// The prelude's trait that says how a type is written, and its method.
pub(super) const TO_STRING: &str = "ToString";
const METHOD: &str = "to_string";

/// The built-in types that implement it, in the prelude.
pub(super) const WITH_TEXT: [&str; 3] = ["number", "boolean", "string"];

impl TyCheck {
  /// The trait by which a program's types say how they're written, as it's called in this program, and its
  /// method. `None` where none of them does.
  pub fn own_text(&self) -> Option<(&str, &'static str)> {
    let trait_name = self.hir_db.prelude_name(TO_STRING);
    (!self.text_impls.is_empty()).then_some((trait_name, METHOD))
  }

  /// Whether a value of type `ty` may be one whose type says how it's written: its value decides.
  pub fn may_have_own_text(&self, ty: &Ty) -> bool {
    let may_be = |ty: &Ty| match ty {
      Ty::Instance(name, ..) => self.says_its_text(name),
      Ty::Object(_) | Ty::Generic | Ty::Trait(_) | Ty::Param(_) => true,
      _ => false,
    };
    self.own_text().is_some() && ty.each().iter().any(may_be)
  }

  /// Whether the struct, enum or variant `name` implements `ToString`, wherever it does.
  fn says_its_text(&self, name: &str) -> bool {
    self.note_type(name);
    let name = name.split("::").next().unwrap_or(name);
    let place = self.text_impls.get(name);
    self.note_first_place(place.copied().into_iter());
    place.is_some()
  }

  /// Whether `trait_name` is the prelude's `ToString`, as it's called in this program.
  pub(super) fn is_text_trait(&self, trait_name: &str) -> bool {
    self.hir_db.prelude_name(TO_STRING) == trait_name
  }

  /// Whether a value of type `ty` can go in a string: a string, number or boolean, one whose type says how
  /// it's written, or a union of them.
  fn goes_in_string(&self, ty: &Ty) -> bool {
    match ty {
      Ty::String(_) | Ty::Number(..) | Ty::Boolean(_) | Ty::Generic | Ty::Error => true,
      // (Where there's no value, it isn't come to.)
      Ty::Never => true,
      Ty::Union(members) => members.iter().all(|m| self.goes_in_string(m)),
      Ty::Instance(name, ..) => self.says_its_text(name),
      Ty::Trait(name) => self.is_text_trait(name),
      _ => false,
    }
  }

  /// Checks each `to_string` of the program's types, for any value of the type: `print` and `"${x}"` call it
  /// where nothing's left to check the call.
  pub(super) fn check_own_texts(&mut self, scope: &Scope, module_map: Option<&ModuleMap<'_>>) {
    for (def, name, module) in std::mem::take(&mut self.own_texts) {
      self.for_module(module.as_deref(), |this| {
        this.check_own_text(scope, def, &name, module_map);
      });
    }
  }

  fn check_own_text(
    &mut self,
    scope: &Scope,
    def: TypedDatabaseIdx,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) {
    let params = self.struct_params.get(name).map_or(0, Vec::len);
    let args = vec![Ty::Generic; params];
    let own = match self.enum_variants.contains_key(name) {
      true => self.enum_ty(name, &args),
      false => Ty::Instance(name.into(), args, None),
    };
    let errors = self.diagnostics.errors_found;
    let inlined = std::mem::take(&mut self.inlined_bodies);
    let gives = self.result_or_errors(scope, def, &[own], module_map);
    self.inlined_bodies = inlined;
    let Some(gives) = gives else {
      return;
    };
    let is_text = |ty: &Ty| matches!(ty, Ty::String(_) | Ty::Generic | Ty::Error | Ty::Never);
    if self.diagnostics.errors_found > errors || gives.each().iter().all(is_text) {
      return;
    }
    let TypedExpr::FunctionDef(FunctionDef { body_hir, .. }) = self.ty_db.expr(&def) else {
      return;
    };
    let span = self.hir_db.get_expr(body_hir).span();
    self.diagnostics.push_labeled(
      "type::mismatch",
      format!("`{METHOD}` returns the wrong type"),
      span,
      format!("expected `string`, found `{}`", gives.written()),
    );
  }

  /// What would let a value of type `ty` go in a string.
  fn text_help(&self, ty: &Ty) -> String {
    let can = "a string can hold strings, numbers and booleans";
    let each = ty.each();
    let without = each.iter().find_map(|ty| match ty {
      Ty::Instance(name, ..) if !self.says_its_text(name) => Some(name.as_str()),
      _ => None,
    });
    let Some(name) = without.filter(|_| !matches!(ty, Ty::Bytes(_))) else {
      return match ty {
        Ty::Bytes(_) => format!(
          "{can}: write the bytes as text with `.to_text_lossy()`, or as hex with `.to_hex()`"
        ),
        _ => can.to_string(),
      };
    };
    let shown = hir::own_name(name.split("::").next().unwrap_or(name));
    if self.hir_db.prelude_name(TO_STRING) != TO_STRING {
      return format!(
        "the prelude's `{TO_STRING}` says how a type is written, but this file has a `{TO_STRING}` of its own: give it another name"
      );
    }
    format!(
      "to say how {} is written, implement `{TO_STRING}`: `impl {TO_STRING} for {shown} {{ f {METHOD}(self) = ... }}`",
      crate::english::a(shown)
    )
  }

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
          } else if !self.goes_in_string(&ty)
            // What's known of it is only what's been read of it so far.
            && !(self.own_text().is_some() && self.is_learned_object(scope, &typed))
          {
            self.diagnostics.push(
              Diagnostic::error(
                "type::interpolation",
                format!("cannot put {} in a string", crate::english::a(ty.written())),
                self.hir_db.get_expr(value).span(),
              )
              .with_primary_label(format!("this is {}", crate::english::a(ty.written())))
              .with_help(self.text_help(&ty)),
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
