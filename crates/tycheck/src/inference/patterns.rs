//! Destructuring `let`s. HIR lowers `let <pattern> = value` into a hidden variable holding
//! the value and one `let` per name, each a `PatternRead` of the hidden variable; this
//! types those reads.

use diagnostics::Diagnostic;
use hir::expr::PatternStep;

use super::*;

impl TyCheck {
  pub(super) fn infer_pattern_read(
    &mut self,
    scope: &mut Scope,
    temp: &str,
    steps: &[PatternStep],
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let mut current = self.infer_variable_ref(scope, temp);
    for step in steps {
      current = match step {
        PatternStep::Field(field) => {
          // A value whose fields are all known (an object literal) must have the field.
          // A parameter's fields are still being learned, so reading one teaches it.
          if let Ty::Object(Some(fields)) = self.ty_db.expr(&current).ty() {
            if !fields.contains_key(field) && !self.is_learned_object(scope, &current) {
              let names: Vec<String> = fields.keys().map(|k| format!("`{}`", k)).collect();
              self.diagnostics.push(
                Diagnostic::error(
                  "type::destructure",
                  format!("the destructured value has no field `{}`", field),
                  span,
                )
                .with_primary_label(format!("`{}` isn't one of its fields", field))
                .with_help(if names.is_empty() {
                  "the value has no fields".to_string()
                } else {
                  format!("its fields are {}", names.join(", "))
                }),
              );
            }
          }
          self.field_access(scope, current, field, span, None, module_map)
        }
        PatternStep::Element(index) => self.array_element(current, *index, span),
        PatternStep::Rest(from) => self.array_rest(current, *from, span),
      };
    }
    current
  }

  /// Whether `idx`'s type is being learned from use (it refers, possibly through `let`s,
  /// to an unannotated function parameter) rather than fully known.
  fn is_learned_object(&self, scope: &Scope, idx: &TypedDatabaseIdx) -> bool {
    let mut idx = *idx;
    for _ in 0..32 {
      match self.ty_db.expr(&idx) {
        TypedExpr::FunctionParameter { .. } => return !self.annotated_params.contains(&idx),
        TypedExpr::VariableRef { var, .. } => match scope.def(var) {
          Some(def) if def != idx => idx = def,
          _ => return false,
        },
        _ => return false,
      }
    }
    false
  }

  /// `...rest` from index `from`: the elements after the ones the pattern names, as an
  /// array (empty when there are none).
  fn array_rest(
    &mut self,
    array: TypedDatabaseIdx,
    from: usize,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let ty = match self.ty_db.expr(&array).ty() {
      Ty::Array(ArrayTy::Elements(elems)) => {
        Ty::array_elements(elems.get(from..).map(<[Ty]>::to_vec).unwrap_or_default())
      }
      ty @ Ty::Array(ArrayTy::Of(_)) => ty,
      Ty::Generic | Ty::Error => Ty::any_array(),
      other => {
        self.diagnostics.push_labeled(
          "type::destructure",
          format!("cannot destructure a `{}` as an array", other.written()),
          span,
          format!("expected an array, found `{}`", other.written()),
        );
        Ty::Error
      }
    };
    self.ty_db.alloc(TypedExpr::ArrayRest { array, from, ty })
  }

  fn array_element(
    &mut self,
    array: TypedDatabaseIdx,
    index: usize,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let ty = match self.ty_db.expr(&array).ty() {
      Ty::Array(ArrayTy::Elements(elems)) => match elems.get(index) {
        Some(t) => t.clone(),
        None => {
          self.diagnostics.push_labeled(
            "type::destructure",
            format!(
              "the pattern takes element {}, but the array has {} element{}",
              index + 1,
              elems.len(),
              if elems.len() == 1 { "" } else { "s" }
            ),
            span,
            format!(
              "expected an array of at least {} elements, found one of {}",
              index + 1,
              elems.len()
            ),
          );
          Ty::Error
        }
      },
      // The length isn't known: the element's type is (a short array stops at runtime).
      Ty::Array(ArrayTy::Of(elem)) => (*elem).clone(),
      Ty::Generic | Ty::Error => Ty::Generic,
      other => {
        self.diagnostics.push_labeled(
          "type::destructure",
          format!("cannot destructure a `{}` as an array", other.written()),
          span,
          format!("expected an array, found `{}`", other.written()),
        );
        Ty::Error
      }
    };
    self
      .ty_db
      .alloc(TypedExpr::ArrayElement { array, index, ty })
  }
}
