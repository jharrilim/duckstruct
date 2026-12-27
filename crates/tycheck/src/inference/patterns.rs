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
        // A tuple pattern's element: when the value isn't a tuple, its `TupleShape` said so.
        // And when it's a tuple of another length, past its end.
        PatternStep::Field(field)
          if field
            .parse::<usize>()
            .is_ok_and(|i| match &*self.ty_db.expr(&current).ty_ref() {
              Ty::Generic => false,
              ty => tuple_length(ty).is_none_or(|n| i >= n),
            }) =>
        {
          self.ty_db.alloc(TypedExpr::Error)
        }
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
              // Reported: reading it as a field would report it again.
              current = self.ty_db.alloc(TypedExpr::Error);
              continue;
            }
          }
          self.field_access(scope, current, field, span, None, module_map)
        }
        PatternStep::Element(index) => self.array_element(current, *index, span),
        PatternStep::FromEnd { back, needs } => {
          self.array_element_from_end(current, *back, *needs, span)
        }
        PatternStep::Rest { from, trailing } => self.array_rest(current, *from, *trailing, span),
      };
    }
    current
  }

  /// A tuple pattern of `arity` parts taking apart what `read` reads: it must be a tuple of
  /// that many elements, or any of several that are. Nothing is left to test as the program runs, so it's the read.
  pub(super) fn infer_tuple_shape(
    &mut self,
    scope: &mut Scope,
    read: &DatabaseIdx,
    arity: usize,
    span: TextRange,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let typed = self.infer_expr(scope, read, module_map);
    let ty = self.ty_db.expr(&typed).ty();
    let elements = |n: usize| match n {
      1 => "1 element".to_string(),
      n => format!("{} elements", n),
    };
    match &ty {
      ty if tuple_length(ty) == Some(arity) => {}
      Ty::Generic | Ty::Error => {}
      Ty::Tuple(es) => self.diagnostics.push(
        Diagnostic::error(
          "type::destructure",
          format!("a pattern of {} for `{}`", elements(arity), ty.written()),
          span,
        )
        .with_primary_label(format!("this takes apart {}", elements(arity)))
        .with_help(format!("the tuple has {}", elements(es.len()))),
      ),
      other => self.diagnostics.push_labeled(
        "type::destructure",
        format!(
          "cannot destructure {} as a tuple",
          crate::english::a(other.written())
        ),
        span,
        format!("expected a tuple, found `{}`", other.written()),
      ),
    }
    typed
  }

  /// Whether `idx`'s type is being learned from use (it refers, possibly through `let`s,
  /// to an unannotated function parameter) rather than fully known.
  pub(super) fn is_learned_object(&self, scope: &Scope, idx: &TypedDatabaseIdx) -> bool {
    let mut idx = *idx;
    for _ in 0..32 {
      if self.learned_elements.contains(&idx) {
        return true;
      }
      match self.ty_db.expr(&idx) {
        TypedExpr::FunctionParameter { .. } => return !self.annotated_params.contains(&idx),
        // A field of one (`user.address`, after `user.address.city`).
        TypedExpr::ObjectFieldAccess { object, .. } => idx = *object,
        TypedExpr::VariableRef { .. } => match self.referent(scope, idx) {
          Some(def) if def != idx => idx = def,
          _ => return false,
        },
        _ => return false,
      }
    }
    false
  }

  /// `...rest` from index `from` up to `trailing` from the end: the elements between the
  /// ones the pattern names, as an array (empty when there are none).
  fn array_rest(
    &mut self,
    array: TypedDatabaseIdx,
    from: usize,
    trailing: usize,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let ty = match self.ty_db.expr(&array).ty() {
      // Too short for the names around it is reported for those names.
      Ty::Array(ArrayTy::Elements(elems)) => Ty::array_elements(
        elems
          .len()
          .checked_sub(trailing)
          .and_then(|end| elems.get(from..end))
          .map(<[Ty]>::to_vec)
          .unwrap_or_default(),
      ),
      ty @ Ty::Array(ArrayTy::Of(_)) => ty,
      Ty::Generic | Ty::Error => Ty::any_array(),
      other => {
        self.diagnostics.push_labeled(
          "type::destructure",
          format!(
            "cannot destructure {} as an array",
            crate::english::a(other.written())
          ),
          span,
          format!("expected an array, found `{}`", other.written()),
        );
        Ty::Error
      }
    };
    self.ty_db.alloc(TypedExpr::ArrayRest {
      array,
      from,
      trailing,
      ty,
    })
  }

  /// A name `back` from the end, after `...`, in a pattern naming `needs` elements.
  fn array_element_from_end(
    &mut self,
    array: TypedDatabaseIdx,
    back: usize,
    needs: usize,
    span: TextRange,
  ) -> TypedDatabaseIdx {
    let ty = match self.ty_db.expr(&array).ty() {
      Ty::Array(ArrayTy::Elements(elems)) if elems.len() >= needs => {
        elems[elems.len() - back].clone()
      }
      Ty::Array(ArrayTy::Elements(elems)) => {
        // Once per pattern: for its last name.
        if back == 1 {
          self.diagnostics.push_labeled(
            "type::destructure",
            format!(
              "the pattern takes {} elements, but the array has {}",
              needs,
              elems.len()
            ),
            span,
            format!(
              "expected an array of at least {} elements, found one of {}",
              needs,
              elems.len()
            ),
          );
        }
        Ty::Error
      }
      Ty::Array(ArrayTy::Of(elem)) => (*elem).clone(),
      Ty::Generic | Ty::Error => Ty::Generic,
      other => {
        self.diagnostics.push_labeled(
          "type::destructure",
          format!(
            "cannot destructure {} as an array",
            crate::english::a(other.written())
          ),
          span,
          format!("expected an array, found `{}`", other.written()),
        );
        Ty::Error
      }
    };
    self.ty_db.alloc(TypedExpr::ArrayElementFromEnd {
      array,
      back,
      needs,
      ty,
    })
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
          format!(
            "cannot destructure {} as an array",
            crate::english::a(other.written())
          ),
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

/// How many elements a tuple of type `ty` has. A union's is known when all its members are
/// tuples of as many: the pairs of `[(Color::Red, 1), (Color::Blue, 2)]`.
fn tuple_length(ty: &Ty) -> Option<usize> {
  match ty {
    Ty::Tuple(es) => Some(es.len()),
    Ty::Union(members) => {
      let first = tuple_length(members.first()?)?;
      let same = members.iter().all(|m| tuple_length(m) == Some(first));
      same.then_some(first)
    }
    _ => None,
  }
}
