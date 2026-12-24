//! `xs[i]`: an array's element at a number. An index known when compiling is checked
//! then (a whole number, in range when the array's length is known), and gives that
//! element's own type; any other index is checked when the program runs.

use diagnostics::Diagnostic;

use super::*;

impl TyCheck {
  pub(super) fn infer_index(
    &mut self,
    scope: &mut Scope,
    array: &DatabaseIdx,
    index: &DatabaseIdx,
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let array_typed = self.infer_expr(scope, array, module_map);
    let index_typed = self.infer_expr(scope, index, module_map);
    let array_ty = self.ty_db.expr(&array_typed).ty().clone();
    let index_ty = self.ty_db.expr(&index_typed).ty().clone();
    let index_span = self.hir_db.get_expr(index).span();
    let array_span = self.hir_db.get_expr(array).span();

    // What the array or map may hold is what's read from it may be, which can be another.
    let held = self.indexed_held(scope, array, array_typed);
    let of_held = |this: &mut Self, read: TypedExpr| {
      let read = this.ty_db.alloc(read);
      match &held {
        Some(Ty::Array(a)) => this.held_as(read, &a.element()),
        Some(Ty::Map(_, value)) => this.held_as(read, value),
        _ => {}
      }
      read
    };

    if let Ty::Map(key, value) = &array_ty {
      let (mut key, value) = (key.clone(), value.clone());
      // A key of another type that the map may have.
      if let Some(Ty::Map(may, _)) = &held {
        if !Ty::assignable_from(&index_ty, &key) {
          key = may.clone();
        }
      }
      if !self.check_key_fits(&key, &index_ty, index_span) {
        return self.ty_db.alloc(TypedExpr::Error);
      }
      // `m[1]` of a map whose keys are `i64`s.
      let index_typed = self.convert_element(index_typed, &key, index_span);
      // (From `[:]`, which has nothing to give.)
      let ty = match *value {
        Ty::Never => Ty::Generic,
        value => value,
      };
      let read = TypedExpr::Index {
        array: array_typed,
        index: index_typed,
        ty,
      };
      return of_held(self, read);
    }

    // What isn't known may be a map, which a key is right for.
    let unknown = matches!(array_ty, Ty::Generic | Ty::Error)
      || (matches!(array_ty, Ty::Object(_)) && self.is_learned_object(scope, &array_typed));
    if unknown && !matches!(index_ty, Ty::Number(..) | Ty::Generic | Ty::Error) {
      let ty = match self.check_map_key(&index_ty, index_span) {
        true => Ty::Generic,
        false => return self.ty_db.alloc(TypedExpr::Error),
      };
      return self.ty_db.alloc(TypedExpr::Index {
        array: array_typed,
        index: index_typed,
        ty,
      });
    }

    let Ok(known) = self.check_index(&index_ty, index_span) else {
      return self.ty_db.alloc(TypedExpr::Error);
    };

    let ty = match &array_ty {
      Ty::Array(ArrayTy::Elements(elems)) => match known {
        Some(i) if !self.check_within(i, elems.len(), index_span) => {
          return self.ty_db.alloc(TypedExpr::Error);
        }
        Some(i) => elems[i].clone(),
        None => ArrayTy::Elements(elems.clone()).element(),
      },
      // The length isn't known: whether the index is in range is checked when it runs.
      Ty::Array(ArrayTy::Of(elem)) => (**elem).clone(),
      // A byte, as a number.
      Ty::Bytes(Some(bytes)) => match known {
        Some(i) if i >= bytes.len() => {
          self.diagnostics.push(
            Diagnostic::error(
              "type::index",
              format!(
                "index {} is past the end of {} byte{}",
                i,
                bytes.len(),
                if bytes.len() == 1 { "" } else { "s" }
              ),
              index_span,
            )
            .with_primary_label(match bytes.len() {
              0 => "there are no bytes".to_string(),
              n => format!("the last byte is at {}", n - 1),
            }),
          );
          return self.ty_db.alloc(TypedExpr::Error);
        }
        Some(i) => Ty::num_value(
          crate::typed_hir::NumTy::U8,
          crate::typed_hir::Num::Int(bytes[i] as i128),
        ),
        None => Ty::num(crate::typed_hir::NumTy::U8),
      },
      Ty::Bytes(None) => Ty::num(crate::typed_hir::NumTy::U8),
      Ty::Generic | Ty::Error => Ty::Generic,
      // A parameter whose type is still being learned from its uses (`xs.length()` made
      // it an object with a method): each call checks the array it's given.
      Ty::Object(_) if self.is_learned_object(scope, &array_typed) => Ty::Generic,
      other => {
        self.diagnostics.push(
          Diagnostic::error(
            "type::not_indexable",
            format!("cannot index {}", crate::english::a(other.written())),
            array_span,
          )
          .with_primary_label(format!("this is {}", crate::english::a(other.written())))
          .with_help(
            "only arrays and bytes can be indexed, with `xs[i]`, and maps, with `m[key]`"
              .to_string(),
          ),
        );
        return self.ty_db.alloc(TypedExpr::Error);
      }
    };
    let read = TypedExpr::Index {
      array: array_typed,
      index: index_typed,
      ty,
    };
    of_held(self, read)
  }

  /// An index: a number, and when it's known (given here), a whole one from 0. An error is
  /// reported.
  fn check_index(&mut self, index_ty: &Ty, index_span: TextRange) -> Result<Option<usize>, ()> {
    match index_ty {
      Ty::Number(t, v) if !t.is_int() && *t != crate::typed_hir::NumTy::Any => {
        let t = crate::typed_hir::settle(*t, *v);
        self.diagnostics.push(
          Diagnostic::error(
            "type::index",
            format!(
              "an index is an integer, not {}",
              crate::english::a(t.name())
            ),
            index_span,
          )
          .with_primary_label("an index counts elements from 0".to_string())
          .with_help("convert it with `as`, like `i as i32`".to_string()),
        );
        Err(())
      }
      Ty::Number(_, Some(crate::typed_hir::Num::Int(n))) if *n < 0 => {
        let (title, label) = (
          format!("index {} is before the first element", n),
          "the first element is at 0".to_string(),
        );
        self
          .diagnostics
          .push(Diagnostic::error("type::index", title, index_span).with_primary_label(label));
        Err(())
      }
      Ty::Number(_, Some(crate::typed_hir::Num::Int(n))) => Ok(Some(*n as usize)),
      Ty::Number(..) | Ty::Generic | Ty::Error => Ok(None),
      other => {
        self.diagnostics.push(
          Diagnostic::error(
            "type::index",
            format!(
              "cannot index an array with {}",
              crate::english::a(other.written())
            ),
            index_span,
          )
          .with_primary_label(format!("this is {}", crate::english::a(other.written())))
          .with_help("an index is a number, counting elements from 0".to_string()),
        );
        Err(())
      }
    }
  }

  /// Whether the known index `at` is one of an array of `len` elements. If it isn't, that's
  /// reported.
  fn check_within(&mut self, at: usize, len: usize, span: TextRange) -> bool {
    if at < len {
      return true;
    }
    self.diagnostics.push(
      Diagnostic::error(
        "type::index",
        format!(
          "index {} is past the end of an array of {} element{}",
          at,
          len,
          if len == 1 { "" } else { "s" }
        ),
        span,
      )
      .with_primary_label(match len {
        0 => "the array is empty".to_string(),
        n => format!("the last element is at {}", n - 1),
      }),
    );
    false
  }

  /// Whether an array of type `array` can have an element replaced at the index of type `index`,
  /// the first argument of the call `ast`. If not, that's reported, as for `xs[i]`.
  pub(super) fn check_index_given(
    &mut self,
    array: &Ty,
    index: &Ty,
    ast: &ast::expr::FunctionCall,
  ) -> bool {
    let first = ast.args().next();
    let span = first.map_or_else(|| ast.span(), |a| a.span());
    match (self.check_index(index, span), array) {
      (Err(()), _) => false,
      (Ok(Some(at)), Ty::Array(ArrayTy::Elements(elems))) => {
        self.check_within(at, elems.len(), span)
      }
      _ => true,
    }
  }
}
