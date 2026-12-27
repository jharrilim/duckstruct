//! Maps, `Map<K, V>` (docs/design/map.md). Only their types are known while checking, never
//! what's in them: a map is for keys known only when the program runs.

use diagnostics::Diagnostic;

use super::*;

/// What an impl for every map is for, in place of a type's name: a program may have a `Map`
/// of its own.
pub const IMPL_KEY: &str = hir::MAP;

impl TyCheck {
  /// `[key: value, ...]`. Its keys have one type and its values one, which is a union of
  /// theirs when they differ, as an array's elements do.
  pub(super) fn infer_map(
    &mut self,
    scope: &mut Scope,
    entries: &[(DatabaseIdx, DatabaseIdx)],
    module_map: Option<&ModuleMap<'_>>,
  ) -> TypedDatabaseIdx {
    let (mut typed_keys, mut typed_values) = (Vec::new(), Vec::new());
    let (mut keys, mut values): (Vec<Ty>, Vec<Ty>) = (Vec::new(), Vec::new());
    let mut seen: Vec<(Ty, TextRange)> = Vec::new();
    let mut failed = false;
    for (key, value) in entries {
      let span = self.hir_db.get_expr(key).span();
      let key = self.infer_value(scope, key, module_map);
      let value = self.infer_value(scope, value, module_map);
      let key_ty = self.ty_db.expr(&key).ty();
      failed |= !self.check_map_key(&key_ty, span);
      // (`==`, so `0` and `-0` are one key.)
      if key_ty.has_value() {
        match seen.iter().find(|(k, _)| *k == key_ty) {
          Some((_, first)) => {
            self.diagnostics.push(
              Diagnostic::error(
                "type::duplicate_key",
                format!("the key `{}` is in this map twice", key_ty),
                span,
              )
              .with_primary_label("the same key again".to_string())
              .with_label(*first, "first here".to_string()),
            );
            failed = true;
          }
          None => seen.push((key_ty.clone(), span)),
        }
      }
      keys.push(key_ty);
      values.push(self.ty_db.expr(&value).ty());
      typed_keys.push(key);
      typed_values.push(value);
    }
    if failed {
      return self.ty_db.alloc(TypedExpr::Error);
    }
    let spans = |of: fn(&(DatabaseIdx, DatabaseIdx)) -> &DatabaseIdx| -> Vec<TextRange> {
      entries
        .iter()
        .map(|e| self.hir_db.get_expr(of(e)).span())
        .collect()
    };
    let (key_spans, value_spans) = (spans(|e| &e.0), spans(|e| &e.1));
    let (typed_keys, keys) = self.one_number_type(typed_keys, keys, &key_spans);
    let (typed_values, values) = self.one_number_type(typed_values, values, &value_spans);
    let typed = typed_keys.into_iter().zip(typed_values).collect();
    let one = |tys: Vec<Ty>| match tys.iter().any(|t| matches!(t, Ty::Generic)) {
      _ if tys.is_empty() => Ty::Never,
      true => Ty::Generic,
      false => Ty::union(tys),
    };
    let ty = self.with_whole_enums(Ty::map_of(&one(keys), &one(values)));
    self.ty_db.alloc(TypedExpr::Map { entries: typed, ty })
  }

  /// Whether a map can have keys of type `key`, reporting it at `span` if not.
  pub(super) fn check_map_key(&mut self, key: &Ty, span: TextRange) -> bool {
    let Some((wrong, why)) = key.each().iter().find_map(|k| {
      self
        .not_a_key(k, &mut Vec::new())
        .map(|why| (k.clone(), why))
    }) else {
      return true;
    };
    let label = match why {
      // The type itself.
      None => format!("this is {}", crate::english::a(key.written())),
      Some((field, ty)) => format!(
        "its {} `{}` is {}",
        if field.parse::<usize>().is_ok() {
          "element"
        } else {
          "field"
        },
        field,
        crate::english::a(ty.written())
      ),
    };
    self.diagnostics.push(
      Diagnostic::error(
        "type::map_key",
        format!(
          "{} can't be a map's key",
          crate::english::a(wrong.written())
        ),
        span,
      )
      .with_primary_label(label)
      .with_help(
        "a key is a number, a string, a boolean or bytes, or an enum, struct or tuple of them"
          .to_string(),
      ),
    );
    false
  }

  /// `None` when a value of type `ty` can be a key: one with a hash, which only what's equal to
  /// it has. Otherwise, the field that can't be one, if that's why.
  fn not_a_key(&self, ty: &Ty, inside: &mut Vec<Name>) -> Option<Option<(String, Ty)>> {
    match ty {
      Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) | Ty::Bytes(_) => None,
      // Not known yet, or already reported.
      Ty::Never | Ty::Generic | Ty::Param(_) | Ty::Error => None,
      // Told apart by which one it is.
      Ty::Host(_) => None,
      ty if crate::vectors::vector_of(ty).is_some() || crate::vectors::mask_of(ty).is_some() => {
        Some(None)
      }
      Ty::Instance(name, args, _) => {
        // (A struct may hold others of itself.)
        if inside.contains(name) {
          return None;
        }
        inside.push(*name);
        let fields = self.instance_fields(name, args, None).unwrap_or_default();
        fields.iter().find_map(|(field, ty)| {
          ty.each()
            .iter()
            .find_map(|t| self.not_a_key(t, inside))
            .map(|why| Some(why.unwrap_or_else(|| (field.clone(), ty.clone()))))
        })
      }
      // A tuple of keys, element by element.
      Ty::Tuple(elements) => elements.iter().enumerate().find_map(|(i, ty)| {
        ty.each()
          .iter()
          .find_map(|t| self.not_a_key(t, inside))
          .map(|why| Some(why.unwrap_or_else(|| (i.to_string(), ty.clone()))))
      }),
      _ => Some(None),
    }
  }

  /// Whether a key of type `given` may be one of a map whose keys are `key`.
  pub(super) fn check_key_fits(&mut self, key: &Ty, given: &Ty, span: TextRange) -> bool {
    if !self.check_map_key(given, span) {
      return false;
    }
    if matches!(key, Ty::Never) || Ty::assignable_from(given, key) {
      return true;
    }
    self.diagnostics.push(
      Diagnostic::error(
        "type::map_key",
        format!("this map's keys aren't {}", plural(given)),
        span,
      )
      .with_primary_label(format!(
        "expected `{}`, found `{}`",
        key.written(),
        given.written()
      )),
    );
    false
  }

  /// Checks the key given to a map's `method`: one not yet known to fit, as from `[:]`.
  pub(super) fn check_keys_given(
    &mut self,
    method: &str,
    args: &[Ty],
    ast: &ast::expr::FunctionCall,
  ) -> bool {
    if args.is_empty() || matches!(method, "length" | "keys" | "values" | "entries") {
      return true;
    }
    let span = ast
      .args()
      .next()
      .map(|a| a.span())
      .unwrap_or_else(|| ast.span());
    self.check_map_key(&args[0], span)
  }

  /// A map whose keys or values are variants of an enum holds any of the enum's: `["a":
  /// Option::None]` takes an `Option::Some` too.
  pub(super) fn with_whole_enums(&self, ty: Ty) -> Ty {
    match ty {
      Ty::Map(key, value) => {
        let whole = |ty: Ty| match ty {
          Ty::Union(members) => Ty::union(members.iter().map(|m| self.fold_start(m))),
          one => self.fold_start(&one),
        };
        Ty::Map(Box::new(whole(*key)), Box::new(whole(*value)))
      }
      other => other,
    }
  }

  /// `value` is declared to be `declared`: a map literal has the types it's declared with,
  /// which an empty one can't tell, rather than those of what's in it.
  pub(super) fn settle_map(&mut self, value: &TypedDatabaseIdx, declared: &Ty) {
    if let (TypedExpr::Map { ty, .. }, Ty::Map(..)) = (self.ty_db.expr(value), declared) {
      if Ty::assignable_from(ty, declared) && !declared.has_unknown() {
        self.ty_db.edit_ty(value, |_| declared.clone());
      }
    }
  }

  /// `value` is declared to be `declared`: a channel that doesn't say what it carries
  /// (`channel()`'s) carries what it's declared to (docs/design/channels.md).
  pub(super) fn settle_channel(&mut self, value: &TypedDatabaseIdx, declared: &Ty) {
    let open = matches!(self.ty_db.expr(value).ty_ref().as_ref(), Ty::Channel(t) if matches!(**t, Ty::Generic));
    if open && matches!(declared, Ty::Channel(_)) && !declared.has_unknown() {
      self.ty_db.edit_ty(value, |_| declared.clone());
    }
  }

  /// `value` is declared to be `declared`: a struct with a type parameter that nothing says yet
  /// (`Rows::new(3)`, declared a `Rows<f32>`) has what it's declared to.
  pub(super) fn settle_struct(&mut self, value: &TypedDatabaseIdx, declared: &Ty) {
    let Ty::Instance(name, declared_args, _) = declared else {
      return;
    };
    if Self::mentions_param(declared) {
      return;
    }
    let settled = match self.ty_db.expr(value).ty_ref().as_ref() {
      Ty::Instance(own, args, known) if own == name => {
        let settle = |(i, declared): (usize, &Ty)| match args.get(i) {
          Some(arg) if !arg.has_unknown() => arg.clone(),
          _ => declared.clone(),
        };
        let args = declared_args.iter().enumerate().map(settle).collect();
        Ty::Instance(*name, args, known.clone())
      }
      _ => return,
    };
    self.ty_db.edit_ty(value, |_| settled.clone());
  }

  /// Whether `ty` is a channel that doesn't say what it carries.
  pub(super) fn is_open_channel(ty: &Ty) -> bool {
    matches!(ty, Ty::Channel(t) if matches!(**t, Ty::Generic))
  }

  /// What a loop over `iterable` goes through: a map's entries, or itself.
  pub(super) fn entries_of_map(&mut self, iterable: TypedDatabaseIdx) -> TypedDatabaseIdx {
    let Ty::Map(key, value) = self.ty_db.expr(&iterable).ty() else {
      return iterable;
    };
    let ty = Ty::array_of(Ty::map_entry(&key, &value));
    let method = self.ty_db.alloc(TypedExpr::ObjectFieldAccess {
      object: iterable,
      field: "entries".to_string(),
      ty: Ty::Function {
        params: Vec::new(),
        ret: Some(Box::new(ty.clone())),
      },
    });
    let ret = self.ty_db.alloc(TypedExpr::Unresolved);
    self.ty_db.alloc(TypedExpr::FunctionCall {
      args: Vec::new(),
      def: method,
      ret,
      ty,
    })
  }
}

/// `strings`, for saying that a map's keys aren't.
fn plural(ty: &Ty) -> String {
  match ty {
    Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) => format!("{}s", ty.written()),
    _ => format!("`{}`", ty.written()),
  }
}
