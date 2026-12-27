//! Which structs' instances a program's `==` could confuse. The JavaScript backend makes
//! an instance a plain object of its fields, so two of different structs (`Color::Red` and
//! `Color::Green`, with none) look the same unless each carries its struct's name. A map's
//! keys need it too, to be told apart, and named when there's no such one; and so does
//! what's printed, which is written with it.

use crate::typed_hir::BinaryOp;

use super::*;

/// The structs whose instances have to carry their names for `==` to tell them apart.
#[derive(Debug, Default, Clone, PartialEq)]
pub enum ComparedStructs {
  #[default]
  None,
  These(FxHashSet<String>),
  /// Any: a value whose type isn't known is compared.
  All,
}

impl ComparedStructs {
  pub fn contains(&self, name: &str) -> bool {
    match self {
      ComparedStructs::None => false,
      ComparedStructs::These(names) => names.contains(name),
      ComparedStructs::All => true,
    }
  }
}

impl TyCheck {
  /// The structs that some `==` or `!=` compares with a different one, or might, those in
  /// maps' keys, and those printed.
  pub fn compared_structs(&self) -> ComparedStructs {
    let mut all = FxHashSet::default();
    for expr in self.ty_db.exprs() {
      if let Ty::Map(key, _) = expr.ty_ref().as_ref() {
        if !self.structs_in(key, &mut all) {
          return ComparedStructs::All;
        }
      }
      if let TypedExpr::FunctionCall { def, args, .. } = expr {
        if self.writes_its_arguments(def)
          && !args
            .iter()
            .all(|a| self.structs_in(&self.ty_db.expr(a).ty(), &mut all))
        {
          return ComparedStructs::All;
        }
        continue;
      }
      let TypedExpr::Binary {
        op: BinaryOp::Eq | BinaryOp::Neq,
        lhs,
        rhs,
        ..
      } = expr
      else {
        continue;
      };
      let (lhs, rhs) = (self.ty_db.expr(lhs).ty(), self.ty_db.expr(rhs).ty());
      if is_plain(&lhs) || is_plain(&rhs) {
        continue;
      }
      let mut names = FxHashSet::default();
      if !(self.structs_in(&lhs, &mut names) && self.structs_in(&rhs, &mut names)) {
        return ComparedStructs::All;
      }
      // Two instances of the only struct there is are told apart by their fields.
      if names.len() > 1 {
        all.extend(names);
      }
    }
    if all.is_empty() {
      ComparedStructs::None
    } else {
      ComparedStructs::These(all)
    }
  }

  /// Whether `def`, what's called, writes values of any type: `print`, `os`'s leaf for
  /// stdout and stderr, `json`'s writer, or what `assert` shows its sides with.
  pub fn writes_its_arguments(&self, def: &TypedDatabaseIdx) -> bool {
    matches!(self.ty_db.expr(def), TypedExpr::VariableRef { var, .. } if var == "print" || var == "__os_write" || var == "__json_text" || var == hir::asserts::WRITTEN)
  }

  /// For an enum's variant (`Shape::Circle`), whether every variant of its enum is without
  /// fields, so JSON writes them as their names alone; `None` for a struct that isn't one.
  pub fn names_only_enum(&self, variant: &str) -> Option<bool> {
    let variants = self
      .enum_variants
      .values()
      .find(|vs| vs.iter().any(|v| v == variant))?;
    Some(
      variants
        .iter()
        .all(|v| self.struct_fields.get(v).is_none_or(|f| f.is_empty())),
    )
  }

  /// The enums whose variants are all without fields, by their variants' names.
  pub fn names_only_variants(&self) -> Vec<String> {
    self
      .enum_variants
      .values()
      .filter(|vs| {
        vs.iter()
          .all(|v| self.struct_fields.get(v).is_none_or(|f| f.is_empty()))
      })
      .flatten()
      .cloned()
      .collect()
  }

  /// `fields`, of an instance of the struct `name`, in the order it declares them.
  pub fn fields_as_declared(&self, name: &str, mut fields: Vec<String>) -> Vec<String> {
    if let Some(declared) = self.struct_fields.get(name) {
      fields.sort_by_key(|f| declared.iter().position(|(d, _)| d == f));
    }
    fields
  }

  /// Adds to `names` the structs a value of type `ty` may be an instance of or hold.
  /// `false` when it could be any: its type isn't known, or is only known by its fields.
  fn structs_in(&self, ty: &Ty, names: &mut FxHashSet<String>) -> bool {
    match ty {
      Ty::Number(..)
      | Ty::String(_)
      | Ty::Bytes(_)
      | Ty::Boolean(_)
      | Ty::Function { .. }
      | Ty::Task(_)
      | Ty::Host(_)
      | Ty::Void
      | Ty::Never => true,
      Ty::Channel(t) => self.structs_in(t, names),
      Ty::Array(ArrayTy::Elements(elems)) => elems.iter().all(|e| self.structs_in(e, names)),
      Ty::Array(ArrayTy::Of(elem)) => self.structs_in(elem, names),
      Ty::Tuple(elems) => elems.iter().all(|e| self.structs_in(e, names)),
      Ty::Union(members) => members.iter().all(|m| self.structs_in(m, names)),
      Ty::Map(key, value) => self.structs_in(key, names) && self.structs_in(value, names),
      Ty::Instance(name, args, _) => {
        args.iter().all(|a| self.structs_in(a, names))
          && (!names.insert(name.to_string())
            || self.struct_fields.get(name.as_str()).is_some_and(|fields| {
              fields
                .iter()
                // (A type parameter is the argument in its place, looked at above.)
                .all(|(_, field)| matches!(field, Ty::Param(_)) || self.structs_in(field, names))
            }))
      }
      Ty::Object(_) | Ty::Param(_) | Ty::Trait(_) | Ty::Generic | Ty::Error => false,
    }
  }
}

/// Whether every value of type `ty` is a number, string, boolean or bytes, which no
/// instance is equal to.
fn is_plain(ty: &Ty) -> bool {
  match ty {
    Ty::Union(members) => members.iter().all(is_plain),
    t => matches!(
      t,
      Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) | Ty::Bytes(_)
    ),
  }
}
