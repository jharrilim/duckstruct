//! What values are at the LLVM level (`Kind`), the layouts of objects and function
//! values, and the generator's registries of them.

use inkwell::context::Context;
use inkwell::types::BasicTypeEnum;
use inkwell::AddressSpace;
use tycheck::{typed_db::TypedDatabaseIdx, typed_hir::Ty};

use super::array::{self, CompiledVal};
use super::LlvmGenerator;

/// What a value is at the LLVM level. User functions get one LLVM function per combination
/// of argument kinds (`f_greet__s` for a string argument); all-number versions keep the
/// plain name (`f_greet`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Kind {
  Number,
  Bool,
  Str,
  /// An object or struct instance: index into the generator's shape registry.
  Object(usize),
  /// A function value: index into the generator's function-shape registry, which says
  /// which definition it is and what it captured.
  Func(usize),
  /// An array: index into the generator's array registry, which records the element kind.
  Array(usize),
  /// A machine integer (`i64`) for array lengths, loop counters and indices in MIR. Never
  /// a language value: `.length()` and a loop's index are converted to numbers.
  Int,
}

impl Kind {
  pub(crate) fn of(val: &CompiledVal<'_>) -> Result<Self, String> {
    match val {
      CompiledVal::Float(_) => Ok(Kind::Number),
      CompiledVal::Bool(_) => Ok(Kind::Bool),
      CompiledVal::String(_) => Ok(Kind::Str),
      CompiledVal::Object { shape, .. } => Ok(Kind::Object(*shape)),
      CompiledVal::Func { shape, .. } => Ok(Kind::Func(*shape)),
      CompiledVal::Array { arr, .. } => Ok(Kind::Array(*arr)),
    }
  }

  pub(crate) fn code(self) -> String {
    match self {
      Kind::Number => "n".to_string(),
      Kind::Bool => "b".to_string(),
      Kind::Str => "s".to_string(),
      Kind::Object(id) => format!("o{}", id),
      Kind::Func(id) => format!("c{}", id),
      Kind::Array(id) => format!("a{}", id),
      Kind::Int => "i".to_string(),
    }
  }
}

/// The layout of an object: its fields sorted by name (so `{ a, b }` and `{ b, a }` share
/// one layout), plus the struct name for `new Name { }` instances. Lowered to an LLVM
/// struct with the fields in this order.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Shape {
  pub(crate) name: Option<String>,
  pub(crate) fields: Vec<(String, Kind)>,
}

/// A function value's identity: the definition it runs (`def`, a `TypedExpr::FunctionDef`),
/// its name if it has one, and the variables it captured, sorted by name. At runtime the
/// value is just an LLVM struct of the captured values; which code to run is known at
/// compile time, so calls through function values are direct calls.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct FuncShape {
  pub(crate) def: TypedDatabaseIdx,
  pub(crate) name: Option<String>,
  pub(crate) captures: Vec<(String, Kind)>,
}

impl<'tycheck> LlvmGenerator<'tycheck> {
  /// The id of `shape`, registering it the first time it is seen.
  pub(crate) fn intern_shape(&self, shape: Shape) -> usize {
    let mut shapes = self.shapes.borrow_mut();
    if let Some(i) = shapes.iter().position(|s| *s == shape) {
      return i;
    }
    shapes.push(shape);
    shapes.len() - 1
  }

  pub(crate) fn shape(&self, id: usize) -> Shape {
    self.shapes.borrow()[id].clone()
  }

  /// The id of `shape`, registering it the first time it is seen. Fails past a generous
  /// limit, which only a function that builds ever-deeper closures of itself reaches.
  pub(crate) fn intern_func(&self, shape: FuncShape) -> Result<usize, String> {
    let mut shapes = self.func_shapes.borrow_mut();
    if let Some(i) = shapes.iter().position(|s| *s == shape) {
      return Ok(i);
    }
    if shapes.len() >= 10_000 {
      return Err(
        "LLVM backend: too many distinct function values (closures nesting without end?)"
          .to_string(),
      );
    }
    shapes.push(shape);
    Ok(shapes.len() - 1)
  }

  pub(crate) fn func_shape(&self, id: usize) -> FuncShape {
    self.func_shapes.borrow()[id].clone()
  }

  /// The id of arrays whose elements are `elem` (`None`: no elements, kind unknown).
  pub(crate) fn intern_array(&self, elem: Option<Kind>) -> usize {
    let mut arrays = self.arrays.borrow_mut();
    if let Some(i) = arrays.iter().position(|e| *e == elem) {
      return i;
    }
    arrays.push(elem);
    arrays.len() - 1
  }

  pub(crate) fn array_elem(&self, id: usize) -> Option<Kind> {
    self.arrays.borrow()[id]
  }

  /// The kind two values joining (if/else branches, loop iterations, a function's
  /// returns) can share: equal kinds, or an empty array of unknown element kind (`[]`)
  /// with any other array, which have the same LLVM type. `None` if they can't join.
  pub(crate) fn join_kinds(&self, a: Kind, b: Kind) -> Option<Kind> {
    match (a, b) {
      _ if a == b => Some(a),
      (Kind::Array(x), Kind::Array(y)) => match (self.array_elem(x), self.array_elem(y)) {
        (None, _) => Some(b),
        (_, None) => Some(a),
        _ => None,
      },
      _ => None,
    }
  }

  /// The array kind for elements `elems`, which must all be of one kind.
  pub(crate) fn array_kind_of(&self, elems: &[CompiledVal<'_>]) -> Result<usize, String> {
    let mut elem: Option<Kind> = None;
    for v in elems {
      let k = Kind::of(v)?;
      match elem {
        None => elem = Some(k),
        Some(e) if e == k => {}
        Some(_) => {
          return Err(
            "LLVM backend: arrays must hold one kind of value (all numbers, all strings, ...)"
              .to_string(),
          )
        }
      }
    }
    Ok(self.intern_array(elem))
  }

  /// The kind for a type the checker has pinned down, if the backend can represent it.
  pub(crate) fn kind_from_ty(&self, ty: &Ty) -> Option<Kind> {
    match ty {
      Ty::Number(_) => Some(Kind::Number),
      Ty::Boolean(_) => Some(Kind::Bool),
      Ty::String(_) => Some(Kind::Str),
      Ty::Object(Some(fields)) => {
        let mut kinds = fields
          .iter()
          .map(|(name, t)| self.kind_from_ty(t).map(|k| (name.clone(), k)))
          .collect::<Option<Vec<_>>>()?;
        kinds.sort_by(|a, b| a.0.cmp(&b.0));
        Some(Kind::Object(self.intern_shape(Shape {
          name: None,
          fields: kinds,
        })))
      }
      Ty::Array(Some(elems)) => {
        let mut kinds = elems.iter().map(|t| self.kind_from_ty(t));
        let first = match kinds.next() {
          None => return Some(Kind::Array(self.intern_array(None))),
          Some(k) => k?,
        };
        for k in kinds {
          if k? != first {
            return None;
          }
        }
        Some(Kind::Array(self.intern_array(Some(first))))
      }
      // A struct instance: its declared fields, sorted like an object literal's.
      Ty::Instance(name) => {
        let declared = self
          .tycheck
          .struct_fields
          .get(name)
          .cloned()
          .unwrap_or_default();
        let mut fields = declared
          .iter()
          .map(|(n, t)| self.kind_from_ty(t).map(|k| (n.clone(), k)))
          .collect::<Option<Vec<_>>>()?;
        fields.sort_by(|a, b| a.0.cmp(&b.0));
        Some(Kind::Object(self.intern_shape(Shape {
          name: Some(name.clone()),
          fields,
        })))
      }
      _ => None,
    }
  }

  pub(crate) fn kind_type<'ctx>(&self, kind: Kind, context: &'ctx Context) -> BasicTypeEnum<'ctx> {
    match kind {
      Kind::Number => context.f64_type().into(),
      Kind::Bool => context.bool_type().into(),
      Kind::Str => context.ptr_type(AddressSpace::default()).into(),
      Kind::Object(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .shape(id)
          .fields
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        context.struct_type(&fields, false).into()
      }
      Kind::Array(_) => array::array_type(context).into(),
      Kind::Int => context.i64_type().into(),
      Kind::Func(id) => {
        let fields: Vec<BasicTypeEnum> = self
          .func_shape(id)
          .captures
          .iter()
          .map(|(_, k)| self.kind_type(*k, context))
          .collect();
        context.struct_type(&fields, false).into()
      }
    }
  }
}
