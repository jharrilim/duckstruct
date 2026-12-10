//! Values in the LLVM backend, and array lowering.
//!
//! An array is a `{ ptr data, i64 len }` struct whose elements all have one kind (the
//! generator's array registry says which). Literals and `.push` allocate their elements
//! with `malloc`, so arrays can be returned, stored and captured; like strings they are
//! never freed. Arrays are immutable: `.push` returns a new array.

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::{BasicType, BasicTypeEnum, StructType};
use inkwell::values::{
  BasicMetadataValueEnum, BasicValueEnum, FloatValue, IntValue, PointerValue, StructValue,
  ValueKind,
};
use inkwell::AddressSpace;

/// A compiled value: `f64` number, `i1` boolean, NUL-terminated `i8*` string, or a struct
/// for objects, function values and arrays.
#[derive(Debug, Copy, Clone)]
pub(crate) enum CompiledVal<'ctx> {
  Float(FloatValue<'ctx>),
  /// An `i1`: `true` is 1, `false` is 0.
  Bool(IntValue<'ctx>),
  /// Pointer to first byte; must be NUL-terminated for `printf` / libc string calls.
  String(PointerValue<'ctx>),
  /// An object, as an LLVM struct value laid out by the generator's shape `shape`.
  Object {
    value: StructValue<'ctx>,
    shape: usize,
  },
  /// A function value: the struct of what it captured, plus which function it is
  /// (the generator's function shape `shape`).
  Func {
    env: StructValue<'ctx>,
    shape: usize,
  },
  /// An array: a `{ ptr, i64 }` struct; `arr` is its entry in the generator's array
  /// registry, which records the element kind.
  Array {
    value: StructValue<'ctx>,
    arr: usize,
  },
}

impl<'ctx> CompiledVal<'ctx> {
  /// Wrap a scalar LLVM value (a call result or a loaded global) by its LLVM type:
  /// `double` is a number, `i1` a boolean and a pointer a string.
  pub(crate) fn from_basic(value: BasicValueEnum<'ctx>) -> Result<Self, String> {
    match value {
      BasicValueEnum::FloatValue(f) => Ok(CompiledVal::Float(f)),
      BasicValueEnum::IntValue(i) if i.get_type().get_bit_width() == 1 => Ok(CompiledVal::Bool(i)),
      BasicValueEnum::PointerValue(p) => Ok(CompiledVal::String(p)),
      other => Err(format!("LLVM backend: unexpected LLVM value {:?}", other)),
    }
  }

  /// Like `from_basic`, but also handles objects, whose layout `kind` supplies.
  pub(crate) fn from_basic_kind(
    value: BasicValueEnum<'ctx>,
    kind: super::Kind,
  ) -> Result<Self, String> {
    match kind {
      super::Kind::Object(shape) => Ok(CompiledVal::Object {
        value: value.into_struct_value(),
        shape,
      }),
      super::Kind::Func(shape) => Ok(CompiledVal::Func {
        env: value.into_struct_value(),
        shape,
      }),
      super::Kind::Array(arr) => Ok(CompiledVal::Array {
        value: value.into_struct_value(),
        arr,
      }),
      _ => Self::from_basic(value),
    }
  }

  /// The value as an LLVM value, for arguments, returns, stores and phi nodes. Arrays have
  /// none.
  pub(crate) fn as_basic(&self) -> Option<BasicValueEnum<'ctx>> {
    match *self {
      CompiledVal::Float(f) => Some(f.into()),
      CompiledVal::Bool(b) => Some(b.into()),
      CompiledVal::String(p) => Some(p.into()),
      CompiledVal::Object { value, .. } => Some(value.into()),
      CompiledVal::Func { env, .. } => Some(env.into()),
      CompiledVal::Array { value, .. } => Some(value.into()),
    }
  }

  fn kind(&self) -> &'static str {
    match self {
      CompiledVal::Float(_) => "a number",
      CompiledVal::Bool(_) => "a boolean",
      CompiledVal::String(_) => "a string",
      CompiledVal::Object { .. } => "an object",
      CompiledVal::Func { .. } => "a function",
      CompiledVal::Array { .. } => "an array",
    }
  }

  pub(crate) fn into_float(self) -> Result<FloatValue<'ctx>, String> {
    match self {
      CompiledVal::Float(f) => Ok(f),
      other => Err(format!(
        "LLVM backend: this position expects a number, but {} was produced",
        other.kind()
      )),
    }
  }

  pub(crate) fn into_bool(self) -> Result<IntValue<'ctx>, String> {
    match self {
      CompiledVal::Bool(b) => Ok(b),
      other => Err(format!(
        "LLVM backend: this position expects a boolean, but {} was produced",
        other.kind()
      )),
    }
  }

  pub(crate) fn into_string(self) -> Result<PointerValue<'ctx>, String> {
    match self {
      CompiledVal::String(p) => Ok(p),
      other => Err(format!(
        "LLVM backend: this position expects a string, but {} was produced",
        other.kind()
      )),
    }
  }
}

/// The LLVM type of every array: `{ ptr data, i64 len }`.
pub(crate) fn array_type<'ctx>(context: &'ctx Context) -> StructType<'ctx> {
  context.struct_type(
    &[
      context.ptr_type(AddressSpace::default()).into(),
      context.i64_type().into(),
    ],
    false,
  )
}

/// The data pointer and length of an array value.
pub(crate) fn array_parts<'ctx>(
  builder: &Builder<'ctx>,
  array: StructValue<'ctx>,
) -> Result<(PointerValue<'ctx>, IntValue<'ctx>), String> {
  let data = builder
    .build_extract_value(array, 0, "arr_data")
    .map_err(|e| e.to_string())?
    .into_pointer_value();
  let len = builder
    .build_extract_value(array, 1, "arr_len")
    .map_err(|e| e.to_string())?
    .into_int_value();
  Ok((data, len))
}

fn make_array<'ctx>(
  context: &'ctx Context,
  builder: &Builder<'ctx>,
  data: PointerValue<'ctx>,
  len: IntValue<'ctx>,
) -> Result<StructValue<'ctx>, String> {
  let v = builder
    .build_insert_value(array_type(context).get_undef(), data, 0, "arr")
    .map_err(|e| e.to_string())?;
  let v = builder
    .build_insert_value(v, len, 1, "arr")
    .map_err(|e| e.to_string())?;
  Ok(v.into_struct_value())
}

/// `malloc(count * sizeof(elem_ty))`.
fn malloc_elements<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  count: IntValue<'ctx>,
) -> Result<PointerValue<'ctx>, String> {
  let malloc_fn = module
    .get_function("malloc")
    .ok_or_else(|| "LLVM module missing malloc declaration".to_string())?;
  let elem_size = elem_ty
    .size_of()
    .ok_or_else(|| "LLVM backend: array element has no size".to_string())?;
  let elem_size = builder
    .build_int_cast(elem_size, context.i64_type(), "elem_size")
    .map_err(|e| e.to_string())?;
  let bytes = builder
    .build_int_mul(count, elem_size, "arr_bytes")
    .map_err(|e| e.to_string())?;
  let call = builder
    .build_call(
      malloc_fn,
      &[BasicMetadataValueEnum::IntValue(bytes)],
      "arr_alloc",
    )
    .map_err(|e| e.to_string())?;
  match call.try_as_basic_value() {
    ValueKind::Basic(bv) => Ok(bv.into_pointer_value()),
    _ => Err("malloc produced no value".to_string()),
  }
}

/// A new array holding `elems`, each of type `elem_ty` (`None` for an empty array whose
/// element kind isn't known).
pub(crate) fn build_array<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  elem_ty: Option<BasicTypeEnum<'ctx>>,
  elems: &[BasicValueEnum<'ctx>],
) -> Result<StructValue<'ctx>, String> {
  let i64_t = context.i64_type();
  let len = i64_t.const_int(elems.len() as u64, false);
  let data = match elem_ty {
    Some(elem_ty) if !elems.is_empty() => {
      let data = malloc_elements(context, module, builder, elem_ty, len)?;
      for (i, v) in elems.iter().enumerate() {
        let slot = element_ptr(builder, elem_ty, data, i64_t.const_int(i as u64, false))?;
        builder.build_store(slot, *v).map_err(|e| e.to_string())?;
      }
      data
    }
    _ => context.ptr_type(AddressSpace::default()).const_null(),
  };
  make_array(context, builder, data, len)
}

fn element_ptr<'ctx>(
  builder: &Builder<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  data: PointerValue<'ctx>,
  index: IntValue<'ctx>,
) -> Result<PointerValue<'ctx>, String> {
  unsafe { builder.build_gep(elem_ty, data, &[index], "elem_ptr") }.map_err(|e| e.to_string())
}

/// Element `index` of the array whose data starts at `data`.
pub(crate) fn load_element<'ctx>(
  builder: &Builder<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  data: PointerValue<'ctx>,
  index: IntValue<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let slot = element_ptr(builder, elem_ty, data, index)?;
  builder
    .build_load(elem_ty, slot, "elem")
    .map_err(|e| e.to_string())
}

/// A new array: `array`'s elements followed by `new_elem` (duckstruct's `push`).
pub(crate) fn array_push<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  array: StructValue<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  new_elem: BasicValueEnum<'ctx>,
) -> Result<StructValue<'ctx>, String> {
  let i64_t = context.i64_type();
  let (old_data, old_len) = array_parts(builder, array)?;
  let new_len = builder
    .build_int_add(old_len, i64_t.const_int(1, false), "push_len")
    .map_err(|e| e.to_string())?;
  let new_data = malloc_elements(context, module, builder, elem_ty, new_len)?;
  let elem_size = elem_ty
    .size_of()
    .ok_or_else(|| "LLVM backend: array element has no size".to_string())?;
  let elem_size = builder
    .build_int_cast(elem_size, i64_t, "elem_size")
    .map_err(|e| e.to_string())?;
  let old_bytes = builder
    .build_int_mul(old_len, elem_size, "push_bytes")
    .map_err(|e| e.to_string())?;
  builder
    .build_memcpy(new_data, 8, old_data, 8, old_bytes)
    .map_err(|e| e.to_string())?;
  let last = element_ptr(builder, elem_ty, new_data, old_len)?;
  builder
    .build_store(last, new_elem)
    .map_err(|e| e.to_string())?;
  make_array(context, builder, new_data, new_len)
}
