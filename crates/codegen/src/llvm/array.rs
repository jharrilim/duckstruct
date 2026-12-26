//! Arrays in the LLVM backend.
//!
//! An array is a `{ ptr data, i64 len }` struct whose elements all have one kind (the
//! generator's array registry says which). Literals put their elements in a counted
//! buffer from `ds_alloc_rc`, shared by copies of the array value and freed when its count
//! reaches zero (see `rc`). `.push` is in `updates`: it returns a new array, reusing the
//! buffer in place when nothing else holds it. So is `reserve`, for a loop that gives an
//! element for each one it's over.

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::types::{BasicType, BasicTypeEnum, IntType, StructType};
use inkwell::values::{
  BasicMetadataValueEnum, BasicValue, BasicValueEnum, IntValue, PointerValue, StructValue,
  ValueKind,
};
use inkwell::AddressSpace;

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

/// A counted buffer for `count` elements of `elem_ty`
/// (`ds_alloc_rc(count * sizeof(elem_ty), count, count)`).
pub(crate) fn malloc_elements<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  count: IntValue<'ctx>,
) -> Result<PointerValue<'ctx>, String> {
  let alloc_rc = module
    .get_function(super::runtime::ALLOC_RC)
    .ok_or_else(|| "LLVM module is missing the runtime's ds_alloc_rc".to_string())?;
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
      alloc_rc,
      &[
        BasicMetadataValueEnum::IntValue(bytes),
        count.into(),
        count.into(),
      ],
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
        store_slot(builder, slot, *v)?;
      }
      data
    }
    _ => context.ptr_type(AddressSpace::default()).const_null(),
  };
  make_array(context, builder, data, len)
}

pub(crate) fn element_ptr<'ctx>(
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
  load_slot(builder, elem_ty, slot)
}

/// The element at `slot`, of type `elem_ty`.
///
/// A boolean takes a byte, 0 or 1, and is read and written as one here. LLVM does the same with an `i1`,
/// but leaves loops that do alone: it wouldn't do several at a time, nor make one that fills an array a
/// `memset`.
pub(crate) fn load_slot<'ctx>(
  builder: &Builder<'ctx>,
  elem_ty: BasicTypeEnum<'ctx>,
  slot: PointerValue<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  let Some(bool_t) = boolean_type(elem_ty) else {
    return builder
      .build_load(elem_ty, slot, "elem")
      .map_err(|e| e.to_string());
  };
  let context = bool_t.get_context();
  let byte_t = context.i8_type();
  let byte = builder
    .build_load(byte_t, slot, "elem")
    .map_err(|e| e.to_string())?;
  let limits = [0, 2].map(|x| byte_t.const_int(x, false).into());
  if let Some(load) = byte.as_instruction_value() {
    load
      .set_metadata(context.metadata_node(&limits), context.get_kind_id("range"))
      .map_err(|e| e.to_string())?;
  }
  builder
    .build_int_truncate(byte.into_int_value(), bool_t, "elem_bool")
    .map(Into::into)
    .map_err(|e| e.to_string())
}

/// Writes the element at `slot` (see [`load_slot`]).
pub(crate) fn store_slot<'ctx>(
  builder: &Builder<'ctx>,
  slot: PointerValue<'ctx>,
  value: BasicValueEnum<'ctx>,
) -> Result<(), String> {
  let value = match boolean_type(value.get_type()) {
    Some(bool_t) => {
      let byte_t = bool_t.get_context().i8_type();
      builder
        .build_int_z_extend(value.into_int_value(), byte_t, "elem_byte")
        .map_err(|e| e.to_string())?
        .into()
    }
    None => value,
  };
  builder
    .build_store(slot, value)
    .map(|_| ())
    .map_err(|e| e.to_string())
}

fn boolean_type(ty: BasicTypeEnum) -> Option<IntType> {
  match ty {
    BasicTypeEnum::IntType(t) if t.get_bit_width() == 1 => Some(t),
    _ => None,
  }
}

/// Write element `index` of the array whose data starts at `data`.
pub(crate) fn store_element<'ctx>(
  builder: &Builder<'ctx>,
  data: PointerValue<'ctx>,
  index: IntValue<'ctx>,
  value: BasicValueEnum<'ctx>,
) -> Result<(), String> {
  let slot = element_ptr(builder, value.get_type(), data, index)?;
  store_slot(builder, slot, value)
}
