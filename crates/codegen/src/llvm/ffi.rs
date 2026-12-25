//! Calling C functions a program declares in `extern` blocks (docs/design/ffi.md).
//!
//! Each call declares its C function with the types its parameters and result cross as,
//! and calls it directly: what goes in is only read. A string's characters are followed by
//! a NUL already, so its pointer is passed as it is. A string coming back is copied by the
//! C runtime, `ffi.c`, which makes it with `ds_ffi_block(text, length)`, defined here.

use hir::CType;
use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::builder::Builder;
use inkwell::types::{BasicMetadataTypeEnum, BasicTypeEnum};
use inkwell::values::{BasicMetadataValueEnum, BasicValueEnum};

use super::net::Net;
use inkwell::types::BasicType;
use tycheck::typed_hir::NumTy;

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|e| format!("LLVM builder error: {}", e))
}

/// The C runtime, linked into a program that takes text from C.
pub const RUNTIME_C: &str = include_str!("ffi.c");

pub(super) const BLOCK: &str = "ds_ffi_block";
pub(super) const TEXT: &str = "ds_ffi_text";

/// The C runtime's functions a program calls: one that uses any needs it linked.
pub(super) const FUNCTIONS: &[&str] = &[
  TEXT,
  "ds_ffi_pass",
  "ds_ffi_text_n",
  "ds_ffi_bytes_n",
  "ds_ffi_export_bytes",
  "ds_ffi_export_copy",
  "ds_ffi_free",
  "ds_library_enter",
  "ds_library_leave",
  "ds_ffi_zeroed",
  "ds_ffi_address",
  "ds_ffi_taken",
  "ds_ffi_handle_put",
  "ds_ffi_handle_get",
  "ds_ffi_handle_take",
  "ds_ffi_handle_message",
  "ds_ffi_lend",
  "ds_ffi_kept_here",
  "ds_ffi_called_back",
  "ds_ffi_keep",
  "ds_ffi_release_kept",
];

/// Whether what C gives for `t` is a string or bytes the runtime made with `ds_ffi_block`.
fn made(t: CType, symbol: &str) -> bool {
  matches!(t, CType::MadeText | CType::MadeBytes) || symbol == "ds_ffi_handle_message"
}

/// The LLVM type a value crosses as.
fn c_type<'ctx>(c: &Net<'_, 'ctx>, t: CType) -> Result<BasicTypeEnum<'ctx>, String> {
  let ctx = c.context;
  Ok(match t {
    CType::Num(n) => match n {
      NumTy::I8 | NumTy::U8 => ctx.i8_type().into(),
      NumTy::I16 | NumTy::U16 => ctx.i16_type().into(),
      NumTy::I32 | NumTy::U32 => ctx.i32_type().into(),
      NumTy::I64 | NumTy::U64 => ctx.i64_type().into(),
      NumTy::F32 => ctx.f32_type().into(),
      NumTy::F64 => ctx.f64_type().into(),
      other => {
        return Err(format!(
          "LLVM backend: a `{}` can't cross into C",
          other.name()
        ))
      }
    },
    CType::Bool => ctx.bool_type().into(),
    CType::Str
    | CType::Bytes
    | CType::Array(_)
    | CType::Text
    | CType::OptionalText
    | CType::Handle
    | CType::OptionalHandle
    | CType::Ptr
    | CType::OptionalPtr
    | CType::MadeText
    | CType::MadeBytes
    | CType::Struct
    | CType::Buffer
    | CType::Callback(_)
    | CType::Context => c.ptr_t().into(),
    CType::HandleId => ctx.i64_type().into(),
    CType::Nothing => return Err("LLVM backend: nothing can't be given to C".to_string()),
  })
}

/// How C's calling convention has a value narrower than 32 bits widened, as clang declares
/// it: `signext` for a signed integer, `zeroext` for an unsigned one or a `bool`.
fn extension(t: CType) -> Option<&'static str> {
  match t {
    CType::Num(NumTy::I8 | NumTy::I16) => Some("signext"),
    CType::Num(NumTy::U8 | NumTy::U16) | CType::Bool => Some("zeroext"),
    _ => None,
  }
}

/// `function`, which C calls with `params` and has give `ret`: those narrower than 32 bits
/// marked to be widened, as `call` marks a C function's.
pub(crate) fn widen<'ctx>(
  context: &'ctx inkwell::context::Context,
  function: inkwell::values::FunctionValue<'ctx>,
  params: &[CType],
  ret: CType,
) {
  let attribute =
    |name: &str| context.create_enum_attribute(Attribute::get_named_enum_kind_id(name), 0);
  for (i, t) in params.iter().enumerate() {
    if let Some(name) = extension(*t) {
      function.add_attribute(AttributeLoc::Param(i as u32), attribute(name));
    }
  }
  if let Some(name) = extension(ret) {
    function.add_attribute(AttributeLoc::Return, attribute(name));
  }
}

/// What's said of a C function whose name one of the compiled program's own functions has.
pub(crate) fn same_name(symbol: &str) -> String {
  format!(
    "the C function `{}` has the name of one the compiled program defines itself: give it another symbol",
    symbol
  )
}

/// A call of the C function `symbol`, with its arguments' values: its result, if it gives
/// one, a pointer as an `i64`. With `through`, an address (an `i64`), the call is of the
/// function there instead, `symbol` naming its type.
pub(crate) fn call<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  symbol: &str,
  args: &[(BasicValueEnum<'ctx>, CType, bool)],
  ret: CType,
  through: Option<BasicValueEnum<'ctx>>,
) -> Result<Option<BasicValueEnum<'ctx>>, String> {
  let ctx = c.context;
  // (The runtime's C file is linked whole, and it uses the block helper.)
  if made(ret, symbol) || symbol.starts_with("ds_ffi_") {
    c.block(BLOCK)?;
  }
  let params = args
    .iter()
    .map(|(_, t, slot)| match slot {
      true => Ok(c.ptr_t().into()),
      false => c_type(c, *t).map(BasicMetadataTypeEnum::from),
    })
    .collect::<Result<Vec<_>, _>>()?;
  let ty = match ret {
    CType::Nothing | CType::Str | CType::Bytes | CType::Array(_) | CType::HandleId => {
      ctx.void_type().fn_type(&params, false)
    }
    t => c_type(c, t)?.fn_type(&params, false),
  };
  let attribute =
    |name: &str| ctx.create_enum_attribute(Attribute::get_named_enum_kind_id(name), 0);
  if let Some(address) = through {
    let values = c_values(c, b, args)?;
    let at = e(b.build_int_to_ptr(address.into_int_value(), c.ptr_t(), "function"))?;
    let site = e(b.build_indirect_call(ty, at, &values, ""))?;
    for (i, (_, t, slot)) in args.iter().enumerate() {
      if let Some(name) = extension(*t).filter(|_| !slot) {
        site.add_attribute(AttributeLoc::Param(i as u32), attribute(name));
      }
    }
    if let Some(name) = extension(ret) {
      site.add_attribute(AttributeLoc::Return, attribute(name));
    }
    let result = match site.try_as_basic_value() {
      inkwell::values::ValueKind::Basic(v) => Some(v),
      _ => None,
    };
    return result_of(c, b, ret, result);
  }
  let f = match c.module.get_function(symbol) {
    Some(f) if f.count_basic_blocks() > 0 => {
      return Err(same_name(symbol))
    }
    Some(f) if f.get_type() == ty => f,
    Some(f) => {
      return Err(format!(
        "the C function `{}` is declared with different types: by an `extern` block, and by another or by Duckstruct's runtime, which calls it as `{}`",
        symbol,
        f.get_type().print_to_string().to_string()
      ))
    }
    None => {
      let f = c.external(symbol, ty);
      for (i, (_, t, slot)) in args.iter().enumerate() {
        if let Some(name) = extension(*t).filter(|_| !slot) {
          f.add_attribute(AttributeLoc::Param(i as u32), attribute(name));
        }
      }
      if let Some(name) = extension(ret) {
        f.add_attribute(AttributeLoc::Return, attribute(name));
      }
      f
    }
  };
  let values = c_values(c, b, args)?;
  let result = c.call(b, f, &values)?;
  result_of(c, b, ret, result)
}

/// The arguments of a C call as C takes them. An array is its elements' pointer and its
/// length: C gets the pointer. An address (of a handle, a `Ptr` or a slot) is an integer
/// until here.
fn c_values<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  args: &[(BasicValueEnum<'ctx>, CType, bool)],
) -> Result<Vec<BasicMetadataValueEnum<'ctx>>, String> {
  args
    .iter()
    .map(|(v, t, slot)| match t {
      _ if *slot => Ok(e(b.build_int_to_ptr(v.into_int_value(), c.ptr_t(), "slot"))?.into()),
      CType::Array(_) => Ok(e(b.build_extract_value(v.into_struct_value(), 0, "elements"))?.into()),
      CType::Handle
      | CType::OptionalHandle
      | CType::Ptr
      | CType::OptionalPtr
      | CType::Struct
      | CType::Callback(_) => {
        Ok(e(b.build_int_to_ptr(v.into_int_value(), c.ptr_t(), "address"))?.into())
      }
      // A box of a callback's captures, or 0 when it has none.
      CType::Context if v.is_int_value() => {
        Ok(e(b.build_int_to_ptr(v.into_int_value(), c.ptr_t(), "context"))?.into())
      }
      _ => Ok((*v).into()),
    })
    .collect::<Result<Vec<BasicMetadataValueEnum<'ctx>>, String>>()
}

/// What a C call gave, as the program has it: a pointer as an `i64`.
fn result_of<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  ret: CType,
  result: Option<BasicValueEnum<'ctx>>,
) -> Result<Option<BasicValueEnum<'ctx>>, String> {
  let ctx = c.context;
  Ok(match (ret, result) {
    (CType::MadeText | CType::MadeBytes, result) => result,
    (_, Some(p)) if p.is_pointer_value() => {
      Some(e(b.build_ptr_to_int(p.into_pointer_value(), ctx.i64_type(), "address"))?.into())
    }
    (_, result) => result,
  })
}

/// The type an `out` of `t` is in memory: a `bool` is a byte there.
fn memory_type<'ctx>(c: &Net<'_, 'ctx>, t: CType) -> Result<BasicTypeEnum<'ctx>, String> {
  match t {
    CType::Bool => Ok(c.context.i8_type().into()),
    t => c_type(c, t),
  }
}

/// A slot for an `out` of `t`, set to zero: its address, as an `i64`. It's made once, at the
/// function's start, so a call in a loop doesn't take more stack each time round.
pub(crate) fn slot<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  t: CType,
) -> Result<BasicValueEnum<'ctx>, String> {
  let ty = memory_type(c, t)?;
  let here = b
    .get_insert_block()
    .ok_or("LLVM backend: a slot outside a block")?;
  let entry = here
    .get_parent()
    .and_then(|f| f.get_first_basic_block())
    .ok_or("LLVM backend: a slot outside a function")?;
  let at_start = c.context.create_builder();
  match entry.get_first_instruction() {
    Some(first) => at_start.position_before(&first),
    None => at_start.position_at_end(entry),
  }
  let slot = e(at_start.build_alloca(ty, "out"))?;
  e(b.build_store(slot, ty.const_zero()))?;
  Ok(e(b.build_ptr_to_int(slot, c.context.i64_type(), "out_address"))?.into())
}

/// What's in the slot at `address` (`slot`) after the call: an address as an `i64`.
pub(crate) fn load<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
  t: CType,
) -> Result<BasicValueEnum<'ctx>, String> {
  let ty = memory_type(c, t)?;
  let p = e(b.build_int_to_ptr(address.into_int_value(), c.ptr_t(), "out"))?;
  let v = e(b.build_load(ty, p, "out_value"))?;
  Ok(match t {
    CType::Bool => e(b.build_int_compare(
      inkwell::IntPredicate::NE,
      v.into_int_value(),
      c.context.i8_type().const_zero(),
      "out_bool",
    ))?
    .into(),
    _ if v.is_pointer_value() => {
      e(b.build_ptr_to_int(v.into_pointer_value(), c.context.i64_type(), "out_address"))?.into()
    }
    _ => v,
  })
}

/// `ds_ffi_text(address)`: the text at an address C gave, copied into a new string, or a
/// null string if it isn't UTF-8.
pub(crate) fn text<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
) -> Result<BasicValueEnum<'ctx>, String> {
  c.block(BLOCK)?;
  let ptr_t = c.ptr_t();
  let text = c.external(TEXT, ptr_t.fn_type(&[ptr_t.into()], false));
  let p = e(b.build_int_to_ptr(address.into_int_value(), ptr_t, "text"))?;
  c.call(b, text, &[p.into()])?
    .ok_or_else(|| format!("{} gave no value", TEXT))
}

/// The size of a number of type `t` in C.
pub(crate) fn number_size(t: NumTy) -> u64 {
  match t {
    NumTy::I8 | NumTy::U8 => 1,
    NumTy::I16 | NumTy::U16 | NumTy::F16 | NumTy::BF16 => 2,
    NumTy::I32 | NumTy::U32 | NumTy::F32 => 4,
    _ => 8,
  }
}

/// Memory of `size` bytes aligned to `align`, made once at the function's start and set to
/// zero here: its address, as an `i64`.
pub(crate) fn memory<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  size: u64,
  align: u64,
) -> Result<BasicValueEnum<'ctx>, String> {
  let i8_t = c.context.i8_type();
  let ty = i8_t.array_type(size.max(1) as u32);
  let here = b
    .get_insert_block()
    .ok_or("LLVM backend: C memory outside a block")?;
  let entry = here
    .get_parent()
    .and_then(|f| f.get_first_basic_block())
    .ok_or("LLVM backend: C memory outside a function")?;
  let at_start = c.context.create_builder();
  match entry.get_first_instruction() {
    Some(first) => at_start.position_before(&first),
    None => at_start.position_at_end(entry),
  }
  let memory = e(at_start.build_alloca(ty, "c_memory"))?;
  if let Some(instruction) = memory.as_instruction() {
    instruction
      .set_alignment(align.max(1) as u32)
      .map_err(|e| e.to_string())?;
  }
  e(b.build_memset(
    memory,
    align.max(1) as u32,
    i8_t.const_zero(),
    c.context.i64_type().const_int(size.max(1), false),
  ))?;
  Ok(e(b.build_ptr_to_int(memory, c.context.i64_type(), "c_address"))?.into())
}

/// The address `offset` bytes past `address` (both `i64`s).
pub(crate) fn at<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
  offset: u64,
) -> Result<BasicValueEnum<'ctx>, String> {
  if offset == 0 {
    return Ok(address);
  }
  let i64_t = c.context.i64_type();
  Ok(
    e(b.build_int_add(
      address.into_int_value(),
      i64_t.const_int(offset, false),
      "c_field",
    ))?
    .into(),
  )
}

/// `v`, of `t` as C has it, stored at `address` (an `i64`): a `bool` as a byte, an address
/// (an `i64`) as a pointer.
pub(crate) fn store<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
  t: CType,
  v: BasicValueEnum<'ctx>,
) -> Result<(), String> {
  let p = e(b.build_int_to_ptr(address.into_int_value(), c.ptr_t(), "c_at"))?;
  let v: BasicValueEnum<'ctx> = match t {
    CType::Bool => {
      e(b.build_int_z_extend(v.into_int_value(), c.context.i8_type(), "c_bool"))?.into()
    }
    CType::Ptr | CType::OptionalPtr => {
      e(b.build_int_to_ptr(v.into_int_value(), c.ptr_t(), "c_pointer"))?.into()
    }
    _ => v,
  };
  e(b.build_store(p, v)).map(|_| ())
}

/// The `n` numbers of `t` at `address` (an `i64`), copied into a new array.
pub(crate) fn array_out<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
  t: NumTy,
  n: u64,
) -> Result<BasicValueEnum<'ctx>, String> {
  let i64_t = c.context.i64_type();
  let alloc = c
    .module
    .get_function(super::runtime::ALLOC_RC)
    .ok_or("LLVM module is missing the runtime's ds_alloc_rc")?;
  let bytes = i64_t.const_int(n * number_size(t), false);
  let count = i64_t.const_int(n, false);
  let data = c
    .call(b, alloc, &[bytes.into(), count.into(), count.into()])?
    .ok_or("ds_alloc_rc gave no value")?
    .into_pointer_value();
  let from = e(b.build_int_to_ptr(address.into_int_value(), c.ptr_t(), "c_array"))?;
  e(b.build_memcpy(data, 1, from, 1, bytes))?;
  let ty = super::array::array_type(c.context);
  let v = e(b.build_insert_value(ty.get_undef(), data, 0, "arr"))?;
  let v = e(b.build_insert_value(v, count, 1, "arr"))?;
  Ok(v.into_struct_value().into())
}

/// The elements of `array`, numbers of `t`, copied to `address` (an `i64`).
pub(crate) fn array_in<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  address: BasicValueEnum<'ctx>,
  t: NumTy,
  array: BasicValueEnum<'ctx>,
) -> Result<(), String> {
  let (data, len) = super::array::array_parts(b, array.into_struct_value())?;
  let size = c.context.i64_type().const_int(number_size(t), false);
  let bytes = e(b.build_int_mul(len, size, "c_array_bytes"))?;
  let to = e(b.build_int_to_ptr(address.into_int_value(), c.ptr_t(), "c_array"))?;
  e(b.build_memcpy(to, 1, data, 1, bytes))?;
  Ok(())
}
