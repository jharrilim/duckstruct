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
    CType::Str | CType::Bytes | CType::Array(_) | CType::Text | CType::OptionalText => {
      c.ptr_t().into()
    }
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

/// A call of the C function `symbol`, with its arguments' values: its result, if it gives
/// one, a pointer as an `i64`.
pub(crate) fn call<'ctx>(
  c: &Net<'_, 'ctx>,
  b: &Builder<'ctx>,
  symbol: &str,
  args: &[(BasicValueEnum<'ctx>, CType)],
  ret: CType,
) -> Result<Option<BasicValueEnum<'ctx>>, String> {
  let ctx = c.context;
  let params = args
    .iter()
    .map(|(_, t)| c_type(c, *t).map(BasicMetadataTypeEnum::from))
    .collect::<Result<Vec<_>, _>>()?;
  let ty = match ret {
    CType::Nothing | CType::Str | CType::Bytes | CType::Array(_) => {
      ctx.void_type().fn_type(&params, false)
    }
    t => c_type(c, t)?.fn_type(&params, false),
  };
  let f = match c.module.get_function(symbol) {
    Some(f) if f.count_basic_blocks() > 0 => {
      return Err(format!(
        "the C function `{}` has the name of one the compiled program defines itself: give it another symbol",
        symbol
      ))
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
      let attribute = |name: &str| ctx.create_enum_attribute(Attribute::get_named_enum_kind_id(name), 0);
      for (i, (_, t)) in args.iter().enumerate() {
        if let Some(name) = extension(*t) {
          f.add_attribute(AttributeLoc::Param(i as u32), attribute(name));
        }
      }
      if let Some(name) = extension(ret) {
        f.add_attribute(AttributeLoc::Return, attribute(name));
      }
      f
    }
  };
  // An array is its elements' pointer and its length: C gets the pointer.
  let values = args
    .iter()
    .map(|(v, t)| match t {
      CType::Array(_) => Ok(e(b.build_extract_value(v.into_struct_value(), 0, "elements"))?.into()),
      _ => Ok((*v).into()),
    })
    .collect::<Result<Vec<BasicMetadataValueEnum<'ctx>>, String>>()?;
  let result = c.call(b, f, &values)?;
  Ok(match (ret, result) {
    (CType::Text | CType::OptionalText, Some(p)) => {
      Some(e(b.build_ptr_to_int(p.into_pointer_value(), ctx.i64_type(), "address"))?.into())
    }
    (_, result) => result,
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
