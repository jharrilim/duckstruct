//! String operations for the LLVM backend. Strings are NUL-terminated `i8*`s, so these
//! lower to libc calls: comparisons via `strcmp`, and `+` via `malloc` + `strcpy` +
//! `strcat`. Concatenated strings are never freed.

use std::sync::atomic::{AtomicUsize, Ordering};

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::FunctionType;
use inkwell::values::{FunctionValue, PointerValue, ValueKind};
use inkwell::{AddressSpace, IntPredicate};
use tycheck::typed_hir::BinaryOp;

use super::array::CompiledVal;

/// The libc function `name`, declaring it with `ty` if the module doesn't have it yet.
fn libc_fn<'ctx>(module: &Module<'ctx>, name: &str, ty: FunctionType<'ctx>) -> FunctionValue<'ctx> {
  module.get_function(name).unwrap_or_else(|| {
    let f = module.add_function(name, ty, None);
    f.set_linkage(Linkage::External);
    f
  })
}

fn call_returning<'ctx>(
  builder: &Builder<'ctx>,
  f: FunctionValue<'ctx>,
  args: &[inkwell::values::BasicMetadataValueEnum<'ctx>],
  name: &str,
) -> Result<inkwell::values::BasicValueEnum<'ctx>, String> {
  let call = builder
    .build_call(f, args, name)
    .map_err(|e| e.to_string())?;
  match call.try_as_basic_value() {
    ValueKind::Basic(bv) => Ok(bv),
    _ => Err(format!(
      "LLVM backend: `{}` returned no value",
      f.get_name().to_string_lossy()
    )),
  }
}

/// `lhs <op> rhs` for two strings: `+` concatenates, comparisons compare bytes like `strcmp`.
pub(crate) fn compile_string_binary<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  op: &BinaryOp,
  lhs: PointerValue<'ctx>,
  rhs: PointerValue<'ctx>,
) -> Result<CompiledVal<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();

  let pred = match op {
    BinaryOp::Add => {
      let strlen = libc_fn(module, "strlen", i64_t.fn_type(&[ptr_t.into()], false));
      let malloc = libc_fn(module, "malloc", ptr_t.fn_type(&[i64_t.into()], false));
      let strcpy = libc_fn(
        module,
        "strcpy",
        ptr_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
      );
      let strcat = libc_fn(
        module,
        "strcat",
        ptr_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
      );

      let l_len = call_returning(builder, strlen, &[lhs.into()], "lhs_len")?.into_int_value();
      let r_len = call_returning(builder, strlen, &[rhs.into()], "rhs_len")?.into_int_value();
      let total = builder
        .build_int_add(l_len, r_len, "cat_len")
        .map_err(|e| e.to_string())?;
      let size = builder
        .build_int_add(total, i64_t.const_int(1, false), "cat_size")
        .map_err(|e| e.to_string())?;
      let buf = call_returning(builder, malloc, &[size.into()], "cat_buf")?.into_pointer_value();
      call_returning(builder, strcpy, &[buf.into(), lhs.into()], "cat_cpy")?;
      call_returning(builder, strcat, &[buf.into(), rhs.into()], "cat_cat")?;
      return Ok(CompiledVal::String(buf));
    }
    BinaryOp::Eq => IntPredicate::EQ,
    BinaryOp::Neq => IntPredicate::NE,
    BinaryOp::Lt => IntPredicate::SLT,
    BinaryOp::Lte => IntPredicate::SLE,
    BinaryOp::Gt => IntPredicate::SGT,
    BinaryOp::Gte => IntPredicate::SGE,
    other => {
      return Err(format!(
        "LLVM backend: `{}` does not work on strings",
        other
      ));
    }
  };
  let strcmp = libc_fn(
    module,
    "strcmp",
    i32_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
  );
  let order =
    call_returning(builder, strcmp, &[lhs.into(), rhs.into()], "strcmp")?.into_int_value();
  let cmp = builder
    .build_int_compare(pred, order, i32_t.const_zero(), "str_cmp")
    .map_err(|e| e.to_string())?;
  Ok(CompiledVal::Bool(cmp))
}

static STRLIT_SEQ: AtomicUsize = AtomicUsize::new(0);

pub(crate) fn llvm_nul_terminated_string_literal<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  text: &str,
) -> Result<CompiledVal<'ctx>, String> {
  let i8_t = context.i8_type();
  let i64_t = context.i64_type();
  let mut elems: Vec<_> = text
    .as_bytes()
    .iter()
    .map(|b| i8_t.const_int(*b as u64, false))
    .collect();
  elems.push(i8_t.const_int(0, false));
  let n = elems.len() as u32;
  let arr_ty = i8_t.array_type(n);
  let arr = i8_t.const_array(&elems);
  let id = STRLIT_SEQ.fetch_add(1, Ordering::SeqCst);
  let name = format!("strlit_{id}");
  let global = module.add_global(arr_ty, None, &name);
  global.set_initializer(&arr);
  global.set_linkage(inkwell::module::Linkage::Private);
  let z = i64_t.const_zero();
  let ptr = unsafe { builder.build_gep(arr_ty, global.as_pointer_value(), &[z, z], "cstr") }
    .map_err(|e| e.to_string())?;
  Ok(CompiledVal::String(ptr))
}
