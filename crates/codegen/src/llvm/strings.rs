//! String operations for the LLVM backend. Strings are NUL-terminated byte pointers into
//! counted blocks (see `rc`), so these are libc calls: comparisons via `strcmp`, and `+`
//! via `ds_alloc_rc` + `strcpy` + `strcat`. Literals are static blocks, never freed.

use super::mir::CmpOp;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::types::FunctionType;
use inkwell::values::{FunctionValue, IntValue, PointerValue, ValueKind};
use inkwell::{AddressSpace, IntPredicate};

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

/// `lhs + rhs`: a new counted string holding both (the operands are only read).
pub(crate) fn concat<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  lhs: PointerValue<'ctx>,
  rhs: PointerValue<'ctx>,
) -> Result<PointerValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let strlen = libc_fn(module, "strlen", i64_t.fn_type(&[ptr_t.into()], false));
  let alloc_rc = module
    .get_function(super::runtime::ALLOC_RC)
    .ok_or_else(|| "LLVM module is missing the runtime's ds_alloc_rc".to_string())?;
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
  let buf = call_returning(
    builder,
    alloc_rc,
    &[size.into(), total.into(), total.into()],
    "cat_buf",
  )?
  .into_pointer_value();
  call_returning(builder, strcpy, &[buf.into(), lhs.into()], "cat_cpy")?;
  call_returning(builder, strcat, &[buf.into(), rhs.into()], "cat_cat")?;
  Ok(buf)
}

/// Compare two strings byte by byte, like `strcmp`.
pub(crate) fn compare<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  op: CmpOp,
  lhs: PointerValue<'ctx>,
  rhs: PointerValue<'ctx>,
) -> Result<IntValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i32_t = context.i32_type();
  let pred = match op {
    CmpOp::Eq => IntPredicate::EQ,
    CmpOp::Ne => IntPredicate::NE,
    CmpOp::Lt => IntPredicate::SLT,
    CmpOp::Le => IntPredicate::SLE,
    CmpOp::Gt => IntPredicate::SGT,
    CmpOp::Ge => IntPredicate::SGE,
  };
  let strcmp = libc_fn(
    module,
    "strcmp",
    i32_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
  );
  let order =
    call_returning(builder, strcmp, &[lhs.into(), rhs.into()], "strcmp")?.into_int_value();
  builder
    .build_int_compare(pred, order, i32_t.const_zero(), "str_cmp")
    .map_err(|e| e.to_string())
}

/// A static string: a private global holding a header whose count is
/// `runtime::STATIC_COUNT` (so `dup`/`drop` leave it alone) followed by `text` and a NUL.
/// Returns a pointer to the characters, as for any string.
pub(crate) fn string_literal<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  text: &str,
) -> Result<PointerValue<'ctx>, String> {
  let i8_t = context.i8_type();
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();
  let mut chars: Vec<_> = text
    .as_bytes()
    .iter()
    .map(|b| i8_t.const_int(*b as u64, false))
    .collect();
  chars.push(i8_t.const_int(0, false));
  let chars_ty = i8_t.array_type(chars.len() as u32);
  let len = i64_t.const_int(text.len() as u64, false);
  let ty = context.struct_type(
    &[i64_t.into(), i64_t.into(), i64_t.into(), chars_ty.into()],
    false,
  );
  let value = ty.const_named_struct(&[
    i64_t
      .const_int(super::runtime::STATIC_COUNT as u64, true)
      .into(),
    len.into(),
    len.into(),
    i8_t.const_array(&chars).into(),
  ]);
  // Numbered within the module, so the IR doesn't depend on what else the process
  // compiled (tests compile in parallel).
  let name = (0..)
    .map(|i| format!("strlit_{i}"))
    .find(|n| module.get_global(n).is_none())
    .expect("a free name");
  let global = module.add_global(ty, None, &name);
  global.set_initializer(&value);
  global.set_linkage(inkwell::module::Linkage::Private);
  global.set_constant(true);
  let field = |i: u64| i32_t.const_int(i, false);
  unsafe {
    builder.build_gep(
      ty,
      global.as_pointer_value(),
      &[field(0), field(3), field(0)],
      "cstr",
    )
  }
  .map_err(|e| e.to_string())
}
