//! String operations for the LLVM backend. Strings are NUL-terminated byte pointers into
//! counted blocks (see `rc`): comparisons via `strcmp`, and literals as static blocks,
//! never freed. `+` is in `updates`.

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
  bytes_literal(context, module, builder, text.as_bytes())
}

/// Static bytes: laid out as a static string is, the NUL after them unread (bytes may
/// hold a 0 of their own; their length is the header's).
pub(crate) fn bytes_literal<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  text: &[u8],
) -> Result<PointerValue<'ctx>, String> {
  let i8_t = context.i8_type();
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();
  let mut chars: Vec<_> = text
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
