//! String operations for the LLVM backend. Strings are NUL-terminated byte pointers into
//! counted blocks (see `rc`), whose header has the length: a string can hold a NUL of its
//! own (`"\0"`), so what reads one goes by that length, never by `strlen`. Comparisons
//! are by `memcmp`, and literals are static blocks, never freed. `+` is in `updates`.

use super::mir::CmpOp;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::{Linkage, Module};
use inkwell::values::{FunctionValue, IntValue, PointerValue, ValueKind};
use inkwell::IntPredicate;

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

/// Compare two strings byte by byte, as `strcmp` would if a string could hold a NUL: by
/// their header's lengths (`Rc::str_cmp`), so a NUL inside one is a character like any
/// other (`"a\0b"` and `"a\0c"` differ).
pub(crate) fn compare<'ctx>(
  rc: &super::rc::Rc<'_, 'ctx>,
  builder: &Builder<'ctx>,
  op: CmpOp,
  lhs: PointerValue<'ctx>,
  rhs: PointerValue<'ctx>,
) -> Result<IntValue<'ctx>, String> {
  let i32_t = rc.context.i32_type();
  let pred = match op {
    CmpOp::Eq => IntPredicate::EQ,
    CmpOp::Ne => IntPredicate::NE,
    CmpOp::Lt => IntPredicate::SLT,
    CmpOp::Le => IntPredicate::SLE,
    CmpOp::Gt => IntPredicate::SGT,
    CmpOp::Ge => IntPredicate::SGE,
  };
  let order = call_returning(
    builder,
    rc.str_cmp()?,
    &[lhs.into(), rhs.into()],
    "str_order",
  )?
  .into_int_value();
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
  // Named after the text, so the name doesn't depend on what else the module has (or the
  // process compiled: tests compile in parallel), and one text is one global. Texts whose
  // hashes meet get a number after it.
  let base = format!(
    "strlit_{}",
    super::names::short(super::names::stable_hash(&[text]))
  );
  let mut global = None;
  for n in 1.. {
    let name = match n {
      1 => base.clone(),
      n => format!("{}_{}", base, n),
    };
    match module.get_global(&name) {
      Some(g) if g.get_initializer() == Some(value.into()) => {
        global = Some(g);
        break;
      }
      Some(_) => continue,
      None => {
        let g = module.add_global(ty, None, &name);
        g.set_initializer(&value);
        g.set_linkage(inkwell::module::Linkage::Private);
        g.set_constant(true);
        global = Some(g);
        break;
      }
    }
  }
  let global = global.expect("a name for the text");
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

/// The NUL-terminated constant `text`, named `name`: made the first time it's asked for,
/// then the same global. (`build_global_string_ptr` makes another each time, numbered by
/// how many came before, so a function's code would depend on what's ahead of it.)
pub(crate) fn c_string<'ctx>(
  module: &Module<'ctx>,
  name: &str,
  text: &str,
) -> Result<inkwell::values::GlobalValue<'ctx>, String> {
  if let Some(global) = module.get_global(name) {
    return Ok(global);
  }
  let value = module.get_context().const_string(text.as_bytes(), true);
  let global = module.add_global(value.get_type(), None, name);
  global.set_initializer(&value);
  global.set_linkage(Linkage::Private);
  global.set_constant(true);
  global.set_unnamed_addr(true);
  global.set_alignment(1);
  Ok(global)
}
