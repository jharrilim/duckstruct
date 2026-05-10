//! LLVM codegen for standard library builtins (e.g. `print`, `file::read`, `file::write`).
//! Implementations are emitted into the module; link with `-lc` for libc (`printf`, `fopen`, …).

use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Linkage;
use inkwell::module::Module;
use inkwell::values::{BasicMetadataValueEnum, FunctionValue, ValueKind};
use inkwell::AddressSpace;
use inkwell::IntPredicate;

/// Declares libc symbols used by `f_read` / `f_write` (no-op if already present).
pub fn declare_libc_file_io<'ctx>(context: &'ctx Context, module: &Module<'ctx>) {
  let i8_t = context.i8_type();
  let i8_ptr = i8_t.ptr_type(AddressSpace::default());
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();

  if module.get_function("fopen").is_none() {
    let ft = i8_ptr.fn_type(&[i8_ptr.into(), i8_ptr.into()], false);
    let f = module.add_function("fopen", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("fclose").is_none() {
    let ft = i32_t.fn_type(&[i8_ptr.into()], false);
    let f = module.add_function("fclose", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("fseek").is_none() {
    let ft = i32_t.fn_type(&[i8_ptr.into(), i64_t.into(), i32_t.into()], false);
    let f = module.add_function("fseek", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("ftell").is_none() {
    let ft = i64_t.fn_type(&[i8_ptr.into()], false);
    let f = module.add_function("ftell", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("rewind").is_none() {
    let ft = context.void_type().fn_type(&[i8_ptr.into()], false);
    let f = module.add_function("rewind", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("fread").is_none() {
    let ft = i64_t.fn_type(
      &[i8_ptr.into(), i64_t.into(), i64_t.into(), i8_ptr.into()],
      false,
    );
    let f = module.add_function("fread", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("fwrite").is_none() {
    let ft = i64_t.fn_type(
      &[i8_ptr.into(), i64_t.into(), i64_t.into(), i8_ptr.into()],
      false,
    );
    let f = module.add_function("fwrite", ft, None);
    f.set_linkage(Linkage::External);
  }
  if module.get_function("strlen").is_none() {
    let ft = i64_t.fn_type(&[i8_ptr.into()], false);
    let f = module.add_function("strlen", ft, None);
    f.set_linkage(Linkage::External);
  }
}

/// Adds the body of the `print` function to the module.
/// `print_fn` must be the already-declared function (e.g. `f_print(double) -> double`).
/// Implements print by calling printf from libc with format "%f\n".
pub fn add_print_implementation<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  print_fn: FunctionValue<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
) -> Result<(), String> {
  let i8_ptr = context.i8_type().ptr_type(AddressSpace::default());
  let i32_type = context.i32_type();
  let printf_ty = i32_type.fn_type(&[i8_ptr.into()], true);
  let printf_fn = match module.get_function("printf") {
    Some(f) => f,
    None => {
      let f = module.add_function("printf", printf_ty, None);
      f.set_linkage(Linkage::External);
      f
    }
  };

  let entry = context.append_basic_block(print_fn, "entry");
  builder.position_at_end(entry);
  let format_str = builder
    .build_global_string_ptr("%f\n", "print_fmt")
    .map_err(|e| e.to_string())?;
  let format_ptr = format_str.as_pointer_value();
  let arg = print_fn.get_nth_param(0).unwrap().into_float_value();
  let args: Vec<BasicMetadataValueEnum> = vec![format_ptr.into(), arg.into()];
  let _ = builder.build_call(printf_fn, &args, "printf_call");
  builder
    .build_return(Some(&f64_type.const_float(0.0)))
    .map_err(|e| e.to_string())?;
  Ok(())
}

/// `read_fn`: `(i8* path) -> i8*`. Reads entire file into a malloc'd NUL-terminated buffer;
/// on failure returns a pointer to an empty C string.
pub fn add_file_read_implementation<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  read_fn: FunctionValue<'ctx>,
) -> Result<(), String> {
  declare_libc_file_io(context, module);

  let i8_t = context.i8_type();
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();
  let zero_i64 = i64_t.const_int(0, false);

  let fopen = module.get_function("fopen").expect("fopen");
  let fclose = module.get_function("fclose").expect("fclose");
  let fseek = module.get_function("fseek").expect("fseek");
  let ftell = module.get_function("ftell").expect("ftell");
  let rewind = module.get_function("rewind").expect("rewind");
  let fread = module.get_function("fread").expect("fread");
  let malloc = module.get_function("malloc").expect("malloc");

  let entry = context.append_basic_block(read_fn, "entry");
  let have_fp = context.append_basic_block(read_fn, "read_have_fp");
  let fail_close = context.append_basic_block(read_fn, "read_fail_close");
  let rewind_blk = context.append_basic_block(read_fn, "read_rewind");
  let fail_close2 = context.append_basic_block(read_fn, "read_fail_close2");
  let fread_blk = context.append_basic_block(read_fn, "read_fread");
  let fail = context.append_basic_block(read_fn, "read_fail");

  builder.position_at_end(entry);
  let path = read_fn.get_nth_param(0).unwrap().into_pointer_value();
  let mode_rb = builder
    .build_global_string_ptr("rb", "read_mode_rb")
    .map_err(|e| e.to_string())?
    .as_pointer_value();
  let fp_call = builder
    .build_call(fopen, &[path.into(), mode_rb.into()], "read_fp")
    .map_err(|e| e.to_string())?;
  let fp = match fp_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_pointer_value(),
    _ => return Err("fopen call produced no value".to_string()),
  };
  let fp_as_i = builder
    .build_ptr_to_int(fp, i64_t, "read_fp_i")
    .map_err(|e| e.to_string())?;
  let fopen_null = builder
    .build_int_compare(IntPredicate::EQ, fp_as_i, i64_t.const_zero(), "read_fopen_null")
    .map_err(|e| e.to_string())?;
  builder
    .build_conditional_branch(fopen_null, fail, have_fp)
    .map_err(|e| e.to_string())?;

  builder.position_at_end(have_fp);
  let seek_end = i32_t.const_int(2, false);
  let _ = builder
    .build_call(
      fseek,
      &[fp.into(), zero_i64.into(), seek_end.into()],
      "read_fseek",
    )
    .map_err(|e| e.to_string())?;
  let len_call = builder
    .build_call(ftell, &[fp.into()], "read_len")
    .map_err(|e| e.to_string())?;
  let len = match len_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_int_value(),
    _ => return Err("ftell produced no value".to_string()),
  };
  let len_neg = builder
    .build_int_compare(IntPredicate::SLT, len, zero_i64, "read_len_neg")
    .map_err(|e| e.to_string())?;
  builder
    .build_conditional_branch(len_neg, fail_close, rewind_blk)
    .map_err(|e| e.to_string())?;

  builder.position_at_end(fail_close);
  let _ = builder
    .build_call(fclose, &[fp.into()], "read_fclose_bad_len")
    .map_err(|e| e.to_string())?;
  builder.build_unconditional_branch(fail).map_err(|e| e.to_string())?;

  builder.position_at_end(rewind_blk);
  let _ = builder
    .build_call(rewind, &[fp.into()], "read_rewind")
    .map_err(|e| e.to_string())?;
  let one_i64 = i64_t.const_int(1, false);
  let alloc_n = builder
    .build_int_add(len, one_i64, "read_alloc_n")
    .map_err(|e| e.to_string())?;
  let malloc_call = builder
    .build_call(malloc, &[alloc_n.into()], "read_buf")
    .map_err(|e| e.to_string())?;
  let buf = match malloc_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_pointer_value(),
    _ => return Err("malloc produced no value".to_string()),
  };
  let buf_as_i = builder
    .build_ptr_to_int(buf, i64_t, "read_buf_i")
    .map_err(|e| e.to_string())?;
  let malloc_null = builder
    .build_int_compare(IntPredicate::EQ, buf_as_i, i64_t.const_zero(), "read_malloc_null")
    .map_err(|e| e.to_string())?;
  builder
    .build_conditional_branch(malloc_null, fail_close2, fread_blk)
    .map_err(|e| e.to_string())?;

  builder.position_at_end(fail_close2);
  let _ = builder
    .build_call(fclose, &[fp.into()], "read_fclose_malloc_fail")
    .map_err(|e| e.to_string())?;
  builder.build_unconditional_branch(fail).map_err(|e| e.to_string())?;

  builder.position_at_end(fread_blk);
  let _ = builder
    .build_call(
      fread,
      &[buf.into(), one_i64.into(), len.into(), fp.into()],
      "read_fread",
    )
    .map_err(|e| e.to_string())?;
  let _ = builder
    .build_call(fclose, &[fp.into()], "read_fclose_done")
    .map_err(|e| e.to_string())?;
  let nul_gep = unsafe { builder.build_gep(i8_t, buf, &[len], "read_nul_gep") }
    .map_err(|e| e.to_string())?;
  builder
    .build_store(nul_gep, i8_t.const_int(0, false))
    .map_err(|e| e.to_string())?;
  builder.build_return(Some(&buf)).map_err(|e| e.to_string())?;

  builder.position_at_end(fail);
  let empty_str = builder
    .build_global_string_ptr("", "read_fail_empty")
    .map_err(|e| e.to_string())?
    .as_pointer_value();
  builder.build_return(Some(&empty_str)).map_err(|e| e.to_string())?;

  Ok(())
}

/// `write_fn`: `(i8* path, i8* content) -> double`. Writes NUL-terminated `content`; returns `0.0`.
pub fn add_file_write_implementation<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  write_fn: FunctionValue<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
) -> Result<(), String> {
  declare_libc_file_io(context, module);

  let i64_t = context.i64_type();

  let fopen = module.get_function("fopen").expect("fopen");
  let fwrite = module.get_function("fwrite").expect("fwrite");
  let fclose = module.get_function("fclose").expect("fclose");
  let strlen = module.get_function("strlen").expect("strlen");

  let entry = context.append_basic_block(write_fn, "entry");
  let fail = context.append_basic_block(write_fn, "write_fail");
  let body = context.append_basic_block(write_fn, "write_body");

  builder.position_at_end(entry);
  let path = write_fn.get_nth_param(0).unwrap().into_pointer_value();
  let content = write_fn.get_nth_param(1).unwrap().into_pointer_value();
  let mode_wb = builder
    .build_global_string_ptr("wb", "write_mode_wb")
    .map_err(|e| e.to_string())?
    .as_pointer_value();
  let fp_call = builder
    .build_call(
      fopen,
      &[path.into(), mode_wb.into()],
      "write_fp",
    )
    .map_err(|e| e.to_string())?;
  let fp = match fp_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_pointer_value(),
    _ => return Err("fopen produced no value".to_string()),
  };
  let fp_as_i = builder
    .build_ptr_to_int(fp, i64_t, "write_fp_i")
    .map_err(|e| e.to_string())?;
  let fopen_null = builder
    .build_int_compare(IntPredicate::EQ, fp_as_i, i64_t.const_zero(), "write_fopen_null")
    .map_err(|e| e.to_string())?;
  builder
    .build_conditional_branch(fopen_null, fail, body)
    .map_err(|e| e.to_string())?;

  builder.position_at_end(body);
  let clen_call = builder
    .build_call(strlen, &[content.into()], "write_strlen")
    .map_err(|e| e.to_string())?;
  let clen = match clen_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_int_value(),
    _ => return Err("strlen produced no value".to_string()),
  };
  let one = i64_t.const_int(1, false);
  let _ = builder
    .build_call(
      fwrite,
      &[content.into(), one.into(), clen.into(), fp.into()],
      "write_fwrite",
    )
    .map_err(|e| e.to_string())?;
  let _ = builder
    .build_call(fclose, &[fp.into()], "write_fclose")
    .map_err(|e| e.to_string())?;
  builder
    .build_return(Some(&f64_type.const_float(0.0)))
    .map_err(|e| e.to_string())?;

  builder.position_at_end(fail);
  builder
    .build_return(Some(&f64_type.const_float(0.0)))
    .map_err(|e| e.to_string())?;

  Ok(())
}
