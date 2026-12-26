//! LLVM codegen for standard library builtins (e.g. `print`, `file::read`, `file::write`).
//! Implementations are emitted into the module; link with `-lc` for libc (`dprintf`, `fopen`, …).

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::module::Linkage;
use inkwell::module::Module;
use inkwell::values::{BasicMetadataValueEnum, FunctionValue, IntValue, PointerValue, ValueKind};
use inkwell::AddressSpace;
use inkwell::IntPredicate;

use crate::llvm::runtime::HEADER_BYTES;

/// Declares libc symbols used by `f_read` / `f_write` (no-op if already present).
pub fn declare_libc_file_io<'ctx>(context: &'ctx Context, module: &Module<'ctx>) {
  let i8_ptr = context.ptr_type(AddressSpace::default());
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

/// `ds_whole_text(i64 size, i1 negative, i8* end) -> i8*`: writes the digits of `size`, which is
/// unsigned, and a `-` before them if `negative`, to end just before `end`. Returns where they
/// start, at most 21 bytes back. As `printf`'s `%llu` would, in a fraction of the time.
const WHOLE_TEXT: &str = "ds_whole_text";

fn add_whole_text<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let (i8_t, i64_t) = (context.i8_type(), context.i64_type());
  let params = [i64_t.into(), context.bool_type().into(), ptr_t.into()];
  let f = module.add_function(WHOLE_TEXT, ptr_t.fn_type(&params, false), None);
  let size = f.get_nth_param(0).unwrap().into_int_value();
  let negative = f.get_nth_param(1).unwrap().into_int_value();
  let end = f.get_nth_param(2).unwrap().into_pointer_value();
  let back = i64_t.const_all_ones();
  let ten = i64_t.const_int(10, false);

  let entry = context.append_basic_block(f, "entry");
  let digit = context.append_basic_block(f, "digit");
  let done = context.append_basic_block(f, "done");
  builder.position_at_end(entry);
  e(builder.build_unconditional_branch(digit))?;

  builder.position_at_end(digit);
  let left = e(builder.build_phi(i64_t, "left"))?;
  let after = e(builder.build_phi(ptr_t, "after"))?;
  let n = left.as_basic_value().into_int_value();
  let tenth = e(builder.build_int_unsigned_div(n, ten, "tenth"))?;
  let last = e(builder.build_int_unsigned_rem(n, ten, "last"))?;
  let last = e(builder.build_int_truncate(last, i8_t, "last"))?;
  let last = e(builder.build_or(last, i8_t.const_int(u64::from(b'0'), false), "char"))?;
  let after_v = after.as_basic_value().into_pointer_value();
  let at = unsafe { e(builder.build_in_bounds_gep(i8_t, after_v, &[back], "at"))? };
  e(builder.build_store(at, last))?;
  left.add_incoming(&[(&size, entry), (&tenth, digit)]);
  after.add_incoming(&[(&end, entry), (&at, digit)]);
  let more = e(builder.build_int_compare(IntPredicate::UGE, n, ten, "more"))?;
  e(builder.build_conditional_branch(more, digit, done))?;

  builder.position_at_end(done);
  // (Written whether or not it's one: there's room.)
  let sign = unsafe { e(builder.build_in_bounds_gep(i8_t, at, &[back], "sign"))? };
  e(builder.build_store(sign, i8_t.const_int(u64::from(b'-'), false)))?;
  let start = e(builder.build_select(negative, sign, at, "start"))?;
  e(builder.build_return(Some(&start)))?;
  Ok(f)
}

/// The text of the integer `n` in `buf`, of 32 bytes, with a NUL after it: where it starts, and
/// where it ends. `negative` says if it's below 0, for one that's signed.
fn whole_text<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  n: IntValue<'ctx>,
  negative: IntValue<'ctx>,
  buf: PointerValue<'ctx>,
) -> Result<(PointerValue<'ctx>, PointerValue<'ctx>), String> {
  let f = module
    .get_function(WHOLE_TEXT)
    .ok_or("whole numbers' formatting isn't defined yet")?;
  let i8_t = context.i8_type();
  let last = context.i64_type().const_int(31, false);
  let end = unsafe { e(builder.build_in_bounds_gep(i8_t, buf, &[last], "end"))? };
  e(builder.build_store(end, i8_t.const_zero()))?;
  let minus = e(builder.build_int_neg(n, "minus"))?;
  let size = e(builder.build_select(negative, minus, n, "size"))?;
  let args = [size.into(), negative.into(), end.into()];
  let start = call_value(e(builder.build_call(f, &args, "start"))?)?;
  Ok((start.into_pointer_value(), end))
}

/// The C runtime that writes a number as text, as JavaScript does, and reads one. A program that does
/// either is linked with it.
pub const NUMBER_C: &str = include_str!("llvm/number.c");

/// `ds_number_text(double x, i8* out) -> i64`: writes `x` to `out`, which has room for 32 bytes, with a
/// NUL after it, and returns how many bytes it is without that (`number.c`).
pub(crate) const NUMBER_TEXT: &str = "ds_number_text";

/// `ds_number_scaled(i64 n, i32 e) -> double`: the float nearest to `n * 10^e`, or -1 if it can't tell
/// (`number.c`).
pub(crate) const NUMBER_SCALED: &str = "ds_number_scaled";

/// [`NUMBER_TEXT`], declared once.
fn number_text<'ctx>(context: &'ctx Context, module: &Module<'ctx>) -> FunctionValue<'ctx> {
  module.get_function(NUMBER_TEXT).unwrap_or_else(|| {
    let ptr_t = context.ptr_type(AddressSpace::default());
    let ty = context
      .i64_type()
      .fn_type(&[context.f64_type().into(), ptr_t.into()], false);
    module.add_function(NUMBER_TEXT, ty, Some(Linkage::External))
  })
}

/// `(double x, i32 fd, ptr fmt)`: writes `x` as `print` does, with `fmt`, to `fd`.
pub const WRITE_NUMBER: &str = "ds_write_number";
/// A number as a new counted string, for `"count: " + n`:
/// `ds_number_to_string(double) -> i8*`.
pub const NUMBER_TO_STRING: &str = "ds_number_to_string";
/// An integer as a new counted string: `ds_int_to_string(i64, i1 unsigned) -> i8*`, the
/// bits read as a `u64` when `unsigned`.
pub const INT_TO_STRING: &str = "ds_int_to_string";

/// Adds [`NUMBER_TO_STRING`] and [`INT_TO_STRING`] to the module, for a program that joins strings and
/// numbers. The runtime's `ds_alloc_rc` must already be defined.
pub fn add_number_formatting<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
) -> Result<(), String> {
  add_whole_text(context, module, builder)?;
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let alloc_rc = module
    .get_function("ds_alloc_rc")
    .ok_or("the runtime's ds_alloc_rc isn't defined yet")?;
  let to_string = module.add_function(
    NUMBER_TO_STRING,
    ptr_t.fn_type(&[f64_type.into()], false),
    None,
  );
  builder.position_at_end(context.append_basic_block(to_string, "entry"));
  let x = to_string.get_nth_param(0).unwrap();
  let buf = e(builder.build_alloca(context.i8_type().array_type(32), "num_buf"))?;
  let format = number_text(context, module);
  let len = e(builder.build_call(format, &[x.into(), buf.into()], "len"))?;
  let len = call_value(len)?.into_int_value();
  // The bytes and the terminating NUL; length and capacity count the bytes.
  let bytes = e(builder.build_int_add(len, i64_t.const_int(1, false), "bytes"))?;
  let out = call_value(e(builder.build_call(
    alloc_rc,
    &[bytes.into(), len.into(), len.into()],
    "out",
  ))?)?
  .into_pointer_value();
  e(builder.build_memcpy(out, 1, buf, 1, bytes))?;
  e(builder.build_return(Some(&out)))?;

  // An integer, in full.
  let int_to_string = module.add_function(
    INT_TO_STRING,
    ptr_t.fn_type(&[i64_t.into(), context.bool_type().into()], false),
    None,
  );
  // Not put in what calls it, whose stack (or, for an async function, whose heap frame) would
  // then hold the buffer.
  let noinline = Attribute::get_named_enum_kind_id("noinline");
  int_to_string.add_attribute(
    AttributeLoc::Function,
    context.create_enum_attribute(noinline, 0),
  );
  builder.position_at_end(context.append_basic_block(int_to_string, "entry"));
  let x = int_to_string.get_nth_param(0).unwrap().into_int_value();
  let unsigned = int_to_string.get_nth_param(1).unwrap().into_int_value();
  let buf = e(builder.build_alloca(context.i8_type().array_type(32), "int_buf"))?;
  let below_0 = e(builder.build_int_compare(IntPredicate::SLT, x, i64_t.const_zero(), "below_0"))?;
  let signed = e(builder.build_not(unsigned, "signed"))?;
  let negative = e(builder.build_and(signed, below_0, "negative"))?;
  let (text, end) = whole_text(context, module, builder, x, negative, buf)?;
  let address = |p| e(builder.build_ptr_to_int(p, i64_t, "address"));
  let len = e(builder.build_int_sub(address(end)?, address(text)?, "len"))?;
  let bytes = e(builder.build_int_add(len, i64_t.const_int(1, false), "bytes"))?;
  let out = call_value(e(builder.build_call(
    alloc_rc,
    &[bytes.into(), len.into(), len.into()],
    "out",
  ))?)?
  .into_pointer_value();
  e(builder.build_memcpy(out, 1, text, 1, bytes))?;
  e(builder.build_return(Some(&out)))?;
  Ok(())
}

/// The value a call returns.
fn call_value<'ctx>(
  call: inkwell::values::CallSiteValue<'ctx>,
) -> Result<inkwell::values::BasicValueEnum<'ctx>, String> {
  match call.try_as_basic_value() {
    ValueKind::Basic(v) => Ok(v),
    _ => Err("a call that should return a value didn't".to_string()),
  }
}

fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

/// `dprintf`, declared once. Output goes straight to a file descriptor, not through stdio's
/// `stdout`: a line reaches a pipe or file when it's printed (as `console.log`'s does), not
/// when the buffer fills or the program exits, and it keeps its place among stderr's lines,
/// which are written the same way. `print` in `mir::emit` uses this declaration too.
fn dprintf<'ctx>(context: &'ctx Context, module: &Module<'ctx>) -> FunctionValue<'ctx> {
  module.get_function("dprintf").unwrap_or_else(|| {
    let i32_t = context.i32_type();
    let f = module.add_function(
      "dprintf",
      i32_t.fn_type(
        &[
          i32_t.into(),
          context.ptr_type(AddressSpace::default()).into(),
        ],
        true,
      ),
      None,
    );
    f.set_linkage(Linkage::External);
    f
  })
}

/// Writes the number `x` as `print` shows it, with `fmt` to `fd`: `print`'s own `%s\n` if
/// it's `None`.
fn write_number<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  x: inkwell::values::BasicValueEnum<'ctx>,
  fd: IntValue<'ctx>,
  fmt: Option<PointerValue<'ctx>>,
) -> Result<(), String> {
  let format = number_text(context, module);
  let buf = e(builder.build_alloca(context.i8_type().array_type(32), "num_buf"))?;
  e(builder.build_call(format, &[x.into(), buf.into()], ""))?;
  // Negative zero prints as `-0`, as JavaScript's `console.log` does (in a string it's
  // `0`, which the formatting gives). Its bits are the sign bit alone.
  let i64_t = context.i64_type();
  let bits = e(builder.build_bit_cast(x, i64_t, "bits"))?.into_int_value();
  let is_negative_zero = e(builder.build_int_compare(
    IntPredicate::EQ,
    bits,
    i64_t.const_int(1 << 63, false),
    "negative_zero",
  ))?;
  let minus_zero = crate::llvm::strings::c_string(module, "print_negative_zero", "-0")?;
  let text = e(builder.build_select(
    is_negative_zero,
    minus_zero.as_pointer_value(),
    buf,
    "shown",
  ))?;
  let fmt = match fmt {
    Some(fmt) => fmt,
    None => crate::llvm::strings::c_string(module, "print_line_fmt", "%s\n")?.as_pointer_value(),
  };
  let dprintf_fn = dprintf(context, module);
  e(builder.build_call(dprintf_fn, &[fd.into(), fmt.into(), text.into()], "dprintf"))?;
  Ok(())
}

/// Adds the body of the `print` function to the module: the number as
/// [`NUMBER_TEXT`] writes it, then a newline. `print_fn` must be the already-declared function
/// (`f_print(double) -> double`).
pub fn add_print_implementation<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  print_fn: FunctionValue<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
) -> Result<(), String> {
  dprintf(context, module);
  builder.position_at_end(context.append_basic_block(print_fn, "entry"));
  let x = print_fn.get_nth_param(0).unwrap();
  let stdout_fd = context.i32_type().const_int(1, false);
  write_number(context, module, builder, x, stdout_fd, None)?;
  e(builder.build_return(Some(&f64_type.const_float(0.0))))?;
  Ok(())
}

/// [`WRITE_NUMBER`], for `os`'s stdout and stderr (`mir::emit`): defined the first time it's
/// asked for, so a program that doesn't use them hasn't got it.
pub fn write_number_function<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  if let Some(f) = module.get_function(WRITE_NUMBER) {
    return Ok(f);
  }
  let (i32_t, ptr_t) = (
    context.i32_type(),
    context.ptr_type(AddressSpace::default()),
  );
  let f = module.add_function(
    WRITE_NUMBER,
    context.void_type().fn_type(
      &[context.f64_type().into(), i32_t.into(), ptr_t.into()],
      false,
    ),
    None,
  );
  f.set_linkage(Linkage::Private);
  let builder = context.create_builder();
  builder.position_at_end(context.append_basic_block(f, "entry"));
  let param = |i| f.get_nth_param(i).unwrap();
  write_number(
    context,
    module,
    &builder,
    param(0),
    param(1).into_int_value(),
    Some(param(2).into_pointer_value()),
  )?;
  e(builder.build_return(None))?;
  Ok(f)
}

/// `read_fn`: `(i8* path) -> i8*`. Reads the entire file into a new counted NUL-terminated
/// string; on failure returns null.
///
/// The size the file says it has is only where to start: some say 0 and have more (`/proc`'s), a
/// pipe has none to say, and any may change as it's read. So it's read until there's no more.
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

  let fopen = module.get_function("fopen").expect("fopen");
  let fclose = module.get_function("fclose").expect("fclose");
  let fseek = module.get_function("fseek").expect("fseek");
  let ftell = module.get_function("ftell").expect("ftell");
  let rewind = module.get_function("rewind").expect("rewind");
  let fread = module.get_function("fread").expect("fread");
  // The result is a counted string (see `llvm::runtime`): a header, then the bytes.
  let alloc_rc = module
    .get_function("ds_alloc_rc")
    .expect("the runtime's ds_alloc_rc");

  let free = module
    .get_function("ds_free")
    .expect("the runtime's ds_free");
  let realloc = module
    .get_function("ds_realloc")
    .expect("the runtime's ds_realloc");
  let ferror = module.get_function("ferror").unwrap_or_else(|| {
    let ptr_t = context.ptr_type(AddressSpace::default());
    module.add_function("ferror", i32_t.fn_type(&[ptr_t.into()], false), None)
  });
  fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
    r.map_err(|e| e.to_string())
  }
  let given = |f: FunctionValue<'ctx>, args: &[BasicMetadataValueEnum<'ctx>], name: &str| match e(
    builder.build_call(f, args, name),
  )?
  .try_as_basic_value()
  {
    ValueKind::Basic(v) => Ok(v),
    _ => Err(format!("{name} produced no value")),
  };
  let int = |n: i64| i64_t.const_int(n as u64, true);
  let header = int(HEADER_BYTES as i64);
  let at = |p, by| unsafe { e(builder.build_gep(i8_t, p, &[by], "read_at")) };
  let [entry, opened, more, grow, ended, whole, failed, fail] = [
    "entry",
    "read_opened",
    "read_more",
    "read_grow",
    "read_ended",
    "read_whole",
    "read_failed",
    "read_fail",
  ]
  .map(|name| context.append_basic_block(read_fn, name));

  builder.position_at_end(entry);
  let path = read_fn.get_nth_param(0).unwrap();
  let mode_rb = crate::llvm::strings::c_string(module, "read_mode_rb", "rbe")?.as_pointer_value();
  let fp = given(fopen, &[path.into(), mode_rb.into()], "read_fp")?.into_pointer_value();
  let unopened = e(builder.build_is_null(fp, "read_unopened"))?;
  e(builder.build_conditional_branch(unopened, fail, opened))?;

  builder.position_at_end(opened);
  let seek_end = i32_t.const_int(2, false);
  given(
    fseek,
    &[fp.into(), int(0).into(), seek_end.into()],
    "read_fseek",
  )?;
  let said = given(ftell, &[fp.into()], "read_said")?.into_int_value();
  e(builder.build_call(rewind, &[fp.into()], "read_rewind"))?;
  // (Below 0 where there's no telling, and for a folder it can be the largest there is.)
  let likely = e(builder.build_int_compare(IntPredicate::ULT, said, int(1 << 40), "read_likely"))?;
  let room0 = e(builder.build_select(likely, said, int(0), "read_room"))?.into_int_value();
  let bytes = e(builder.build_int_add(room0, int(1), "read_bytes"))?;
  let buf0 = given(
    alloc_rc,
    &[bytes.into(), int(0).into(), room0.into()],
    "read_buf",
  )?;
  e(builder.build_unconditional_branch(more))?;

  // `have` bytes are in `buf`, which has room for `room` and the NUL. That one more is asked for
  // too, so that a file as long as it says is read in one go.
  builder.position_at_end(more);
  let ptr_t = context.ptr_type(AddressSpace::default());
  let buf_phi = e(builder.build_phi(ptr_t, "read_buf"))?;
  let room_phi = e(builder.build_phi(i64_t, "read_room"))?;
  let have_phi = e(builder.build_phi(i64_t, "read_have"))?;
  let buf = buf_phi.as_basic_value().into_pointer_value();
  let room = room_phi.as_basic_value().into_int_value();
  let have = have_phi.as_basic_value().into_int_value();
  let with_nul = e(builder.build_int_add(room, int(1), "read_with_nul"))?;
  let wanted = e(builder.build_int_sub(with_nul, have, "read_wanted"))?;
  let got = given(
    fread,
    &[
      at(buf, have)?.into(),
      int(1).into(),
      wanted.into(),
      fp.into(),
    ],
    "read_got",
  )?
  .into_int_value();
  let now = e(builder.build_int_add(have, got, "read_now"))?;
  let all = e(builder.build_int_compare(IntPredicate::ULT, got, wanted, "read_all"))?;
  e(builder.build_conditional_branch(all, ended, grow))?;

  builder.position_at_end(grow);
  let twice = e(builder.build_int_mul(room, int(2), "read_twice"))?;
  let room1 = e(builder.build_int_add(twice, int(4096), "read_room"))?;
  let total = |room| {
    let nul = e(builder.build_int_add(room, int(1), "read_nul"))?;
    e(builder.build_int_add(nul, header, "read_total"))
  };
  let block = at(buf, int(-(HEADER_BYTES as i64)))?;
  let moved = given(
    realloc,
    &[block.into(), total(room)?.into(), total(room1)?.into()],
    "read_moved",
  )?;
  let buf1 = at(moved.into_pointer_value(), header)?;
  e(builder.build_unconditional_branch(more))?;
  buf_phi.add_incoming(&[(&buf0, opened), (&buf1, grow)]);
  room_phi.add_incoming(&[(&room0, opened), (&room1, grow)]);
  have_phi.add_incoming(&[(&int(0), opened), (&now, grow)]);

  builder.position_at_end(ended);
  let error = given(ferror, &[fp.into()], "read_error")?.into_int_value();
  let is_error =
    e(builder.build_int_compare(IntPredicate::NE, error, i32_t.const_zero(), "read_is_error"))?;
  e(builder.build_call(fclose, &[fp.into()], "read_fclose"))?;
  e(builder.build_conditional_branch(is_error, failed, whole))?;

  builder.position_at_end(whole);
  e(builder.build_store(at(buf, now)?, i8_t.const_zero()))?;
  e(builder.build_store(at(buf, int(-16))?, now))?;
  e(builder.build_store(at(buf, int(-8))?, room))?;
  e(builder.build_return(Some(&buf)))?;

  builder.position_at_end(failed);
  let block = at(buf, int(-(HEADER_BYTES as i64)))?;
  e(builder.build_call(free, &[block.into()], ""))?;
  e(builder.build_unconditional_branch(fail))?;

  builder.position_at_end(fail);
  // A null string: the caller asks why (`Op::FileErrorKind`). Dropping it does nothing.
  e(builder.build_return(Some(&ptr_t.const_null())))?;

  Ok(())
}

/// `write_fn`: `(i8* path, i8* content) -> double`. Writes `content`, by the length in its
/// header (it may hold a NUL); returns the number of bytes written, or `-1.0` if the file
/// couldn't be opened or written.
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

  let entry = context.append_basic_block(write_fn, "entry");
  let fail = context.append_basic_block(write_fn, "write_fail");
  let body = context.append_basic_block(write_fn, "write_body");

  builder.position_at_end(entry);
  let path = write_fn.get_nth_param(0).unwrap().into_pointer_value();
  let content = write_fn.get_nth_param(1).unwrap().into_pointer_value();
  let mode_wb = crate::llvm::strings::c_string(module, "write_mode_wb", "wbe")?.as_pointer_value();
  let fp_call = builder
    .build_call(fopen, &[path.into(), mode_wb.into()], "write_fp")
    .map_err(|e| e.to_string())?;
  let fp = match fp_call.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_pointer_value(),
    _ => return Err("fopen produced no value".to_string()),
  };
  let fp_as_i = builder
    .build_ptr_to_int(fp, i64_t, "write_fp_i")
    .map_err(|e| e.to_string())?;
  let fopen_null = builder
    .build_int_compare(
      IntPredicate::EQ,
      fp_as_i,
      i64_t.const_zero(),
      "write_fopen_null",
    )
    .map_err(|e| e.to_string())?;
  builder
    .build_conditional_branch(fopen_null, fail, body)
    .map_err(|e| e.to_string())?;

  builder.position_at_end(body);
  // The length in the counted block's header (`llvm::runtime`), 16 bytes before the
  // contents: bytes may hold a 0, so not `strlen`.
  let len_at = unsafe {
    builder.build_gep(
      context.i8_type(),
      content,
      &[i64_t.const_int((-16_i64) as u64, true)],
      "write_len_at",
    )
  }
  .map_err(|e| e.to_string())?;
  let clen = builder
    .build_load(i64_t, len_at, "write_len")
    .map_err(|e| e.to_string())?
    .into_int_value();
  let one = i64_t.const_int(1, false);
  let written = builder
    .build_call(
      fwrite,
      &[content.into(), one.into(), clen.into(), fp.into()],
      "write_fwrite",
    )
    .map_err(|e| e.to_string())?;
  let written = match written.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_int_value(),
    _ => return Err("fwrite produced no value".to_string()),
  };
  let closed = builder
    .build_call(fclose, &[fp.into()], "write_fclose")
    .map_err(|e| e.to_string())?;
  let closed = match closed.try_as_basic_value() {
    ValueKind::Basic(bv) => bv.into_int_value(),
    _ => return Err("fclose produced no value".to_string()),
  };
  // All of it written, and flushed when closed.
  let all = builder
    .build_int_compare(IntPredicate::EQ, written, clen, "write_all")
    .map_err(|e| e.to_string())?;
  let closed_ok = builder
    .build_int_compare(
      IntPredicate::EQ,
      closed,
      closed.get_type().const_zero(),
      "write_closed",
    )
    .map_err(|e| e.to_string())?;
  let ok = builder
    .build_and(all, closed_ok, "write_ok")
    .map_err(|e| e.to_string())?;
  let bytes = builder
    .build_unsigned_int_to_float(clen, f64_type, "write_bytes")
    .map_err(|e| e.to_string())?;
  let result = builder
    .build_select(ok, bytes, f64_type.const_float(-1.0), "write_result")
    .map_err(|e| e.to_string())?;
  builder
    .build_return(Some(&result))
    .map_err(|e| e.to_string())?;

  builder.position_at_end(fail);
  builder
    .build_return(Some(&f64_type.const_float(-1.0)))
    .map_err(|e| e.to_string())?;

  Ok(())
}
