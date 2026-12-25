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

/// The function that writes a number as text, [`FORMAT_NUMBER`]:
/// `ds_format_number(double x, i8* buf) -> i8*`, with `buf` at least 32 bytes. Returns the
/// text: in `buf`, or a constant (`NaN`, `Infinity`).
///
/// Writes the number the way JavaScript does, so both backends agree:
/// `NaN`, `Infinity` / `-Infinity`; whole numbers below 1e21 without decimals (`120`, and
/// `-0` as `0`), from 2^53 with the fewest digits that read back as the same number,
/// padded with zeros (`39226321354207265000`); anything else with those fewest digits,
/// in JavaScript's form: without an exponent from 1e-6 up to 1e21 (`0.30000000000000004`,
/// `0.00001`), and with an unpadded one outside it (`1e-7`, `1e+21`).
fn add_format_number<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
) -> Result<FunctionValue<'ctx>, String> {
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i32_t = context.i32_type();
  let i64_t = context.i64_type();
  let libc = |name: &str, ty: inkwell::types::FunctionType<'ctx>| {
    module.get_function(name).unwrap_or_else(|| {
      let f = module.add_function(name, ty, None);
      f.set_linkage(Linkage::External);
      f
    })
  };
  let print_fn = module.add_function(
    FORMAT_NUMBER,
    ptr_t.fn_type(&[f64_type.into(), ptr_t.into()], false),
    None,
  );
  let snprintf_fn = libc(
    "snprintf",
    i32_t.fn_type(&[ptr_t.into(), i64_t.into(), ptr_t.into()], true),
  );
  let strtod_fn = libc(
    "strtod",
    f64_type.fn_type(&[ptr_t.into(), ptr_t.into()], false),
  );
  fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
    r.map_err(|err| err.to_string())
  }

  let entry = context.append_basic_block(print_fn, "entry");
  let nan_bb = context.append_basic_block(print_fn, "nan");
  let finite_check_bb = context.append_basic_block(print_fn, "finite_check");
  let inf_bb = context.append_basic_block(print_fn, "inf");
  let int_check_bb = context.append_basic_block(print_fn, "int_check");
  let small_bb = context.append_basic_block(print_fn, "small");
  let whole_bb = context.append_basic_block(print_fn, "whole");
  let shortest_bb = context.append_basic_block(print_fn, "shortest");
  let loop_bb = context.append_basic_block(print_fn, "try_digits");
  let found_bb = context.append_basic_block(print_fn, "found");

  let x = print_fn.get_nth_param(0).unwrap().into_float_value();
  let zero = f64_type.const_zero();
  // entry: NaN?
  builder.position_at_end(entry);
  // Each path returns its text.
  let print_str = |text: PointerValue<'ctx>| -> Result<(), String> {
    e(builder.build_return(Some(&text)))?;
    Ok(())
  };
  let buf = print_fn.get_nth_param(1).unwrap().into_pointer_value();
  let is_nan = e(builder.build_float_compare(inkwell::FloatPredicate::UNO, x, x, "is_nan"))?;
  e(builder.build_conditional_branch(is_nan, nan_bb, finite_check_bb))?;

  builder.position_at_end(nan_bb);
  let nan_str = crate::llvm::strings::c_string(module, "nan_str", "NaN")?;
  print_str(nan_str.as_pointer_value())?;

  // finite_check: |x| == infinity?
  builder.position_at_end(finite_check_bb);
  let is_neg = e(builder.build_float_compare(inkwell::FloatPredicate::OLT, x, zero, "is_neg"))?;
  let neg_x = e(builder.build_float_neg(x, "neg_x"))?;
  let abs_x = e(builder.build_select(is_neg, neg_x, x, "abs_x"))?.into_float_value();
  let is_inf = e(builder.build_float_compare(
    inkwell::FloatPredicate::OEQ,
    abs_x,
    f64_type.const_float(f64::INFINITY),
    "is_inf",
  ))?;
  e(builder.build_conditional_branch(is_inf, inf_bb, int_check_bb))?;

  builder.position_at_end(inf_bb);
  let pos_inf = crate::llvm::strings::c_string(module, "inf_str", "Infinity")?;
  let neg_inf = crate::llvm::strings::c_string(module, "neg_inf_str", "-Infinity")?;
  let inf_text = e(builder.build_select(
    is_neg,
    neg_inf.as_pointer_value(),
    pos_inf.as_pointer_value(),
    "inf_text",
  ))?;
  print_str(inf_text.into_pointer_value())?;

  // int_check: every double >= 2^53 is whole; below that, round-trip through i64.
  builder.position_at_end(int_check_bb);
  let below_2_53 = e(builder.build_float_compare(
    inkwell::FloatPredicate::OLT,
    abs_x,
    f64_type.const_float(9007199254740992.0),
    "below_2_53",
  ))?;
  e(builder.build_conditional_branch(below_2_53, small_bb, shortest_bb))?;

  builder.position_at_end(small_bb);
  let as_int = e(builder.build_float_to_signed_int(x, i64_t, "as_int"))?;
  let back = e(builder.build_signed_int_to_float(as_int, f64_type, "back"))?;
  let is_whole = e(builder.build_float_compare(inkwell::FloatPredicate::OEQ, back, x, "is_whole"))?;
  e(builder.build_conditional_branch(is_whole, whole_bb, shortest_bb))?;

  // whole: below 2^53, every digit is significant: write them all (-0 is 0 as an integer).
  // From 2^53, JavaScript writes the fewest digits that read back as the number, padded with
  // zeros below 1e21 and in exponent form from it: the shortest-%g path below finds those
  // digits, and `found` pads them.
  builder.position_at_end(whole_bb);
  let (text, _) = whole_text(context, module, builder, as_int, is_neg, buf)?;
  print_str(text)?;

  // shortest: try more significant digits, up to 17, until the text parses back to x. From 15:
  // a double holds any decimal of 15 digits, so if one of 15 or fewer reads back as x, it's
  // what x is to 15 digits (`%g` leaves out zeros at the end). One below the least normal
  // double holds fewer, so its are tried from 1.
  //
  // At each,
  // `%.*g` of x rounds to the nearest n-digit decimal, a tie to even, and that may not read
  // back as x where the n-digit decimal on x's other side would: 2^-24 is
  // 5.9604644775390625e-8, whose 16 digits by `%g` are 5.960464477539062e-8, which reads
  // back below it, but 5.960464477539063e-8 reads back as it, and is what JavaScript
  // writes. No double formats as that one (x is the nearest to it), so x is formatted again
  // rounding toward it: `printf` rounds in the current rounding mode. (A C library that
  // didn't would only write the 17 digits it did before.)
  builder.position_at_end(shortest_bb);
  let subnormal = e(builder.build_float_compare(
    inkwell::FloatPredicate::OLT,
    abs_x,
    f64_type.const_float(f64::MIN_POSITIVE),
    "subnormal",
  ))?;
  let first = e(builder.build_select(
    subnormal,
    i32_t.const_int(1, false),
    i32_t.const_int(15, false),
    "first",
  ))?;
  e(builder.build_unconditional_branch(loop_bb))?;
  builder.position_at_end(loop_bb);
  let digits = e(builder.build_phi(i32_t, "digits"))?;
  digits.add_incoming(&[(&first, shortest_bb)]);
  let digits_v = digits.as_basic_value().into_int_value();
  let g_fmt = crate::llvm::strings::c_string(module, "print_g_fmt", "%.*g")?;
  let fesetround_fn = libc("fesetround", i32_t.fn_type(&[i32_t.into()], false));
  // `<fenv.h>`'s rounding modes, which differ by machine.
  let (to_nearest, upward, downward): (u64, u64, u64) = if cfg!(target_arch = "aarch64") {
    (0, 0x40_0000, 0x80_0000)
  } else {
    (0, 0x800, 0x400)
  };
  // x written with `digits_v` digits into `buf`, rounding `mode`: what that reads back as.
  let written = |mode: Option<IntValue<'ctx>>| -> Result<_, String> {
    if let Some(mode) = mode {
      e(builder.build_call(fesetround_fn, &[mode.into()], "round"))?;
    }
    e(builder.build_call(
      snprintf_fn,
      &[
        buf.into(),
        i64_t.const_int(32, false).into(),
        g_fmt.as_pointer_value().into(),
        digits_v.into(),
        x.into(),
      ],
      "snprintf",
    ))?;
    if mode.is_some() {
      let nearest = i32_t.const_int(to_nearest, false);
      e(builder.build_call(fesetround_fn, &[nearest.into()], "round"))?;
    }
    match e(builder.build_call(
      strtod_fn,
      &[buf.into(), ptr_t.const_null().into()],
      "strtod",
    ))?
    .try_as_basic_value()
    {
      ValueKind::Basic(bv) => Ok(bv.into_float_value()),
      _ => Err("strtod returned no value".to_string()),
    }
  };
  let other_bb = context.append_basic_block(print_fn, "try_other_side");
  let nearest = written(None)?;
  let exact = e(builder.build_float_compare(inkwell::FloatPredicate::OEQ, nearest, x, "exact"))?;
  e(builder.build_conditional_branch(exact, found_bb, other_bb))?;
  builder.position_at_end(other_bb);
  // Away from where the nearest one fell, which is toward zero for a negative x's below.
  let below = e(builder.build_float_compare(inkwell::FloatPredicate::OLT, nearest, x, "below"))?;
  let mode = e(builder.build_select(
    below,
    i32_t.const_int(upward, false),
    i32_t.const_int(downward, false),
    "mode",
  ))?
  .into_int_value();
  let back = written(Some(mode))?;
  let exact = e(builder.build_float_compare(inkwell::FloatPredicate::OEQ, back, x, "exact"))?;
  let at_max = e(builder.build_int_compare(
    IntPredicate::UGE,
    digits_v,
    i32_t.const_int(17, false),
    "at_max",
  ))?;
  let stop = e(builder.build_or(exact, at_max, "stop"))?;
  let next = e(builder.build_int_add(digits_v, i32_t.const_int(1, false), "next_digits"))?;
  digits.add_incoming(&[(&next, other_bb)]);
  e(builder.build_conditional_branch(stop, found_bb, loop_bb))?;

  // found: `buf` holds the fewest digits that read back as x, in %g's form. JavaScript
  // writes 1e-6 <= |x| < 1e-4 without an exponent, and writes an exponent without a
  // leading zero (`1e-7`, where %g writes `1e-07`).
  builder.position_at_end(found_bb);
  let strstr_fn = libc(
    "strstr",
    ptr_t.fn_type(&[ptr_t.into(), ptr_t.into()], false),
  );
  let strlen_fn = libc("strlen", i64_t.fn_type(&[ptr_t.into()], false));
  let memmove_fn = libc(
    "memmove",
    ptr_t.fn_type(&[ptr_t.into(), ptr_t.into(), i64_t.into()], false),
  );
  let fixed_bb = context.append_basic_block(print_fn, "fixed");
  let large_check_bb = context.append_basic_block(print_fn, "large_check");
  let expand_bb = context.append_basic_block(print_fn, "expand");
  let exponent_bb = context.append_basic_block(print_fn, "exponent");
  let at_least = e(builder.build_float_compare(
    inkwell::FloatPredicate::OGE,
    abs_x,
    f64_type.const_float(1e-6),
    "at_least_1e_6",
  ))?;
  let below = e(builder.build_float_compare(
    inkwell::FloatPredicate::OLT,
    abs_x,
    f64_type.const_float(1e-4),
    "below_1e_4",
  ))?;
  let in_fixed_range = e(builder.build_and(at_least, below, "fixed_range"))?;
  e(builder.build_conditional_branch(in_fixed_range, fixed_bb, large_check_bb))?;

  // large_check: a whole number from 2^53 below 1e21 is written without an exponent.
  builder.position_at_end(large_check_bb);
  let below_1e21 = e(builder.build_float_compare(
    inkwell::FloatPredicate::OLT,
    abs_x,
    f64_type.const_float(1e21),
    "below_1e21",
  ))?;
  let large_whole = e(builder.build_and(
    e(builder.build_not(below_2_53, "from_2_53"))?,
    below_1e21,
    "large_whole",
  ))?;
  e(builder.build_conditional_branch(large_whole, expand_bb, exponent_bb))?;

  // expand: %g wrote `d.ddde+NN` (or the digits alone, when they reach the units). Drop
  // the `.`, then write zeros over the exponent: NN - (digits - 1) of them.
  builder.position_at_end(expand_bb);
  let strchr_fn = libc(
    "strchr",
    ptr_t.fn_type(&[ptr_t.into(), i32_t.into()], false),
  );
  let atoi_fn = libc("atoi", i32_t.fn_type(&[ptr_t.into()], false));
  let memset_fn = libc(
    "memset",
    ptr_t.fn_type(&[ptr_t.into(), i32_t.into(), i64_t.into()], false),
  );
  let find = |c: u8, name: &str| -> Result<PointerValue<'ctx>, String> {
    let found = e(builder.build_call(
      strchr_fn,
      &[buf.into(), i32_t.const_int(u64::from(c), false).into()],
      name,
    ))?;
    match found.try_as_basic_value() {
      ValueKind::Basic(v) => Ok(v.into_pointer_value()),
      _ => Err("strchr returned no value".to_string()),
    }
  };
  // How many characters come before `at` in `buf`, without the sign.
  let before = |at: PointerValue<'ctx>| -> Result<IntValue<'ctx>, String> {
    let address = |p| e(builder.build_ptr_to_int(p, i64_t, "address"));
    let n = e(builder.build_int_sub(address(at)?, address(buf)?, "n"))?;
    let sign = e(builder.build_int_z_extend(is_neg, i64_t, "sign"))?;
    let n = e(builder.build_int_sub(n, sign, "n"))?;
    e(builder.build_int_truncate(n, i32_t, "before"))
  };
  let e_at = find(b'e', "e_at")?;
  let has_exponent = e(builder.build_is_not_null(e_at, "has_exponent"))?;
  let undot_bb = context.append_basic_block(print_fn, "undot");
  let expanded_bb = context.append_basic_block(print_fn, "expanded");
  e(builder.build_conditional_branch(has_exponent, undot_bb, expanded_bb))?;
  builder.position_at_end(undot_bb);
  let i8_t = context.i8_type();
  let after_e =
    unsafe { e(builder.build_gep(i8_t, e_at, &[i64_t.const_int(1, false)], "after_e"))? };
  let exponent = e(builder.build_call(atoi_fn, &[after_e.into()], "exponent"))?;
  let exponent = match exponent.try_as_basic_value() {
    ValueKind::Basic(v) => v.into_int_value(),
    _ => return Err("atoi returned no value".to_string()),
  };
  let dot_at = find(b'.', "dot_at")?;
  let has_dot = e(builder.build_is_not_null(dot_at, "has_dot"))?;
  let remove_dot_bb = context.append_basic_block(print_fn, "remove_dot");
  let pad_bb = context.append_basic_block(print_fn, "pad");
  e(builder.build_conditional_branch(has_dot, remove_dot_bb, pad_bb))?;
  builder.position_at_end(remove_dot_bb);
  let after_dot =
    unsafe { e(builder.build_gep(i8_t, dot_at, &[i64_t.const_int(1, false)], "after_dot"))? };
  let tail_len = e(builder.build_call(strlen_fn, &[after_dot.into()], "tail_len"))?;
  let tail_len = match tail_len.try_as_basic_value() {
    ValueKind::Basic(v) => v.into_int_value(),
    _ => return Err("strlen returned no value".to_string()),
  };
  let tail_moved = e(builder.build_int_add(tail_len, i64_t.const_int(1, false), "tail_moved"))?;
  e(builder.build_call(
    memmove_fn,
    &[dot_at.into(), after_dot.into(), tail_moved.into()],
    "remove_dot",
  ))?;
  e(builder.build_unconditional_branch(pad_bb))?;
  builder.position_at_end(pad_bb);
  // The digits end where the `e` now is.
  let digits_end = find(b'e', "digits_end")?;
  let digits = before(digits_end)?;
  let zeros = e(builder.build_int_sub(exponent, digits, "zeros_minus_one"))?;
  let zeros = e(builder.build_int_add(zeros, i32_t.const_int(1, false), "zeros"))?;
  let zeros = e(builder.build_int_z_extend(zeros, i64_t, "zeros_wide"))?;
  e(builder.build_call(
    memset_fn,
    &[
      digits_end.into(),
      i32_t.const_int(u64::from(b'0'), false).into(),
      zeros.into(),
    ],
    "pad_zeros",
  ))?;
  let end = unsafe { e(builder.build_gep(i8_t, digits_end, &[zeros], "end"))? };
  e(builder.build_store(end, i8_t.const_zero()))?;
  e(builder.build_unconditional_branch(expanded_bb))?;
  builder.position_at_end(expanded_bb);
  print_str(buf)?;

  // fixed: the same digits after "0.0000" (or "0.00000" below 1e-5):
  // decimals = digits - 1 + 5 (or + 6).
  builder.position_at_end(fixed_bb);
  let below_1e_5 = e(builder.build_float_compare(
    inkwell::FloatPredicate::OLT,
    abs_x,
    f64_type.const_float(1e-5),
    "below_1e_5",
  ))?;
  let leading = e(builder.build_select(
    below_1e_5,
    i32_t.const_int(6, false),
    i32_t.const_int(5, false),
    "leading",
  ))?
  .into_int_value();
  // (Below 1e-4, %g wrote `d.ddde-NN`, or `de-NN`.)
  let written = before(find(b'e', "mantissa_end")?)?;
  let one = i32_t.const_int(1, false);
  let has_point = e(builder.build_int_compare(IntPredicate::UGT, written, one, "has_point"))?;
  let point = e(builder.build_int_z_extend(has_point, i32_t, "point"))?;
  let digits = e(builder.build_int_sub(written, point, "digits"))?;
  let decimals = e(builder.build_int_add(digits, leading, "decimals_plus_one"))?;
  let decimals = e(builder.build_int_sub(decimals, i32_t.const_int(1, false), "decimals"))?;
  let f_fmt = crate::llvm::strings::c_string(module, "print_f_fmt", "%.*f")?;
  e(builder.build_call(
    snprintf_fn,
    &[
      buf.into(),
      i64_t.const_int(32, false).into(),
      f_fmt.as_pointer_value().into(),
      decimals.into(),
      x.into(),
    ],
    "snprintf_fixed",
  ))?;
  print_str(buf)?;

  // exponent: drop a leading zero from a negative exponent ("e-07" -> "e-7").
  builder.position_at_end(exponent_bb);
  let pad = crate::llvm::strings::c_string(module, "exp_pad", "e-0")?;
  let at = e(builder.build_call(
    strstr_fn,
    &[buf.into(), pad.as_pointer_value().into()],
    "at",
  ))?;
  let at = match at.try_as_basic_value() {
    ValueKind::Basic(v) => v.into_pointer_value(),
    _ => return Err("strstr returned no value".to_string()),
  };
  let padded = e(builder.build_is_not_null(at, "padded"))?;
  let unpad_bb = context.append_basic_block(print_fn, "unpad");
  let formatted_bb = context.append_basic_block(print_fn, "formatted");
  e(builder.build_conditional_branch(padded, unpad_bb, formatted_bb))?;
  builder.position_at_end(unpad_bb);
  let zero_at = unsafe { e(builder.build_gep(i8_t, at, &[i64_t.const_int(2, false)], "zero_at"))? };
  let rest = unsafe { e(builder.build_gep(i8_t, at, &[i64_t.const_int(3, false)], "rest"))? };
  let rest_len = e(builder.build_call(strlen_fn, &[rest.into()], "rest_len"))?;
  let rest_len = match rest_len.try_as_basic_value() {
    ValueKind::Basic(v) => v.into_int_value(),
    _ => return Err("strlen returned no value".to_string()),
  };
  // The digits and the terminating NUL move left one place.
  let moved = e(builder.build_int_add(rest_len, i64_t.const_int(1, false), "moved"))?;
  e(builder.build_call(
    memmove_fn,
    &[zero_at.into(), rest.into(), moved.into()],
    "unpad",
  ))?;
  e(builder.build_unconditional_branch(formatted_bb))?;
  builder.position_at_end(formatted_bb);
  print_str(buf)?;
  Ok(print_fn)
}

/// Writes a number as text (see [`add_format_number`]).
pub const FORMAT_NUMBER: &str = "ds_format_number";

/// `(double x, i32 fd, ptr fmt)`: writes `x` as `print` does, with `fmt`, to `fd`.
pub const WRITE_NUMBER: &str = "ds_write_number";
/// A number as a new counted string, for `"count: " + n`:
/// `ds_number_to_string(double) -> i8*`.
pub const NUMBER_TO_STRING: &str = "ds_number_to_string";
/// An integer as a new counted string: `ds_int_to_string(i64, i1 unsigned) -> i8*`, the
/// bits read as a `u64` when `unsigned`.
pub const INT_TO_STRING: &str = "ds_int_to_string";

/// Adds [`FORMAT_NUMBER`] to the module, and [`NUMBER_TO_STRING`] when `to_string` (a
/// program that joins strings and numbers). The runtime's `ds_alloc_rc` must already be
/// defined.
pub fn add_number_formatting<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  f64_type: inkwell::types::FloatType<'ctx>,
  to_string: bool,
) -> Result<(), String> {
  fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
    r.map_err(|err| err.to_string())
  }
  add_whole_text(context, module, builder)?;
  let format = add_format_number(context, module, builder, f64_type)?;
  if !to_string {
    return Ok(());
  }
  let ptr_t = context.ptr_type(AddressSpace::default());
  let i64_t = context.i64_type();
  let strlen = module.get_function("strlen").unwrap_or_else(|| {
    let f = module.add_function("strlen", i64_t.fn_type(&[ptr_t.into()], false), None);
    f.set_linkage(Linkage::External);
    f
  });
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
  let text = call_value(e(builder.build_call(
    format,
    &[x.into(), buf.into()],
    "text",
  ))?)?
  .into_pointer_value();
  let len = call_value(e(builder.build_call(strlen, &[text.into()], "len"))?)?.into_int_value();
  // The bytes and the terminating NUL; length and capacity count the bytes.
  let bytes = e(builder.build_int_add(len, i64_t.const_int(1, false), "bytes"))?;
  let out = call_value(e(builder.build_call(
    alloc_rc,
    &[bytes.into(), len.into(), len.into()],
    "out",
  ))?)?
  .into_pointer_value();
  e(builder.build_memcpy(out, 1, text, 1, bytes))?;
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
/// it's `None`. [`add_number_formatting`] must have run.
fn write_number<'ctx>(
  context: &'ctx Context,
  module: &Module<'ctx>,
  builder: &Builder<'ctx>,
  x: inkwell::values::BasicValueEnum<'ctx>,
  fd: IntValue<'ctx>,
  fmt: Option<PointerValue<'ctx>>,
) -> Result<(), String> {
  let format = module
    .get_function(FORMAT_NUMBER)
    .ok_or("number formatting isn't defined yet")?;
  let buf = e(builder.build_alloca(context.i8_type().array_type(32), "num_buf"))?;
  let text = call_value(e(builder.build_call(
    format,
    &[x.into(), buf.into()],
    "text",
  ))?)?;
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
    text.into_pointer_value(),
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
/// [`add_format_number`] writes it, then a newline. `print_fn` must be the
/// already-declared function (`f_print(double) -> double`), and [`add_number_formatting`]
/// must have run.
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
