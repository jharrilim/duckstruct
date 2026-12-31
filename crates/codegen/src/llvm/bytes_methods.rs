//! Bytes' built-in methods (`PRIMITIVE_METHODS` in the standard library says what each is),
//! generated into the module as private functions the first time one is used, and the two
//! steps of `xs.to_bytes()` on an array of numbers.
//!
//! Bytes are laid out as a string is (see `Kind::Bytes`): a pointer just past a counted
//! block's header, whose length is the byte count. Positions and lengths count bytes, and
//! a 0 is a byte like any other, so searching is `memmem`, never `strstr`. Bytes the
//! methods make are new counted blocks, owned by the caller; the receiver and arguments
//! are only read.
//!
//! UTF-8 is checked a character at a time (`ds_utf8_step`), by the bounds in the Unicode
//! standard's table of well-formed byte sequences. An invalid part is a "maximal subpart"
//! (the longest start of a valid sequence there, or else one byte), which `to_text_lossy`
//! replaces with one U+FFFD, as JavaScript's `TextDecoder` and Rust's
//! `String::from_utf8_lossy` do.

use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::types::BasicTypeEnum;
use inkwell::values::{FunctionValue, IntValue, PointerValue};
use inkwell::{FloatPredicate, IntPredicate};

use super::rc::Rc;
use super::string_methods::{e, param_ptr, StrMethod};

/// A bytes method, as MIR's `BytesMethod` names it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BytesMethod {
  Length,
  Slice,
  IndexOf,
  Contains,
  StartsWith,
  EndsWith,
  Split,
  ToTextLossy,
  /// `__text_error_at`: where the bytes stop being UTF-8, or -1 (the prelude's `to_text`).
  TextErrorAt,
  ToArray,
  ToHex,
  /// `__from_hex`: the bytes that pairs of hex digits say, or none if anything else is there
  /// (`hex::decode`).
  FromHex,
  /// Not methods of bytes, but `xs.to_bytes()` on an array of numbers: first where the
  /// array holds something that isn't a byte, or -1, which the lowering checks (stopping
  /// the program if there is one); then the bytes.
  ArrayBadByte,
  ArrayToBytes,
  /// `xs.join(sep)` on an array of bytes: as strings are joined, whose blocks are the same.
  ArrayJoin,
}

impl BytesMethod {
  pub(crate) const ALL: &'static [BytesMethod] = &[
    BytesMethod::Length,
    BytesMethod::Slice,
    BytesMethod::IndexOf,
    BytesMethod::Contains,
    BytesMethod::StartsWith,
    BytesMethod::EndsWith,
    BytesMethod::Split,
    BytesMethod::ToTextLossy,
    BytesMethod::TextErrorAt,
    BytesMethod::ToArray,
    BytesMethod::ToHex,
    BytesMethod::FromHex,
  ];

  pub(crate) fn name(self) -> &'static str {
    match self {
      BytesMethod::Length => "length",
      BytesMethod::Slice => "slice",
      BytesMethod::IndexOf => "index_of",
      BytesMethod::Contains => "contains",
      BytesMethod::StartsWith => "starts_with",
      BytesMethod::EndsWith => "ends_with",
      BytesMethod::Split => "split",
      BytesMethod::ToTextLossy => "to_text_lossy",
      BytesMethod::TextErrorAt => "__text_error_at",
      BytesMethod::ToArray => "to_array",
      BytesMethod::ToHex => "to_hex",
      BytesMethod::FromHex => "__from_hex",
      BytesMethod::ArrayBadByte => "__array_bad_byte",
      BytesMethod::ArrayToBytes => "__array_to_bytes",
      BytesMethod::ArrayJoin => "__array_join",
    }
  }

  pub(crate) fn from_name(name: &str) -> Option<BytesMethod> {
    BytesMethod::ALL.iter().copied().find(|m| m.name() == name)
  }

  /// Whether it takes an array rather than bytes.
  pub(crate) fn takes_an_array(self) -> bool {
    matches!(
      self,
      BytesMethod::ArrayBadByte | BytesMethod::ArrayToBytes | BytesMethod::ArrayJoin
    )
  }

  /// Whether its arguments (after the receiver) are numbers; otherwise they're bytes.
  pub(crate) fn takes_numbers(self) -> bool {
    self == BytesMethod::Slice
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ds_bytes_<method>(b, args...)`: numbers are doubles; results a double, a bool, new
  /// bytes, a new string, or a new array.
  pub(crate) fn bytes_method(&self, method: BytesMethod) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, f64_t, bool_t, i64_t) = (
      self.ptr_t(),
      self.context.f64_type(),
      self.context.bool_type(),
      self.context.i64_type(),
    );
    let array_t: BasicTypeEnum = super::array::array_type(self.context).into();
    let name = format!("ds_bytes_{}", method.name().trim_start_matches('_'));
    match method {
      BytesMethod::ArrayJoin => self.string_method(StrMethod::Join),
      BytesMethod::Length => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let len = rc.byte_len(b, param_ptr(f, 0))?;
        let r = e(b.build_signed_int_to_float(len, f64_t, "n"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      BytesMethod::Slice => self.str_fn(
        &name,
        ptr.into(),
        &[ptr.into(), f64_t.into(), f64_t.into()],
        |rc, b, f| {
          let s = param_ptr(f, 0);
          let len = rc.byte_len(b, s)?;
          let start = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(1).unwrap().into(), len.into()],
          )?;
          let end = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(2).unwrap().into(), len.into()],
          )?;
          let backwards = e(b.build_int_compare(IntPredicate::SLT, end, start, "backwards"))?;
          let end = e(b.build_select(backwards, start, end, "end"))?.into_int_value();
          let at = rc.byte_ptr(b, s, start)?;
          let n = e(b.build_int_sub(end, start, "n"))?;
          let r = rc.call_ptr(b, rc.str_from()?, &[at.into(), n.into()])?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      BytesMethod::IndexOf => self.str_fn(
        &name,
        f64_t.into(),
        &[ptr.into(), ptr.into()],
        |rc, b, f| {
          let (s, t) = (param_ptr(f, 0), param_ptr(f, 1));
          let at = rc.find(b, s, rc.byte_len(b, s)?, t)?;
          let (found, missing) = rc.branch_on(b, f, e(b.build_is_not_null(at, "found"))?)?;
          b.position_at_end(missing);
          e(b.build_return(Some(&f64_t.const_float(-1.0))))?;
          b.position_at_end(found);
          let n = rc.distance(b, s, at)?;
          let r = e(b.build_signed_int_to_float(n, f64_t, "at"))?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      BytesMethod::Contains => self.str_fn(
        &name,
        bool_t.into(),
        &[ptr.into(), ptr.into()],
        |rc, b, f| {
          let (s, t) = (param_ptr(f, 0), param_ptr(f, 1));
          let at = rc.find(b, s, rc.byte_len(b, s)?, t)?;
          let r = e(b.build_is_not_null(at, "found"))?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      // A string's compare the bytes of each, by the lengths in their headers.
      BytesMethod::StartsWith => self.string_method(StrMethod::StartsWith),
      BytesMethod::EndsWith => self.string_method(StrMethod::EndsWith),
      BytesMethod::Split => self.str_fn(&name, array_t, &[ptr.into(), ptr.into()], |rc, b, f| {
        let (s, sep) = (param_ptr(f, 0), param_ptr(f, 1));
        let one = i64_t.const_int(1, false);
        let len = rc.byte_len(b, s)?;
        let lsep = rc.byte_len(b, sep)?;
        let end = rc.byte_ptr(b, s, len)?;
        let empty = e(b.build_int_compare(IntPredicate::EQ, lsep, i64_t.const_zero(), "empty"))?;
        let (by_byte, by_sep) = rc.branch_on(b, f, empty)?;
        // `split(b"")`: each byte alone.
        b.position_at_end(by_byte);
        let data = rc.new_array(b, len)?;
        rc.each_index(b, f, len, |b, i| {
          let piece = rc.call_ptr(
            b,
            rc.str_from()?,
            &[rc.byte_ptr(b, s, i)?.into(), one.into()],
          )?;
          rc.store_string(b, data, i, piece)
        })?;
        let arr = rc.array_value(b, data, len)?;
        e(b.build_return(Some(&arr)))?;
        // First count the separators, then cut the pieces between them.
        b.position_at_end(by_sep);
        let pieces = {
          let entry = b.get_insert_block().unwrap();
          let [head, step, done] = rc.blocks(f, ["count", "count_step", "count_done"]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(head);
          let cur = e(b.build_phi(rc.ptr_t(), "cur"))?;
          let n = e(b.build_phi(i64_t, "n"))?;
          cur.add_incoming(&[(&s, entry)]);
          n.add_incoming(&[(&one, entry)]);
          let curv = cur.as_basic_value().into_pointer_value();
          let at = rc.find(b, curv, rc.distance(b, curv, end)?, sep)?;
          let found = e(b.build_is_not_null(at, "found"))?;
          e(b.build_conditional_branch(found, step, done))?;
          b.position_at_end(step);
          let after = rc.byte_ptr(b, at, lsep)?;
          let more = e(b.build_int_add(n.as_basic_value().into_int_value(), one, "more"))?;
          cur.add_incoming(&[(&after, step)]);
          n.add_incoming(&[(&more, step)]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(done);
          n.as_basic_value().into_int_value()
        };
        let data = rc.new_array(b, pieces)?;
        let entry = b.get_insert_block().unwrap();
        let [head, step, last] = rc.blocks(f, ["cut", "cut_step", "cut_last"]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let cur = e(b.build_phi(rc.ptr_t(), "cur"))?;
        let j = e(b.build_phi(i64_t, "j"))?;
        cur.add_incoming(&[(&s, entry)]);
        j.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let (curv, jv) = (
          cur.as_basic_value().into_pointer_value(),
          j.as_basic_value().into_int_value(),
        );
        let at = rc.find(b, curv, rc.distance(b, curv, end)?, sep)?;
        let found = e(b.build_is_not_null(at, "found"))?;
        e(b.build_conditional_branch(found, step, last))?;
        b.position_at_end(step);
        let n = rc.distance(b, curv, at)?;
        let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), n.into()])?;
        rc.store_string(b, data, jv, piece)?;
        let after = rc.byte_ptr(b, at, lsep)?;
        let next = e(b.build_int_add(jv, one, "next"))?;
        cur.add_incoming(&[(&after, step)]);
        j.add_incoming(&[(&next, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(last);
        let n = rc.distance(b, curv, end)?;
        let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), n.into()])?;
        rc.store_string(b, data, jv, piece)?;
        let arr = rc.array_value(b, data, pieces)?;
        e(b.build_return(Some(&arr))).map(|_| ())
      }),
      // Valid text is the same block, laid out as a string is: shared, not copied.
      // Otherwise measured, then written.
      BytesMethod::ToTextLossy => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let at = rc.call_int(b, rc.text_error_at()?, &[s.into(), len.into()])?;
        let valid = e(b.build_int_compare(IntPredicate::SLT, at, i64_t.const_zero(), "valid"))?;
        let (share, rewrite) = rc.branch_on(b, f, valid)?;
        b.position_at_end(share);
        e(b.build_call(rc.retain()?, &[s.into()], ""))?;
        e(b.build_return(Some(&s)))?;
        b.position_at_end(rewrite);
        let walk = rc.lossy_walk()?;
        let null = rc.ptr_t().const_null();
        let n = rc.call_int(b, walk, &[s.into(), len.into(), null.into()])?;
        let out = rc.new_string(b, n)?;
        rc.call_int(b, walk, &[s.into(), len.into(), out.into()])?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
      BytesMethod::TextErrorAt => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let at = rc.call_int(b, rc.text_error_at()?, &[s.into(), len.into()])?;
        let r = e(b.build_signed_int_to_float(at, f64_t, "at"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      BytesMethod::ToArray => self.str_fn(&name, array_t, &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let size = f64_t.size_of();
        let bytes = e(b.build_int_mul(len, size, "bytes"))?;
        let data = rc.call_ptr(
          b,
          rc.alloc_block()?,
          &[bytes.into(), len.into(), len.into()],
        )?;
        rc.each_index(b, f, len, |b, i| {
          let byte = rc.load_byte(b, s, i)?;
          let x = e(b.build_unsigned_int_to_float(byte, f64_t, "x"))?;
          let slot = unsafe { e(b.build_gep(f64_t, data, &[i], "slot"))? };
          e(b.build_store(slot, x)).map(|_| ())
        })?;
        let arr = rc.array_value(b, data, len)?;
        e(b.build_return(Some(&arr))).map(|_| ())
      }),
      BytesMethod::ToHex => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let two = i64_t.const_int(2, false);
        let n = e(b.build_int_mul(len, two, "n"))?;
        let out = rc.new_string(b, n)?;
        let digits = crate::llvm::strings::c_string(self.module, "hex_digits", "0123456789abcdef")?;
        let i8_t = rc.context.i8_type();
        rc.each_index(b, f, len, |b, i| {
          let byte = rc.load_byte(b, s, i)?;
          let high = e(b.build_right_shift(byte, i64_t.const_int(4, false), false, "high"))?;
          let low = e(b.build_and(byte, i64_t.const_int(15, false), "low"))?;
          let at = e(b.build_int_mul(i, two, "at"))?;
          for (k, nibble) in [high, low].into_iter().enumerate() {
            let digit = rc.byte_ptr(b, digits.as_pointer_value(), nibble)?;
            let c = e(b.build_load(i8_t, digit, "digit"))?;
            let to = e(b.build_int_add(at, i64_t.const_int(k as u64, false), "to"))?;
            e(b.build_store(rc.byte_ptr(b, out, to)?, c))?;
          }
          Ok(())
        })?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
      // Two loops without a branch in them, which LLVM does many digits at a time in: whether all are
      // digits, and then the bytes.
      BytesMethod::FromHex => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let i8_t = rc.context.i8_type();
        let k = |n: u64| i8_t.const_int(n, false);
        // What the digit at `i` says, and whether it's one.
        let digit = |b: &Builder<'ctx>, i: IntValue<'ctx>| -> Result<_, String> {
          let c = e(b.build_load(i8_t, rc.byte_ptr(b, s, i)?, "c"))?.into_int_value();
          let number = e(b.build_int_sub(c, k(48), "number"))?;
          let lower = e(b.build_or(c, k(32), "lower"))?;
          let letter = e(b.build_int_sub(lower, k(97), "letter"))?;
          let is_number = e(b.build_int_compare(IntPredicate::ULT, number, k(10), "is_number"))?;
          let is_letter = e(b.build_int_compare(IntPredicate::ULT, letter, k(6), "is_letter"))?;
          let said = e(b.build_int_add(letter, k(10), "said"))?;
          let said = e(b.build_select(is_number, number, said, "said"))?.into_int_value();
          Ok((said, e(b.build_or(is_number, is_letter, "is_digit"))?))
        };
        let fine = e(b.build_alloca(i8_t, "fine"))?;
        let odd = e(b.build_int_truncate(len, i8_t, "len8"))?;
        let odd = e(b.build_and(odd, k(1), "odd"))?;
        let even = e(b.build_xor(odd, k(1), "even"))?;
        e(b.build_store(fine, even))?;
        rc.each_index(b, f, len, |b, i| {
          let (_, is_digit) = digit(b, i)?;
          let is_digit = e(b.build_int_z_extend(is_digit, i8_t, "is_digit"))?;
          let so_far = e(b.build_load(i8_t, fine, "so_far"))?.into_int_value();
          e(b.build_store(fine, e(b.build_and(so_far, is_digit, "fine"))?)).map(|_| ())
        })?;
        let all = e(b.build_load(i8_t, fine, "all"))?.into_int_value();
        let all = e(b.build_int_z_extend(all, i64_t, "all"))?;
        let half = e(b.build_right_shift(len, i64_t.const_int(1, false), false, "half"))?;
        let n = e(b.build_int_mul(half, all, "n"))?;
        let out = rc.new_string(b, n)?;
        rc.each_index(b, f, n, |b, i| {
          let at = e(b.build_left_shift(i, i64_t.const_int(1, false), "at"))?;
          let next = e(b.build_or(at, i64_t.const_int(1, false), "next"))?;
          let ((high, _), (low, _)) = (digit(b, at)?, digit(b, next)?);
          let high = e(b.build_left_shift(high, k(4), "high"))?;
          let byte = e(b.build_or(high, low, "byte"))?;
          e(b.build_store(rc.byte_ptr(b, out, i)?, byte)).map(|_| ())
        })?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
      BytesMethod::ArrayBadByte => {
        self.str_fn(&name, f64_t.into(), &[array_t.into()], |rc, b, f| {
          let arr = f.get_nth_param(0).unwrap().into_struct_value();
          let (data, len) = super::array::array_parts(b, arr)?;
          let entry = b.get_insert_block().unwrap();
          let [head, check, step, bad, done] =
            rc.blocks(f, ["each", "check", "each_step", "bad", "done"]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(head);
          let i = e(b.build_phi(i64_t, "i"))?;
          i.add_incoming(&[(&i64_t.const_zero(), entry)]);
          let iv = i.as_basic_value().into_int_value();
          let more = e(b.build_int_compare(IntPredicate::ULT, iv, len, "more"))?;
          e(b.build_conditional_branch(more, check, done))?;
          b.position_at_end(check);
          let slot = unsafe { e(b.build_gep(f64_t, data, &[iv], "slot"))? };
          let x = e(b.build_load(f64_t, slot, "x"))?.into_float_value();
          // A whole number from 0 to 255 (NaN fails every comparison).
          let low = e(b.build_float_compare(FloatPredicate::OGE, x, f64_t.const_zero(), "low"))?;
          let high =
            e(b.build_float_compare(FloatPredicate::OLE, x, f64_t.const_float(255.0), "high"))?;
          let in_range = e(b.build_and(low, high, "in_range"))?;
          let safe = e(b.build_select(in_range, x, f64_t.const_zero(), "safe"))?.into_float_value();
          let whole = e(b.build_float_to_unsigned_int(safe, i64_t, "whole"))?;
          let back = e(b.build_unsigned_int_to_float(whole, f64_t, "back"))?;
          let same = e(b.build_float_compare(FloatPredicate::OEQ, back, x, "same"))?;
          let ok = e(b.build_and(in_range, same, "ok"))?;
          e(b.build_conditional_branch(ok, step, bad))?;
          b.position_at_end(step);
          let next = e(b.build_int_add(iv, i64_t.const_int(1, false), "next"))?;
          i.add_incoming(&[(&next, step)]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(bad);
          let r = e(b.build_signed_int_to_float(iv, f64_t, "at"))?;
          e(b.build_return(Some(&r)))?;
          b.position_at_end(done);
          e(b.build_return(Some(&f64_t.const_float(-1.0)))).map(|_| ())
        })
      }
      BytesMethod::ArrayToBytes => self.str_fn(&name, ptr.into(), &[array_t.into()], |rc, b, f| {
        let arr = f.get_nth_param(0).unwrap().into_struct_value();
        let (data, len) = super::array::array_parts(b, arr)?;
        let out = rc.new_string(b, len)?;
        let i8_t = rc.context.i8_type();
        rc.each_index(b, f, len, |b, i| {
          let slot = unsafe { e(b.build_gep(f64_t, data, &[i], "slot"))? };
          let x = e(b.build_load(f64_t, slot, "x"))?.into_float_value();
          let byte = e(b.build_float_to_unsigned_int(x, i8_t, "byte"))?;
          e(b.build_store(rc.byte_ptr(b, out, i)?, byte)).map(|_| ())
        })?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
    }
  }

  /// Byte `i` of `s`, as an `i64` from 0 to 255.
  fn load_byte(
    &self,
    b: &inkwell::builder::Builder<'ctx>,
    s: PointerValue<'ctx>,
    i: IntValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let c = e(b.build_load(self.context.i8_type(), self.byte_ptr(b, s, i)?, "c"))?;
    e(b.build_int_z_extend(c.into_int_value(), self.context.i64_type(), "byte"))
  }

  /// Where the bytes `t` first start in the `n` bytes at `p`, or null (`memmem`; at `p`
  /// when `t` is empty, which is checked here: macOS's `memmem` gives null for an empty `t`).
  /// Strings search with it too (`str_find`): their header has their length as bytes' does.
  pub(super) fn find(
    &self,
    b: &inkwell::builder::Builder<'ctx>,
    p: PointerValue<'ctx>,
    n: IntValue<'ctx>,
    t: PointerValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let (ptr, i64_t) = (self.ptr_t(), self.context.i64_type());
    let memmem = self.libc(
      "memmem",
      ptr.fn_type(&[ptr.into(), i64_t.into(), ptr.into(), i64_t.into()], false),
    );
    let lt = self.byte_len(b, t)?;
    let at = self.call_ptr(b, memmem, &[p.into(), n.into(), t.into(), lt.into()])?;
    let empty = e(b.build_int_compare(IntPredicate::EQ, lt, i64_t.const_zero(), "empty"))?;
    Ok(e(b.build_select(empty, p, at, "at"))?.into_pointer_value())
  }

  /// `ds_utf8_step(p, len, i) -> i64`: how many bytes the UTF-8 character at byte `i` takes,
  /// or minus how many bytes the invalid part there has (at least 1).
  fn utf8_step(&self) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, i64_t) = (self.ptr_t(), self.context.i64_type());
    self.str_fn(
      "ds_utf8_step",
      i64_t.into(),
      &[ptr.into(), i64_t.into(), i64_t.into()],
      |rc, b, f| {
        let p = param_ptr(f, 0);
        let len = f.get_nth_param(1).unwrap().into_int_value();
        let i = f.get_nth_param(2).unwrap().into_int_value();
        let k = |v: u64| i64_t.const_int(v, false);
        let below =
          |x: IntValue<'ctx>, v: u64| e(b.build_int_compare(IntPredicate::ULT, x, k(v), "below"));
        let is =
          |x: IntValue<'ctx>, v: u64| e(b.build_int_compare(IntPredicate::EQ, x, k(v), "is"));
        let select = |c: IntValue<'ctx>, x: IntValue<'ctx>, y: IntValue<'ctx>| {
          e(b.build_select(c, x, y, "pick")).map(|v| v.into_int_value())
        };
        let b0 = rc.load_byte(b, p, i)?;
        // How many bytes a character starting with `b0` takes: 0 if none can.
        let n = select(below(b0, 0xF5)?, k(4), k(0))?;
        let n = select(below(b0, 0xF0)?, k(3), n)?;
        let n = select(below(b0, 0xE0)?, k(2), n)?;
        let n = select(below(b0, 0xC2)?, k(0), n)?;
        let n = select(below(b0, 0x80)?, k(1), n)?;
        // The second byte's bounds, which some first bytes narrow.
        let lo2 = select(is(b0, 0xF0)?, k(0x90), k(0x80))?;
        let lo2 = select(is(b0, 0xE0)?, k(0xA0), lo2)?;
        let hi2 = select(is(b0, 0xF4)?, k(0x8F), k(0xBF))?;
        let hi2 = select(is(b0, 0xED)?, k(0x9F), hi2)?;
        let none = is(n, 0)?;
        let (invalid, starts) = rc.branch_on(b, f, none)?;
        b.position_at_end(invalid);
        e(b.build_return(Some(&i64_t.const_all_ones())))?;
        b.position_at_end(starts);
        let [head, check, step, short, whole] = rc.blocks(
          f,
          ["follow", "follow_check", "follow_step", "short", "whole"],
        );
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let j = e(b.build_phi(i64_t, "j"))?;
        j.add_incoming(&[(&k(1), starts)]);
        let jv = j.as_basic_value().into_int_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, jv, n, "more"))?;
        e(b.build_conditional_branch(more, check, whole))?;
        b.position_at_end(check);
        let at = e(b.build_int_add(i, jv, "at"))?;
        let past = e(b.build_int_compare(IntPredicate::UGE, at, len, "past"))?;
        let read = rc.context.append_basic_block(f, "follow_read");
        e(b.build_conditional_branch(past, short, read))?;
        b.position_at_end(read);
        let c = rc.load_byte(b, p, at)?;
        let first = is(jv, 1)?;
        let lo = select(first, lo2, k(0x80))?;
        let hi = select(first, hi2, k(0xBF))?;
        let under = e(b.build_int_compare(IntPredicate::ULT, c, lo, "under"))?;
        let over = e(b.build_int_compare(IntPredicate::UGT, c, hi, "over"))?;
        let outside = e(b.build_or(under, over, "outside"))?;
        e(b.build_conditional_branch(outside, short, step))?;
        b.position_at_end(step);
        let next = e(b.build_int_add(jv, k(1), "next"))?;
        j.add_incoming(&[(&next, step)]);
        e(b.build_unconditional_branch(head))?;
        // The character stops after `j` bytes: they're the invalid part.
        b.position_at_end(short);
        let r = e(b.build_int_neg(jv, "invalid"))?;
        e(b.build_return(Some(&r)))?;
        b.position_at_end(whole);
        e(b.build_return(Some(&n))).map(|_| ())
      },
    )
  }

  /// Asks whether the 8 bytes from `i` at `p`, of `len`, are there and all ASCII, as nearly all
  /// text is, so that they're passed over at once: those 8, where to go on if they are, and
  /// where if not. Ends the block it's in.
  fn ascii_word(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    p: PointerValue<'ctx>,
    len: IntValue<'ctx>,
    i: IntValue<'ctx>,
  ) -> Result<(IntValue<'ctx>, BasicBlock<'ctx>, BasicBlock<'ctx>), String> {
    let i64_t = self.context.i64_type();
    let [look, ascii, one] = self.blocks(f, ["word", "ascii", "one"]);
    let left = e(b.build_int_sub(len, i, "left"))?;
    let eight = i64_t.const_int(8, false);
    let fits = e(b.build_int_compare(IntPredicate::UGE, left, eight, "fits"))?;
    e(b.build_conditional_branch(fits, look, one))?;
    b.position_at_end(look);
    let word = e(b.build_load(i64_t, self.byte_ptr(b, p, i)?, "word"))?.into_int_value();
    let load = word.as_instruction().ok_or("a load is an instruction")?;
    load.set_alignment(1).map_err(|err| err.to_string())?;
    let high_bits = i64_t.const_int(0x8080_8080_8080_8080, false);
    let high = e(b.build_and(word, high_bits, "high"))?;
    let none = e(b.build_int_compare(IntPredicate::EQ, high, i64_t.const_zero(), "none"))?;
    e(b.build_conditional_branch(none, ascii, one))?;
    Ok((word, ascii, one))
  }

  /// `ds_utf8_error_at(p, len) -> i64`: where the `len` bytes at `p` stop being UTF-8, or -1.
  fn text_error_at(&self) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, i64_t) = (self.ptr_t(), self.context.i64_type());
    self.str_fn(
      "ds_utf8_error_at",
      i64_t.into(),
      &[ptr.into(), i64_t.into()],
      |rc, b, f| {
        let p = param_ptr(f, 0);
        let len = f.get_nth_param(1).unwrap().into_int_value();
        let entry = b.get_insert_block().unwrap();
        let names = ["each", "check", "single", "wide", "step", "bad", "done"];
        let [head, check, single, wide, step, bad, done] = rc.blocks(f, names);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let i = e(b.build_phi(i64_t, "i"))?;
        i.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let iv = i.as_basic_value().into_int_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, iv, len, "more"))?;
        e(b.build_conditional_branch(more, check, done))?;
        b.position_at_end(check);
        let (_, ascii, one) = rc.ascii_word(b, f, p, len, iv)?;
        b.position_at_end(ascii);
        let past = e(b.build_int_add(iv, i64_t.const_int(8, false), "past"))?;
        i.add_incoming(&[(&past, ascii)]);
        e(b.build_unconditional_branch(head))?;
        // An ASCII character among the last few, or by one that isn't: most of what's in a short text.
        b.position_at_end(one);
        let byte = rc.load_byte(b, p, iv)?;
        let limit = i64_t.const_int(0x80, false);
        let is_ascii = e(b.build_int_compare(IntPredicate::ULT, byte, limit, "is_ascii"))?;
        e(b.build_conditional_branch(is_ascii, single, wide))?;
        b.position_at_end(single);
        let past = e(b.build_int_add(iv, i64_t.const_int(1, false), "past"))?;
        i.add_incoming(&[(&past, single)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(wide);
        let n = rc.call_int(b, rc.utf8_step()?, &[p.into(), len.into(), iv.into()])?;
        let invalid = e(b.build_int_compare(IntPredicate::SLT, n, i64_t.const_zero(), "invalid"))?;
        e(b.build_conditional_branch(invalid, bad, step))?;
        b.position_at_end(step);
        let next = e(b.build_int_add(iv, n, "next"))?;
        i.add_incoming(&[(&next, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(bad);
        e(b.build_return(Some(&iv)))?;
        b.position_at_end(done);
        e(b.build_return(Some(&i64_t.const_all_ones()))).map(|_| ())
      },
    )
  }

  /// `ds_utf8_lossy(p, len, out) -> i64`: the length of the `len` bytes at `p` as text,
  /// each invalid part becoming U+FFFD (`EF BF BD`), written to `out` unless it's null.
  fn lossy_walk(&self) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, i64_t) = (self.ptr_t(), self.context.i64_type());
    self.str_fn(
      "ds_utf8_lossy",
      i64_t.into(),
      &[ptr.into(), i64_t.into(), ptr.into()],
      |rc, b, f| {
        let p = param_ptr(f, 0);
        let len = f.get_nth_param(1).unwrap().into_int_value();
        let out = param_ptr(f, 2);
        let i8_t = rc.context.i8_type();
        let writes = e(b.build_is_not_null(out, "writes"))?;
        let entry = b.get_insert_block().unwrap();
        let [head, check, valid, copy, invalid, replace, next, done] = rc.blocks(
          f,
          [
            "each", "check", "valid", "copy", "invalid", "replace", "next", "done",
          ],
        );
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let i = e(b.build_phi(i64_t, "i"))?;
        let n = e(b.build_phi(i64_t, "n"))?;
        i.add_incoming(&[(&i64_t.const_zero(), entry)]);
        n.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let (iv, nv) = (
          i.as_basic_value().into_int_value(),
          n.as_basic_value().into_int_value(),
        );
        let more = e(b.build_int_compare(IntPredicate::ULT, iv, len, "more"))?;
        e(b.build_conditional_branch(more, check, done))?;
        b.position_at_end(check);
        let (word, ascii, one) = rc.ascii_word(b, f, p, len, iv)?;
        b.position_at_end(ascii);
        let [copy_word, past_word] = rc.blocks(f, ["copy_word", "past_word"]);
        e(b.build_conditional_branch(writes, copy_word, past_word))?;
        b.position_at_end(copy_word);
        let store = e(b.build_store(rc.byte_ptr(b, out, nv)?, word))?;
        store.set_alignment(1).map_err(|err| err.to_string())?;
        e(b.build_unconditional_branch(past_word))?;
        b.position_at_end(past_word);
        let eight = i64_t.const_int(8, false);
        let (i8, n8) = (
          e(b.build_int_add(iv, eight, "i8"))?,
          e(b.build_int_add(nv, eight, "n8"))?,
        );
        i.add_incoming(&[(&i8, past_word)]);
        n.add_incoming(&[(&n8, past_word)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(one);
        let step = rc.call_int(b, rc.utf8_step()?, &[p.into(), len.into(), iv.into()])?;
        let ok = e(b.build_int_compare(IntPredicate::SGT, step, i64_t.const_zero(), "ok"))?;
        e(b.build_conditional_branch(ok, valid, invalid))?;
        // A character: its bytes as they are.
        b.position_at_end(valid);
        e(b.build_conditional_branch(writes, copy, next))?;
        b.position_at_end(copy);
        let to = rc.byte_ptr(b, out, nv)?;
        e(b.build_memcpy(to, 1, rc.byte_ptr(b, p, iv)?, 1, step))?;
        e(b.build_unconditional_branch(next))?;
        // An invalid part: U+FFFD.
        b.position_at_end(invalid);
        e(b.build_conditional_branch(writes, replace, next))?;
        b.position_at_end(replace);
        for (k, byte) in [0xEF_u64, 0xBF, 0xBD].into_iter().enumerate() {
          let at = e(b.build_int_add(nv, i64_t.const_int(k as u64, false), "at"))?;
          e(b.build_store(rc.byte_ptr(b, out, at)?, i8_t.const_int(byte, false)))?;
        }
        e(b.build_unconditional_branch(next))?;
        b.position_at_end(next);
        // Read: `step` bytes, or the invalid part's; written: those, or U+FFFD's 3.
        let invalid_len = e(b.build_int_neg(step, "invalid_len"))?;
        let read = e(b.build_select(ok, step, invalid_len, "read"))?.into_int_value();
        let wrote =
          e(b.build_select(ok, step, i64_t.const_int(3, false), "wrote"))?.into_int_value();
        let i2 = e(b.build_int_add(iv, read, "i2"))?;
        let n2 = e(b.build_int_add(nv, wrote, "n2"))?;
        i.add_incoming(&[(&i2, next)]);
        n.add_incoming(&[(&n2, next)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(done);
        e(b.build_return(Some(&nv))).map(|_| ())
      },
    )
  }
}
