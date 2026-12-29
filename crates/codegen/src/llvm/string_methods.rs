//! Strings' built-in methods (`PRIMITIVE_METHODS` in the standard library says what each
//! is), generated into the module as private functions the first time one is used.
//!
//! A string is a pointer to UTF-8 bytes ending in NUL, after a counted block's header whose
//! length is the byte count. Positions and lengths count characters (code points): a
//! character starts at each byte that isn't a continuation byte (`10xxxxxx`). Strings the
//! methods make are new counted blocks, owned by the caller; the receiver and arguments
//! are only read.

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::builder::Builder;
use inkwell::module::Linkage;
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum};
use inkwell::values::{BasicValueEnum, FunctionValue, IntValue, PointerValue, ValueKind};
use inkwell::{AddressSpace, FloatPredicate, IntPredicate};

use super::mir::{MessagePart, SplitOp};
use super::names::{short, stable_hash};
use super::rc::Rc;
use super::runtime::ALLOC_RC;

pub(super) fn e<T>(r: Result<T, inkwell::builder::BuilderError>) -> Result<T, String> {
  r.map_err(|err| err.to_string())
}

pub(super) fn returned(
  call: inkwell::values::CallSiteValue<'_>,
) -> Result<BasicValueEnum<'_>, String> {
  match call.try_as_basic_value() {
    ValueKind::Basic(v) => Ok(v),
    _ => Err("LLVM backend: a call that should return a value didn't".to_string()),
  }
}

/// A string method, as MIR's `StrMethod` names it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum StrMethod {
  Length,
  Slice,
  IndexOf,
  Contains,
  StartsWith,
  EndsWith,
  Split,
  Chars,
  Trim,
  TrimStart,
  TrimEnd,
  Repeat,
  ToUppercase,
  ToLowercase,
  /// The string's UTF-8 bytes: the same block, as bytes are laid out as a string is.
  ToBytes,
  /// `__is_decimal()`: whether the string writes a number in decimal notation.
  IsDecimal,
  /// `__to_number()`: the number a decimal string writes (`strtod`).
  ToNumber,
  /// `split(sep, times)`: cut at most `times` times, the rest whole in the last piece (not in
  /// `ALL`: the call with two arguments is lowered to it).
  SplitTimes,
  /// `index_of(t, from)`, with the position to search from (not in `ALL`: the call with
  /// two arguments is lowered to it).
  IndexFrom,
  /// The prelude's `__fixed(x, places)`: `x` with `places` digits after the point, rounded
  /// as `printf`'s `%.*f` rounds (`places` rounded down and clamped to 0..100).
  Fixed,
  /// An array's `join(sep)`, not a string's (it's not in `ALL`): the array of strings is
  /// the first argument.
  Join,
  /// The `json` module's leaves, not methods (they're not in `ALL`): `__parse_number(s)`,
  /// the number written in `s` (`strtod`); `__code_of(s)`, the code of `s`'s first
  /// character, or -1 for `""`; `__from_code(n)`, the character with code `n`, a Unicode
  /// scalar value (the module never gives a surrogate or anything past `0x10FFFF`).
  ParseNumber,
  /// `__scaled(n, by)`: the float nearest to `n * 10^by`, or -1 where that's for `__parse_number`
  /// to say (`number.c`). `n` is an `i64`, given as the `f64` with its bits.
  Scaled,
  CodeOf,
  FromCode,
  /// The `os` module's leaves: `__env_has(name)`, whether the environment variable is set,
  /// and `__env_get(name)`, its value (`""` when it isn't). `getenv`, copied.
  EnvHas,
  EnvGet,
  /// And `__os_arg_count()`, how many arguments the program was given (its own name, the
  /// first of `argv`, isn't one), and `__os_arg(i)`, a copy of one, from 0. `main` keeps them
  /// in `ARGC` and `ARGV`.
  ArgCount,
  Arg,
  /// The `time` module's `__time_now()`: whole milliseconds since 1970 began. Here with the
  /// other leaves that need only the C library, so a program that asks the time isn't linked
  /// with `net.c`.
  Now,
  /// The `os` module's `__os_is_tty(fd)`: whether stdin, stdout or stderr is a terminal
  /// (`isatty`). Here for the same reason.
  IsTty,
  /// The `os` module's `__os_write_bytes(fd, data)`: writes bytes to stdout or stderr, from
  /// `system.c` (`ds_system_write`), giving 0, or `errno` if they couldn't all be.
  WriteBytes,
  /// The `random` module's `__random_bytes(n)`: `n` new bytes from `getentropy` (which
  /// gives at most 256 a call), or empty bytes if it fails.
  RandomBytes,
  /// The `time` module's `__time_offset(ms)`: the system's offset from UTC at that instant,
  /// in minutes, cut toward 0 (`localtime_r`'s `tm_gmtoff`, which follows `tm_isdst` in a
  /// `struct tm` on Linux and macOS alike). And `__time_monotonic()`: `CLOCK_MONOTONIC`, in
  /// milliseconds with a fraction.
  LocalOffset,
  Monotonic,
  /// The `os` module's `__os_cwd()`: the folder the program is in (`getcwd`), or `""` if it
  /// has none (it was removed). And `__os_chdir(path)`: moves it there (`chdir`), giving 0,
  /// or `errno` if it can't.
  Cwd,
  Chdir,
  /// The `json` module's `__json_quote(text)`: the text as a JSON string, in quotes, with `"`,
  /// `\` and control characters escaped as `json`'s writer escapes them.
  JsonQuote,
  /// The `os` module's `__os_info(what)`: a text about the system or the user, from `system.c`
  /// (`ds_system_info`); `__os_can_run(path)`, 1 when the program may execute `path`, a file;
  /// and `__os_pid()`, its process ID (`getpid`).
  SysInfo,
  CanRun,
  Pid,
  /// The `term` module's `__term(what)`: raw mode, putting it back, and the terminal's size,
  /// from `term.c` (`ds_term`).
  Term,
  /// And `__random_u32()`: 32 random bits as a whole number, or -1 if `getentropy` fails.
  /// From a buffer of 64 draws, filled by one `getentropy` call when it runs out, as
  /// `arc4random` does, so most draws are a load. Each thread has its own.
  RandomU32,
}

/// The functions of `system.c`, which a program that calls one is linked with.
pub(crate) const SYSTEM_FUNCTIONS: [&str; 3] =
  ["ds_system_info", "ds_system_can_run", "ds_system_write"];

/// The function of `term.c`, which a program that calls it is linked with.
pub(crate) const TERM_FUNCTION: &str = "ds_term";

/// The bytes `__fixed` writes into: the most `%.*f` writes for an `f64` with 100 places, and
/// its NUL.
const FIXED_MOST: u64 = 416;

/// The globals `main` keeps its parameters in, in a program that reads its arguments.
pub(crate) const ARGC: &str = "ds_argc";
pub(crate) const ARGV: &str = "ds_argv";

impl StrMethod {
  pub(crate) const ALL: &'static [StrMethod] = &[
    StrMethod::Length,
    StrMethod::Slice,
    StrMethod::IndexOf,
    StrMethod::Contains,
    StrMethod::StartsWith,
    StrMethod::EndsWith,
    StrMethod::Split,
    StrMethod::Chars,
    StrMethod::Trim,
    StrMethod::TrimStart,
    StrMethod::TrimEnd,
    StrMethod::Repeat,
    StrMethod::ToUppercase,
    StrMethod::ToLowercase,
    StrMethod::ToBytes,
    StrMethod::IsDecimal,
    StrMethod::ToNumber,
  ];

  pub(crate) fn name(self) -> &'static str {
    match self {
      StrMethod::Length => "length",
      StrMethod::Slice => "slice",
      StrMethod::IndexOf => "index_of",
      StrMethod::Contains => "contains",
      StrMethod::StartsWith => "starts_with",
      StrMethod::EndsWith => "ends_with",
      StrMethod::Split => "split",
      StrMethod::Chars => "chars",
      StrMethod::Trim => "trim",
      StrMethod::TrimStart => "trim_start",
      StrMethod::TrimEnd => "trim_end",
      StrMethod::IndexFrom => "index_from",
      StrMethod::SplitTimes => "split_times",
      StrMethod::Fixed => "__fixed",
      StrMethod::Repeat => "repeat",
      StrMethod::ToUppercase => "to_uppercase",
      StrMethod::ToLowercase => "to_lowercase",
      StrMethod::ToBytes => "to_bytes",
      StrMethod::IsDecimal => "__is_decimal",
      StrMethod::ToNumber => "__to_number",
      StrMethod::Join => "join",
      StrMethod::ParseNumber => "__parse_number",
      StrMethod::Scaled => "__scaled",
      StrMethod::CodeOf => "__code_of",
      StrMethod::FromCode => "__from_code",
      StrMethod::EnvHas => "__env_has",
      StrMethod::EnvGet => "__env_get",
      StrMethod::ArgCount => "__os_arg_count",
      StrMethod::Arg => "__os_arg",
      StrMethod::Now => "__time_now",
      StrMethod::IsTty => "__os_is_tty",
      StrMethod::WriteBytes => "__os_write_bytes",
      StrMethod::RandomBytes => "__random_bytes",
      StrMethod::RandomU32 => "__random_u32",
      StrMethod::LocalOffset => "__time_offset",
      StrMethod::Monotonic => "__time_monotonic",
      StrMethod::Cwd => "__os_cwd",
      StrMethod::Chdir => "__os_chdir",
      StrMethod::JsonQuote => "__json_quote",
      StrMethod::SysInfo => "__os_info",
      StrMethod::CanRun => "__os_can_run",
      StrMethod::Pid => "__os_pid",
      StrMethod::Term => "__term",
    }
  }

  pub(crate) fn from_name(name: &str) -> Option<StrMethod> {
    StrMethod::ALL.iter().copied().find(|m| m.name() == name)
  }

  /// The `json` or `os` module's leaf `name`, of those that take one argument.
  pub(crate) fn leaf(name: &str) -> Option<StrMethod> {
    [
      StrMethod::ParseNumber,
      StrMethod::CodeOf,
      StrMethod::FromCode,
      StrMethod::EnvHas,
      StrMethod::EnvGet,
      StrMethod::Arg,
      StrMethod::IsTty,
      StrMethod::RandomBytes,
      StrMethod::LocalOffset,
      StrMethod::Chdir,
      StrMethod::JsonQuote,
      StrMethod::SysInfo,
      StrMethod::CanRun,
      StrMethod::Term,
    ]
    .into_iter()
    .find(|m| m.name() == name)
  }

  /// Whether its first argument is an array of strings rather than a string (`join`).
  pub(crate) fn takes_an_array(self) -> bool {
    self == StrMethod::Join
  }

  /// Whether its first argument is a number rather than a string (`__from_code`,
  /// `__os_arg`).
  pub(crate) fn takes_a_number_first(self) -> bool {
    matches!(
      self,
      StrMethod::FromCode
        | StrMethod::Arg
        | StrMethod::IsTty
        | StrMethod::WriteBytes
        | StrMethod::RandomBytes
        | StrMethod::LocalOffset
        | StrMethod::Fixed
        | StrMethod::Scaled
        | StrMethod::SysInfo
        | StrMethod::Term
    )
  }

  /// Whether it reads the program's arguments, which `main` then has to keep.
  pub(crate) fn reads_arguments(self) -> bool {
    matches!(self, StrMethod::ArgCount | StrMethod::Arg)
  }

  /// Whether its arguments (after the string) are numbers; otherwise they're strings.
  pub(crate) fn takes_numbers(self) -> bool {
    matches!(self, StrMethod::Slice | StrMethod::Repeat)
  }

  /// Whether its argument `i` (from 1) is bytes rather than a string.
  pub(crate) fn bytes_at(self, i: usize) -> bool {
    self == StrMethod::WriteBytes && i == 1
  }

  /// Whether its argument `i` (from 1, after the string) is a number rather than a string.
  pub(crate) fn number_at(self, i: usize) -> bool {
    self.takes_numbers()
      || (matches!(self, StrMethod::IndexFrom | StrMethod::SplitTimes) && i == 2)
      || matches!(self, StrMethod::Fixed | StrMethod::Scaled)
  }
}

impl<'ctx> Rc<'_, 'ctx> {
  /// `ARGC` or `ARGV`, empty until `main` starts.
  pub(crate) fn argument_global(&self, name: &str, ty: BasicTypeEnum<'ctx>) -> PointerValue<'ctx> {
    let global = self.module.get_global(name).unwrap_or_else(|| {
      let global = self.module.add_global(ty, None, name);
      global.set_initializer(&ty.const_zero());
      global
    });
    global.as_pointer_value()
  }

  /// `ds_str_<method>(s, args...)`: numbers are doubles, results a double (`length`,
  /// `index_of`), a bool, a new string, or a new array of new strings (`split`, `chars`).
  pub(crate) fn string_method(&self, method: StrMethod) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, f64_t, bool_t) = (
      self.ptr_t(),
      self.context.f64_type(),
      self.context.bool_type(),
    );
    let array_t: BasicTypeEnum = super::array::array_type(self.context).into();
    let name = format!("ds_str_{}", method.name().trim_start_matches('_'));
    match method {
      StrMethod::Length => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let n = rc.call_int(b, rc.count()?, &[s.into(), rc.byte_len(b, s)?.into()])?;
        let r = e(b.build_signed_int_to_float(n, f64_t, "n"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::Slice => self.str_fn(
        &name,
        ptr.into(),
        &[ptr.into(), f64_t.into(), f64_t.into()],
        |rc, b, f| {
          let s = param_ptr(f, 0);
          let len = rc.byte_len(b, s)?;
          let n = rc.call_int(b, rc.count()?, &[s.into(), len.into()])?;
          let start = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(1).unwrap().into(), n.into()],
          )?;
          let end = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(2).unwrap().into(), n.into()],
          )?;
          let backwards = e(b.build_int_compare(IntPredicate::SLT, end, start, "backwards"))?;
          let end = e(b.build_select(backwards, start, end, "end"))?.into_int_value();
          let from = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), start.into()])?;
          let to = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), end.into()])?;
          let at = rc.byte_ptr(b, s, from)?;
          let bytes = e(b.build_int_sub(to, from, "bytes"))?;
          let r = rc.call_ptr(b, rc.str_from()?, &[at.into(), bytes.into()])?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::IndexOf => self.str_fn(
        &name,
        f64_t.into(),
        &[ptr.into(), ptr.into()],
        |rc, b, f| {
          let (s, t) = (param_ptr(f, 0), param_ptr(f, 1));
          let at = rc.str_find(b, s, s, t)?;
          let (found, missing) = rc.branch_on(b, f, e(b.build_is_not_null(at, "found"))?)?;
          b.position_at_end(missing);
          e(b.build_return(Some(&f64_t.const_float(-1.0))))?;
          b.position_at_end(found);
          let bytes = rc.distance(b, s, at)?;
          let n = rc.call_int(b, rc.count()?, &[s.into(), bytes.into()])?;
          let r = e(b.build_signed_int_to_float(n, f64_t, "at"))?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::IndexFrom => self.str_fn(
        &name,
        f64_t.into(),
        &[ptr.into(), ptr.into(), f64_t.into()],
        |rc, b, f| {
          let (s, t) = (param_ptr(f, 0), param_ptr(f, 1));
          let len = rc.byte_len(b, s)?;
          let n = rc.call_int(b, rc.count()?, &[s.into(), len.into()])?;
          // Searched from character `start`, `from` rounded down and clamped.
          let start = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(2).unwrap().into(), n.into()],
          )?;
          let skip = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), start.into()])?;
          let rest = rc.byte_ptr(b, s, skip)?;
          let at = rc.str_find(b, s, rest, t)?;
          let (found, missing) = rc.branch_on(b, f, e(b.build_is_not_null(at, "found"))?)?;
          b.position_at_end(missing);
          e(b.build_return(Some(&f64_t.const_float(-1.0))))?;
          b.position_at_end(found);
          let bytes = rc.distance(b, rest, at)?;
          let k = rc.call_int(b, rc.count()?, &[rest.into(), bytes.into()])?;
          let k = e(b.build_int_add(start, k, "at"))?;
          let r = e(b.build_signed_int_to_float(k, f64_t, "at"))?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::Fixed => self.str_fn(
        &name,
        ptr.into(),
        &[f64_t.into(), f64_t.into()],
        |rc, b, f| {
          let (i32_t, i64_t, i8_t) = (
            rc.context.i32_type(),
            rc.context.i64_type(),
            rc.context.i8_type(),
          );
          let x = f.get_nth_param(0).unwrap();
          // At most 309 digits before the point, 100 after it, a sign and the point.
          let size = i64_t.const_int(FIXED_MOST, false);
          let places = rc.call_int(
            b,
            rc.position()?,
            &[
              f.get_nth_param(1).unwrap().into(),
              i64_t.const_int(100, false).into(),
            ],
          )?;
          let places = e(b.build_int_truncate(places, i32_t, "places"))?;
          let buf = e(b.build_array_alloca(i8_t, size, "buf"))?;
          let snprintf = rc.libc(
            "snprintf",
            i32_t.fn_type(&[ptr.into(), i64_t.into(), ptr.into()], true),
          );
          let format = super::strings::c_string(rc.module, "ds_fixed_format", "%.*f")?;
          let n = e(b.build_call(
            snprintf,
            &[
              buf.into(),
              size.into(),
              format.as_pointer_value().into(),
              places.into(),
              x.into(),
            ],
            "n",
          ))?;
          let n = returned(n)?.into_int_value();
          let n = e(b.build_int_s_extend(n, i64_t, "n"))?;
          let r = rc.call_ptr(b, rc.str_from()?, &[buf.into(), n.into()])?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::Contains => self.str_fn(
        &name,
        bool_t.into(),
        &[ptr.into(), ptr.into()],
        |rc, b, f| {
          let at = rc.str_find(b, param_ptr(f, 0), param_ptr(f, 0), param_ptr(f, 1))?;
          let r = e(b.build_is_not_null(at, "found"))?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::StartsWith | StrMethod::EndsWith => {
        let at_end = method == StrMethod::EndsWith;
        self.str_fn(
          &name,
          bool_t.into(),
          &[ptr.into(), ptr.into()],
          move |rc, b, f| {
            let (s, t) = (param_ptr(f, 0), param_ptr(f, 1));
            let (ls, lt) = (rc.byte_len(b, s)?, rc.byte_len(b, t)?);
            let fits = e(b.build_int_compare(IntPredicate::ULE, lt, ls, "fits"))?;
            let (compare, too_long) = rc.branch_on(b, f, fits)?;
            b.position_at_end(too_long);
            e(b.build_return(Some(&bool_t.const_zero())))?;
            b.position_at_end(compare);
            let from = if at_end {
              let skip = e(b.build_int_sub(ls, lt, "skip"))?;
              rc.byte_ptr(b, s, skip)?
            } else {
              s
            };
            let diff = rc.call_int(b, rc.libc_memcmp(), &[from.into(), t.into(), lt.into()])?;
            let r =
              e(b.build_int_compare(IntPredicate::EQ, diff, diff.get_type().const_zero(), "same"))?;
            e(b.build_return(Some(&r))).map(|_| ())
          },
        )
      }
      StrMethod::Trim | StrMethod::TrimStart | StrMethod::TrimEnd => {
        // Whitespace off the front, the back, or both.
        let front = method != StrMethod::TrimEnd;
        let back = method != StrMethod::TrimStart;
        self.str_fn(&name, ptr.into(), &[ptr.into()], move |rc, b, f| {
          let s = param_ptr(f, 0);
          let len = rc.byte_len(b, s)?;
          let i64_t = rc.context.i64_type();
          let one = i64_t.const_int(1, false);
          // from the start: skip whitespace.
          let start = if front {
            let entry = b.get_insert_block().unwrap();
            let [lhead, lstep, ldone] =
              rc.blocks(f, ["trim_start", "trim_start_step", "trim_start_done"]);
            e(b.build_unconditional_branch(lhead))?;
            b.position_at_end(lhead);
            let a = e(b.build_phi(i64_t, "a"))?;
            a.add_incoming(&[(&i64_t.const_zero(), entry)]);
            let av = a.as_basic_value().into_int_value();
            let more = e(b.build_int_compare(IntPredicate::ULT, av, len, "more"))?;
            let check = rc.context.append_basic_block(f, "trim_start_check");
            e(b.build_conditional_branch(more, check, ldone))?;
            b.position_at_end(check);
            let space = rc.is_space(b, s, av)?;
            e(b.build_conditional_branch(space, lstep, ldone))?;
            b.position_at_end(lstep);
            let next = e(b.build_int_add(av, one, "next"))?;
            a.add_incoming(&[(&next, lstep)]);
            e(b.build_unconditional_branch(lhead))?;
            b.position_at_end(ldone);
            av
          } else {
            i64_t.const_zero()
          };
          // from the end: back over whitespace, not past `start`.
          let end = if back {
            let before = b.get_insert_block().unwrap();
            let [rhead, rcheck, rstep, rdone] = rc.blocks(
              f,
              [
                "trim_end",
                "trim_end_check",
                "trim_end_step",
                "trim_end_done",
              ],
            );
            e(b.build_unconditional_branch(rhead))?;
            b.position_at_end(rhead);
            let z = e(b.build_phi(i64_t, "z"))?;
            z.add_incoming(&[(&len, before)]);
            let zv = z.as_basic_value().into_int_value();
            let more = e(b.build_int_compare(IntPredicate::UGT, zv, start, "more"))?;
            e(b.build_conditional_branch(more, rcheck, rdone))?;
            b.position_at_end(rcheck);
            let last = e(b.build_int_sub(zv, one, "last"))?;
            let space = rc.is_space(b, s, last)?;
            e(b.build_conditional_branch(space, rstep, rdone))?;
            b.position_at_end(rstep);
            z.add_incoming(&[(&last, rstep)]);
            e(b.build_unconditional_branch(rhead))?;
            b.position_at_end(rdone);
            zv
          } else {
            len
          };
          let at = rc.byte_ptr(b, s, start)?;
          let bytes = e(b.build_int_sub(end, start, "bytes"))?;
          let r = rc.call_ptr(b, rc.str_from()?, &[at.into(), bytes.into()])?;
          e(b.build_return(Some(&r))).map(|_| ())
        })
      }
      // Text that's all ASCII, as most is, a byte at a time, which LLVM does many of at once.
      // Other text is measured, then written: the result's length isn't known until each
      // character's mapping is (`ß` uppercases to two).
      StrMethod::ToUppercase | StrMethod::ToLowercase => {
        let upper = method == StrMethod::ToUppercase;
        self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
          let s = param_ptr(f, 0);
          let len = rc.byte_len(b, s)?;
          let (i8_t, i64_t) = (rc.context.i8_type(), rc.context.i64_type());
          let entry = b.get_insert_block().unwrap();
          let [any, any_step, asked, ascii, other] =
            rc.blocks(f, ["any", "any_step", "asked", "ascii", "other"]);
          e(b.build_unconditional_branch(any))?;
          b.position_at_end(any);
          let at = e(b.build_phi(i64_t, "at"))?;
          let seen = e(b.build_phi(i8_t, "seen"))?;
          at.add_incoming(&[(&i64_t.const_zero(), entry)]);
          seen.add_incoming(&[(&i8_t.const_zero(), entry)]);
          let atv = at.as_basic_value().into_int_value();
          let seenv = seen.as_basic_value().into_int_value();
          let more = e(b.build_int_compare(IntPredicate::ULT, atv, len, "more"))?;
          e(b.build_conditional_branch(more, any_step, asked))?;
          b.position_at_end(any_step);
          let byte = e(b.build_load(i8_t, rc.byte_ptr(b, s, atv)?, "byte"))?.into_int_value();
          let now = e(b.build_or(seenv, byte, "now"))?;
          let next = e(b.build_int_add(atv, i64_t.const_int(1, false), "next"))?;
          at.add_incoming(&[(&next, any_step)]);
          seen.add_incoming(&[(&now, any_step)]);
          e(b.build_unconditional_branch(any))?;
          b.position_at_end(asked);
          let plain = e(b.build_int_compare(IntPredicate::SGE, seenv, i8_t.const_zero(), "plain"))?;
          e(b.build_conditional_branch(plain, ascii, other))?;

          b.position_at_end(ascii);
          let out = rc.new_string(b, len)?;
          let first = i8_t.const_int(u64::from(if upper { b'a' } else { b'A' }), false);
          rc.each_index(b, f, len, |b, i| {
            let c = e(b.build_load(i8_t, rc.byte_ptr(b, s, i)?, "c"))?.into_int_value();
            let from = e(b.build_int_sub(c, first, "from"))?;
            let changes = e(b.build_int_compare(
              IntPredicate::ULT,
              from,
              i8_t.const_int(26, false),
              "changes",
            ))?;
            // (Their codes differ in one bit.)
            let changed = e(b.build_xor(c, i8_t.const_int(32, false), "changed"))?;
            let c = e(b.build_select(changes, changed, c, "c"))?;
            e(b.build_store(rc.byte_ptr(b, out, i)?, c)).map(|_| ())
          })?;
          e(b.build_return(Some(&out)))?;

          b.position_at_end(other);
          let walk = rc.case_walk(upper)?;
          let null = rc.ptr_t().const_null();
          let n = rc.call_int(b, walk, &[s.into(), len.into(), null.into()])?;
          let out = rc.new_string(b, n)?;
          rc.call_int(b, walk, &[s.into(), len.into(), out.into()])?;
          e(b.build_return(Some(&out))).map(|_| ())
        })
      }
      StrMethod::Repeat => self.str_fn(
        &name,
        ptr.into(),
        &[ptr.into(), f64_t.into()],
        |rc, b, f| {
          let s = param_ptr(f, 0);
          let len = rc.byte_len(b, s)?;
          let i64_t = rc.context.i64_type();
          // How many: rounded down, 0 for anything not above 0 (NaN included), and capped so
          // the conversion stays defined.
          let x = f.get_nth_param(1).unwrap().into_float_value();
          let positive =
            e(b.build_float_compare(FloatPredicate::OGT, x, f64_t.const_zero(), "positive"))?;
          let capped = e(b.build_select(
            e(b.build_float_compare(
              FloatPredicate::OGT,
              x,
              f64_t.const_float(2147483648.0),
              "huge",
            ))?,
            f64_t.const_float(2147483648.0),
            x,
            "capped",
          ))?
          .into_float_value();
          let safe =
            e(b.build_select(positive, capped, f64_t.const_zero(), "safe"))?.into_float_value();
          let times = e(b.build_float_to_signed_int(safe, i64_t, "times"))?;
          let total = e(b.build_int_mul(len, times, "total"))?;
          let out = rc.new_string(b, total)?;
          rc.each_index(b, f, times, |b, i| {
            let offset = e(b.build_int_mul(i, len, "offset"))?;
            let to = rc.byte_ptr(b, out, offset)?;
            e(b.build_memcpy(to, 1, s, 1, len)).map(|_| ())
          })?;
          e(b.build_return(Some(&out))).map(|_| ())
        },
      ),
      // Shared, not copied: neither is ever changed while another holds it.
      StrMethod::ToBytes => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        e(b.build_call(rc.retain()?, &[s.into()], ""))?;
        e(b.build_return(Some(&s))).map(|_| ())
      }),
      StrMethod::Chars => self.str_fn(&name, array_t, &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let arr = rc.chars_of(b, f, s)?;
        e(b.build_return(Some(&arr))).map(|_| ())
      }),
      StrMethod::Split => self.str_fn(&name, array_t, &[ptr.into(), ptr.into()], |rc, b, f| {
        let (s, sep) = (param_ptr(f, 0), param_ptr(f, 1));
        let i64_t = rc.context.i64_type();
        let lsep = rc.byte_len(b, sep)?;
        let empty = e(b.build_int_compare(IntPredicate::EQ, lsep, i64_t.const_zero(), "empty"))?;
        let (by_char, by_sep) = rc.branch_on(b, f, empty)?;
        // `split("")`: the characters.
        b.position_at_end(by_char);
        let arr = rc.chars_of(b, f, s)?;
        e(b.build_return(Some(&arr)))?;
        b.position_at_end(by_sep);
        // First count the separators, then cut the pieces between them.
        let pieces = rc.call_int(b, rc.pieces()?, &[s.into(), sep.into()])?;
        let data = rc.new_array(b, pieces)?;
        let end = {
          let len = rc.byte_len(b, s)?;
          rc.byte_ptr(b, s, len)?
        };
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
        let at = rc.str_find(b, s, curv, sep)?;
        let found = e(b.build_is_not_null(at, "found"))?;
        e(b.build_conditional_branch(found, step, last))?;
        b.position_at_end(step);
        let bytes = rc.distance(b, curv, at)?;
        let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), bytes.into()])?;
        rc.store_string(b, data, jv, piece)?;
        let after = rc.byte_ptr(b, at, lsep)?;
        let next = e(b.build_int_add(jv, i64_t.const_int(1, false), "next"))?;
        cur.add_incoming(&[(&after, step)]);
        j.add_incoming(&[(&next, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(last);
        let bytes = rc.distance(b, curv, end)?;
        let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), bytes.into()])?;
        rc.store_string(b, data, jv, piece)?;
        let arr = rc.array_value(b, data, pieces)?;
        e(b.build_return(Some(&arr))).map(|_| ())
      }),
      StrMethod::SplitTimes => self.str_fn(
        &name,
        array_t,
        &[ptr.into(), ptr.into(), f64_t.into()],
        |rc, b, f| {
          let (s, sep) = (param_ptr(f, 0), param_ptr(f, 1));
          let i64_t = rc.context.i64_type();
          let one = i64_t.const_int(1, false);
          let len = rc.byte_len(b, s)?;
          // At most `most` pieces: `times` rounded down and clamped (there are never more cuts
          // than bytes), and one.
          let cuts = rc.call_int(
            b,
            rc.position()?,
            &[f.get_nth_param(2).unwrap().into(), len.into()],
          )?;
          let most = e(b.build_int_add(cuts, one, "most"))?;
          let lsep = rc.byte_len(b, sep)?;
          let empty = e(b.build_int_compare(IntPredicate::EQ, lsep, i64_t.const_zero(), "empty"))?;
          let (by_char, by_sep) = rc.branch_on(b, f, empty)?;
          // `split("", times)`: the first `times` characters, then the rest.
          b.position_at_end(by_char);
          let n = rc.call_int(b, rc.count()?, &[s.into(), len.into()])?;
          let few = e(b.build_int_compare(IntPredicate::ULE, n, most, "few"))?;
          let (all_chars, cut_chars) = rc.branch_on(b, f, few)?;
          b.position_at_end(all_chars);
          let arr = rc.chars_of(b, f, s)?;
          e(b.build_return(Some(&arr)))?;
          b.position_at_end(cut_chars);
          let data = rc.new_array(b, most)?;
          let entry = b.get_insert_block().unwrap();
          let [head, step, last] = rc.blocks(f, ["char", "char_step", "char_rest"]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(head);
          let j = e(b.build_phi(i64_t, "j"))?;
          j.add_incoming(&[(&i64_t.const_zero(), entry)]);
          let jv = j.as_basic_value().into_int_value();
          let more = e(b.build_int_compare(IntPredicate::ULT, jv, cuts, "more"))?;
          e(b.build_conditional_branch(more, step, last))?;
          b.position_at_end(step);
          let next = e(b.build_int_add(jv, one, "next"))?;
          let from = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), jv.into()])?;
          let to = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), next.into()])?;
          let bytes = e(b.build_int_sub(to, from, "bytes"))?;
          let piece = rc.call_ptr(
            b,
            rc.str_from()?,
            &[rc.byte_ptr(b, s, from)?.into(), bytes.into()],
          )?;
          rc.store_string(b, data, jv, piece)?;
          j.add_incoming(&[(&next, step)]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(last);
          let from = rc.call_int(b, rc.offset()?, &[s.into(), len.into(), cuts.into()])?;
          let bytes = e(b.build_int_sub(len, from, "bytes"))?;
          let piece = rc.call_ptr(
            b,
            rc.str_from()?,
            &[rc.byte_ptr(b, s, from)?.into(), bytes.into()],
          )?;
          rc.store_string(b, data, cuts, piece)?;
          let arr = rc.array_value(b, data, most)?;
          e(b.build_return(Some(&arr)))?;
          b.position_at_end(by_sep);
          // First count the pieces, up to `most`, then cut all but the last at a separator.
          let pieces = {
            let entry = b.get_insert_block().unwrap();
            let [head, check, step, done] =
              rc.blocks(f, ["count", "count_check", "count_step", "count_done"]);
            e(b.build_unconditional_branch(head))?;
            b.position_at_end(head);
            let cur = e(b.build_phi(rc.ptr_t(), "cur"))?;
            let n = e(b.build_phi(i64_t, "n"))?;
            cur.add_incoming(&[(&s, entry)]);
            n.add_incoming(&[(&one, entry)]);
            let nv = n.as_basic_value().into_int_value();
            let under = e(b.build_int_compare(IntPredicate::ULT, nv, most, "under"))?;
            e(b.build_conditional_branch(under, check, done))?;
            b.position_at_end(check);
            let at = rc.str_find(b, s, cur.as_basic_value().into_pointer_value(), sep)?;
            let found = e(b.build_is_not_null(at, "found"))?;
            e(b.build_conditional_branch(found, step, done))?;
            b.position_at_end(step);
            let after = rc.byte_ptr(b, at, lsep)?;
            let more = e(b.build_int_add(nv, one, "more"))?;
            cur.add_incoming(&[(&after, step)]);
            n.add_incoming(&[(&more, step)]);
            e(b.build_unconditional_branch(head))?;
            b.position_at_end(done);
            nv
          };
          let data = rc.new_array(b, pieces)?;
          let end = rc.byte_ptr(b, s, len)?;
          let cut = e(b.build_int_sub(pieces, one, "cut"))?;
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
          // Each of the first `pieces - 1` ends at a separator, which the count found.
          let more = e(b.build_int_compare(IntPredicate::ULT, jv, cut, "more"))?;
          e(b.build_conditional_branch(more, step, last))?;
          b.position_at_end(step);
          let at = rc.str_find(b, s, curv, sep)?;
          let bytes = rc.distance(b, curv, at)?;
          let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), bytes.into()])?;
          rc.store_string(b, data, jv, piece)?;
          let after = rc.byte_ptr(b, at, lsep)?;
          let next = e(b.build_int_add(jv, one, "next"))?;
          cur.add_incoming(&[(&after, step)]);
          j.add_incoming(&[(&next, step)]);
          e(b.build_unconditional_branch(head))?;
          b.position_at_end(last);
          let bytes = rc.distance(b, curv, end)?;
          let piece = rc.call_ptr(b, rc.str_from()?, &[curv.into(), bytes.into()])?;
          rc.store_string(b, data, jv, piece)?;
          let arr = rc.array_value(b, data, pieces)?;
          e(b.build_return(Some(&arr))).map(|_| ())
        },
      ),
      StrMethod::ParseNumber | StrMethod::ToNumber => {
        self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
          let strtod = rc.libc("strtod", f64_t.fn_type(&[ptr.into(), ptr.into()], false));
          let site = e(b.build_call(
            strtod,
            &[param_ptr(f, 0).into(), ptr.const_null().into()],
            "n",
          ))?;
          let n = returned(site)?;
          e(b.build_return(Some(&n))).map(|_| ())
        })
      }
      StrMethod::Scaled => self.str_fn(
        &name,
        f64_t.into(),
        &[f64_t.into(), f64_t.into()],
        |rc, b, f| {
          let (i64_t, i32_t) = (rc.context.i64_type(), rc.context.i32_type());
          let n = e(b.build_bit_cast(f.get_nth_param(0).unwrap(), i64_t, "n"))?;
          let by = f.get_nth_param(1).unwrap().into_float_value();
          let by = e(b.build_float_to_signed_int(by, i32_t, "by"))?;
          let scaled = rc.libc(
            crate::stdlib::NUMBER_SCALED,
            f64_t.fn_type(&[i64_t.into(), i32_t.into()], false),
          );
          let x = returned(e(b.build_call(scaled, &[n.into(), by.into()], "x"))?)?;
          e(b.build_return(Some(&x))).map(|_| ())
        },
      ),
      // Whether `strtod` reads the whole string, and the string is decimal: it starts with
      // a digit or `.`, after a sign or none (not spaces, `inf` or `nan`), and has no `x`
      // (not hexadecimal). The rest of decimal's grammar is `strtod`'s own.
      StrMethod::IsDecimal => self.str_fn(&name, bool_t.into(), &[ptr.into()], |rc, b, f| {
        let (i64_t, i8_t) = (rc.context.i64_type(), rc.context.i8_type());
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        let byte = |k: u64| -> Result<IntValue<'ctx>, String> {
          let k = i64_t.const_int(k, false);
          let short = e(b.build_int_compare(IntPredicate::ULT, len, k, "short"))?;
          let at = e(b.build_select(short, len, k, "at"))?.into_int_value();
          let p = rc.byte_ptr(b, s, at)?;
          e(b.build_load(i8_t, p, "byte")).map(|v| v.into_int_value())
        };
        let (c0, c1) = (byte(0)?, byte(1)?);
        let is = |c: IntValue<'ctx>, v: u8| {
          e(b.build_int_compare(IntPredicate::EQ, c, i8_t.const_int(v as u64, false), "is"))
        };
        let starts_number = |c: IntValue<'ctx>| -> Result<IntValue<'ctx>, String> {
          let from0 = e(b.build_int_compare(
            IntPredicate::UGE,
            c,
            i8_t.const_int(b'0' as u64, false),
            "from0",
          ))?;
          let to9 = e(b.build_int_compare(
            IntPredicate::ULE,
            c,
            i8_t.const_int(b'9' as u64, false),
            "to9",
          ))?;
          let digit = e(b.build_and(from0, to9, "digit"))?;
          e(b.build_or(digit, is(c, b'.')?, "starts"))
        };
        let signed = e(b.build_or(is(c0, b'+')?, is(c0, b'-')?, "signed"))?;
        let after_sign = e(b.build_and(signed, starts_number(c1)?, "after_sign"))?;
        let start_ok = e(b.build_or(starts_number(c0)?, after_sign, "start_ok"))?;
        let strpbrk = rc.libc("strpbrk", ptr.fn_type(&[ptr.into(), ptr.into()], false));
        let xs = crate::llvm::strings::c_string(self.module, "hex_marks", "xX")?.as_pointer_value();
        let hex = returned(e(b.build_call(strpbrk, &[s.into(), xs.into()], "hex"))?)?;
        let not_hex = e(b.build_is_null(hex.into_pointer_value(), "not_hex"))?;
        let strtod = rc.libc("strtod", f64_t.fn_type(&[ptr.into(), ptr.into()], false));
        let end_slot = e(b.build_alloca(ptr, "end_slot"))?;
        e(b.build_call(strtod, &[s.into(), end_slot.into()], "n"))?;
        let end = e(b.build_load(ptr, end_slot, "end"))?.into_pointer_value();
        let whole = rc.byte_ptr(b, s, len)?;
        let read_all = e(b.build_int_compare(
          IntPredicate::EQ,
          e(b.build_ptr_to_int(end, i64_t, "end"))?,
          e(b.build_ptr_to_int(whole, i64_t, "whole"))?,
          "read_all",
        ))?;
        let ok = e(b.build_and(start_ok, not_hex, "ok"))?;
        let ok = e(b.build_and(ok, read_all, "ok"))?;
        e(b.build_return(Some(&ok))).map(|_| ())
      }),
      // Measured, then written: each element, and the separator after all but the last.
      StrMethod::Join => self.str_fn(
        &name,
        ptr.into(),
        &[array_t.into(), ptr.into()],
        |rc, b, f| {
          let i64_t = rc.context.i64_type();
          let arr = f.get_nth_param(0).unwrap().into_struct_value();
          let sep = param_ptr(f, 1);
          let (data, n) = super::array::array_parts(b, arr)?;
          let lsep = rc.byte_len(b, sep)?;
          let one = i64_t.const_int(1, false);
          let element =
            |b: &Builder<'ctx>, i: IntValue<'ctx>| -> Result<PointerValue<'ctx>, String> {
              let slot = unsafe { e(b.build_gep(rc.ptr_t(), data, &[i], "slot"))? };
              e(b.build_load(rc.ptr_t(), slot, "piece")).map(|v| v.into_pointer_value())
            };
          // The separator's bytes after element `i`: none after the last.
          let gap = |b: &Builder<'ctx>, i: IntValue<'ctx>| -> Result<IntValue<'ctx>, String> {
            let next = e(b.build_int_add(i, one, "next"))?;
            let last = e(b.build_int_compare(IntPredicate::EQ, next, n, "last"))?;
            e(b.build_select(last, i64_t.const_zero(), lsep, "gap")).map(|v| v.into_int_value())
          };
          let total = e(b.build_alloca(i64_t, "total"))?;
          e(b.build_store(total, i64_t.const_zero()))?;
          rc.each_index(b, f, n, |b, i| {
            let piece = element(b, i)?;
            let t = e(b.build_load(i64_t, total, "t"))?.into_int_value();
            let t = e(b.build_int_add(t, rc.byte_len(b, piece)?, "t"))?;
            let t = e(b.build_int_add(t, gap(b, i)?, "t"))?;
            e(b.build_store(total, t)).map(|_| ())
          })?;
          let size = e(b.build_load(i64_t, total, "size"))?.into_int_value();
          let out = rc.new_string(b, size)?;
          e(b.build_store(total, i64_t.const_zero()))?;
          rc.each_index(b, f, n, |b, i| {
            let piece = element(b, i)?;
            let len = rc.byte_len(b, piece)?;
            let at = e(b.build_load(i64_t, total, "at"))?.into_int_value();
            e(b.build_memcpy(rc.byte_ptr(b, out, at)?, 1, piece, 1, len))?;
            let at = e(b.build_int_add(at, len, "at"))?;
            let g = gap(b, i)?;
            e(b.build_memcpy(rc.byte_ptr(b, out, at)?, 1, sep, 1, g))?;
            let at = e(b.build_int_add(at, g, "at"))?;
            e(b.build_store(total, at)).map(|_| ())
          })?;
          e(b.build_return(Some(&out))).map(|_| ())
        },
      ),
      StrMethod::EnvHas => self.str_fn(&name, bool_t.into(), &[ptr.into()], |rc, b, f| {
        let getenv = rc.libc("getenv", ptr.fn_type(&[ptr.into()], false));
        let v = returned(e(b.build_call(getenv, &[param_ptr(f, 0).into()], "v"))?)?;
        let set = e(b.build_is_not_null(v.into_pointer_value(), "set"))?;
        e(b.build_return(Some(&set))).map(|_| ())
      }),
      // A copy, owned by the caller: the environment's own may change.
      StrMethod::EnvGet => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let i64_t = rc.context.i64_type();
        let getenv = rc.libc("getenv", ptr.fn_type(&[ptr.into()], false));
        let v =
          returned(e(b.build_call(getenv, &[param_ptr(f, 0).into()], "v"))?)?.into_pointer_value();
        let (found, missing) = rc.branch_on(b, f, e(b.build_is_not_null(v, "set"))?)?;
        b.position_at_end(missing);
        let empty = rc.new_string(b, i64_t.const_zero())?;
        e(b.build_return(Some(&empty)))?;
        b.position_at_end(found);
        let strlen = rc.libc("strlen", i64_t.fn_type(&[ptr.into()], false));
        let len = returned(e(b.build_call(strlen, &[v.into()], "len"))?)?.into_int_value();
        let r = rc.call_ptr(b, rc.str_from()?, &[v.into(), len.into()])?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::ArgCount => self.str_fn(&name, f64_t.into(), &[], |rc, b, _| {
        let i32_t = rc.context.i32_type();
        let argc = rc.argument_global(ARGC, i32_t.into());
        let n = e(b.build_load(i32_t, argc, "argc"))?.into_int_value();
        let n = e(b.build_int_sub(n, i32_t.const_int(1, false), "n"))?;
        // A program can be started without even its name.
        let none = e(b.build_int_compare(IntPredicate::SLT, n, i32_t.const_zero(), "none"))?;
        let n = e(b.build_select(none, i32_t.const_zero(), n, "n"))?.into_int_value();
        let n = e(b.build_signed_int_to_float(n, f64_t, "count"))?;
        e(b.build_return(Some(&n))).map(|_| ())
      }),
      // `clock_gettime(CLOCK_REALTIME)`: that clock is 0, and a `timespec` two 64-bit
      // numbers, on every system this builds for.
      StrMethod::Now => self.str_fn(&name, f64_t.into(), &[], |rc, b, _| {
        let (i32_t, i64_t) = (rc.context.i32_type(), rc.context.i64_type());
        let spec_t = rc.context.struct_type(&[i64_t.into(), i64_t.into()], false);
        let spec = e(b.build_alloca(spec_t, "spec"))?;
        e(b.build_store(spec, spec_t.const_zero()))?;
        let gettime = rc.libc(
          "clock_gettime",
          i32_t.fn_type(&[i32_t.into(), ptr.into()], false),
        );
        e(b.build_call(gettime, &[i32_t.const_zero().into(), spec.into()], ""))?;
        let read = e(b.build_load(spec_t, spec, "time"))?.into_struct_value();
        let seconds = e(b.build_extract_value(read, 0, "seconds"))?.into_int_value();
        let nanos = e(b.build_extract_value(read, 1, "nanos"))?.into_int_value();
        let whole = e(b.build_int_mul(seconds, i64_t.const_int(1000, false), "whole"))?;
        let part = e(b.build_int_unsigned_div(nanos, i64_t.const_int(1_000_000, false), "part"))?;
        let ms = e(b.build_int_add(whole, part, "ms"))?;
        let ms = e(b.build_signed_int_to_float(ms, f64_t, "now"))?;
        e(b.build_return(Some(&ms))).map(|_| ())
      }),
      StrMethod::WriteBytes => self.str_fn(
        &name,
        f64_t.into(),
        &[f64_t.into(), ptr.into()],
        |rc, b, f| {
          let write = rc.libc(
            SYSTEM_FUNCTIONS[2],
            f64_t.fn_type(&[f64_t.into(), ptr.into()], false),
          );
          let fd = f.get_nth_param(0).unwrap();
          let r = returned(e(b.build_call(
            write,
            &[fd.into(), param_ptr(f, 1).into()],
            "r",
          ))?)?;
          e(b.build_return(Some(&r))).map(|_| ())
        },
      ),
      StrMethod::IsTty => self.str_fn(&name, bool_t.into(), &[f64_t.into()], |rc, b, f| {
        let i32_t = rc.context.i32_type();
        let isatty = rc.libc("isatty", i32_t.fn_type(&[i32_t.into()], false));
        let fd = f.get_nth_param(0).unwrap().into_float_value();
        let fd = e(b.build_float_to_signed_int(fd, i32_t, "fd"))?;
        let r = returned(e(b.build_call(isatty, &[fd.into()], "r"))?)?;
        let tty = e(b.build_int_compare(
          IntPredicate::NE,
          r.into_int_value(),
          i32_t.const_zero(),
          "tty",
        ))?;
        e(b.build_return(Some(&tty))).map(|_| ())
      }),
      StrMethod::RandomBytes => self.str_fn(&name, ptr.into(), &[f64_t.into()], |rc, b, f| {
        let (i32_t, i64_t) = (rc.context.i32_type(), rc.context.i64_type());
        let n = f.get_nth_param(0).expect("count").into_float_value();
        let n = e(b.build_float_to_signed_int(n, i64_t, "n"))?;
        let out = rc.new_string(b, n)?;
        let getentropy = rc.libc(
          "getentropy",
          i32_t.fn_type(&[ptr.into(), i64_t.into()], false),
        );
        let entry = b.get_insert_block().unwrap();
        let [head, step, next, failed, done] = rc.blocks(
          f,
          ["fill", "fill_step", "fill_next", "fill_failed", "fill_done"],
        );
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let at = e(b.build_phi(i64_t, "at"))?;
        at.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let atv = at.as_basic_value().into_int_value();
        let more = e(b.build_int_compare(IntPredicate::ULT, atv, n, "more"))?;
        e(b.build_conditional_branch(more, step, done))?;
        b.position_at_end(step);
        let left = e(b.build_int_sub(n, atv, "left"))?;
        let most = i64_t.const_int(256, false);
        let big = e(b.build_int_compare(IntPredicate::UGT, left, most, "big"))?;
        let size = e(b.build_select(big, most, left, "size"))?.into_int_value();
        let to = rc.byte_ptr(b, out, atv)?;
        let r = rc.call_int(b, getentropy, &[to.into(), size.into()])?;
        let ok = e(b.build_int_compare(IntPredicate::EQ, r, i32_t.const_zero(), "ok"))?;
        e(b.build_conditional_branch(ok, next, failed))?;
        b.position_at_end(next);
        let after = e(b.build_int_add(atv, size, "after"))?;
        at.add_incoming(&[(&after, next)]);
        e(b.build_unconditional_branch(head))?;
        // Empty bytes, in the same block: its length 0, and the NUL after none.
        b.position_at_end(failed);
        e(b.build_store(rc.header_ptr(b, out, 1)?, i64_t.const_zero()))?;
        e(b.build_store(out, rc.context.i8_type().const_zero()))?;
        e(b.build_return(Some(&out)))?;
        b.position_at_end(done);
        e(b.build_return(Some(&out))).map(|_| ())
      }),
      StrMethod::LocalOffset => self.str_fn(&name, f64_t.into(), &[f64_t.into()], |rc, b, f| {
        let (i64_t, i8_t) = (rc.context.i64_type(), rc.context.i8_type());
        let ms = f.get_nth_param(0).expect("ms").into_float_value();
        // Seconds, rounded down: `floor` is an intrinsic.
        let floor = inkwell::intrinsics::Intrinsic::find("llvm.floor")
          .and_then(|i| i.get_declaration(rc.module, &[f64_t.into()]))
          .ok_or("LLVM backend: no llvm.floor")?;
        let s = e(b.build_float_div(ms, f64_t.const_float(1000.0), "s"))?;
        let s = returned(e(b.build_call(floor, &[s.into()], "floor"))?)?.into_float_value();
        let secs = e(b.build_float_to_signed_int(s, i64_t, "secs"))?;
        let t = e(b.build_alloca(i64_t, "t"))?;
        e(b.build_store(t, secs))?;
        // A `struct tm`: nine ints, then `tm_gmtoff` (a long) at 40, then `tm_zone`.
        let tm_t = i8_t.array_type(64);
        let tm = e(b.build_alloca(tm_t, "tm"))?;
        e(b.build_store(tm, tm_t.const_zero()))?;
        let localtime = rc.libc("localtime_r", ptr.fn_type(&[ptr.into(), ptr.into()], false));
        e(b.build_call(localtime, &[t.into(), tm.into()], ""))?;
        let at = unsafe { e(b.build_gep(i8_t, tm, &[i64_t.const_int(40, false)], "gmtoff"))? };
        let off = e(b.build_load(i64_t, at, "off"))?.into_int_value();
        let minutes = e(b.build_int_signed_div(off, i64_t.const_int(60, false), "minutes"))?;
        let minutes = e(b.build_signed_int_to_float(minutes, f64_t, "offset"))?;
        e(b.build_return(Some(&minutes))).map(|_| ())
      }),
      // `getcwd(NULL, 0)` allocates what it needs, on Linux and macOS alike: copied, then freed.
      StrMethod::SysInfo => self.str_fn(&name, ptr.into(), &[f64_t.into()], |rc, b, f| {
        let i64_t = rc.context.i64_type();
        let info = rc.libc(SYSTEM_FUNCTIONS[0], ptr.fn_type(&[f64_t.into()], false));
        let what = f.get_nth_param(0).unwrap();
        let v = returned(e(b.build_call(info, &[what.into()], "v"))?)?.into_pointer_value();
        let strlen = rc.libc("strlen", i64_t.fn_type(&[ptr.into()], false));
        let len = returned(e(b.build_call(strlen, &[v.into()], "len"))?)?.into_int_value();
        let r = rc.call_ptr(b, rc.str_from()?, &[v.into(), len.into()])?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::CanRun => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let can = rc.libc(SYSTEM_FUNCTIONS[1], f64_t.fn_type(&[ptr.into()], false));
        let r = returned(e(b.build_call(can, &[param_ptr(f, 0).into()], "r"))?)?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::Term => self.str_fn(&name, f64_t.into(), &[f64_t.into()], |rc, b, f| {
        let term = rc.libc(TERM_FUNCTION, f64_t.fn_type(&[f64_t.into()], false));
        let what = f.get_nth_param(0).unwrap();
        let r = returned(e(b.build_call(term, &[what.into()], "r"))?)?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::Pid => self.str_fn(&name, f64_t.into(), &[], |rc, b, _| {
        let i32_t = rc.context.i32_type();
        let getpid = rc.libc("getpid", i32_t.fn_type(&[], false));
        let pid = returned(e(b.build_call(getpid, &[], "pid"))?)?.into_int_value();
        let r = e(b.build_signed_int_to_float(pid, f64_t, "pid"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::Cwd => self.str_fn(&name, ptr.into(), &[], |rc, b, f| {
        let i64_t = rc.context.i64_type();
        let getcwd = rc.libc("getcwd", ptr.fn_type(&[ptr.into(), i64_t.into()], false));
        let null = ptr.const_null();
        let v = returned(e(b.build_call(
          getcwd,
          &[null.into(), i64_t.const_zero().into()],
          "v",
        ))?)?
        .into_pointer_value();
        let (found, missing) = rc.branch_on(b, f, e(b.build_is_not_null(v, "found"))?)?;
        b.position_at_end(missing);
        let empty = rc.new_string(b, i64_t.const_zero())?;
        e(b.build_return(Some(&empty)))?;
        b.position_at_end(found);
        let strlen = rc.libc("strlen", i64_t.fn_type(&[ptr.into()], false));
        let len = returned(e(b.build_call(strlen, &[v.into()], "len"))?)?.into_int_value();
        let r = rc.call_ptr(b, rc.str_from()?, &[v.into(), len.into()])?;
        let free = rc.libc("free", rc.context.void_type().fn_type(&[ptr.into()], false));
        e(b.build_call(free, &[v.into()], ""))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      // Measured, then written, a byte at a time from a table of what each byte becomes: UTF-8
      // past ASCII is kept as it is.
      StrMethod::JsonQuote => self.str_fn(&name, ptr.into(), &[ptr.into()], |rc, b, f| {
        let s = param_ptr(f, 0);
        let (i64_t, i8_t) = (rc.context.i64_type(), rc.context.i8_type());
        let (lens, slots) = rc.json_escapes();
        let total = e(b.build_alloca(i64_t, "total"))?;
        let o = e(b.build_alloca(i64_t, "o"))?;
        let len = rc.byte_len(b, s)?;
        e(b.build_store(total, i64_t.const_int(2, false)))?;
        let width = |b: &Builder<'ctx>,
                     i: IntValue<'ctx>|
         -> Result<(IntValue<'ctx>, IntValue<'ctx>), String> {
          let c = e(b.build_load(i8_t, rc.byte_ptr(b, s, i)?, "c"))?.into_int_value();
          let c = e(b.build_int_z_extend(c, i64_t, "c"))?;
          let at = rc.byte_ptr(b, lens, c)?;
          let w = e(b.build_load(i8_t, at, "w"))?.into_int_value();
          Ok((c, e(b.build_int_z_extend(w, i64_t, "w"))?))
        };
        rc.each_index(b, f, len, |b, i| {
          let (_, w) = width(b, i)?;
          let t = e(b.build_load(i64_t, total, "t"))?.into_int_value();
          e(b.build_store(total, e(b.build_int_add(t, w, "t"))?)).map(|_| ())
        })?;
        let n = e(b.build_load(i64_t, total, "n"))?.into_int_value();
        let out = rc.new_string(b, n)?;
        let quote = i8_t.const_int(b'"' as u64, false);
        e(b.build_store(out, quote))?;
        e(b.build_store(o, i64_t.const_int(1, false)))?;
        rc.each_index(b, f, len, |b, i| {
          let (c, w) = width(b, i)?;
          let slot = e(b.build_int_mul(c, i64_t.const_int(8, false), "slot"))?;
          let from = rc.byte_ptr(b, slots, slot)?;
          let at = e(b.build_load(i64_t, o, "at"))?.into_int_value();
          let to = rc.byte_ptr(b, out, at)?;
          e(b.build_memcpy(to, 1, from, 1, w))?;
          e(b.build_store(o, e(b.build_int_add(at, w, "at"))?)).map(|_| ())
        })?;
        let last = e(b.build_int_sub(n, i64_t.const_int(1, false), "last"))?;
        e(b.build_store(rc.byte_ptr(b, out, last)?, quote))?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
      // `errno` is a function's result on each system: `__error()` on macOS,
      // `__errno_location()` on Linux.
      StrMethod::Chdir => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let i32_t = rc.context.i32_type();
        let chdir = rc.libc("chdir", i32_t.fn_type(&[ptr.into()], false));
        let r = rc.call_int(b, chdir, &[param_ptr(f, 0).into()])?;
        let (ok, failed) = rc.branch_on(
          b,
          f,
          e(b.build_int_compare(IntPredicate::EQ, r, i32_t.const_zero(), "ok"))?,
        )?;
        b.position_at_end(ok);
        e(b.build_return(Some(&f64_t.const_zero())))?;
        b.position_at_end(failed);
        let errno_at = if cfg!(target_os = "macos") {
          "__error"
        } else {
          "__errno_location"
        };
        let at = rc.libc(errno_at, ptr.fn_type(&[], false));
        let at = returned(e(b.build_call(at, &[], "at"))?)?.into_pointer_value();
        let code = e(b.build_load(i32_t, at, "errno"))?.into_int_value();
        let code = e(b.build_signed_int_to_float(code, f64_t, "code"))?;
        e(b.build_return(Some(&code))).map(|_| ())
      }),
      // `CLOCK_MONOTONIC` is 1 on Linux and 6 on macOS; the backend builds for this machine.
      StrMethod::Monotonic => self.str_fn(&name, f64_t.into(), &[], |rc, b, _| {
        let (i32_t, i64_t) = (rc.context.i32_type(), rc.context.i64_type());
        let spec_t = rc.context.struct_type(&[i64_t.into(), i64_t.into()], false);
        let spec = e(b.build_alloca(spec_t, "spec"))?;
        e(b.build_store(spec, spec_t.const_zero()))?;
        let gettime = rc.libc(
          "clock_gettime",
          i32_t.fn_type(&[i32_t.into(), ptr.into()], false),
        );
        let clock = if cfg!(target_os = "macos") { 6 } else { 1 };
        e(b.build_call(
          gettime,
          &[i32_t.const_int(clock, false).into(), spec.into()],
          "",
        ))?;
        let read = e(b.build_load(spec_t, spec, "time"))?.into_struct_value();
        let seconds = e(b.build_extract_value(read, 0, "seconds"))?.into_int_value();
        let nanos = e(b.build_extract_value(read, 1, "nanos"))?.into_int_value();
        let seconds = e(b.build_signed_int_to_float(seconds, f64_t, "s"))?;
        let nanos = e(b.build_signed_int_to_float(nanos, f64_t, "ns"))?;
        let whole = e(b.build_float_mul(seconds, f64_t.const_float(1000.0), "whole"))?;
        let part = e(b.build_float_div(nanos, f64_t.const_float(1_000_000.0), "part"))?;
        let ms = e(b.build_float_add(whole, part, "ms"))?;
        e(b.build_return(Some(&ms))).map(|_| ())
      }),
      StrMethod::RandomU32 => self.str_fn(&name, f64_t.into(), &[], |rc, b, f| {
        let (i32_t, i64_t) = (rc.context.i32_type(), rc.context.i64_type());
        let pool_t = i32_t.array_type(64);
        let global = |name: &str, ty: BasicTypeEnum<'ctx>, init: BasicValueEnum<'ctx>| {
          // Each thread's own (the `thread` module's draw too): this function never waits,
          // so it never holds one thread's address past a wait.
          let g = rc.module.get_global(name).unwrap_or_else(|| {
            let g = rc.module.add_global(ty, None, name);
            g.set_linkage(Linkage::Private);
            g.set_initializer(&init);
            g.set_thread_local_mode(Some(inkwell::ThreadLocalMode::LocalExecTLSModel));
            g
          });
          g.as_pointer_value()
        };
        let pool = global("ds_random_pool", pool_t.into(), pool_t.const_zero().into());
        // The next draw's index: 64 when the pool is used up (and at first).
        let next = global(
          "ds_random_next",
          i64_t.into(),
          i64_t.const_int(64, false).into(),
        );
        let getentropy = rc.libc(
          "getentropy",
          i32_t.fn_type(&[ptr.into(), i64_t.into()], false),
        );
        let at = e(b.build_load(i64_t, next, "at"))?.into_int_value();
        let empty =
          e(b.build_int_compare(IntPredicate::UGE, at, i64_t.const_int(64, false), "empty"))?;
        let [fill, failed, draw] = rc.blocks(f, ["refill", "refill_failed", "draw"]);
        let start = b.get_insert_block().unwrap();
        e(b.build_conditional_branch(empty, fill, draw))?;
        b.position_at_end(fill);
        let r = rc.call_int(
          b,
          getentropy,
          &[pool.into(), i64_t.const_int(256, false).into()],
        )?;
        let ok = e(b.build_int_compare(IntPredicate::EQ, r, i32_t.const_zero(), "ok"))?;
        e(b.build_conditional_branch(ok, draw, failed))?;
        b.position_at_end(failed);
        e(b.build_return(Some(&f64_t.const_float(-1.0))))?;
        b.position_at_end(draw);
        let i = e(b.build_phi(i64_t, "i"))?;
        i.add_incoming(&[(&at, start), (&i64_t.const_zero(), fill)]);
        let i = i.as_basic_value().into_int_value();
        let slot = unsafe { e(b.build_gep(i32_t, pool, &[i], "slot"))? };
        let v = e(b.build_load(i32_t, slot, "v"))?.into_int_value();
        let after = e(b.build_int_add(i, i64_t.const_int(1, false), "after"))?;
        e(b.build_store(next, after))?;
        let v = e(b.build_unsigned_int_to_float(v, f64_t, "u32"))?;
        e(b.build_return(Some(&v))).map(|_| ())
      }),
      StrMethod::Arg => self.str_fn(&name, ptr.into(), &[f64_t.into()], |rc, b, f| {
        let i64_t = rc.context.i64_type();
        let i = f.get_nth_param(0).expect("index").into_float_value();
        let i = e(b.build_float_to_signed_int(i, i64_t, "i"))?;
        let at = e(b.build_int_add(i, i64_t.const_int(1, false), "at"))?;
        let argv = rc.argument_global(ARGV, ptr.into());
        let argv = e(b.build_load(ptr, argv, "argv"))?.into_pointer_value();
        let slot = unsafe { e(b.build_gep(ptr, argv, &[at], "slot"))? };
        let arg = e(b.build_load(ptr, slot, "arg"))?.into_pointer_value();
        let strlen = rc.libc("strlen", i64_t.fn_type(&[ptr.into()], false));
        let len = returned(e(b.build_call(strlen, &[arg.into()], "len"))?)?.into_int_value();
        let r = rc.call_ptr(b, rc.str_from()?, &[arg.into(), len.into()])?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::CodeOf => self.str_fn(&name, f64_t.into(), &[ptr.into()], |rc, b, f| {
        let (i64_t, i8_t) = (rc.context.i64_type(), rc.context.i8_type());
        let s = param_ptr(f, 0);
        let len = rc.byte_len(b, s)?;
        // Byte `k`, or the NUL after the bytes when the string is shorter: never past it.
        let byte = |k: u64| -> Result<IntValue<'ctx>, String> {
          let k = i64_t.const_int(k, false);
          let short = e(b.build_int_compare(IntPredicate::ULT, len, k, "short"))?;
          let at = e(b.build_select(short, len, k, "at"))?.into_int_value();
          let p = rc.byte_ptr(b, s, at)?;
          let v = e(b.build_load(i8_t, p, "byte"))?.into_int_value();
          e(b.build_int_z_extend(v, i64_t, "byte"))
        };
        let (b0, b1, b2, b3) = (byte(0)?, byte(1)?, byte(2)?, byte(3)?);
        let c = |v: u64| i64_t.const_int(v, false);
        let low6 = |v: IntValue<'ctx>, shift: u64| -> Result<IntValue<'ctx>, String> {
          let m = e(b.build_and(v, c(0x3F), "low"))?;
          e(b.build_left_shift(m, c(shift), "shifted"))
        };
        let or = |x: IntValue<'ctx>, y: IntValue<'ctx>| e(b.build_or(x, y, "or"));
        let lead = |mask: u64, shift: u64| -> Result<IntValue<'ctx>, String> {
          let m = e(b.build_and(b0, c(mask), "lead"))?;
          e(b.build_left_shift(m, c(shift), "lead"))
        };
        let two = or(lead(0x1F, 6)?, low6(b1, 0)?)?;
        let three = or(or(lead(0x0F, 12)?, low6(b1, 6)?)?, low6(b2, 0)?)?;
        let four = or(
          or(or(lead(0x07, 18)?, low6(b1, 12)?)?, low6(b2, 6)?)?,
          low6(b3, 0)?,
        )?;
        let lt = |v: u64, name: &str| e(b.build_int_compare(IntPredicate::ULT, b0, c(v), name));
        let code = e(b.build_select(lt(0xF0, "not4")?, three, four, "code"))?.into_int_value();
        let code = e(b.build_select(lt(0xE0, "not3")?, two, code, "code"))?.into_int_value();
        let code = e(b.build_select(lt(0x80, "ascii")?, b0, code, "code"))?.into_int_value();
        let n = e(b.build_signed_int_to_float(code, f64_t, "n"))?;
        let empty = e(b.build_int_compare(IntPredicate::EQ, len, c(0), "empty"))?;
        let r = e(b.build_select(empty, f64_t.const_float(-1.0), n, "r"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      }),
      StrMethod::FromCode => self.str_fn(&name, ptr.into(), &[f64_t.into()], |rc, b, f| {
        let (i64_t, i8_t) = (rc.context.i64_type(), rc.context.i8_type());
        let code = f.get_nth_param(0).unwrap().into_float_value();
        let cp = e(b.build_float_to_unsigned_int(code, i64_t, "cp"))?;
        let c = |v: u64| i64_t.const_int(v, false);
        let lt = |v: u64, name: &str| e(b.build_int_compare(IntPredicate::ULT, cp, c(v), name));
        // How many bytes: 1 below 0x80, 2 below 0x800, 3 below 0x10000, else 4.
        let n = e(b.build_select(lt(0x10000, "not4")?, c(3), c(4), "n"))?.into_int_value();
        let n = e(b.build_select(lt(0x800, "not3")?, c(2), n, "n"))?.into_int_value();
        let n = e(b.build_select(lt(0x80, "ascii")?, c(1), n, "n"))?.into_int_value();
        // Byte j of an n-byte character: the lead marker and the top bits for j = 0, then
        // 10 and six bits each, the top ones first.
        let buf = e(b.build_array_alloca(i8_t, c(4), "buf"))?;
        let six = c(6);
        for j in 0..4u64 {
          // shift = 6 * (n - 1 - j), when j < n; bytes past n aren't copied.
          let rest = e(b.build_int_sub(n, c(1 + j), "rest"))?;
          let shift = e(b.build_int_mul(rest, six, "shift"))?;
          let top = e(b.build_right_shift(cp, shift, false, "top"))?;
          let v = if j == 0 {
            // 0, 0xC0, 0xE0, 0xF0 for 1 to 4 bytes.
            let marks = [0u64, 0xC0, 0xE0, 0xF0];
            let mut mark = c(marks[3]);
            for (k, m) in marks.iter().enumerate().take(3).rev() {
              let is = e(b.build_int_compare(IntPredicate::EQ, n, c(k as u64 + 1), "is"))?;
              mark = e(b.build_select(is, c(*m), mark, "mark"))?.into_int_value();
            }
            e(b.build_or(top, mark, "lead"))?
          } else {
            let low = e(b.build_and(top, c(0x3F), "low"))?;
            e(b.build_or(low, c(0x80), "cont"))?
          };
          let v = e(b.build_int_truncate(v, i8_t, "byte"))?;
          let p = rc.byte_ptr(b, buf, c(j))?;
          e(b.build_store(p, v))?;
        }
        let out = rc.new_string(b, n)?;
        e(b.build_memcpy(out, 1, buf, 1, n))?;
        e(b.build_return(Some(&out))).map(|_| ())
      }),
    }
  }

  // -- shared pieces ----------------------------------------------------------------------

  pub(super) fn ptr_t(&self) -> inkwell::types::PointerType<'ctx> {
    self.context.ptr_type(AddressSpace::default())
  }

  /// The private function `name`, defined with `body` the first time.
  pub(super) fn str_fn(
    &self,
    name: &str,
    ret: BasicTypeEnum<'ctx>,
    params: &[BasicMetadataTypeEnum<'ctx>],
    body: impl FnOnce(&Self, &Builder<'ctx>, FunctionValue<'ctx>) -> Result<(), String>,
  ) -> Result<FunctionValue<'ctx>, String> {
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let f = self
      .module
      .add_function(name, ret.fn_type(params, false), None);
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    b.position_at_end(self.context.append_basic_block(f, "entry"));
    body(self, &b, f)?;
    Ok(f)
  }

  pub(super) fn blocks<const N: usize>(
    &self,
    f: FunctionValue<'ctx>,
    names: [&str; N],
  ) -> [inkwell::basic_block::BasicBlock<'ctx>; N] {
    names.map(|n| self.context.append_basic_block(f, n))
  }

  /// Branch on `cond`: the blocks for true and false.
  pub(super) fn branch_on(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    cond: IntValue<'ctx>,
  ) -> Result<
    (
      inkwell::basic_block::BasicBlock<'ctx>,
      inkwell::basic_block::BasicBlock<'ctx>,
    ),
    String,
  > {
    let [yes, no] = self.blocks(f, ["yes", "no"]);
    e(b.build_conditional_branch(cond, yes, no))?;
    Ok((yes, no))
  }

  pub(super) fn call_int(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    args: &[inkwell::values::BasicMetadataValueEnum<'ctx>],
  ) -> Result<IntValue<'ctx>, String> {
    Ok(returned(e(b.build_call(f, args, "r"))?)?.into_int_value())
  }

  pub(super) fn call_ptr(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    args: &[inkwell::values::BasicMetadataValueEnum<'ctx>],
  ) -> Result<PointerValue<'ctx>, String> {
    Ok(returned(e(b.build_call(f, args, "r"))?)?.into_pointer_value())
  }

  /// A string's byte length, from its header.
  pub(super) fn byte_len(
    &self,
    b: &Builder<'ctx>,
    s: PointerValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    self.header_field(b, s, 1)
  }

  pub(super) fn byte_ptr(
    &self,
    b: &Builder<'ctx>,
    s: PointerValue<'ctx>,
    offset: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    unsafe { e(b.build_gep(self.context.i8_type(), s, &[offset], "at")) }
  }

  /// Bytes from `from` up to `to`.
  pub(super) fn distance(
    &self,
    b: &Builder<'ctx>,
    from: PointerValue<'ctx>,
    to: PointerValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let (f, t) = (
      e(b.build_ptr_to_int(from, i64_t, "from"))?,
      e(b.build_ptr_to_int(to, i64_t, "to"))?,
    );
    e(b.build_int_sub(t, f, "distance"))
  }

  /// Whether byte `i` of `s` is whitespace `trim` removes.
  fn is_space(
    &self,
    b: &Builder<'ctx>,
    s: PointerValue<'ctx>,
    i: IntValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let i8_t = self.context.i8_type();
    let c = e(b.build_load(i8_t, self.byte_ptr(b, s, i)?, "c"))?.into_int_value();
    let mut any = self.context.bool_type().const_zero();
    for ws in [b' ', b'\t', b'\n', b'\r', 0x0b, 0x0c] {
      let is = e(b.build_int_compare(IntPredicate::EQ, c, i8_t.const_int(ws as u64, false), "ws"))?;
      any = e(b.build_or(any, is, "space"))?;
    }
    Ok(any)
  }

  /// A loop running `body` with each `i` in `0..n`.
  pub(super) fn each_index(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    n: IntValue<'ctx>,
    body: impl FnOnce(&Builder<'ctx>, IntValue<'ctx>) -> Result<(), String>,
  ) -> Result<(), String> {
    let i64_t = self.context.i64_type();
    let entry = b.get_insert_block().unwrap();
    let [head, step, done] = self.blocks(f, ["each", "each_step", "each_done"]);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(head);
    let i = e(b.build_phi(i64_t, "i"))?;
    i.add_incoming(&[(&i64_t.const_zero(), entry)]);
    let iv = i.as_basic_value().into_int_value();
    let more = e(b.build_int_compare(IntPredicate::ULT, iv, n, "more"))?;
    e(b.build_conditional_branch(more, step, done))?;
    b.position_at_end(step);
    body(b, iv)?;
    let next = e(b.build_int_add(iv, i64_t.const_int(1, false), "next"))?;
    i.add_incoming(&[(&next, b.get_insert_block().unwrap())]);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(done);
    Ok(())
  }

  pub(super) fn alloc_block(&self) -> Result<FunctionValue<'ctx>, String> {
    self
      .module
      .get_function(ALLOC_RC)
      .ok_or_else(|| "the runtime's ds_alloc_rc isn't defined".to_string())
  }

  /// A new counted string of `len` bytes (and a NUL after them), to fill in.
  pub(super) fn new_string(
    &self,
    b: &Builder<'ctx>,
    len: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let bytes = e(b.build_int_add(len, i64_t.const_int(1, false), "bytes"))?;
    let out = self.call_ptr(
      b,
      self.alloc_block()?,
      &[bytes.into(), len.into(), len.into()],
    )?;
    let end = self.byte_ptr(b, out, len)?;
    e(b.build_store(end, self.context.i8_type().const_zero()))?;
    Ok(out)
  }

  /// A new array buffer of `n` strings, to fill in.
  pub(super) fn new_array(
    &self,
    b: &Builder<'ctx>,
    n: IntValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let size = self.ptr_t().size_of();
    let bytes = e(b.build_int_mul(n, size, "bytes"))?;
    self.call_ptr(b, self.alloc_block()?, &[bytes.into(), n.into(), n.into()])
  }

  pub(super) fn store_string(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    i: IntValue<'ctx>,
    value: PointerValue<'ctx>,
  ) -> Result<(), String> {
    let slot = unsafe { e(b.build_gep(self.ptr_t(), data, &[i], "slot"))? };
    e(b.build_store(slot, value)).map(|_| ())
  }

  /// An array value: the buffer and its length.
  pub(super) fn array_value(
    &self,
    b: &Builder<'ctx>,
    data: PointerValue<'ctx>,
    len: IntValue<'ctx>,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let t = super::array::array_type(self.context);
    let v = e(b.build_insert_value(t.get_undef(), data, 0, "arr"))?;
    let v = e(b.build_insert_value(v, len, 1, "arr"))?;
    Ok(v.into_struct_value().into())
  }

  /// `s`'s characters, each a new string, in a new array.
  fn chars_of(
    &self,
    b: &Builder<'ctx>,
    f: FunctionValue<'ctx>,
    s: PointerValue<'ctx>,
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let (i64_t, i8_t) = (self.context.i64_type(), self.context.i8_type());
    let len = self.byte_len(b, s)?;
    let n = self.call_int(b, self.count()?, &[s.into(), len.into()])?;
    let data = self.new_array(b, n)?;
    let entry = b.get_insert_block().unwrap();
    let [head, step, done] = self.blocks(f, ["char", "char_step", "char_done"]);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(head);
    let j = e(b.build_phi(i64_t, "j"))?;
    let at = e(b.build_phi(i64_t, "at"))?;
    j.add_incoming(&[(&i64_t.const_zero(), entry)]);
    at.add_incoming(&[(&i64_t.const_zero(), entry)]);
    let (jv, atv) = (
      j.as_basic_value().into_int_value(),
      at.as_basic_value().into_int_value(),
    );
    let more = e(b.build_int_compare(IntPredicate::ULT, jv, n, "more"))?;
    e(b.build_conditional_branch(more, step, done))?;
    b.position_at_end(step);
    // A character's width from its first byte (a stray continuation byte counts as one),
    // kept within the string.
    let c = e(b.build_load(i8_t, self.byte_ptr(b, s, atv)?, "c"))?.into_int_value();
    let c = e(b.build_int_z_extend(c, i64_t, "c"))?;
    let at_least = |limit: u64, name: &str| {
      e(b.build_int_compare(IntPredicate::UGE, c, i64_t.const_int(limit, false), name))
    };
    let (w2, w3, w4) = (
      at_least(0xC0, "w2")?,
      at_least(0xE0, "w3")?,
      at_least(0xF0, "w4")?,
    );
    let one = i64_t.const_int(1, false);
    let width = e(b.build_select(w2, i64_t.const_int(2, false), one, "width"))?.into_int_value();
    let width = e(b.build_select(w3, i64_t.const_int(3, false), width, "width"))?.into_int_value();
    let width = e(b.build_select(w4, i64_t.const_int(4, false), width, "width"))?.into_int_value();
    let left = e(b.build_int_sub(len, atv, "left"))?;
    let over = e(b.build_int_compare(IntPredicate::UGT, width, left, "over"))?;
    let width = e(b.build_select(over, left, width, "width"))?.into_int_value();
    let from = self.byte_ptr(b, s, atv)?;
    let piece = self.call_ptr(b, self.str_from()?, &[from.into(), width.into()])?;
    self.store_string(b, data, jv, piece)?;
    let next_j = e(b.build_int_add(jv, one, "next_j"))?;
    let next_at = e(b.build_int_add(atv, width, "next_at"))?;
    let end = b.get_insert_block().unwrap();
    j.add_incoming(&[(&next_j, end)]);
    at.add_incoming(&[(&next_at, end)]);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(done);
    self.array_value(b, data, n)
  }

  /// `ds_case_<upper|lower>(s, len, out) -> i64`: the bytes of the first `len` of `s` with
  /// each character in upper (or lower) case, written to `out` unless it's null; returns
  /// how many. A character is looked up in a table of those that change, built from
  /// Rust's own mappings (see [`case_table`]), by binary search.
  /// What `__json_quote` writes for each byte: its length (`ds_json_lens`, 256 bytes), and
  /// the bytes, eight to a byte (`ds_json_slots`).
  fn json_escapes(&self) -> (PointerValue<'ctx>, PointerValue<'ctx>) {
    let mut lens = vec![0u8; 256];
    let mut slots = vec![0u8; 256 * 8];
    for c in 0..256usize {
      let text: Vec<u8> = match c as u8 {
        b'"' => b"\\\"".to_vec(),
        b'\\' => b"\\\\".to_vec(),
        b'\n' => b"\\n".to_vec(),
        b'\r' => b"\\r".to_vec(),
        b'\t' => b"\\t".to_vec(),
        8 => b"\\b".to_vec(),
        12 => b"\\f".to_vec(),
        x if x < 32 => format!("\\u{:04x}", x).into_bytes(),
        x => vec![x],
      };
      lens[c] = text.len() as u8;
      slots[c * 8..c * 8 + text.len()].copy_from_slice(&text);
    }
    let global = |name: &str, bytes: &[u8]| {
      if let Some(g) = self.module.get_global(name) {
        return g.as_pointer_value();
      }
      let value = self.context.const_string(bytes, false);
      let g = self.module.add_global(value.get_type(), None, name);
      g.set_linkage(Linkage::Private);
      g.set_constant(true);
      g.set_initializer(&value);
      g.as_pointer_value()
    };
    (
      global("ds_json_lens", &lens),
      global("ds_json_slots", &slots),
    )
  }

  fn case_walk(&self, upper: bool) -> Result<FunctionValue<'ctx>, String> {
    let name = if upper {
      "ds_case_upper"
    } else {
      "ds_case_lower"
    };
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let (ptr, i64_t, i32_t, i8_t) = (
      self.ptr_t(),
      self.context.i64_type(),
      self.context.i32_type(),
      self.context.i8_type(),
    );
    let table = case_table(upper);
    let global = |label: &str, value: BasicValueEnum<'ctx>| {
      let g = self
        .module
        .add_global(value.get_type(), None, &format!("{}_{}", name, label));
      g.set_linkage(Linkage::Private);
      g.set_constant(true);
      g.set_initializer(&value);
      g.as_pointer_value()
    };
    let i32s = |v: &[u32]| {
      let vals: Vec<_> = v
        .iter()
        .map(|x| i32_t.const_int(*x as u64, false))
        .collect();
      i32_t.const_array(&vals).into()
    };
    let keys = global("keys", i32s(table.keys));
    let offsets = global("offsets", i32s(table.offsets));
    let lens = global("lens", self.context.const_string(table.lens, false).into());
    let bytes = global(
      "bytes",
      self.context.const_string(table.bytes, false).into(),
    );
    let count = i64_t.const_int(table.keys.len() as u64, false);

    let f = self.module.add_function(
      name,
      i64_t.fn_type(&[ptr.into(), i64_t.into(), ptr.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let entry = self.context.append_basic_block(f, "entry");
    let [head, body, dec_head, dec_step, dec_done, bs_head, bs_step, bs_next, found, kept, write, copy, after, done] =
      self.blocks(
        f,
        [
          "head", "body", "dec_head", "dec_step", "dec_done", "bs_head", "bs_step", "bs_next",
          "found", "kept", "write", "copy", "after", "done",
        ],
      );
    let s = param_ptr(f, 0);
    let len = f.get_nth_param(1).unwrap().into_int_value();
    let out = param_ptr(f, 2);
    let (zero, one) = (i64_t.const_zero(), i64_t.const_int(1, false));
    let k64 = |n: u64| i64_t.const_int(n, false);

    b.position_at_end(entry);
    e(b.build_unconditional_branch(head))?;

    // Each character: `at` in `s`, `o` written so far.
    b.position_at_end(head);
    let at = e(b.build_phi(i64_t, "at"))?;
    let o = e(b.build_phi(i64_t, "o"))?;
    at.add_incoming(&[(&zero, entry)]);
    o.add_incoming(&[(&zero, entry)]);
    let (atv, ov) = (
      at.as_basic_value().into_int_value(),
      o.as_basic_value().into_int_value(),
    );
    let more = e(b.build_int_compare(IntPredicate::ULT, atv, len, "more"))?;
    e(b.build_conditional_branch(more, body, done))?;

    // Its width from the first byte, kept within the string (as `chars` does).
    b.position_at_end(body);
    let c0 = e(b.build_load(i8_t, self.byte_ptr(&b, s, atv)?, "c0"))?.into_int_value();
    let c0 = e(b.build_int_z_extend(c0, i64_t, "c0"))?;
    let at_least =
      |limit: u64, label: &str| e(b.build_int_compare(IntPredicate::UGE, c0, k64(limit), label));
    let (w2, w3, w4) = (
      at_least(0xC0, "w2")?,
      at_least(0xE0, "w3")?,
      at_least(0xF0, "w4")?,
    );
    let width = e(b.build_select(w2, k64(2), one, "width"))?.into_int_value();
    let width = e(b.build_select(w3, k64(3), width, "width"))?.into_int_value();
    let width = e(b.build_select(w4, k64(4), width, "width"))?.into_int_value();
    let left = e(b.build_int_sub(len, atv, "left"))?;
    let over = e(b.build_int_compare(IntPredicate::UGT, width, left, "over"))?;
    let width = e(b.build_select(over, left, width, "width"))?.into_int_value();
    // The first byte's bits of the code point.
    let mask = e(b.build_select(w2, k64(0x1F), k64(0x7F), "mask"))?.into_int_value();
    let mask = e(b.build_select(w3, k64(0x0F), mask, "mask"))?.into_int_value();
    let mask = e(b.build_select(w4, k64(0x07), mask, "mask"))?.into_int_value();
    let first = e(b.build_and(c0, mask, "first"))?;
    e(b.build_unconditional_branch(dec_head))?;

    // The continuation bytes' six bits each.
    b.position_at_end(dec_head);
    let k = e(b.build_phi(i64_t, "k"))?;
    let cp = e(b.build_phi(i64_t, "cp"))?;
    k.add_incoming(&[(&one, body)]);
    cp.add_incoming(&[(&first, body)]);
    let (kv, cpv) = (
      k.as_basic_value().into_int_value(),
      cp.as_basic_value().into_int_value(),
    );
    let more_bytes = e(b.build_int_compare(IntPredicate::ULT, kv, width, "more_bytes"))?;
    e(b.build_conditional_branch(more_bytes, dec_step, dec_done))?;
    b.position_at_end(dec_step);
    let i = e(b.build_int_add(atv, kv, "i"))?;
    let byte = e(b.build_load(i8_t, self.byte_ptr(&b, s, i)?, "byte"))?.into_int_value();
    let byte = e(b.build_int_z_extend(byte, i64_t, "byte"))?;
    let bits = e(b.build_and(byte, k64(0x3F), "bits"))?;
    let shifted = e(b.build_left_shift(cpv, k64(6), "shifted"))?;
    let next_cp = e(b.build_or(shifted, bits, "next_cp"))?;
    let next_k = e(b.build_int_add(kv, one, "next_k"))?;
    k.add_incoming(&[(&next_k, dec_step)]);
    cp.add_incoming(&[(&next_cp, dec_step)]);
    e(b.build_unconditional_branch(dec_head))?;

    // Binary search for it among the characters that change.
    b.position_at_end(dec_done);
    e(b.build_unconditional_branch(bs_head))?;
    b.position_at_end(bs_head);
    let lo = e(b.build_phi(i64_t, "lo"))?;
    let hi = e(b.build_phi(i64_t, "hi"))?;
    lo.add_incoming(&[(&zero, dec_done)]);
    hi.add_incoming(&[(&count, dec_done)]);
    let (lov, hiv) = (
      lo.as_basic_value().into_int_value(),
      hi.as_basic_value().into_int_value(),
    );
    let searching = e(b.build_int_compare(IntPredicate::ULT, lov, hiv, "searching"))?;
    e(b.build_conditional_branch(searching, bs_step, kept))?;
    b.position_at_end(bs_step);
    let sum = e(b.build_int_add(lov, hiv, "sum"))?;
    let mid = e(b.build_right_shift(sum, one, false, "mid"))?;
    let key_at = unsafe { e(b.build_gep(i32_t, keys, &[mid], "key_at"))? };
    let key = e(b.build_load(i32_t, key_at, "key"))?.into_int_value();
    let key = e(b.build_int_z_extend(key, i64_t, "key"))?;
    let hit = e(b.build_int_compare(IntPredicate::EQ, key, cpv, "hit"))?;
    e(b.build_conditional_branch(hit, found, bs_next))?;
    b.position_at_end(bs_next);
    let below = e(b.build_int_compare(IntPredicate::ULT, key, cpv, "below"))?;
    let mid1 = e(b.build_int_add(mid, one, "mid1"))?;
    let new_lo = e(b.build_select(below, mid1, lov, "new_lo"))?.into_int_value();
    let new_hi = e(b.build_select(below, hiv, mid, "new_hi"))?.into_int_value();
    lo.add_incoming(&[(&new_lo, bs_next)]);
    hi.add_incoming(&[(&new_hi, bs_next)]);
    e(b.build_unconditional_branch(bs_head))?;

    // Found: its mapping's bytes. Otherwise: its own.
    b.position_at_end(found);
    let off_at = unsafe { e(b.build_gep(i32_t, offsets, &[mid], "off_at"))? };
    let off = e(b.build_load(i32_t, off_at, "off"))?.into_int_value();
    let off = e(b.build_int_z_extend(off, i64_t, "off"))?;
    let len_at = unsafe { e(b.build_gep(i8_t, lens, &[mid], "len_at"))? };
    let mapped_len = e(b.build_load(i8_t, len_at, "mapped_len"))?.into_int_value();
    let mapped_len = e(b.build_int_z_extend(mapped_len, i64_t, "mapped_len"))?;
    let mapped = unsafe { e(b.build_gep(i8_t, bytes, &[off], "mapped"))? };
    e(b.build_unconditional_branch(write))?;
    b.position_at_end(kept);
    let own = self.byte_ptr(&b, s, atv)?;
    e(b.build_unconditional_branch(write))?;

    b.position_at_end(write);
    let src = e(b.build_phi(ptr, "src"))?;
    src.add_incoming(&[(&mapped, found), (&own, kept)]);
    let n = e(b.build_phi(i64_t, "n"))?;
    n.add_incoming(&[(&mapped_len, found), (&width, kept)]);
    let (srcv, nv) = (
      src.as_basic_value().into_pointer_value(),
      n.as_basic_value().into_int_value(),
    );
    let measuring = e(b.build_is_null(out, "measuring"))?;
    e(b.build_conditional_branch(measuring, after, copy))?;
    b.position_at_end(copy);
    let dst = self.byte_ptr(&b, out, ov)?;
    e(b.build_memcpy(dst, 1, srcv, 1, nv))?;
    e(b.build_unconditional_branch(after))?;

    b.position_at_end(after);
    let next_at = e(b.build_int_add(atv, width, "next_at"))?;
    let next_o = e(b.build_int_add(ov, nv, "next_o"))?;
    at.add_incoming(&[(&next_at, after)]);
    o.add_incoming(&[(&next_o, after)]);
    e(b.build_unconditional_branch(head))?;

    b.position_at_end(done);
    e(b.build_return(Some(&ov)))?;
    Ok(f)
  }

  /// `ds_str_from(p, n) -> string`: the `n` bytes at `p` as a new string.
  pub(super) fn str_from(&self) -> Result<FunctionValue<'ctx>, String> {
    let ptr = self.ptr_t();
    let i64_t = self.context.i64_type();
    self.str_fn(
      "ds_str_from",
      ptr.into(),
      &[ptr.into(), i64_t.into()],
      |rc, b, f| {
        let (p, n) = (
          param_ptr(f, 0),
          f.get_nth_param(1).unwrap().into_int_value(),
        );
        let out = rc.new_string(b, n)?;
        e(b.build_memcpy(out, 1, p, 1, n))?;
        e(b.build_return(Some(&out))).map(|_| ())
      },
    )
  }

  /// `ds_str_pieces(s, sep) -> i64`: how many pieces `s.split(sep)` has, for a `sep` that
  /// isn't empty.
  fn pieces(&self) -> Result<FunctionValue<'ctx>, String> {
    let (ptr, i64_t) = (self.ptr_t(), self.context.i64_type());
    self.str_fn(
      "ds_str_pieces",
      i64_t.into(),
      &[ptr.into(), ptr.into()],
      |rc, b, f| {
        let (s, sep) = (param_ptr(f, 0), param_ptr(f, 1));
        let lsep = rc.byte_len(b, sep)?;
        let one = i64_t.const_int(1, false);
        let entry = b.get_insert_block().unwrap();
        let [head, step, done] = rc.blocks(f, ["count", "count_step", "count_done"]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let cur = e(b.build_phi(rc.ptr_t(), "cur"))?;
        let n = e(b.build_phi(i64_t, "n"))?;
        cur.add_incoming(&[(&s, entry)]);
        n.add_incoming(&[(&one, entry)]);
        let nv = n.as_basic_value().into_int_value();
        let at = rc.str_find(b, s, cur.as_basic_value().into_pointer_value(), sep)?;
        let found = e(b.build_is_not_null(at, "found"))?;
        e(b.build_conditional_branch(found, step, done))?;
        b.position_at_end(step);
        let after = rc.byte_ptr(b, at, lsep)?;
        let more = e(b.build_int_add(nv, one, "more"))?;
        cur.add_incoming(&[(&after, step)]);
        n.add_incoming(&[(&more, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(done);
        e(b.build_return(Some(&nv))).map(|_| ())
      },
    )
  }

  /// One step of cutting a string as a loop comes to its pieces.
  pub(crate) fn split_step(
    &self,
    b: &Builder<'ctx>,
    op: SplitOp,
    args: &[BasicValueEnum<'ctx>],
  ) -> Result<BasicValueEnum<'ctx>, String> {
    let i64_t = self.context.i64_type();
    let s = args[0].into_pointer_value();
    Ok(match op {
      SplitOp::Count => self
        .call_int(b, self.pieces()?, &[args[0].into(), args[1].into()])?
        .into(),
      SplitOp::End(byte) => {
        let from = args[2].into_int_value();
        let len = self.byte_len(b, s)?;
        let start = self.byte_ptr(b, s, from)?;
        let at = match byte {
          Some(byte) => {
            let (ptr, i32_t) = (self.ptr_t(), self.context.i32_type());
            let ty = ptr.fn_type(&[ptr.into(), i32_t.into(), i64_t.into()], false);
            let left = e(b.build_int_sub(len, from, "left"))?;
            let byte = i32_t.const_int(byte.into(), false);
            let memchr = self.libc("memchr", ty);
            self.call_ptr(b, memchr, &[start.into(), byte.into(), left.into()])?
          }
          None => self.str_find(b, s, start, args[1].into_pointer_value())?,
        };
        let last = e(b.build_is_null(at, "last"))?;
        let found = self.distance(b, s, at)?;
        e(b.build_select(last, len, found, "end"))?
      }
      SplitOp::Piece => {
        let (from, end) = (args[1].into_int_value(), args[2].into_int_value());
        let bytes = e(b.build_int_sub(end, from, "bytes"))?;
        let start = self.byte_ptr(b, s, from)?;
        self
          .call_ptr(b, self.str_from()?, &[start.into(), bytes.into()])?
          .into()
      }
      SplitOp::Next => {
        let end = args[2].into_int_value();
        // (What it's cut at takes at least a byte, so what's found ends before the string does.)
        let len = self.byte_len(b, s)?;
        let last = e(b.build_int_compare(IntPredicate::EQ, end, len, "last"))?;
        let by = self.byte_len(b, args[1].into_pointer_value())?;
        let after = e(b.build_int_add(end, by, "after"))?;
        e(b.build_select(last, i64_t.const_all_ones(), after, "next"))?
      }
    })
  }

  /// `ds_str_count(p, n) -> i64`: how many characters start in the first `n` bytes at `p`.
  fn count(&self) -> Result<FunctionValue<'ctx>, String> {
    let ptr = self.ptr_t();
    let i64_t = self.context.i64_type();
    self.str_fn(
      "ds_str_count",
      i64_t.into(),
      &[ptr.into(), i64_t.into()],
      |rc, b, f| {
        let (p, n) = (
          param_ptr(f, 0),
          f.get_nth_param(1).unwrap().into_int_value(),
        );
        let entry = b.get_insert_block().unwrap();
        let [head, step, done] = rc.blocks(f, ["count", "count_step", "count_done"]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let i = e(b.build_phi(i64_t, "i"))?;
        let c = e(b.build_phi(i64_t, "c"))?;
        i.add_incoming(&[(&i64_t.const_zero(), entry)]);
        c.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let (iv, cv) = (
          i.as_basic_value().into_int_value(),
          c.as_basic_value().into_int_value(),
        );
        let more = e(b.build_int_compare(IntPredicate::ULT, iv, n, "more"))?;
        e(b.build_conditional_branch(more, step, done))?;
        b.position_at_end(step);
        let starts = rc.starts_char(b, p, iv)?;
        let add = e(b.build_int_z_extend(starts, i64_t, "add"))?;
        let next_c = e(b.build_int_add(cv, add, "next_c"))?;
        let next_i = e(b.build_int_add(iv, i64_t.const_int(1, false), "next_i"))?;
        i.add_incoming(&[(&next_i, step)]);
        c.add_incoming(&[(&next_c, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(done);
        e(b.build_return(Some(&cv))).map(|_| ())
      },
    )
  }

  /// `ds_str_offset(p, n, k) -> i64`: the byte where character `k` starts (`n`, the end,
  /// if there are no more than `k` characters).
  fn offset(&self) -> Result<FunctionValue<'ctx>, String> {
    let ptr = self.ptr_t();
    let i64_t = self.context.i64_type();
    self.str_fn(
      "ds_str_offset",
      i64_t.into(),
      &[ptr.into(), i64_t.into(), i64_t.into()],
      |rc, b, f| {
        let p = param_ptr(f, 0);
        let (n, k) = (
          f.get_nth_param(1).unwrap().into_int_value(),
          f.get_nth_param(2).unwrap().into_int_value(),
        );
        let entry = b.get_insert_block().unwrap();
        let [head, check, step, found, done] = rc.blocks(
          f,
          ["seek", "seek_check", "seek_step", "seek_found", "seek_done"],
        );
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(head);
        let i = e(b.build_phi(i64_t, "i"))?;
        let c = e(b.build_phi(i64_t, "c"))?;
        i.add_incoming(&[(&i64_t.const_zero(), entry)]);
        c.add_incoming(&[(&i64_t.const_zero(), entry)]);
        let (iv, cv) = (
          i.as_basic_value().into_int_value(),
          c.as_basic_value().into_int_value(),
        );
        let more = e(b.build_int_compare(IntPredicate::ULT, iv, n, "more"))?;
        e(b.build_conditional_branch(more, check, done))?;
        b.position_at_end(check);
        let starts = rc.starts_char(b, p, iv)?;
        let is_k = e(b.build_int_compare(IntPredicate::EQ, cv, k, "is_k"))?;
        let here = e(b.build_and(starts, is_k, "here"))?;
        e(b.build_conditional_branch(here, found, step))?;
        b.position_at_end(found);
        e(b.build_return(Some(&iv)))?;
        b.position_at_end(step);
        let add = e(b.build_int_z_extend(starts, i64_t, "add"))?;
        let next_c = e(b.build_int_add(cv, add, "next_c"))?;
        let next_i = e(b.build_int_add(iv, i64_t.const_int(1, false), "next_i"))?;
        i.add_incoming(&[(&next_i, step)]);
        c.add_incoming(&[(&next_c, step)]);
        e(b.build_unconditional_branch(head))?;
        b.position_at_end(done);
        e(b.build_return(Some(&n))).map(|_| ())
      },
    )
  }

  /// `ds_str_position(x, n) -> i64`: a position as the methods take it, rounded down and
  /// clamped to `0..=n` (`NaN` is 0), without converting a value out of range.
  pub(super) fn position(&self) -> Result<FunctionValue<'ctx>, String> {
    let f64_t = self.context.f64_type();
    let i64_t = self.context.i64_type();
    self.str_fn(
      "ds_str_position",
      i64_t.into(),
      &[f64_t.into(), i64_t.into()],
      |_, b, f| {
        let x = f.get_nth_param(0).unwrap().into_float_value();
        let n = f.get_nth_param(1).unwrap().into_int_value();
        let nf = e(b.build_signed_int_to_float(n, f64_t, "nf"))?;
        let positive =
          e(b.build_float_compare(FloatPredicate::OGT, x, f64_t.const_zero(), "positive"))?;
        let past = e(b.build_float_compare(FloatPredicate::OGE, x, nf, "past"))?;
        let inside =
          e(b.build_select(positive, x, f64_t.const_zero(), "inside"))?.into_float_value();
        let inside =
          e(b.build_select(past, f64_t.const_zero(), inside, "inside"))?.into_float_value();
        let at = e(b.build_float_to_signed_int(inside, i64_t, "at"))?;
        let r = e(b.build_select(past, n, at, "position"))?;
        e(b.build_return(Some(&r))).map(|_| ())
      },
    )
  }

  /// Whether byte `i` of `p` starts a character (isn't a continuation byte, `10xxxxxx`).
  fn starts_char(
    &self,
    b: &Builder<'ctx>,
    p: PointerValue<'ctx>,
    i: IntValue<'ctx>,
  ) -> Result<IntValue<'ctx>, String> {
    let i8_t = self.context.i8_type();
    let c = e(b.build_load(i8_t, self.byte_ptr(b, p, i)?, "c"))?.into_int_value();
    let top = e(b.build_and(c, i8_t.const_int(0xC0, false), "top"))?;
    e(b.build_int_compare(IntPredicate::NE, top, i8_t.const_int(0x80, false), "starts"))
  }

  pub(super) fn libc(
    &self,
    name: &str,
    ty: inkwell::types::FunctionType<'ctx>,
  ) -> FunctionValue<'ctx> {
    self.module.get_function(name).unwrap_or_else(|| {
      let f = self.module.add_function(name, ty, None);
      f.set_linkage(Linkage::External);
      f
    })
  }

  /// `ds_write_text(fd, s, line)`: string `s` written to file descriptor `fd`, then a
  /// newline if `line`, as `print` and `os`'s writes do. Straight to it with `dprintf`, as
  /// before, when the string holds no NUL; one that does (`"a\0b"`) has its bytes written
  /// with `write`, by its header's length, as `%s` would stop at the NUL.
  pub(crate) fn write_text(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_write_text";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let (ptr, i32_t, i64_t, bool_t) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.i64_type(),
      self.context.bool_type(),
    );
    let dprintf = self.libc("dprintf", i32_t.fn_type(&[i32_t.into(), ptr.into()], true));
    let strlen = self.libc("strlen", i64_t.fn_type(&[ptr.into()], false));
    let write = self.libc(
      "write",
      i64_t.fn_type(&[i32_t.into(), ptr.into(), i64_t.into()], false),
    );
    let f = self.module.add_function(
      name,
      self
        .context
        .void_type()
        .fn_type(&[i32_t.into(), ptr.into(), bool_t.into()], false),
      None,
    );
    f.set_linkage(Linkage::Private);
    let b = self.context.create_builder();
    let [entry, plain, bytes, head, step, done, newline, out] = self.blocks(
      f,
      [
        "entry", "plain", "bytes", "head", "step", "done", "newline", "out",
      ],
    );
    b.position_at_end(entry);
    let fd = f.get_nth_param(0).unwrap().into_int_value();
    let s = param_ptr(f, 1);
    let line = f.get_nth_param(2).unwrap().into_int_value();
    let len = self.byte_len(&b, s)?;
    let upto = returned(e(b.build_call(strlen, &[s.into()], "upto"))?)?.into_int_value();
    let whole = e(b.build_int_compare(IntPredicate::EQ, upto, len, "whole"))?;
    e(b.build_conditional_branch(whole, plain, bytes))?;

    b.position_at_end(plain);
    let with_line =
      super::strings::c_string(self.module, "print_s_fmt", "%s\n")?.as_pointer_value();
    let alone = super::strings::c_string(self.module, "write_s_fmt", "%s")?.as_pointer_value();
    let fmt = e(b.build_select(line, with_line, alone, "fmt"))?;
    e(b.build_call(dprintf, &[fd.into(), fmt.into(), s.into()], ""))?;
    e(b.build_return(None))?;

    // What's left to write, until it's all written or `write` fails.
    b.position_at_end(bytes);
    e(b.build_unconditional_branch(head))?;
    b.position_at_end(head);
    let wrote = e(b.build_phi(i64_t, "wrote"))?;
    wrote.add_incoming(&[(&i64_t.const_zero(), bytes)]);
    let wrote_v = wrote.as_basic_value().into_int_value();
    let more = e(b.build_int_compare(IntPredicate::ULT, wrote_v, len, "more"))?;
    e(b.build_conditional_branch(more, step, done))?;
    b.position_at_end(step);
    let at = self.byte_ptr(&b, s, wrote_v)?;
    let left = e(b.build_int_sub(len, wrote_v, "left"))?;
    let n = returned(e(b.build_call(
      write,
      &[fd.into(), at.into(), left.into()],
      "n",
    ))?)?
    .into_int_value();
    let failed = e(b.build_int_compare(IntPredicate::SLE, n, i64_t.const_zero(), "failed"))?;
    let next = e(b.build_int_add(wrote_v, n, "next"))?;
    wrote.add_incoming(&[(&next, step)]);
    e(b.build_conditional_branch(failed, done, head))?;
    b.position_at_end(done);
    e(b.build_conditional_branch(line, newline, out))?;
    b.position_at_end(newline);
    let nl = super::strings::c_string(self.module, "newline", "\n")?.as_pointer_value();
    e(b.build_call(
      write,
      &[fd.into(), nl.into(), i64_t.const_int(1, false).into()],
      "",
    ))?;
    e(b.build_unconditional_branch(out))?;
    b.position_at_end(out);
    e(b.build_return(None))?;
    Ok(f)
  }

  /// `ds_fail(message, at, failed_in)`: the program stopped partway, with `message`, where
  /// (`at`, a line of its own, `  at src/main.ds:3:5`, or null) and a backtrace. `failed_in`
  /// is the name of the function that failed, which LLVM may have inlined into the one that
  /// calls this (`backtrace::failed_in`).
  ///
  /// A function of its own, never inlined, so that each check that can fail (an integer's
  /// overflow, an index) costs its caller one call: written out in each, what it does would
  /// make a small function too big for LLVM to inline. `cold` puts the calls out of the way
  /// of the code that runs.
  pub(crate) fn fail(&self) -> Result<FunctionValue<'ctx>, String> {
    let name = "ds_fail";
    if let Some(f) = self.module.get_function(name) {
      return Ok(f);
    }
    let (ptr, i32_t, void) = (
      self.ptr_t(),
      self.context.i32_type(),
      self.context.void_type(),
    );
    let fflush = self.libc("fflush", i32_t.fn_type(&[ptr.into()], false));
    let exit = self.libc("_exit", void.fn_type(&[i32_t.into()], false));
    let write_text = self.write_text()?;
    let walk = super::backtrace::walk(self.module);
    let f = self.module.add_function(
      name,
      void.fn_type(&[ptr.into(), ptr.into(), ptr.into()], false),
      None,
    );
    self.stops(f);
    let b = self.context.create_builder();
    let [entry, place, walk_back] = self.blocks(f, ["entry", "place", "walk"]);
    b.position_at_end(entry);
    // Output written so far first, then the message; `_exit` skips the exit-time work (and
    // leak checks) of a program that's stopping partway.
    e(b.build_call(fflush, &[ptr.const_null().into()], ""))?;
    let (stderr, line) = (
      i32_t.const_int(2, false),
      self.context.bool_type().const_all_ones(),
    );
    e(b.build_call(
      write_text,
      &[stderr.into(), param_ptr(f, 0).into(), line.into()],
      "",
    ))?;
    let at = param_ptr(f, 1);
    let somewhere = e(b.build_is_not_null(at, "somewhere"))?;
    e(b.build_conditional_branch(somewhere, place, walk_back))?;
    b.position_at_end(place);
    e(b.build_call(write_text, &[stderr.into(), at.into(), line.into()], ""))?;
    e(b.build_unconditional_branch(walk_back))?;
    b.position_at_end(walk_back);
    e(b.build_call(walk, &[param_ptr(f, 2).into()], ""))?;
    e(b.build_call(exit, &[i32_t.const_int(1, false).into()], ""))?;
    e(b.build_unreachable())?;
    Ok(f)
  }

  /// Marks `f` as a function that stops the program (see `fail`).
  fn stops(&self, f: FunctionValue<'ctx>) {
    f.set_linkage(Linkage::Private);
    for kind in ["cold", "noinline", "noreturn"] {
      let id = Attribute::get_named_enum_kind_id(kind);
      f.add_attribute(
        AttributeLoc::Function,
        self.context.create_enum_attribute(id, 0),
      );
    }
  }

  /// `ds_fail_<parts>(numbers..., at, failed_in)`: `ds_fail` with the message `parts` make, given
  /// the numbers in it. One for each message, so that joining it isn't written out in each
  /// function that can fail with it (an index out of range).
  pub(crate) fn fail_with(&self, parts: &[MessagePart]) -> Result<FunctionValue<'ctx>, String> {
    let mut key: Vec<&[u8]> = Vec::new();
    for part in parts {
      match part {
        MessagePart::Text(t) => key.extend([b"text".as_slice(), t.as_bytes()]),
        MessagePart::Number(_) => key.push(b"number"),
      }
    }
    let name = format!("ds_fail_{}", short(stable_hash(&key)));
    if let Some(f) = self.module.get_function(&name) {
      return Ok(f);
    }
    let numbers = parts
      .iter()
      .filter(|p| matches!(p, MessagePart::Number(_)))
      .count();
    let mut params: Vec<BasicMetadataTypeEnum> = vec![self.context.f64_type().into(); numbers];
    params.extend([BasicMetadataTypeEnum::from(self.ptr_t()); 2]);
    let f = self.module.add_function(
      &name,
      self.context.void_type().fn_type(&params, false),
      None,
    );
    self.stops(f);
    let (fail, concat) = (self.fail()?, self.concat()?);
    let to_string = self
      .module
      .get_function(crate::stdlib::NUMBER_TO_STRING)
      .ok_or("LLVM backend: number formatting isn't defined")?;
    let b = self.context.create_builder();
    let [entry] = self.blocks(f, ["entry"]);
    b.position_at_end(entry);
    let mut message: Option<PointerValue> = None;
    let mut given = f.get_param_iter();
    for part in parts {
      let text = match part {
        MessagePart::Text(t) => super::strings::string_literal(self.context, self.module, &b, t)?,
        MessagePart::Number(_) => {
          let n = given.next().expect("a number for each in the message");
          returned(e(b.build_call(to_string, &[n.into()], "text"))?)?.into_pointer_value()
        }
      };
      message = Some(match message {
        Some(m) => returned(e(b.build_call(concat, &[m.into(), text.into()], "joined"))?)?
          .into_pointer_value(),
        None => text,
      });
    }
    let message = message.ok_or("LLVM backend: a failure with an empty message")?;
    let (at, failed_in) = (
      param_ptr(f, numbers as u32),
      param_ptr(f, numbers as u32 + 1),
    );
    e(b.build_call(fail, &[message.into(), at.into(), failed_in.into()], ""))?;
    e(b.build_unreachable())?;
    Ok(f)
  }

  /// Where string `t` first starts in string `s` at or after `from` (a pointer into
  /// `s`), or null: by the strings' lengths (`memmem`), so a NUL in either is a character
  /// to look for, not the end. At `from` when `t` is empty.
  pub(super) fn str_find(
    &self,
    b: &Builder<'ctx>,
    s: PointerValue<'ctx>,
    from: PointerValue<'ctx>,
    t: PointerValue<'ctx>,
  ) -> Result<PointerValue<'ctx>, String> {
    let len = self.byte_len(b, s)?;
    let skipped = self.distance(b, s, from)?;
    let left = e(b.build_int_sub(len, skipped, "left"))?;
    self.find(b, from, left, t)
  }

  pub(super) fn libc_memcmp(&self) -> FunctionValue<'ctx> {
    let ptr = self.ptr_t();
    let i64_t = self.context.i64_type();
    self.libc(
      "memcmp",
      self
        .context
        .i32_type()
        .fn_type(&[ptr.into(), ptr.into(), i64_t.into()], false),
    )
  }
}

/// The characters whose upper (or lower) case differs from them, as Rust's
/// [`char::to_uppercase`] and [`char::to_lowercase`] give it: their code points in order,
/// and for each, where its mapping's UTF-8 bytes start in `bytes` and how many there are.
pub(crate) struct CaseTable {
  pub(crate) keys: &'static [u32],
  pub(crate) offsets: &'static [u32],
  pub(crate) lens: &'static [u8],
  pub(crate) bytes: &'static [u8],
}

/// The table for upper case, or lower: the same for every program, so worked out when `ds`
/// is built (`build.rs`), from every character there is.
pub(crate) fn case_table(upper: bool) -> &'static CaseTable {
  static TABLES: [CaseTable; 2] = include!(concat!(env!("OUT_DIR"), "/case_tables.rs"));
  &TABLES[usize::from(upper)]
}

pub(super) fn param_ptr(f: FunctionValue<'_>, i: u32) -> PointerValue<'_> {
  f.get_nth_param(i).expect("parameter").into_pointer_value()
}

#[cfg(test)]
mod tests {
  use super::case_table;

  /// Each table against every character's mapping, worked out the plain way.
  #[test]
  fn case_tables_hold_every_character_that_changes() {
    for upper in [true, false] {
      let table = case_table(upper);
      let mut at = 0;
      for c in (0..=char::MAX as u32).filter_map(char::from_u32) {
        let mapped: String = if upper {
          c.to_uppercase().collect()
        } else {
          c.to_lowercase().collect()
        };
        if mapped.chars().eq(std::iter::once(c)) {
          continue;
        }
        assert_eq!(table.keys.get(at), Some(&(c as u32)), "{:?}", c);
        let (start, len) = (table.offsets[at] as usize, table.lens[at] as usize);
        assert_eq!(
          &table.bytes[start..start + len],
          mapped.as_bytes(),
          "{:?}",
          c
        );
        at += 1;
      }
      assert_eq!(table.keys.len(), at);
      assert!(at > 1000);
    }
  }
}
