//! Standard library `time` module: waiting (see docs/design/cancelling.md), and what time it is.
//!
//! On both backends. `within` cancels: natively that's `cancel.c`, and in JavaScript
//! `js/tasks.js`. `sleep` is over one leaf: natively the `net` runtime's, which already
//! waits for the nearest of many deadlines (`NetOp::Sleep`), and in JavaScript a timer
//! (`js/time.js`). `now` is another: the system's clock, natively `clock_gettime` and in
//! JavaScript `Date.now()`. `monotonic` is `CLOCK_MONOTONIC`, and `performance.now()`.
//!
//! Dates (`DateTime`) are written in Duckstruct, over one more leaf, `__time_offset(ms)`:
//! the system's offset from UTC at an instant, natively `localtime_r`'s `tm_gmtoff` and in
//! JavaScript `getTimezoneOffset()`, both cut toward 0 to whole minutes. Everything else,
//! the calendar, formatting and parsing, is the module's own, so both backends agree.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
// A task that finishes `ms` milliseconds from now, or on its next turn if that's not more
// than 0. It gives nothing.
pub f sleep(ms: number) = {
  let _ = await __time_sleep(ms)
}

// What time it is: how many milliseconds since 1970 began (UTC), a whole number.
pub f now(): number = __time_now()

// Why `within` gave up.
pub struct TookTooLong { ms: number }
impl Error for TookTooLong { f message(self) = "took longer than " + self.ms + " ms" }

// Waits for `task`, but no longer than `ms` milliseconds: it's cancelled then, and those it
// started with it (docs/design/cancelling.md).
pub f within<T>(ms: number, task: Task<T>): Task<Result<T, TookTooLong>> = {
  let outcome = await __time_within(ms, task)
  if outcome.ok { Result::Ok { value: task.await } } else { Result::Err { error: TookTooLong { ms } } }
}

// A clock that never goes back, for measuring how long something takes: milliseconds, with
// a fraction, since a moment that means nothing. Only the difference of two means anything.
pub f monotonic(): f64 = __time_monotonic()

// Why a date or time couldn't be read or made: what's wrong, and at which character of the
// text (-1 when there's no text).
pub struct TimeError { reason: string, at: i32 }

impl Error for TimeError {
  f message(self) = if self.at < 0 { self.reason } else { self.reason + " at character " + self.at }
}

// An instant (`ms`, what `now()` gives) as a calendar date and a clock time, at an offset
// from UTC (`offset`, in minutes east of it). `month` is 1 to 12, `weekday` 1 (Monday) to
// 7 (Sunday).
pub struct DateTime {
  ms: f64,
  offset: i32,
  year: i32,
  month: i32,
  day: i32,
  hour: i32,
  minute: i32,
  second: i32,
  millisecond: i32,
  weekday: i32,
}

// `ms` as a whole number of milliseconds (rounded down), within JavaScript's dates' range:
// 8.64e15 either side of 1970, about 273,000 years.
f __instant(ms: number): f64 = {
  let x = ms as f64
  if !(x >= -8640000000000000.0 && x <= 8640000000000000.0) {
    __stop("a time is a number of milliseconds within 8.64e15 of 1970, not " + x)
  }
  let whole = (x as i64) as f64
  if whole > x { whole - 1.0 } else { whole }
}

// Days since 1970-01-01 of a date in the proleptic Gregorian calendar (Howard Hinnant's
// `days_from_civil`).
f __days_from_civil(y0: i32, m: i32, d: i32): i32 = {
  let y = if m <= 2 { y0 - 1 } else { y0 }
  let era = (if y >= 0 { y } else { y - 399 }) / 400
  let yoe = y - era * 400
  let doy = (153 * (if m > 2 { m - 3 } else { m + 9 }) + 2) / 5 + d - 1
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
  era * 146097 + doe - 719468
}

// The instant `ms` at `offset` minutes from UTC (and `civil_from_days` for the date).
f __at(ms: f64, offset: i32): DateTime = {
  let wall = (ms + (offset as f64) * 60000.0) as i64
  let days = if wall >= 0 { wall / 86400000 } else { (wall - 86399999) / 86400000 }
  let rest = (wall - days * 86400000) as i32
  let z = (days as i32) + 719468
  let era = (if z >= 0 { z } else { z - 146096 }) / 146097
  let doe = z - era * 146097
  let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp = (5 * doy + 2) / 153
  let month = if mp < 10 { mp + 3 } else { mp - 9 }
  DateTime {
    ms,
    offset,
    year: yoe + era * 400 + (if month <= 2 { 1 } else { 0 }),
    month,
    day: doy - (153 * mp + 2) / 5 + 1,
    hour: rest / 3600000,
    minute: rest / 60000 % 60,
    second: rest / 1000 % 60,
    millisecond: rest % 1000,
    weekday: ((days as i32) % 7 + 10) % 7 + 1,
  }
}

// The system's offset from UTC at the instant `ms`, in whole minutes.
f __local_offset(ms: f64): i32 = __time_offset(ms) as i32

// The instant a local clock reads `wall` (that reading's milliseconds, as if it were UTC)
// at. Where clocks go back and it reads it twice, the first; where they skip ahead past it,
// it's read with the offset from before, so a minute later. Both as JavaScript has them.
f __from_local(wall: f64): f64 = {
  let a = __local_offset(wall - 86400000.0)
  let b = __local_offset(wall + 86400000.0)
  let ca = wall - (a as f64) * 60000.0
  if a == b { ca } else {
    let cb = wall - (b as f64) * 60000.0
    if __local_offset(ca) == a { ca } else if __local_offset(cb) == b { cb } else { ca }
  }
}

// The instant `ms` in UTC.
pub f __DateTime__utc(ms: number): DateTime = __at(__instant(ms), 0)

// The instant `ms` where the program runs: at the system's offset from UTC then.
pub f __DateTime__local(ms: number): DateTime = {
  let t = __instant(ms)
  __at(t, __local_offset(t))
}

// The instant `ms` at `offset` minutes east of UTC, from -1439 to 1439.
pub f __DateTime__at(ms: number, offset: i32): DateTime = {
  if offset < -1439 || offset > 1439 {
    __stop("an offset is from -1439 to 1439 minutes, not " + offset)
  }
  __at(__instant(ms), offset)
}

f __leap(y: i32): boolean = y % 4 == 0 && (y % 100 != 0 || y % 400 == 0)

f __days_in(y: i32, m: i32): i32 =
  if m == 2 { if __leap(y) { 29 } else { 28 } }
  else if m == 4 || m == 6 || m == 9 || m == 11 { 30 }
  else { 31 }

f __month_name(m: i32): string =
  ["January", "February", "March", "April", "May", "June", "July", "August", "September",
   "October", "November", "December"][m - 1]

f __weekday_name(w: i32): string =
  ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"][w - 1]

// What's wrong with a date and time, or "".
f __wrong(year: i32, month: i32, day: i32, hour: i32, minute: i32, second: i32, millisecond: i32): string =
  if year < -271821 || year > 275760 { "the year must be from -271821 to 275760, not " + year }
  else if month < 1 || month > 12 { "the month must be from 1 to 12, not " + month }
  else if day < 1 || day > __days_in(year, month) {
    "the day must be from 1 to " + __days_in(year, month) + " in " + __month_name(month) + " " + year + ", not " + day
  }
  else if hour < 0 || hour > 23 { "the hour must be from 0 to 23, not " + hour }
  else if minute < 0 || minute > 59 { "the minute must be from 0 to 59, not " + minute }
  else if second < 0 || second > 59 { "the second must be from 0 to 59, not " + second }
  else if millisecond < 0 || millisecond > 999 { "the millisecond must be from 0 to 999, not " + millisecond }
  else { "" }

// The instants there are: JavaScript's, 8.64e15 milliseconds either side of 1970.
let __RANGE = "a date and time must be from -271821-04-20T00:00Z to +275760-09-13T00:00Z"
f __out_of_range(t: f64): boolean = t < -8640000000000000.0 || t > 8640000000000000.0

// The milliseconds a clock reading is, as if it were UTC.
f __wall(year: i32, month: i32, day: i32, hour: i32, minute: i32, second: i32, millisecond: i32): f64 =
  (__days_from_civil(year, month, day) as f64) * 86400000.0
    + ((hour * 3600000 + minute * 60000 + second * 1000 + millisecond) as f64)

// The local date and time with these parts, or what's wrong with them.
pub f __DateTime__of(
  year: i32,
  month: i32,
  day: i32,
  hour: i32 = 0,
  minute: i32 = 0,
  second: i32 = 0,
  millisecond: i32 = 0,
): Result<DateTime, TimeError> = {
  let wrong = __wrong(year, month, day, hour, minute, second, millisecond)
  if wrong != "" { Result::Err { error: TimeError { reason: wrong, at: -1 } } }
  else {
    let t = __from_local(__wall(year, month, day, hour, minute, second, millisecond))
    if __out_of_range(t) { Result::Err { error: TimeError { reason: __RANGE, at: -1 } } }
    else { Result::Ok { value: __at(t, __local_offset(t)) } }
  }
}

// The date and time in UTC with these parts, or what's wrong with them.
pub f __DateTime__of_utc(
  year: i32,
  month: i32,
  day: i32,
  hour: i32 = 0,
  minute: i32 = 0,
  second: i32 = 0,
  millisecond: i32 = 0,
): Result<DateTime, TimeError> = {
  let wrong = __wrong(year, month, day, hour, minute, second, millisecond)
  if wrong != "" { Result::Err { error: TimeError { reason: wrong, at: -1 } } }
  else {
    let t = __wall(year, month, day, hour, minute, second, millisecond)
    if __out_of_range(t) { Result::Err { error: TimeError { reason: __RANGE, at: -1 } } }
    else { Result::Ok { value: __at(t, 0) } }
  }
}

// Reading text, a character at a time.
f __fail<T>(reason: string, at: i32): Result<T, TimeError> = Result::Err { error: TimeError { reason, at } }

f __char(cs: [string], at: i32): string = if at < cs.length() { cs[at] } else { "" }

f __shown(c: string): string = if c == "" { "the end" } else { "`" + c + "`" }

// The number written in `n` digits from `at`.
f __number(cs: [string], at: i32, n: i32, what: string): Result<i32, TimeError> =
  for k in 0..n |Result::Ok { value: 0 }| |r| {
    let d = "0123456789".index_of(__char(cs, at + k))
    match r {
      Result::Ok { value } =>
        if d < 0 || __char(cs, at + k) == "" {
          __fail("expected a digit of the " + what + ", not " + __shown(__char(cs, at + k)), at + k)
        } else { Result::Ok { value: value * 10 + d } },
      Result::Err { error } => r,
    }
  }

// Fine if the character at `at` is `c`.
f __expect(cs: [string], at: i32, c: string, after: string): Result<i32, TimeError> =
  if __char(cs, at) == c { Result::Ok { value: at + 1 } }
  else { __fail("expected `" + c + "` after the " + after + ", not " + __shown(__char(cs, at)), at) }

// A part that must be from `low` to `high`.
f __within(value: i32, low: i32, high: i32, what: string, at: i32, width: i32): Result<i32, TimeError> =
  if value < low || value > high {
    __fail("the " + what + " must be from " + __pad(low, width) + " to " + __pad(high, width) + ", not " + __pad(value, width), at)
  } else { Result::Ok { value } }

// How many digits of a fraction of a second there are from `at` (at most 9), and the
// milliseconds they write (the rest dropped).
struct Fraction { digits: i32, ms: i32 }

f __fraction(cs: [string], at: i32): Fraction =
  for k in 0..9 |Fraction { digits: 0, ms: 0 }| |so_far| {
    let d = "0123456789".index_of(__char(cs, at + k))
    if so_far.digits < k || d < 0 || __char(cs, at + k) == "" { so_far }
    else if k < 3 { Fraction { digits: k + 1, ms: so_far.ms + d * (if k == 0 { 100 } else if k == 1 { 10 } else { 1 }) } }
    else { Fraction { digits: k + 1, ms: so_far.ms } }
  }

// The date and time ISO 8601 (and RFC 3339) write: `YYYY-MM-DD`, then `T` (or a space) and
// `HH:MM`, `:SS`, a fraction of a second, and `Z` or an offset `+HH:MM` (or `+HHMM`), each
// after the one before. Without an offset, it's local time.
pub f __DateTime__parse(text: string): Result<DateTime, TimeError> = {
  let cs = text.chars()
  let signed = __char(cs, 0) == "+" || __char(cs, 0) == "-"
  let year_digits = if signed { 6 } else { 4 }
  let start = if signed { 1 } else { 0 }
  let unsigned_year = __number(cs, start, year_digits, "year")?
  let year = if __char(cs, 0) == "-" { 0 - unsigned_year } else { unsigned_year }
  let at = __expect(cs, start + year_digits, "-", "year")?
  let month = __within(__number(cs, at, 2, "month")?, 1, 12, "month", at, 2)?
  let at = __expect(cs, at + 2, "-", "month")?
  let day = __number(cs, at, 2, "day")?
  if day < 1 || day > __days_in(year, month) {
    __fail("the day must be from 01 to " + __days_in(year, month) + " in " + __month_name(month) + " " + year + ", not " + __pad(day, 2), at)?
  }
  let at = at + 2
  let timed = __char(cs, at) == "T" || __char(cs, at) == "t" || __char(cs, at) == " "
  let hour = if timed { __within(__number(cs, at + 1, 2, "hour")?, 0, 23, "hour", at + 1, 2)? } else { 0 }
  let at = if timed { __expect(cs, at + 3, ":", "hour")? } else { at }
  let minute = if timed { __within(__number(cs, at, 2, "minute")?, 0, 59, "minute", at, 2)? } else { 0 }
  let at = if timed { at + 2 } else { at }
  let seconds = timed && __char(cs, at) == ":"
  let second = if seconds { __within(__number(cs, at + 1, 2, "second")?, 0, 59, "second", at + 1, 2)? } else { 0 }
  let at = if seconds { at + 3 } else { at }
  let fractional = seconds && (__char(cs, at) == "." || __char(cs, at) == ",")
  let fraction = if fractional { __fraction(cs, at + 1) } else { Fraction { digits: 0, ms: 0 } }
  if fractional && fraction.digits == 0 {
    __fail("expected a digit of the fraction of a second, not " + __shown(__char(cs, at + 1)), at + 1)?
  }
  let at = if fractional { at + 1 + fraction.digits } else { at }
  let zone = __char(cs, at)
  let utc = timed && (zone == "Z" || zone == "z")
  let offset_sign = if timed && zone == "+" { 1 } else if timed && zone == "-" { -1 } else { 0 }
  let offset_hours = if offset_sign != 0 { __within(__number(cs, at + 1, 2, "offset's hours")?, 0, 23, "offset's hours", at + 1, 2)? } else { 0 }
  let colon = offset_sign != 0 && __char(cs, at + 3) == ":"
  let minutes_at = if colon { at + 4 } else { at + 3 }
  let offset_minutes = if offset_sign != 0 { __within(__number(cs, minutes_at, 2, "offset's minutes")?, 0, 59, "offset's minutes", minutes_at, 2)? } else { 0 }
  let end = if utc { at + 1 } else if offset_sign != 0 { minutes_at + 2 } else { at }
  if end < cs.length() {
    __fail("unexpected " + __shown(cs[end]) + " after the " + (if utc || offset_sign != 0 { "offset" } else if fractional { "fraction of a second" } else if seconds { "second" } else if timed { "minute" } else { "day" }), end)?
  }

  let wall = __wall(year, month, day, hour, minute, second, fraction.ms)
  // (A function with `?` in it gives its result wrapped in `Ok`.)
  let offset = offset_sign * (offset_hours * 60 + offset_minutes)
  let t = if utc || offset_sign != 0 { wall - (offset as f64) * 60000.0 } else { __from_local(wall) }
  if __out_of_range(t) { __fail(__RANGE, 0)? }
  if utc || offset_sign != 0 { __at(t, offset) } else { __at(t, __local_offset(t)) }
}

// `n` written with at least `width` digits, after a `-` if it's below 0.
f __pad(n: i32, width: i32): string = {
  let digits = "" + (if n < 0 { 0 - n } else { n })
  let zeros = if digits.length() < width { "0".repeat(width - digits.length()) } else { "" }
  (if n < 0 { "-" } else { "" }) + zeros + digits
}

// An offset as `+HHMM`, or with `colon`, `+HH:MM`.
f __offset_text(offset: i32, colon: boolean): string = {
  let size = if offset < 0 { 0 - offset } else { offset }
  (if offset < 0 { "-" } else { "+" }) + __pad(size / 60, 2) + (if colon { ":" } else { "" }) + __pad(size % 60, 2)
}

// What a code in a format gives (without its `%`).
f __code(d: DateTime, code: string): string =
  if code == "Y" { __pad(d.year, 4) }
  else if code == "m" { __pad(d.month, 2) }
  else if code == "-m" { "" + d.month }
  else if code == "d" { __pad(d.day, 2) }
  else if code == "-d" { "" + d.day }
  else if code == "H" { __pad(d.hour, 2) }
  else if code == "-H" { "" + d.hour }
  else if code == "I" { __pad(if d.hour % 12 == 0 { 12 } else { d.hour % 12 }, 2) }
  else if code == "-I" { "" + (if d.hour % 12 == 0 { 12 } else { d.hour % 12 }) }
  else if code == "p" { if d.hour < 12 { "AM" } else { "PM" } }
  else if code == "M" { __pad(d.minute, 2) }
  else if code == "S" { __pad(d.second, 2) }
  else if code == "3f" { __pad(d.millisecond, 3) }
  else if code == "B" { __month_name(d.month) }
  else if code == "b" { __month_name(d.month).slice(0, 3) }
  else if code == "A" { __weekday_name(d.weekday) }
  else if code == "a" { __weekday_name(d.weekday).slice(0, 3) }
  else if code == "z" { __offset_text(d.offset, false) }
  else if code == ":z" { __offset_text(d.offset, true) }
  else if code == "%" { "%" }
  else {
    __stop("unknown format code `%" + code + "`")
    ""
  }

// Reading a format: the text so far, and a code begun (`%`, or `%-`, `%:`, `%3`).
struct Formatting { parts: [string], code: string }

f __render(d: DateTime, pattern: string): string = {
  let done = for c in pattern.chars() |Formatting { parts: [], code: "" }| |out| {
    let code = out.code
    if code == "" {
      if c == "%" { Formatting { parts: out.parts, code: "%" } }
      else { Formatting { parts: out.parts.push(c), code: "" } }
    }
    else if code == "%" && (c == "-" || c == ":" || c == "3") { Formatting { parts: out.parts, code: code + c } }
    else { Formatting { parts: out.parts.push(__code(d, code.slice(1) + c)), code: "" } }
  }
  if done.code != "" { __stop("a format can't end with `" + done.code + "`") }
  done.parts.join("")
}

pub trait Calendar {
  f format(self, pattern: string): string;
  f to_iso(self): string;
  f to_utc(self): DateTime;
  f to_local(self): DateTime;
  f in_offset(self, offset: i32): DateTime;
}

// RFC 3339, with milliseconds and the offset (`Z` for UTC).
f __iso(d: DateTime): string = {
  let year = if d.year >= 0 && d.year <= 9999 { __pad(d.year, 4) }
    else { (if d.year < 0 { "-" } else { "+" }) + __pad(if d.year < 0 { 0 - d.year } else { d.year }, 6) }
  year + __render(d, "-%m-%dT%H:%M:%S.%3f") + (if d.offset == 0 { "Z" } else { __offset_text(d.offset, true) })
}

// (Each method is a function of a `DateTime`, whose type its body then knows.)
impl Calendar for DateTime {
  // The date and time as `pattern` says, with `strftime`'s codes (see the reference).
  f format(self, pattern: string) = __render(self, pattern)

  // RFC 3339, with milliseconds and the offset (`Z` for UTC): what `DateTime::parse` reads
  // back as the same instant, at the same offset.
  f to_iso(self) = __iso(self)

  // The same instant in UTC, where the program runs, or at another offset.
  f to_utc(self) = __DateTime__utc(self.ms)
  f to_local(self) = __DateTime__local(self.ms)
  f in_offset(self, offset: i32) = __DateTime__at(self.ms, offset)
}
"#;

/// `__time_sleep(ms)`: a task, of what `net`'s leaves give, though none of it means
/// anything.
fn sleep_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

/// `__time_now()`: whole milliseconds since 1970 began.
fn now_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::number())),
  }
}

/// `__time_within(ms, task)`: a task that ends when `task` does (`ok`), or after `ms`
/// milliseconds with `task` cancelled.
fn within_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::number(), Ty::Generic],
    ret: Some(Box::new(crate::net::outcome())),
  }
}

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "time",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__time_sleep",
      backends: BackendSet::ALL,
      signature: sleep_ty,
    },
    ExternalDescriptor {
      name: "__time_now",
      backends: BackendSet::ALL,
      signature: now_ty,
    },
    ExternalDescriptor {
      name: "__time_within",
      backends: BackendSet::ALL,
      signature: within_ty,
    },
    ExternalDescriptor {
      name: "__time_offset",
      backends: BackendSet::ALL,
      signature: offset_ty,
    },
    ExternalDescriptor {
      name: "__time_monotonic",
      backends: BackendSet::ALL,
      signature: monotonic_ty,
    },
  ],
};

/// `__time_offset(ms)`: the system's offset from UTC at the instant `ms`, in minutes east of
/// it, cut toward 0 to whole minutes.
fn offset_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::f64()],
    ret: Some(Box::new(Ty::f64())),
  }
}

/// `__time_monotonic()`: milliseconds, with a fraction, on a clock that never goes back.
fn monotonic_ty() -> Ty {
  Ty::Function {
    params: vec![],
    ret: Some(Box::new(Ty::f64())),
  }
}
