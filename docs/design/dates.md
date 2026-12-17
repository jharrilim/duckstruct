# Dates and times: `DateTime`, and `monotonic`

Status: built.

Asked for in [jharrilim/duckstruct#11](https://github.com/jharrilim/duckstruct/issues/11):
`time::now()` gave milliseconds since 1970, and a program had nothing to turn that into a
date a person reads, or to read one back, short of running `date`. A comment there asked for
a clock that never goes back. The user docs are the `time` page,
`site/src/content/docs/docs/reference/time.md`.

## The API

```duckstruct nocheck
use time::{ now, monotonic, DateTime, TimeError }

DateTime::local(ms) / DateTime::utc(ms) / DateTime::at(ms, offset)
DateTime::parse(text): Result<DateTime, TimeError>          // ISO 8601 / RFC 3339
DateTime::of(year, month, day, hour = 0, ...) and of_utc     // Result too
d.year, d.month, d.day, d.hour, d.minute, d.second, d.millisecond, d.weekday, d.offset, d.ms
d.format("%B %-d, %Y"), d.to_iso(), d.to_local(), d.to_utc(), d.in_offset(minutes)
monotonic(): f64
```

## Decisions

- **The local offset is asked for each instant, never kept.** The issue suggested an
  `Offset::local()` value; but a zone's offset changes with the date (DST), so a value taken
  once would be wrong for other instants. `DateTime::local(ms)` asks for the offset at `ms`:
  natively `localtime_r`'s `tm_gmtoff`, and in JavaScript `getTimezoneOffset()`.
- **Offsets are whole minutes, cut toward 0.** That's what `getTimezoneOffset` gives, and
  natively the seconds are divided away the same way, so both backends agree even for the
  local mean times with seconds that some zones had before about 1940 (JavaScript's `Date`
  constructor alone uses the seconds there).
- **Text without an offset, and `of`, are local time,** as ISO 8601 says and JavaScript does,
  so a program reads back the local timestamps it wrote. Where clocks go back, the first of the
  two instants; where they skip ahead, the offset from before the change, so a moment later.
  Both are JavaScript's rules (ECMA-262's `UTC(t)`), worked out from the offsets a day either
  side and checked at each candidate, so no backend's own conversion of local time is used.
  `to_iso()` writes the offset, and the docs say to store that.
- **Everything else is the module's own duckstruct.** The calendar (Howard Hinnant's
  `days_from_civil` and `civil_from_days`, proleptic Gregorian), formatting and parsing don't
  touch the C library's or the engine's date code, so both backends give the same text for
  the same instant. A test against JavaScript's `Date` over 4,300 instants and wall times in 7
  zones (New York, London, Lord Howe, Kolkata, Chatham, St John's, UTC) matched on every
  instant, and native output matched JavaScript's on every line.
- **The range is JavaScript's:** 8.64e15 ms either side of 1970. A `ms` outside it stops the
  program (as a bad argument does); text or parts outside it are a `TimeError`. Years past
  9999 or before 0 are written and read as `+YYYYYY` / `-YYYYYY`, so `to_iso()` always reads
  back.
- **`format` is a small `strftime`:** the codes a log line or a sentence needs, English names,
  `%-d` and friends for no padding, `%3f` for milliseconds, `%:z`. An unknown code stops the
  program, naming it: it's a mistake in the program, and writing it out would hide a typo. No
  zone names (`%Z`): neither backend can give the same ones.
- **`parse` reads ISO 8601 / RFC 3339 only,** strictly: each field's range, the day in its
  month, `T`, `t` or a space, `.` or `,` before 1 to 9 digits of a fraction (the first 3
  kept), `Z`, `z`, `+HH:MM` or `+HHMM`. No leap seconds. `TimeError { reason, at }` says
  where, like `Base64Error`.
- **`monotonic()` has a fraction:** `CLOCK_MONOTONIC` natively (1 on Linux, 6 on macOS; the
  backend builds for the machine it runs on), `performance.now()` in a page. Short things are
  what it's for, and whole milliseconds would hide them.
- **Methods delegate to typed functions.** In the module's `impl`, `"a" + __render(self, ...)`
  reached the JavaScript generator as an unreported type error; each method calls a function
  of a `DateTime` instead. (A separate fix for the checker is noted as its own task.)
- **Errors name `DateTime::parse`, not `__DateTime__parse`.** The checker's "this argument
  doesn't fit" message now writes a standard library type's function as it's called, which
  fixes `Regex::compile`'s too.

## Later

- Parsing with a pattern (`strptime`), when something needs to read dates that aren't ISO.
- Calendar arithmetic (adding a month), and named zones other than the system's.
- `now()` as an `i64`, if `number` ever stops being the right type for it.
