---
title: time
description: What time it is, dates and times as people write them, waiting for a while, and giving up on a task that takes too long.
---

The `time` module is for waiting, for not waiting too long, for asking what time it is, and for
dates and times as people and other programs write them. It works with both backends.

```duckstruct
use time::{ sleep }

f countdown(from: number) = for n in 0..from |0| |done| {
  print(from - n)
  sleep(10).await
  done + 1
}

countdown(3).await   // 3, 2, 1, a hundredth of a second apart
print("lift off")
```

## `now`

`now()` gives the time as a number: how many milliseconds have passed since 1970 began, in
UTC. Take one from another to see how long something took:

```duckstruct
use time::{ now, sleep }

let start = now()
sleep(50).await
let took = now() - start
print(took >= 45 && took < 5000)   // true
```

- It's a whole number of milliseconds, the same as JavaScript's `Date.now()`. Divide by 1000
  for the seconds most other systems count in.
- It's the system's clock, which can be set, or corrected, while a program runs. So a later
  `now()` can be a little smaller than an earlier one. To wait, use `sleep` or `within`, which
  that doesn't affect in a native program.
- It's an ordinary call, with no `await`.

## `monotonic`

`monotonic()` reads a clock that never goes back, for measuring how long something takes:
milliseconds, with a fraction, since a moment that means nothing. Only the difference of two
readings means anything.

```duckstruct
use time::{ monotonic, sleep }

let start = monotonic()
sleep(20).await
let took = monotonic() - start
print(took >= 15.0)   // true
```

It's `CLOCK_MONOTONIC` in a native program and `performance.now()` in a page, which browsers
round to about a tenth of a millisecond. Setting the system's clock doesn't change it.

## Dates and times

A `DateTime` is an instant, what `now()` gives, as a calendar date and a clock time at some
offset from UTC.

```duckstruct
use time::{ now, DateTime }

let d = DateTime::utc(1797457643104)
print(d.year)                                   // 2026
print(d.format("%B %-d, %Y"))                   // December 16, 2026
print(d.format("%Y-%m-%dT%H:%M:%S"))            // 2026-12-16T21:47:23
print(d.to_iso())                               // 2026-12-16T21:47:23.104Z
print(DateTime::at(d.ms, -300).to_iso())        // 2026-12-16T16:47:23.104-05:00
print(DateTime::local(now()).year >= 2026)      // true
```

| Making one | Gives |
|---|---|
| `DateTime::local(ms)` | the instant `ms` where the program runs, at the system's offset from UTC then |
| `DateTime::utc(ms)` | the instant `ms` in UTC |
| `DateTime::at(ms, offset)` | the instant `ms` at `offset` minutes east of UTC (`-300` is `-05:00`) |
| `DateTime::parse(text)` | a `Result<DateTime, TimeError>`: the date and time ISO 8601 text writes |
| `DateTime::of(year, month, day, hour = 0, minute = 0, second = 0, millisecond = 0)` | a `Result<DateTime, TimeError>`: that local date and time |
| `DateTime::of_utc(...)` | the same, in UTC |

Its fields are `ms` (the instant, an `f64`), `offset` (minutes east of UTC), `year`, `month`
(1 to 12), `day`, `hour` (0 to 23), `minute`, `second`, `millisecond` and `weekday` (1 for
Monday to 7 for Sunday), all `i32`. Its methods:

| Method | Gives |
|---|---|
| `format(pattern)` | a `string`, as `pattern` says (below) |
| `to_iso()` | the RFC 3339 `string`, with milliseconds and the offset: `2026-12-16T21:47:23.104-05:00`, or `Z` for UTC |
| `to_local()`, `to_utc()`, `in_offset(offset)` | the same instant at another offset |

### Local time

The system's offset from UTC changes during the year where clocks change, so `local` asks for
the offset at the instant it's given, each time: a `DateTime::local` in July and one in
December can be an hour apart. In a page, it's the browser's time zone. An offset is a whole
number of minutes; offsets with seconds in them, as some places had before about 1940, are cut
toward 0, as JavaScript's `getTimezoneOffset` does.

Text without an offset, and `DateTime::of`, are local time. Where clocks go back and an hour
happens twice, it's the first; where they skip ahead past it, it's read with the offset from
before, so it comes out an hour later (`02:30` on the morning clocks go forward is `03:30`).
That's what JavaScript does too.

To store a time and read it back as the same instant anywhere, store `to_iso()`, which has the
offset in it.

### Formatting

`format` writes `pattern`, with each code in it replaced:

| Code | Gives | Example |
|---|---|---|
| `%Y` | the year, at least 4 digits | `2026` |
| `%m`, `%-m` | the month, 2 digits or as few as it needs | `03`, `3` |
| `%d`, `%-d` | the day | `07`, `7` |
| `%H`, `%-H` | the hour, 0 to 23 | `09`, `9` |
| `%I`, `%-I` | the hour, 1 to 12 | `09`, `9` |
| `%p` | `AM` or `PM` | `PM` |
| `%M` | the minute | `05` |
| `%S` | the second | `03` |
| `%3f` | the millisecond, 3 digits | `104` |
| `%B`, `%b` | the month's name, or its first three letters | `December`, `Dec` |
| `%A`, `%a` | the weekday's name, or its first three letters | `Wednesday`, `Wed` |
| `%z`, `%:z` | the offset | `-0500`, `-05:00` |
| `%%` | a `%` | `%` |

Names are in English. Any other code is a mistake in the program, which stops it, saying which
(`unknown format code %Q`). There are no time zones' names, such as `EST`: neither backend can
give them the same way.

### Parsing

`DateTime::parse` reads what ISO 8601 and RFC 3339 write, each part after the one before:

- the date, `YYYY-MM-DD` (or `+YYYYYY` and `-YYYYYY` for years past 9999 and before 0);
- then `T` (or `t`, or a space) and the time, `HH:MM`;
- then `:SS`;
- then a fraction of a second after `.` or `,`, 1 to 9 digits, of which the first 3 count;
- then `Z` (or `z`), or an offset `+HH:MM`, `-HH:MM`, `+HHMM` or `-HHMM`.

Without an offset, it's local time, and a date alone is local midnight. Each part is checked:
the month is 01 to 12, the day is in that month (February 29 only in leap years), the hour 00
to 23, and the minute and second 00 to 59 (leap seconds aren't read). Anything else gives a
`TimeError`, whose `message()` says what's wrong and at which character, counted from 0:

```duckstruct
use time::{ DateTime, TimeError }

f show(r: Result<DateTime, TimeError>) = match r {
  Result::Ok { value } => print(value.to_utc().to_iso()),
  Result::Err { error } => print(error.message()),
}

show(DateTime::parse("2026-12-16T21:47:23.5+05:30"))   // 2026-12-16T16:17:23.500Z
show(DateTime::parse("2026-02-29"))                    // the day must be from 01 to 28 in February 2026, not 29 at character 8
show(DateTime::parse("2026-12-16T21:47Zx"))            // unexpected `x` after the offset at character 17
```

Dates go from `-271821-04-20T00:00Z` to `+275760-09-13T00:00Z`, as JavaScript's do. A `ms`
outside them, or one that isn't a number, stops the program; text or parts outside them give a
`TimeError`. The calendar is the Gregorian one throughout, before 1582 too.

## `sleep`

`sleep(ms)` gives a [task](../../async/) that finishes `ms` milliseconds from now, and gives
nothing. Await it to wait; other tasks go on meanwhile:

```duckstruct
use time::{ sleep }

f after(ms: number, name: string) = {
  sleep(ms).await
  print(name)
}

// All three wait at the same time, so this takes 30 milliseconds and not 60.
[after(30, "third"), after(10, "first"), after(20, "second")].await
```

- It never finishes early, and can be late: a task goes on when the one that's running next
  waits.
- Timers due at the same time finish in the order they were started.
- `sleep(0)`, or less, finishes on the next turn, after the tasks that are ready now.
- The program runs until its last `sleep` is over, waited for or not.
- `sync sleep(ms)` stops everything for that long. In JavaScript that keeps the processor
  busy, and a page doesn't respond meanwhile.

## `within`

`within(ms, task)` waits for a task, but no longer than `ms` milliseconds. It gives a task of
a `Result`: `Ok` with the task's value, or `Err` with a `TookTooLong`, and then the task has
been **cancelled**.

```duckstruct
use time::{ sleep, within }

f cook(minutes: number) = {
  sleep(minutes * 10).await
  "${minutes} minutes"
}

for minutes in [1, 50] {
  match within(100, cook(minutes)).await {
    Result::Ok { value } => print(value),             // 1 minutes
    Result::Err { error } => print(error.message()),  // took longer than 100 ms
  }
}
```

`TookTooLong { ms }` implements `Error`. For a task that gives a `Result` of its own, use one
`?` for the time and one for the task: `within(2000, read(path)).await??`.

The task has to give a value. One that ends in `print(...)` doesn't; end it with another, such
as `true`.

### What cancelling does

- **The task stops at an `await`**: the one it's at, or the next one it comes to. Work that
  never waits can't be stopped.
- **What it opened with [`with let`](../../syntax/#closing-what-you-open-with-let) is closed**, before
  `within` gives its `Err`. Nothing else after that `await` runs, so use `with let` for
  anything that has to be closed or undone.
- **The tasks it started are cancelled too**, and close what they opened first.
- **A task it let go isn't**: `let _ = save(note)`, or a call on a line of its own. Nor is a
  task that was started elsewhere, even if it's waiting for it.

```duckstruct
use time::{ sleep, within }

struct Job { name: string }
trait Closes { f close(self); }
impl Closes for Job { f close(self) = print("stopped " + self.name) }

f work(name: string) = with let job = (Job { name }) {
  sleep(1000).await
  print("never printed")
  1
}
f both() = with let job = (Job { name: "both" }) {
  let parts = [work("left"), work("right")]
  parts.await
}

match within(20, both()).await {
  Result::Ok { value } => print("done"),
  Result::Err { error } => print(error.message()),
}
// stopped left
// stopped right
// stopped both
// took longer than 20 ms
```

**Waiting for a task that was cancelled** cancels the one that waits, as there's no value to
go on with. At the top level, the program ends with status 1 and says `waited for a task that
was cancelled`.

What becomes of something a cancelled task was waiting for, in a native program:

| Waiting for | What happens |
|---|---|
| `read`, `accept`, `receive` | The connection is as it was. What arrives later is there for the next one. |
| `write` | The same, if none of it has been sent. If some has, the connection can't be used again: later uses give `Closed`. |
| `connect` | The connection is closed. |
| a file | It can't be stopped once it has started, so a write may still happen. |

In a function called with `sync`, there are no tasks, so `within` has no limit to enforce: it
always gives `Ok`.
