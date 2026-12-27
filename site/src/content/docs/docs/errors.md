---
title: Errors
description: Result, Option and the ? operator.
---

A function that can fail says so in its type: it gives a `Result`. The caller then
decides what to do about a failure, or passes it on with `?`.

## `Result` and `Option`

Every program has two generic enums without importing anything, from the
[prelude](../reference/prelude/):

```duckstruct
enum Result<T, E> { Ok { value: T }, Err { error: E } }
enum Option<T> { Some { value: T }, None }
```

A `Result` is either a value or an error; an `Option` is a value or nothing. Handle one
with `match`:

```duckstruct
enum ParseError { Empty, NotADigit { text: string } }

f digit(s: string): Result<number, ParseError> {
  if s == "" { Result::Err { error: ParseError::Empty } }
  else if s == "1" { Result::Ok { value: 1 } }
  else { Result::Err { error: ParseError::NotADigit { text: s } } }
}

match digit("x") {
  Result::Ok { value } => print(value),
  Result::Err { error: ParseError::NotADigit { text } } => print(text + " isn't a digit"),
  Result::Err { error } => print("couldn't read it"),
}
```

A part of a pattern can name a variant, as `error: ParseError::NotADigit { text }` does
here: the case matches only that error.

## Passing errors on with `?`

`x?` is the `Ok` value of `x`, or else it returns the `Err` from the function straight
away:

```duckstruct
enum ParseError { Empty, NotADigit { text: string } }

f digit(s: string): Result<number, ParseError> =
  if s == "1" { Result::Ok { value: 1 } } else { Result::Err { error: ParseError::Empty } }

f sum(a, b) = digit(a)? + digit(b)?

// An annotation states what callers get.
f total(a, b): Result<number, ParseError> = digit(a)? + digit(b)?

match sum("1", "1") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print("no sum"),
}
```

A function that uses `?` gives a `Result` itself: its value wrapped in `Ok`, and as its
error any error its `?`s can return. `sum` gives `Result<number, ParseError>`; with a
second kind of error it would be `Result<number, ParseError | TooBig>`.

`?` chains, so a value can be taken apart step by step: `load(p).await?.trim()`.

`?` leaves the function there and then, so a `conn.close()` further down never runs. Open
things that need closing in a [`with let`](../syntax/#closing-what-you-open-with-let), which
closes them on the way out.

On an `Option`, `?` gives the `Some` value or returns `None`, and the function gives an
`Option`. One function can't use `?` on both.

`?` is a guard for errors: it gives up when there's an error to pass on. To give up
with an ordinary value instead, use a [guard](../syntax/#guards):
`let Result::Ok { value } = parse(input) else { 0 }`.

## Error messages

The built-in `Error` trait gives an error a message:

```duckstruct nocheck
trait Error { f message(self): string }
```

Implement it for your error types. An `impl` for an enum covers every variant:

```duckstruct
enum ParseError { Empty, NotADigit { text: string } }

impl Error for ParseError {
  f message(self) = match self {
    ParseError::Empty => "nothing to parse",
    ParseError::NotADigit { text } => "not a digit: " + text,
  }
}

f digit(s: string): Result<number, ParseError> =
  if s == "1" { Result::Ok { value: 1 } } else { Result::Err { error: ParseError::NotADigit { text: s } } }

print(digit("1")?)
```

At the top level of a program, `?` on an `Err` prints its error's `message()` and ends
the program with status 1, after anything already printed. So a short script can use `?`
freely and still fail cleanly. The error must implement `Error` for this. (A page has no
status: see what stopping is [there](../cli/#in-a-page).)

## Ignoring a result

A `Result` nobody looks at is a warning, since its error would go unnoticed:

```duckstruct
f check(n: number): Result<number, string> =
  if n > 0 { Result::Ok { value: n } } else { Result::Err { error: "not positive" } }

check(2)          // warning: this `Result` is never looked at
let _ = check(2)  // fine: ignored on purpose
```

Bugs in the program, such as an [array index out of range](../core-types/#arrays),
still stop it rather than giving an error value.

## Where a program stopped

A native program that stops on a bug says where, then the functions it was in, innermost
first:

```text
index 10 is out of range: the array's length is 4
  at src/main.ds:16:37
backtrace:
  in search (6 calls)
  in the top level
```

The `at` line is the expression that failed, as line and column: the index, the division,
the map lookup. It's there in every native build, debug info or not, for a failure in the
program's own files and modules. A failure inside the standard library has none, as its line
there isn't where the bug is: its message names the function the program called
(`compress::Gzip::compress takes a level from 0 to 9, not 10`), and the backtrace has the
calls. A failed [`assert`](../testing/) has its own `at` line, and a `?` at the top level
prints only its error's message.

In the backtrace, a recursion takes one line, with how deep it went. The function that
failed is always the first. One further out that the compiler inlined into its caller has
no frame of its own, so it shows as that caller. A program that stops at its top level has
no backtrace, and neither does a [test](../testing/) that fails in its own body.

A program built [with debug info](../cli/#debugging) on Linux says where each frame was,
which is where it called the frame before it, and the functions inlined into a frame show
as frames of their own:

```text
index 10 is out of range: the array's length is 4
  at src/main.ds:16:37
backtrace:
  in item
  in search at src/main.ds:20:19
  in search at src/main.ds:20:42 (5 calls)
  in a closure at src/main.ds:24:19
  in the top level at src/main.ds:25:7
```

The first frame has no place of its own: it's the `at` line. A recursion takes one line for
each place it calls from. A frame in the standard library says where in its source, written
beside the program (`std/json.ds`, under `index-sources/`). A program that waited (`.await`)
was resumed by the loop that runs its tasks, so its top level has no place.

The JavaScript build prints only the message: the browser's developer tools show where.
