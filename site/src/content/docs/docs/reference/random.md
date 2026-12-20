---
title: random
description: Random bytes, UUIDs, numbers, choices and shuffles, and draws from the normal and exponential distributions, from the system's secure random source.
---

```duckstruct nocheck
use random::{ bytes, uuid, int, float, choice, shuffle, normal, exponential }
```

`random` is a builtin module, on both backends: `use random::...` means this one, not a
`random.ds` of your own.

| Function | Gives |
| --- | --- |
| `bytes(n)` | `n` random `bytes` |
| `uuid()` | a random version 4 UUID, as a `string` |
| `int(low, high)` | a random `i32` from `low` up to, not including, `high` |
| `float()` | a random `f64` from 0 up to, not including, 1 |
| `choice(xs)` | an `Option`: a random element of the array `xs`, or `None` when it's empty |
| `shuffle(xs)` | a new array of `xs`'s elements in a random order |
| `normal(mean, sd)` | a random `f64` from the normal distribution; `mean` and `sd` are optional, 0 and 1 by default |
| `exponential(rate)` | a random `f64` from the exponential distribution: the wait for the next event when `rate` come per unit of time on average; `rate` is optional, 1 by default |

```duckstruct
use random::{ bytes, uuid, int, float, choice, shuffle }

let salt = bytes(16)
print(salt.to_hex())                   // e.g. 9f2c4e0b7a1d83f6c5e2b9a04d7f1e38
print(uuid())                          // e.g. 3b241101-e2bb-4255-8caf-4136c566a962
print(int(1, 7))                       // a die: e.g. 4
print(float() < 0.1)                   // true one time in ten
print(choice(["red", "green"]))        // e.g. Option::Some { value: "green" }
print(shuffle([1, 2, 3, 4]))           // e.g. [3, 1, 4, 2]
```

```duckstruct
use random::{ normal, exponential }

print(normal(mean=170.0, sd=8.0))      // a height: e.g. 176.4
print(exponential(rate=2.0))           // a wait, when 2 come a minute: e.g. 0.31
```

## Where it comes from

Everything comes from the system's secure random source: `getentropy` in a native program,
and `crypto.getRandomValues` in a page. That's what keys and salts need, so `bytes` and
`uuid` are fine for session ids, tokens and secrets, and the same source is quick enough for
dice and shuffles: a million `int` draws take about 0.03 s natively and 0.3 s in a page.

Nothing can seed it, so a run can't be repeated. A program that wants the same "random"
values each time, for a test, can pass them in itself.

Nothing here is worked out when compiling: `int(1, 7)` is drawn each time it runs, and
`uuid() == uuid()` is `false`.

## Exact rules

- **`int(low, high)`** leaves out `high`, as `low..high` does, so `int(0, xs.length())` is
  always a position in `xs`. Every value is as likely: the draw is 32 bits, and those at the
  top that don't divide evenly by how many values there are are drawn again. `high` must be
  above `low`; `int(5, 5)` has nothing to give, and stops the program, saying so.
- **`float()`** is a multiple of 2⁻⁵³, all of them as likely, so it's never 1 and every bit
  of the `f64` is random.
- **`bytes(n)`** with `n` below 0 stops the program. `bytes(0)` is empty bytes.
- **`uuid()`** is [RFC 9562](https://www.rfc-editor.org/rfc/rfc9562)'s version 4: 32
  lowercase hex digits in groups of 8, 4, 4, 4 and 12, with 122 random bits. The version
  digit (the 13th) is `4`, and the 17th is one of `8`, `9`, `a` or `b`.
- **`choice(xs)`** is `None` for `[]`, since an empty array is often what a program has.
- **`shuffle(xs)`** is the Fisher-Yates shuffle: each order is as likely. It gives a new
  array, and `xs` stays as it was.
- **`normal(mean, sd)`** is the Box-Muller transform of two `float()`s, using `ln`, `sqrt`
  and `cos`. A standard deviation below 0 stops the program; 0 gives `mean`. To work with
  the distribution itself (its density, cumulative chance or quantiles), see
  [`stats`](../stats/#distributions).
- **`exponential(rate)`** is `-ln(1 - float()) / rate`: never negative, and never infinite,
  since `1 - float()` is above 0. The mean is `1 / rate`. A `rate` that isn't above 0 stops
  the program.

If the system can't give random bytes at all, which doesn't happen on any system duckstruct
builds for, the program stops and says so, rather than give values that aren't random.
