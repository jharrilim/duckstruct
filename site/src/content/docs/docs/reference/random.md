---
title: random
description: Random bytes, UUIDs, numbers, choices and shuffles, and draws from the normal and exponential distributions, from the system's secure random source.
tableOfContents:
  maxHeadingLevel: 4
---

Random bytes, UUIDs, numbers, choices and shuffles, and draws from the normal and exponential
distributions, all from the system's secure random source.

```duckstruct nocheck
use random::{ bytes, uuid, int, float, choice, shuffle, normal, exponential }
```

**Backends:** both. `random` is a builtin module: `use random::...` means this one, not a
`random.ds` of your own.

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

## Index

### Functions

| Name | Description |
| --- | --- |
| [`bytes`](#bytes) | Returns `n` random bytes. |
| [`choice`](#choice) | Returns a random element of `xs`, or `Option::None` when `xs` is `[]`. |
| [`exponential`](#exponential) | Draws from the exponential distribution. |
| [`float`](#float) | Returns a random `f64` from 0 up to, not including, 1. |
| [`int`](#int) | Returns a random `i32` from `low` up to, not including, `high`. |
| [`normal`](#normal) | Draws from the normal distribution with the given mean and standard deviation. |
| [`shuffle`](#shuffle) | Returns a new array of `xs`'s elements in a random order, each order as likely. |
| [`uuid`](#uuid) | Returns a random version 4 UUID. |

## Functions

### `bytes`

```duckstruct nocheck
f bytes(n: i32): bytes
```

Returns `n` random bytes. `bytes(0)` is empty bytes.

They come from the same source as everything here, so they're fine for keys, salts, session
ids and tokens.

**Stops the program** when `n` is below 0.

### `choice`

```duckstruct nocheck
f choice<T>(xs: [T]): Option<T>
```

Returns a random element of `xs`, or `Option::None` when `xs` is `[]`.

Each element is as likely. An empty array returns `Option::None`, rather than stopping the
program, since an empty array is often what a program has.

### `exponential`

```duckstruct nocheck
f exponential(rate: f64 = 1.0): f64
```

Draws from the exponential distribution: the wait for the next event when `rate` come per unit
of time on average. The mean is `1 / rate`.

It's `-ln(1 - float()) / rate`: never negative, and never infinite, since `1 - float()` is
above 0.

**Stops the program** when `rate` isn't above 0.

```duckstruct
use random::{ exponential }

print(exponential(rate=2.0))           // a wait, when 2 come a minute: e.g. 0.31
```

### `float`

```duckstruct nocheck
f float(): f64
```

Returns a random `f64` from 0 up to, not including, 1.

It's a multiple of 2⁻⁵³, all of them as likely, so it's never 1 and every bit of the `f64` is
random.

### `int`

```duckstruct nocheck
f int(low: i32, high: i32): i32
```

Returns a random `i32` from `low` up to, not including, `high`, each as likely.

It leaves out `high`, as `low..high` does, so `int(0, xs.length())` is always a position in
`xs`. The draw is 32 bits, and those at the top that don't divide evenly by how many values
there are are drawn again.

**Stops the program** when `high` isn't above `low`: `int(5, 5)` has nothing to return.

### `normal`

```duckstruct nocheck
f normal(mean: f64 = 0.0, sd: f64 = 1.0): f64
```

Draws from the normal distribution with the given mean and standard deviation.

It's the Box-Muller transform of two `float()`s, using `ln`, `sqrt` and `cos`. An `sd` of 0
returns `mean`. To work with the distribution itself (its density, cumulative chance or
quantiles), see [`stats`](../stats/#distributions).

**Stops the program** when `sd` is below 0.

```duckstruct
use random::{ normal }

print(normal(mean=170.0, sd=8.0))      // a height: e.g. 176.4
```

### `shuffle`

```duckstruct nocheck
f shuffle<T>(xs: [T]): [T]
```

Returns a new array of `xs`'s elements in a random order, each order as likely. `xs` stays as
it was.

It's the Fisher-Yates shuffle.

### `uuid`

```duckstruct nocheck
f uuid(): string
```

Returns a random version 4 UUID, as [RFC 9562](https://www.rfc-editor.org/rfc/rfc9562)
writes it: 32 lowercase hex digits in groups of 8, 4, 4, 4 and 12, with 122 random bits. The
version digit (the 13th) is `4`, and the 17th is one of `8`, `9`, `a` or `b`.

## Notes

### Where it comes from

Everything comes from the system's secure random source: `getentropy` in a native program,
and `crypto.getRandomValues` in a page. That's what keys and salts need, and it's quick
enough for dice and shuffles too: a million `int` draws take about 0.03 s natively and 0.3 s
in a page.

Nothing can seed it, so a run can't be repeated. A program that wants the same "random"
values each time, for a test, can pass them in itself.

Nothing here is worked out when compiling: `int(1, 7)` is drawn each time it runs, and
`uuid() == uuid()` is `false`.

If the system can't give random bytes at all, which doesn't happen on any system duckstruct
builds for, the program stops and says so, rather than return values that aren't random.

## See also

- [`stats`](../stats/#distributions): the normal distribution's density, cumulative chance
  and quantiles.
- [`crypto`](../crypto/): hashing, signing and comparing secrets.
