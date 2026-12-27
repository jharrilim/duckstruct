---
title: Prelude
description: What every program has without a use.
tableOfContents:
  maxHeadingLevel: 4
---

Every program has these without a `use`: two functions, the types that say a value may not be
there or something may fail, and the methods of strings, bytes, arrays, maps and sets.

**Backends:** both.

```duckstruct
f half(n: number) = if n % 2 == 0 { Result::Ok { value: n / 2 } } else { Result::Err { error: "odd" } }

print("hello")                  // hello
print(from_code(233))           // é
print(half(10))                 // Result::Ok { value: 5 }
print([1, 2].get(5))            // Option::None
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`from_code`](#from_code) | Returns the character with code point `n`. |
| [`print`](#print) | Writes a value on its own line. |

### Types

| Name | Description |
| --- | --- |
| [`Add`](#add) | Gives a type `+`. |
| [`Compare`](#compare) | Gives a type `<`, `<=`, `>` and `>=`. |
| [`Div`](#div) | Gives a type `/`. |
| [`Error`](#error) | Lets an error describe itself. |
| [`Mul`](#mul) | Gives a type `*`. |
| [`Neg`](#neg) | Gives a type `-` before a value. |
| [`Option`](#option) | Holds a value that may not be there. |
| [`Rem`](#rem) | Gives a type `%`. |
| [`Result`](#result) | Holds the value of something that can fail, or what went wrong. |
| [`Set`](#set) | Holds values each once. |
| [`Sub`](#sub) | Gives a type `-` between two values. |
| [`TextError`](#texterror) | Says where bytes stop being UTF-8 text. |
| [`ToString`](#tostring) | Says how a type is written. |

## Functions

### `from_code`

```duckstruct nocheck
f from_code(n: number): string
```

Returns the character with code point `n`. It's the other way from a string's
[`code()`](../strings/#code): `from_code(233)` is `"é"`. See
[`from_code`](../strings/#from_code) on the Strings page.

### `print`

```duckstruct nocheck
f print(x)
```

Writes a value on its own line. It returns no value, so its result can't be used.

Numbers are written the way JavaScript writes them (`3.5`, `120`, `0.30000000000000004`),
with either backend, and anything that isn't a number, a string or a boolean as it's written
in a program, or as its [`ToString`](#tostring) says: see [Printing](../../syntax/#printing). It doesn't take
[bytes](../bytes/#things-bytes-dont-do).

```duckstruct
print("hello")   // hello
print(1 + 2)     // 3
print(0.1 + 0.2) // 0.30000000000000004
```

## Types

### `Add`

```duckstruct nocheck
trait Add { f add(self, other) }
```

Gives a type `+`.

Where `a`'s type implements it, `a + b` is `a.add(b)`. See [Operators](#operators).

#### `Add.add`

```duckstruct nocheck
f add(self, other)
```

Returns what `self + other` is, which can be of any type.

```duckstruct
struct Point { x: number, y: number }

impl Add for Point {
  f add(self, other: Point) = Point { x: self.x + other.x, y: self.y + other.y }
}

print(Point { x: 1, y: 2 } + Point { x: 3, y: 4 })   // Point { x: 4, y: 6 }
```

### `Compare`

```duckstruct nocheck
trait Compare { f compare(self, other): i32 }
```

Gives a type `<`, `<=`, `>` and `>=`.

Where `a`'s type implements it, `a < b` is `a.compare(b) < 0`, and so on for the others. `==` and
`!=` don't go by it: they compare what two values hold. See [Operators](#operators).

#### `Compare.compare`

```duckstruct nocheck
f compare(self, other): i32
```

Returns a number below 0 when `self` comes before `other`, 0 when neither does, and a number
above 0 when it comes after.

```duckstruct
struct Version { major: i32, minor: i32 }

impl Compare for Version {
  f compare(self, other: Version) =
    if self.major != other.major { self.major - other.major } else { self.minor - other.minor }
}

print(Version { major: 1, minor: 9 } < Version { major: 2, minor: 0 })   // true
```

### `Div`

```duckstruct nocheck
trait Div { f div(self, other) }
```

Gives a type `/`.

Where `a`'s type implements it, `a / b` is `a.div(b)`. See [Operators](#operators).

#### `Div.div`

```duckstruct nocheck
f div(self, other)
```

Returns what `self / other` is, which can be of any type.

```duckstruct
struct Path { text: string }

impl Div for Path { f div(self, part: string) = Path { text: self.text + "/" + part } }

print(Path { text: "usr" } / "local" / "bin")   // Path { text: "usr/local/bin" }
```

### `Error`

```duckstruct nocheck
trait Error { f message(self): string }
```

Lets an error describe itself.

When `?` at the top level of a program meets an `Err` whose error implements `Error`, the
program stops with its message. [`TextError`](#texterror),
[`FileError`](../file/#fileerror), [`NetError`](../net/#neterror),
[`HttpError`](../http/#httperror), [`WebSocketError`](../websocket/#websocketerror) and
[`SqliteError`](../sqlite/#sqliteerror) implement it.

#### `Error.message`

```duckstruct nocheck
f message(self): string
```

Returns what went wrong, as a sentence.

### `Mul`

```duckstruct nocheck
trait Mul { f mul(self, other) }
```

Gives a type `*`.

Where `a`'s type implements it, `a * b` is `a.mul(b)`. See [Operators](#operators).

#### `Mul.mul`

```duckstruct nocheck
f mul(self, other)
```

Returns what `self * other` is, which can be of any type.

```duckstruct
struct Point { x: number, y: number }

impl Mul for Point { f mul(self, by: number) = Point { x: self.x * by, y: self.y * by } }

print(Point { x: 1, y: 2 } * 3)   // Point { x: 3, y: 6 }
```

### `Neg`

```duckstruct nocheck
trait Neg { f neg(self) }
```

Gives a type `-` before a value.

Where `a`'s type implements it, `-a` is `a.neg()`. See [Operators](#operators).

#### `Neg.neg`

```duckstruct nocheck
f neg(self)
```

Returns what `-self` is, which can be of any type.

```duckstruct
struct Point { x: number, y: number }

impl Neg for Point { f neg(self) = Point { x: -self.x, y: -self.y } }

print(-Point { x: 1, y: 2 })   // Point { x: -1, y: -2 }
```

### `Option`

```duckstruct nocheck
enum Option<T> { Some { value: T }, None }
```

Holds a value that may not be there.

It's `Some` with the value, or `None`.

It's what [`xs.get(i)`](../arrays/#get), [`xs.find(keep)`](../arrays/#find) and a map's
[`get`](../maps/#get) return, among others. See [Errors](../../errors/) for taking one apart.

```duckstruct
f describe(o: Option<number>) = match o {
  Option::Some { value } => "got " + value,
  Option::None => "nothing",
}

print(describe([10, 20].get(1)))   // got 20
print(describe([10, 20].get(5)))   // nothing
```

#### `Option.expect`

```duckstruct nocheck
f expect(self, why: string): T
```

Returns the value there is.

**Stops the program** when it's `None`, with `why` as the message. It's for what's always there
unless the program is wrong. Use a `match` for what may well be missing.

```duckstruct
let ports = ["http": 80, "https": 443]
print(ports.get("https").expect("no port for https"))   // 443
```

### `Rem`

```duckstruct nocheck
trait Rem { f rem(self, other) }
```

Gives a type `%`.

Where `a`'s type implements it, `a % b` is `a.rem(b)`. See [Operators](#operators).

#### `Rem.rem`

```duckstruct nocheck
f rem(self, other)
```

Returns what `self % other` is, which can be of any type.

```duckstruct
struct Money { cents: i64 }

impl Rem for Money { f rem(self, by: i64) = self.cents % by }

print(Money { cents: 1250 } % 100)   // 50
```

### `Result`

```duckstruct nocheck
enum Result<T, E> { Ok { value: T }, Err { error: E } }
```

Holds the value of something that can fail, or what went wrong.

It's `Ok` with the value, or `Err` with the error.

It's what [`read`](../file/) and bytes' [`to_text`](../bytes/#to_text) return, among others.
`?` passes an `Err` on; see [Errors](../../errors/).

```duckstruct
match b"caf\xc3".to_text() {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),
}
// not UTF-8: the character at byte 3 (195) isn't valid
```

### `Set`

```duckstruct nocheck
struct Set<T> { ... }
```

Holds values each once.

See [Sets](../sets/). [`xs.to_set()`](../arrays/#to_set) or
[`Set::of(xs)`](../sets/#setof) makes one from an array, and [`Set::empty()`](../sets/#setempty)
an empty one.

### `Sub`

```duckstruct nocheck
trait Sub { f sub(self, other) }
```

Gives a type `-` between two values.

Where `a`'s type implements it, `a - b` is `a.sub(b)`. See [Operators](#operators).

#### `Sub.sub`

```duckstruct nocheck
f sub(self, other)
```

Returns what `self - other` is, which can be of any type.

```duckstruct
struct Point { x: number, y: number }

impl Sub for Point {
  f sub(self, other: Point) = Point { x: self.x - other.x, y: self.y - other.y }
}

print(Point { x: 3, y: 4 } - Point { x: 1, y: 2 })   // Point { x: 2, y: 2 }
```

### `TextError`

```duckstruct nocheck
struct TextError { at: number, byte: number }  // where, and the byte there
```

Says where bytes stop being UTF-8 text.

It's what bytes' [`to_text()`](../bytes/#to_text) returns when they aren't. It implements [`Error`](#error). See [`TextError`](../bytes/#texterror) on
the Bytes page.

### `ToString`

```duckstruct nocheck
trait ToString {
  f to_string(self): string;
}
```

Says how a type is written.

[`print`](#print), a string's `${x}` and a failed [`assert`](../../testing/) write a struct or an
enum that implements it as its `to_string` says, also one inside an array, a map or another struct. Numbers,
strings and booleans implement it, and other built-in types can't.

#### `ToString.to_string`

```duckstruct nocheck
f to_string(self): string
```

Returns the value as text.

It can't put `self` itself in a string, which would call it again without end.

```duckstruct
struct Celsius { degrees: number }

impl ToString for Celsius { f to_string(self) = "${self.degrees}°C" }

let today = Celsius { degrees: 21 }
print(today)              // 21°C
print("it's ${today}")    // it's 21°C
print([today])            // [21°C]
```

## Notes

### Methods on built-in types

Strings, bytes, arrays, maps and sets have methods without a `use`: see
[Strings](../strings/), [Bytes](../bytes/), [Arrays](../arrays/), [Maps](../maps/) and
[Sets](../sets/). So do channels, which [`task`](../task/#channel-1)'s `channel` makes.

Numbers have methods too:

- [`to_fixed`](../strings/#numberto_fixed) and [`to_hex`](../strings/#numberto_hex), which
  write them as text.
- [`to_le_bytes`](../bytes/#numberto_le_bytes) and [`to_be_bytes`](../bytes/#numberto_be_bytes),
  which return their bytes, with bytes' `read_u32_le` and the rest to read them back: see
  [Numbers in bytes](../bytes/#numbers-in-bytes).
- `to_bits`, with `f64::from_bits` and `f32::from_bits` to turn bits back into a float: see
  [Number types](../../core-types/#number-types).

### Operators

`Add`, `Sub`, `Mul`, `Div`, `Rem`, `Neg` and `Compare` are for structs and enums. The left side's type
decides what an operator does, so `v * 2` needs `Mul` for `v`'s type, and nothing gives a number a
`2 * v`.

The built-in types that have an operator count as having its trait, so a
[type parameter](../../type-annotations/) can ask for one: `<T: Add>` takes numbers, strings, bytes and arrays,
`<T: Compare>` numbers and strings, and the others numbers.

See [Operators on your own types](../../functions-and-traits/#operators-on-your-own-types).

### Using your own

You can use any of the prelude's names for something of your own: a `struct Result` with
the score of a game, or an `Error` that isn't a trait. In that file the name means yours.
The prelude and the modules you use go on meaning the prelude's, so `json`, `file` and
the rest work as before. `NetError` and the other names a module adds are the same.

What the file can't do is name the prelude's:

- **With your own `Option`,** the methods that return the prelude's aren't there, as you
  couldn't take what they return apart: `xs.get(i)`, `xs.find(keep)`, `xs.position(keep)`
  and the other methods of their traits (`any`, `all`), `xs.first()`, `xs.last()`,
  `xs.min_by(key)`, `xs.max_by(key)`, `s.to_number()`,
  `s.strip_prefix(t)`, `s.strip_suffix(t)`, a map's `m.get(k)`, and a channel's `send`,
  `recv` and `close`. Yours doesn't have [`expect`](#optionexpect) either. With your own
  `Result`, `b.to_text()` isn't.
- **With your own `Result`,** `match` can't take apart what `parse(text)` returns, say, but
  `?` works on it.
- **With your own `Error`,** `?` at the top level of a program can't report your own error
  types, as they can't implement the prelude's `Error`.
- **With your own `Add`** or another operator's trait, no type in the file can be given that operator.

`?`, and a `for` loop that starts from its first element, also work with your own `Result`
or `Option` in that file if it has the prelude's variants and fields, such as
`enum Option { Some { value: number }, None }`.

An `Option`, `Result`, `TextError`, `Error` or operator's trait declared just as the prelude's is
the same as the prelude's, and changes nothing.

## See also

- [Errors](../../errors/): taking `Option` and `Result` apart, and `?`.
- [Printing](../../syntax/#printing): what `print` writes for each kind of value.
- [Strings](../strings/), [Bytes](../bytes/), [Arrays](../arrays/), [Maps](../maps/) and
  [Sets](../sets/): the methods they have without a `use`.
