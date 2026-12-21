# Data formats: CSV, hex, base32 and TOML

Status: `csv`, `hex`, `base32` and `toml` built, on both backends (issue #55). YAML and XML
aren't planned yet.

## Goal

`json` reads and writes JSON, into `Json` and into a program's own types. A program also
meets spreadsheet exports (CSV), hashes and keys written in hex, one-time password secrets in
base32, and configuration files in TOML, and had to read each by hand. Each is a small spec, and is in Go's standard
library.

```duckstruct nocheck
use csv
use hex
use base32
use toml
```

## What you'd write

| | What it does |
|---|---|
| `csv::parse(text, separator = ",")` | `Result<[[string]], CsvError>`: the rows, each a list of its fields |
| `csv::records(text, separator = ",")` | `Result<[Json], CsvError>`: the rows after the header, as objects named by it |
| `csv::write(rows, separator = ",")` | the rows as CSV text |
| `hex::encode(data)`, `hex::decode(text)` | two digits for each byte, and back (`HexError`) |
| `base32::encode(data, padding = true)`, `base32::decode(text)` | RFC 4648's base32, and back (`Base32Error`) |
| `toml::parse(text)` | `Result<Json, TomlError>`: TOML 1.0, read into a `Json` object |
| `toml::stringify(value)` | `Result<string, TomlError>`: a `Json` object written as TOML |

## Decisions

### 1. Duckstruct, with no leaves

Each module is Duckstruct source, as `flags` is, so both backends run the same code and give
the same answers and errors. None needs anything the language lacks: CSV is read over the
text's bytes, hex and base32 work on character codes (`code()`) and small integers.

### 2. CSV is read over bytes

The separator and the quote are one byte each, and no byte of a character of more than one
byte is an ASCII byte, so reading the text's UTF-8 bytes finds every separator, quote and
line break, and a field's bytes are always whole characters. Positions are O(1) and a field
is one `slice` of the bytes, rather than a string built a character at a time. The reader is
a loop over the bytes with a small state (0 at a field's start, 1 in a field without quotes,
2 in quotes, 3 just after a quote in quotes), which takes the state apart before building the
next, so its arrays grow in place. 3.4 MB of CSV reads in under 0.1 s natively.

### 3. Strict where a guess would be wrong

RFC 4180 leaves some text undefined. A quote in a field that doesn't start with one, and text
after the quote that ends one, are errors with the line and column, as in Go's `encoding/csv`
(without its `LazyQuotes`): reading them as something would hide a broken file. What's
common and harmless is accepted: `\n`, `\r\n` or `\r` line ends, a byte order mark, blank
lines (skipped, as Go does), rows of different lengths.

### 4. `records` keeps strings

CSV says nothing of what a field is. `records` gives each as a `Json::String`, so
`Type::from_json` reads a record into a struct of strings, and the program converts the rest.
Guessing types (`007` as `7`, `1e5` as a number, `true` as a boolean) would lose data in the
cases that matter. Reading fields by a struct's own types would need the compiler to give
`from_json` a CSV mode, and isn't done.

### 5. Mistakes in the program stop it

A separator that's a quote, a line break, or more than one byte isn't something the text can
fix: `csv` `__stop`s the program with a message, as `flags` does for a flag declared twice.

### 6. hex and base32 are as forgiving as base64

`hex::decode` and `base32::decode` skip whitespace, as `base64::decode` does, so a dump or a
secret shown in groups decodes as it is. base32 reads either case (secrets are often written
in lowercase) and padding left out, but padding that's there must be all of it, and bits left
over in the last character must be 0, so each bytes value has one encoding.

### 7. TOML is read into a `Json`

A program reads its settings as it reads JSON: `Config::from_json(toml::parse(text)?)`. That
reuses `from_json`'s rules (a missing field is `Option::None`, a number fits the field's type
or is an error) rather than a second set. What `Json` can't hold is handled so nothing is
lost silently:
- An integer must be exact in a `Json::Number` (|n| < 2^53): a bigger one is an error, not a
  number close to it.
- A date or time is a `Json::String`, as RFC 3339 writes it (`T` and `Z` in capitals). It's
  checked as TOML requires (no 30 February), and a program that wants more parses the string.
- An integer and a float are both a number, so `1.0` reads as `1`.

`stringify` writes a `Json` object back: objects as `[tables]`, arrays of objects as
`[[arrays of tables]]`, and a table's other values before its tables, as TOML needs. TOML has
no null, so a null field is left out (which `from_json` reads back as `Option::None`), and a
null in an array is an error, as leaving it out would move what comes after it.

### 8. TOML is read over bytes, and built at the end

As with CSV, the reader works on the text's bytes, by recursive descent: each part (a key, a
string, a value, an array, an inline table) returns what it read and where reading goes on,
or an error and the byte it's at. The line and column are worked out from that byte only
when there's an error.

TOML forbids defining a key or table twice, with rules that depend on how each table was
made. The reader keeps, by each table's and value's path, what made it:
- a `[header]`;
- a table made for one below it (`[a.b]` makes `a`), which a later `[a]` may still define;
- a dotted key;
- a value;
- an array of tables.

Paths below an array of tables say which of its tables they're in, so `[[a]]` then `[a.b]`
twice is fine. Every check is then a lookup.

The document is kept as maps until the end, when the `Json` is built once:
- what made each path;
- each table's keys in order;
- each value.

Building the `Json` as it went rebuilt a table's fields for every key, and grew arrays held
in maps, which copies them. Both are quadratic; the maps are not. The reader also takes its
state apart before changing the document, so the maps are changed in place rather than
copied. 550 KB of TOML is read and written back in 0.15 s natively.

### 9. A checker fix this needed

The reader's functions call each other: a value can be an array, whose items are values. A
call back into a function whose body was still being checked gave a type that wasn't known,
even when the function declares its result. Reading a field of that result then made it an
object with only that field. It now gives the declared result: `Later` (the function being
checked) holds the resolved annotation while its body is checked
(`tests/programs/recursive_call_checked_ahead.ds`).

## Tests

- `tests/programs/csv_hex_base32.ds`, on both backends:
  - hex both ways, in either case, with whitespace, and its errors;
  - base32's RFC 4648 vectors with and without padding, round trips, lowercase and
    whitespace, and each error;
  - CSV with `\r\n`, quotes holding separators, line breaks and `""`, a byte order mark,
    blank lines, characters of more than one byte, other separators, each error with its
    line and column, `records` with a row that doesn't fit its header, and `write` read back.
- `tests/programs/csv_bad_separator.ds`: a bad separator stops the program.
- `tests/programs/toml.ds`, on both backends:
  - TOML 1.0's own examples (every kind of string, number, date and time, inline tables,
    tables in any order the rules allow, arrays of tables, `\r\n`, a byte order mark), each
    read, written with `stringify`, and read back;
  - each error, with its line and column (including after characters of more than one byte);
  - `Json` written as TOML: keys that need quotes, escapes, numbers, mixed arrays, and nulls;
  - a struct read with `from_json`.

## Later

- Reading CSV fields by a struct's own types.
- YAML and XML.
