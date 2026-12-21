# Data formats: CSV, hex and base32 (TOML next)

Status: `csv`, `hex` and `base32` built, on both backends (issue #55). TOML is next. YAML and
XML aren't planned yet.

## Goal

`json` reads and writes JSON, into `Json` and into a program's own types. A program also
meets spreadsheet exports (CSV), hashes and keys written in hex, and one-time password secrets
in base32, and had to read each by hand. Each is a small spec, and is in Go's standard
library.

```duckstruct nocheck
use csv
use hex
use base32
```

## What you'd write

| | What it does |
|---|---|
| `csv::parse(text, separator = ",")` | `Result<[[string]], CsvError>`: the rows, each a list of its fields |
| `csv::records(text, separator = ",")` | `Result<[Json], CsvError>`: the rows after the header, as objects named by it |
| `csv::write(rows, separator = ",")` | the rows as CSV text |
| `hex::encode(data)`, `hex::decode(text)` | two digits for each byte, and back (`HexError`) |
| `base32::encode(data, padding = true)`, `base32::decode(text)` | RFC 4648's base32, and back (`Base32Error`) |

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

## Tests

- `tests/programs/csv_hex_base32.ds`, on both backends:
  - hex both ways, in either case, with whitespace, and its errors;
  - base32's RFC 4648 vectors with and without padding, round trips, lowercase and
    whitespace, and each error;
  - CSV with `\r\n`, quotes holding separators, line breaks and `""`, a byte order mark,
    blank lines, characters of more than one byte, other separators, each error with its
    line and column, `records` with a row that doesn't fit its header, and `write` read back.
- `tests/programs/csv_bad_separator.ds`: a bad separator stops the program.

## Later

- TOML (`toml::parse` into a `Json`, and back), the rest of #55.
- Reading CSV fields by a struct's own types.
- YAML and XML.
