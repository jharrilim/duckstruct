# Data formats: CSV, hex, base32, TOML, YAML and XML

Status: `csv`, `hex`, `base32`, `toml`, `yaml` and `xml` built, on both backends (issue #55).

## Goal

`json` reads and writes JSON, into `Json` and into a program's own types. A program also
meets spreadsheet exports (CSV), hashes and keys written in hex, one-time password secrets in
base32, configuration files in TOML and YAML, and feeds, property lists and SVG in XML, and had
to read each by hand. Each is a small spec, and is in Go's standard
library.

```duckstruct nocheck
use csv
use hex
use base32
use toml
use yaml
use xml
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
| `yaml::parse(text)`, `yaml::parse_all(text)` | `Result<Json, YamlError>`, `Result<[Json], YamlError>`: a YAML 1.2 document, or each in a stream |
| `yaml::stringify(value)` | a `Json` written as a YAML document |
| `xml::parse(input)` | `Result<Document, XmlError>`: XML 1.0 with namespaces, from text or bytes, read into a tree |
| `xml::stringify(doc)` | `Result<string, XmlError>`: a tree written as XML |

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
next, so its arrays grow in place. 3.4 MB of CSV reads in under 0.1 s natively. On
JavaScript, `push` appends in place only onto a loop's own accumulator, written in the loop's
body (`crates/codegen/src/js/owned.rs`), so a function works out what each byte does
(`__step`: a field ended, a row, or neither) and the loop's body pushes the fields and rows:
pushed in functions the loop called, they were copied at each row, and 80,000 rows took 25 s.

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

Text that's only digits, as a hash is, is decoded by a built-in, `__from_hex`: 40 digits take 70 ns natively, where
going through them in Duckstruct took 920. It gives no bytes for anything else, and then they're gone through, for the
spaces to be skipped or for what's wrong and where.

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

### 10. YAML: the core schema, and errors for what `Json` can't hold

YAML is big, and much of it is policy. `yaml` reads YAML 1.2 into a `Json`, as `toml` does,
and makes these choices:
- **The core schema, not YAML 1.1's.** `yes`, `no`, `on` and `off` are strings, so
  `country: NO` isn't `false`. A decimal integer with a leading zero (`010`, octal in 1.1)
  and `1:30` (a number in 1.1) stay strings as written, rather than being read as something
  a 1.1 reader would read differently. Dates are strings.
- **Merge keys are read.** `<<` is YAML 1.1, but compose and CI files use it everywhere.
  Keys the mapping gives itself win; of several merged mappings, the first one's win.
- **What `Json` can't hold is an error, not dropped:**
  - a complex key (`? `) or a collection as a key (`Json` keys are strings), though a scalar
    key is its text (`1:` is `"1"`);
  - a tag other than YAML's own (`!Ref`, `!!binary`), as the value would lose what it says;
  - an integer too big to hold exactly.
- **Strict where a guess would hide a bug:** a key given twice, a tab in indentation, and a
  line indented more than its mapping's keys are errors.
- **Anchors are copies.** An alias is the node its anchor named, copied; one that names
  an anchor not yet defined (its own node included) is an error, so there are no cycles.
- `parse` reads one document, and a second is an error that names `parse_all`.

`stringify` writes block style:
- A string is plain only when YAML 1.2 *and* 1.1 readers read it back as that string: so
  `"yes"`, `"010"` and `"2024-01-01"` are quoted.
- A string of more than one line is a literal block scalar, with `|-`, `|` or `|+` for its
  line breaks at the end.
- Null is `null`, as YAML has one (unlike TOML).

Typed `Type::decode`-style codecs for YAML, `%TAG` directives, writing anchors, and keeping
comments are left out.

### 11. YAML is read by indentation, over bytes

The reader is a recursive descent over the text's bytes, as TOML's is:
- A block node knows the indentation of its parent. Its content is on the same line, or on
  lines indented more, or is nothing (null). A mapping's value may also be a sequence
  indented as much as the key (`key:\n- a`).
- A mapping and a sequence read entries while lines are indented as theirs are. A line
  indented more is an error.
- Flow collections (`[...]`, `{...}`) ignore indentation, over any number of lines.
- Plain and quoted scalars fold their lines as the spec says, and block scalars keep or fold
  theirs, with their chomping and indentation indicators.

Each part returns what it read, where reading goes on, and the anchors so far, or an error
and the byte it's at. Writing appends each line to the array in place, as joining arrays
with `+` copies them. 430 KB is read and written back in 0.13 s natively, and twice that
in twice the time.

### 12. XML: a conforming reader that never loads anything

XML is read into a tree of its own, not a `Json`: elements have attributes, namespaces and
mixed content that `Json` has no place for. `Document` has the root `element` (`root` is a
keyword), with the comments and processing instructions before and after it. `Element` keeps
its name as written and its prefix, local name and namespace, so a program can match either.
`Element.attribute`, `child`, `children_named` and `text` cover most reading, without a query
language.

The goal was correctness and safety over size:
- **A conforming non-validating reader** of XML 1.0 (fifth edition) with Namespaces 1.0. It
  checks every well-formedness rule and namespace rule:
  - characters (`Char`) and the fifth edition's name characters;
  - every part of the DTD's internal subset, which is read for its entities and attribute
    defaults.

  Line ends and attribute values are normalized, and a value of a tokenized type (by
  `ATTLIST`) has its spaces collapsed.
- **Internal parameter entities** are read between declarations, as the internal subset
  allows. The W3C suite has valid documents that need them.
- **Nothing outside the text is read**, so reading XML from anyone is safe:
  - An external DTD is noted, never fetched.
  - A reference to an external entity is an error, rather than being skipped as a
    non-validating reader may.
  - An entity not declared is an error, which says so when there's an external DTD that
    wasn't read.
  - Conditional sections are errors, as only an external DTD may have them.
- **Limits, each an error:**
  - entities nest at most 16 deep, and recursion is an error;
  - expanding them makes at most 1,000,000 bytes, or 10 times the input if that's more,
    which stops "billion laughs" and quadratic blowup;
  - elements and content-model groups nest at most 512 deep, so a reader's stack is safe.
- **Bytes** are read in the encoding their byte order mark or declaration says:
  - UTF-8;
  - UTF-16 (a byte order mark, or a declaration of `UTF-16LE`/`BE`);
  - ISO-8859-1 and US-ASCII.

  Any other encoding is an error, rather than a guess.
- **Errors have a line and column**, counted in characters. A mistake inside an entity names
  the entities it's in.

`stringify` writes `name` and ignores the derived `prefix`, `local` and `namespace`. It checks
everything `parse` would: names, characters, comments and PIs, attributes given twice, and
namespaces (a prefix used must be declared by an `xmlns:` attribute in scope). So what it writes
always reads back as the same tree, and an error names the element by its path (`/feed/entry`).
It escapes `\r` anywhere, and line breaks and tabs in attribute values, as references, since
they'd read back differently otherwise.

Deliberate differences from the W3C suite, each in `DELIBERATE` in
`tests/xml_conformance/run.py`:
- `rmt-e3e-13` refers to an entity not declared, in a document whose internal subset has a
  parameter entity reference, where XML makes that only a validity error and lets a reader
  skip the reference. `parse` refuses it, as it does an entity it can't load, rather than drop
  text.

Validation, external entities, XML 1.1, and typed `from_xml` are left out.

### 13. XML is read over bytes, with maps for growing lists

The reader is a recursive descent over the text's UTF-8 bytes, decoded first from the input's
encoding, with line ends normalized and every character checked once. Entities are expanded
by reading their replacement text, recursively, with what's in force (the entities being
expanded, the depth, how much text so far) passed down.

Lists that grow while reading (an element's children, its attributes, the pieces of text in
one node) are `Map<i32, T>`s with the next index as key, made an array at the end. On
JavaScript, `push` copies an array unless it's on a fold's accumulator, and the reader's
lists grow across calls. A map's `set` doesn't copy, so reading is linear on both backends.
40,000 children, references or attributes are read in under a second, and the W3C suite's
largest document (200 KB, Japanese) in 1.4 s natively.

Two names the module first used, `__read` and `__width`, are names the prelude has. Then a
module's own item of a prelude item's name replaced the prelude's, and made every struct look
missing inside it. #156 fixed that, so a module's helper is its own, but these keep the
clearer names `__read_document` and `__char_width`.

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
- `tests/programs/yaml.ds`, on both backends:
  - most of YAML 1.2's own examples (chapter 2), the YAML 1.1 words, merge keys, block
    scalar indicators, flow collections over lines, `\r\n`, a byte order mark, and documents
    with nothing in them, each read, written with `stringify`, and read back;
  - streams of documents with `parse_all`;
  - each error, with its line and column;
  - `Json` written as YAML (strings that need quotes, block scalars, numbers, empty
    collections, keys), and read back;
  - a struct read with `from_json`.
- `tests/programs/xml.ds`, on both backends:
  - an Atom feed, a property list with an external DTD, an SVG image with namespaces,
    entities with markup and a parameter entity, attribute defaults and tokenized types,
    line ends, CDATA and references, each read and written back;
  - the methods for finding elements and text;
  - each error, with its line and column;
  - billion laughs (in text and attributes), recursion, nesting past each limit, and external
    entities and DTDs;
  - UTF-8 with and without a byte order mark, UTF-16 in both byte orders, ISO-8859-1,
    US-ASCII, and each encoding error;
  - trees written with `stringify` and read back, and each error writing.
- `tests/xml_conformance/run.py` (`runt xml`) runs W3C's XML conformance suite (2013-09-23),
  downloaded and checked against its SHA-256, on both backends. Every case for XML 1.0
  (fifth edition) with namespaces, and not needing external entities, passes except
  `rmt-e3e-13` (above). Every document read is also written with `stringify` and read back
  the same. `results.txt` records each case's outcome, the others too, so any change in what's
  read fails the run.

## Later

- Reading CSV fields by a struct's own types.
- Typed XML (`from_xml`), validation against a DTD, and XML 1.1.
- Typed YAML and TOML codecs (`Type::decode`-style), rather than through `from_json`.
