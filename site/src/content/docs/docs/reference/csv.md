---
title: csv
description: Comma-separated values - spreadsheets and exports - read into rows and written back.
tableOfContents:
  maxHeadingLevel: 4
---

Comma-separated values, as spreadsheets and databases export them, read into rows and
written back, following [RFC 4180](https://www.rfc-editor.org/rfc/rfc4180). Fields in quotes
can hold the separator, line breaks and quotes; another separator (a tab, `;`) reads the
same way.

```duckstruct nocheck
use csv::{ parse, records, write, CsvError }
```

**Backends:** both. `csv` is a builtin module: `use csv::...` means this one, not a `csv.ds`
of your own.

```duckstruct
use csv::{ parse, write }

let text = "name,city\nAda,London\n\"Hopper, Grace\",New York\n"
match parse(text) {
  Result::Ok { value } => {
    print(value[2][0])        // Hopper, Grace
    print(write(value) == text)   // true
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`parse`](#parse) | Returns the rows of CSV `text`, each a list of its fields. |
| [`records`](#records) | Returns the rows of CSV `text` after its header, each as an object named by the header. |
| [`write`](#write) | Returns `rows` as CSV text. |

### Types

| Name | Description |
| --- | --- |
| [`CsvError`](#csverror) | What's wrong with CSV text, and on which line and column. |

## Functions

### `parse`

```duckstruct nocheck
f parse(text: string, separator: string = ","): Result<[[string]], CsvError>
```

Returns the rows of CSV `text`, each a list of its fields. See [Fields](#fields) for how
they're read: quotes, line breaks, and lines with nothing on them. Rows can have different
numbers of fields.

`separator` is one character of one byte, which isn't a quote or a line break: `"\t"` for
tab-separated values, `";"` as some spreadsheets write. Another one **stops the program**: it's
a mistake in it, not in the text.

**Errors:** a [`CsvError`](#csverror), with the line and column: text after the quote that
ends a field, a quote in a field that doesn't start with one, or a quote that's never closed
(where it opened).

```duckstruct
use csv::{ parse }

print(parse("a;b\n1;\"2;3\"", separator = ";"))   // Result::Ok { value: [["a", "b"], ["1", "2;3"]] }

match parse("a,\"b\"c") {
  Result::Ok { value } => print(value),
  Result::Err { error } => print(error.message()),   // text after the quote that ends a field (a quote in it is written `""`) at line 1, column 6
}
```

### `records`

```duckstruct nocheck
f records(text: string, separator: string = ","): Result<[Json], CsvError>
```

Returns the rows of CSV `text` after its header, each as an object named by the header: a
`Json` object whose keys are the header's names, in its order. It reads the text as
[`parse`](#parse) does.

Each value is a `Json::String`: CSV says nothing of what a field is, and guessing would turn
`007` into `7`. So [`Type::from_json`](../json/#typefrom_json) reads a record into a struct
whose fields are strings, and anything else is converted from there (`to_number`).

**Errors:** what [`parse`](#parse) returns, and a row that doesn't have as many fields as the
header, at the line it starts on.

```duckstruct
use csv::{ records }

struct Person { name: string, age: string }

match records("name,age\nAda,36\nGrace,85\n") {
  Result::Ok { value } => for r in value {
    match Person::from_json(r) {
      Result::Ok { value } => print(value.name + " is " + value.age),   // Ada is 36, then Grace is 85
      Result::Err { error } => print(error.message()),
    }
  },
  Result::Err { error } => print(error.message()),
}
```

### `write`

```duckstruct nocheck
f write(rows: [[string]], separator: string = ","): string
```

Returns `rows` as CSV text, each row a line ending with `\n`. A field is put in quotes, with
each quote in it doubled, only when it holds the separator, a quote or a line break. A row of
one empty field is written `""`, so it isn't read back as a line with nothing on it; a row
with no fields is an empty line, which isn't.

`separator` is as for [`parse`](#parse).

```duckstruct
use csv::{ write }

print(write([["id", "note"], ["1", "says \"hi\", twice"]]))
// id,note
// 1,"says ""hi"", twice"
```

## Types

### `CsvError`

```duckstruct nocheck
pub struct CsvError {
  reason: string,
  line: i32,       // counted from 1
  column: i32,     // which character of the line, counted from 1
}
```

What's wrong with CSV text, and on which line and column. It implements `Error`: its
`message()` is `reason`, then ` at line `, the line, `, column ` and the column.

## Notes

### Fields

- A field is everything between separators, spaces included: `a, b` is `a` and ` b`.
- A field in quotes starts with a quote and ends with the next one that isn't doubled. It can
  hold the separator and line breaks, and `""` in it is one quote. Only the separator or the
  end of the line can follow it.
- A quote in a field that doesn't start with one is an error, rather than a guess at what
  was meant.
- A line ends with `\n`, `\r\n` or `\r`. Line breaks in a field in quotes are kept as they are.
- A line with nothing on it isn't a row, so a blank line between rows, or at the end, is
  skipped. A line ending with a separator ends with an empty field.
- A byte order mark at the very start, as spreadsheets write, isn't part of the first field.

## See also

- [`json`](../json/) for `Json` and `Type::from_json`.
- [`dataframe`](../dataframe/#dataframefrom_csv) for a table with a column of numbers where a file has one.
- [`file`](../file/) for reading and writing files.
- [Design notes](https://github.com/jharrilim/duckstruct/blob/main/docs/design/data-formats.md).
