---
title: mime
description: The media type a file's name says, and content-type and accept headers taken apart.
tableOfContents:
  maxHeadingLevel: 4
---

The media type a file's name says, and `content-type` and `accept` headers taken apart.
Media types are as [RFC 9110](https://www.rfc-editor.org/rfc/rfc9110#name-media-type) writes
them.

```duckstruct nocheck
use mime
```

**Backends:** both. `mime` is a builtin module: `use mime` means this one, not a `mime.ds` of
your own. Its functions are written with the module's name, `mime::parse(text)`.

```duckstruct
use mime

print(mime::type_of("photos/duck.PNG"))   // Option::Some { value: "image/png" }
print(mime::type_of("index.html"))        // Option::Some { value: "text/html; charset=utf-8" }
print(mime::type_of("notes"))             // Option::None

match mime::parse("multipart/form-data; boundary=\"a b\"") {
  Result::Ok { value } => {
    print(value.kind)                // multipart/form-data
    print(value.param("boundary"))   // Option::Some { value: "a b" }
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`parse`](#parse) | Reads one media type, as a `content-type` header has it. |
| [`parse_list`](#parse_list) | Reads a list of media types, as an `accept` header has it. |
| [`type_of`](#type_of) | Returns the media type a file's name says, by its extension. |

### Types

| Name | Description |
| --- | --- |
| [`MediaType`](#mediatype) | A media type and its parameters. |
| [`MimeError`](#mimeerror) | What's wrong with a media type, and at which character. |
| [`Pair`](#pair) | A parameter's name and value. |

## Functions

### `parse`

```duckstruct nocheck
f parse(text: string): Result<MediaType, MimeError>
```

Reads one media type, as a `content-type` header has it: `type/subtype`, then any number of
`; name=value` parameters.

- the type and subtype are in lowercase in `kind`, and so are the parameters' names;
- a value is as written, or without its quotes, and a `\` in quotes keeps the character
  after it;
- spaces and tabs can be around `;`, but not around `/` or `=`;
- an empty parameter, as in `;;` or a `;` at the end, is skipped.

**Errors:** a [`MimeError`](#mimeerror) for text that isn't one media type: no type, `/` or
subtype, a parameter without a name, `=` or value, a quote that isn't closed, a parameter
named twice, or a `,` and more after it.

```duckstruct
use mime

match mime::parse("Text/HTML ; Charset=UTF-8") {
  Result::Ok { value } => {
    print(value.kind)          // text/html
    print(value.params)        // [Pair { name: "charset", value: "UTF-8" }]
    print(value.to_string())   // text/html; charset=UTF-8
  },
  Result::Err { error } => print(error.message()),
}
match mime::parse("text/html; charset") {
  Result::Ok { value } => print(value.kind),
  Result::Err { error } => print(error.message()),
  // no `=` after a parameter's name at character 18 of text/html; charset
}
```

### `parse_list`

```duckstruct nocheck
f parse_list(text: string): Result<[MediaType], MimeError>
```

Reads a list of media types, as an `accept` header has it. They're in the order written.

It splits the list at its commas (not one in quotes) and reads each as [`parse`](#parse)
does. Empty entries are skipped, and an empty list is `[]`. `q`, how much the client wants
each, is a parameter like any other.

**Errors:** the first entry that [`parse`](#parse) wouldn't read.

```duckstruct
use mime

match mime::parse_list("text/html, application/json;q=0.9, */*;q=0.1") {
  Result::Ok { value } => for m in value {
    // Without a `q`, it's 1.
    print(m.kind + " " + match m.param("q") { Option::Some { value } => value, Option::None => "1" })
  },
  Result::Err { error } => print(error.message()),
}
// text/html 1
// application/json 0.9
// */* 0.1
```

### `type_of`

```duckstruct nocheck
f type_of(path: string): Option<string>
```

Returns the media type a file's name says, by its extension.

It takes a file's name or path, and looks its extension up, in any case, in a table of about
100 common ones: web pages and their parts, data formats, documents, archives, images, audio,
video and fonts. Text types say `; charset=utf-8`, since strings are UTF-8.

Only the last extension counts: `archive.tar.gz` is `application/gzip`. A name that only
starts with a dot, such as `.bashrc`, has no extension.

An extension it doesn't know, or a name without one, is `Option::None`, not a guess, so the
program decides what to send:

```duckstruct
use mime

f content_type(path: string): string = match mime::type_of(path) {
  Option::Some { value } => value,
  Option::None => "application/octet-stream",
}
print(content_type("app.wasm"))      // application/wasm
print(content_type("data.custom"))   // application/octet-stream
```

## Types

### `MediaType`

```duckstruct nocheck
pub struct MediaType {
  kind: string,      // text/html, in lowercase
  params: [Pair],    // charset=utf-8, in order, names in lowercase
}
```

A media type and its parameters. [`parse`](#parse) and [`parse_list`](#parse_list) return
them.

#### `MediaType.param`

```duckstruct nocheck
f param(self, name: string): Option<string>
```

Returns the value of the parameter named `name`, in any case.

#### `MediaType.to_string`

```duckstruct nocheck
f to_string(self): string
```

Returns the media type as a header writes it (and as `print` and a string's `${...}` do), `text/html; charset=utf-8`, with a value in
quotes (and a `\` before each `"` and `\` in it) if it has to be.

### `MimeError`

```duckstruct nocheck
pub struct MimeError {
  reason: string,
  text: string,
  at: number,       // which character of text, counted from 0
}
```

What's wrong with a media type, and at which character. Its `message()` is `reason`, then
` at character `, `at`, ` of ` and `text`. The reasons are:

- `"no media type"`
- ``"no `/` after the type"``
- `"no subtype"`
- ``"no `;` before a parameter"``
- `"no parameter name"`
- ``"no `=` after a parameter's name"``
- ``"no closing `"`"``
- `"no parameter value"`
- ``"a second `name` parameter"``, naming it
- `"more than one media type"`, from [`parse`](#parse)

### `Pair`

```duckstruct nocheck
pub struct Pair {
  name: string,
  value: string,
}
```

A parameter's name and value. It's [`url`](../url/#pair)'s `Pair`, which comes with `url`,
[`http`](../http/) and `mime`, so a program that uses any of them can write `Pair` without
importing it.

## See also

- [`http`](../http/): requests and responses, and their headers.
- [`url`](../url/): URLs and query strings.
