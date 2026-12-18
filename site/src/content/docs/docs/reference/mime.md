---
title: mime
description: The media type a file's name says, and content-type and accept headers taken apart.
---

```duckstruct nocheck
use mime
```

`mime` is a builtin module, on both backends: `use mime` means this one, not a `mime.ds`
of your own. Its functions are written with the module's name, `mime::parse(text)`. Media types are as
[RFC 9110](https://www.rfc-editor.org/rfc/rfc9110#name-media-type) writes them.

| Function | Gives |
| --- | --- |
| `mime::type_of(path)` | an `Option<string>`: the media type a file's name says, by its extension |
| `mime::parse(text)` | a `Result<MediaType, MimeError>`: one media type, as a `content-type` header has it |
| `mime::parse_list(text)` | a `Result<[MediaType], MimeError>`: a list of them, as an `accept` header has it |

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

## By extension

`mime::type_of` takes a file's name or path, and looks its extension up, in any case, in a table
of about 100 common ones: web pages and their parts, data formats, documents, archives,
images, audio, video and fonts. Text types say `; charset=utf-8`, since strings are UTF-8.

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

Only the last extension counts: `archive.tar.gz` is `application/gzip`. A name that only
starts with a dot, such as `.bashrc`, has no extension.

## Media types

```duckstruct nocheck
pub struct MediaType { kind: string, params: [Pair] }
```

| Method | Gives |
| --- | --- |
| `m.param(name)` | an `Option<string>`: the value of the parameter named `name`, in any case |
| `m.to_string()` | the media type as a header writes it, a value in quotes if it has to be |

`mime::parse` takes `type/subtype`, then any number of `; name=value` parameters:

- the type and subtype are in lowercase in `kind`, and so are the parameters' names;
- a value is as written, or without its quotes, and a `\` in quotes keeps the character
  after it;
- spaces and tabs can be around `;`, but not around `/` or `=`;
- an empty parameter, as in `;;` or a `;` at the end, is skipped;
- a parameter named twice is an error.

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

A `MimeError` has the `reason`, the `text`, and the character it's `at`, counted from 0.

## Lists

`mime::parse_list` splits a list at its commas (not one in quotes) and reads each, in order.
Empty entries are skipped, and an empty list is `[]`. `q`, how much the client wants each, is
a parameter like any other:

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
