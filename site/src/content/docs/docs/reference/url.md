---
title: url
description: URLs taken apart, put back together and resolved against each other, and query strings read and written.
tableOfContents:
  maxHeadingLevel: 4
---

Parsing URLs, resolving links against them, and reading and writing query strings, following
[RFC 3986](https://www.rfc-editor.org/rfc/rfc3986), with queries read as a browser's form
writes them.

```duckstruct nocheck
use url
```

**Backends:** both. `url` is a builtin module: `use url` means this one, not a `url.ds` of
your own. Its functions are called with the module's name, `url::parse(text)`, as their names
are short and other modules have an `encode` or a `parse` too.

```duckstruct
use url

match url::parse("https://example.com:8443/docs/guide?page=2#install") {
  Result::Ok { value } => {
    print(value.host)        // example.com
    print(value.port)        // Option::Some { value: 8443 }
    print(value.path)        // /docs/guide
    print(value.query)       // page=2
    match url::join(value, "../api/") {
      Result::Ok { value } => print(value.to_string()),   // https://example.com:8443/api/
      Result::Err { error } => print(error.message()),
    }
  },
  Result::Err { error } => print(error.message()),
}
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`decode`](#decode) | Decodes each `%` and two hex digits in `text` to the byte they write. |
| [`encode`](#encode) | Encodes `text` so it can be one part of a URL. |
| [`encode_query`](#encode_query) | Writes names and values as a query string, as a browser's form does. |
| [`join`](#join) | Resolves `reference`, a link, against `base`, as a browser does. |
| [`parse`](#parse) | Takes a URL apart into a `Url`. |
| [`parse_query`](#parse_query) | Reads a query string's names and values, decoded, in order. |

### Types

| Name | Description |
| --- | --- |
| [`Pair`](#pair) | A query's name and value, or a header's. |
| [`Url`](#url) | A URL taken apart. |
| [`UrlError`](#urlerror) | What's wrong with a URL, and the URL. |

## Functions

### `decode`

```duckstruct nocheck
f decode(text: string): string
```

Decodes each `%` and two hex digits in `text` to the byte they write.

It never fails, as a browser's decoding doesn't: a `%` without two hex digits stays as it is,
and bytes that aren't UTF-8 become `�`. A `+` stays a `+`, which is right for a path. In a
query a `+` is a space, which [`parse_query`](#parse_query) and
[`Url.query_pairs`](#urlquery_pairs) know.

```duckstruct
use url

print(url::decode("bread%20%26+jam"))    // bread &+jam
print(url::decode("100%"))               // 100%
```

### `encode`

```duckstruct nocheck
f encode(text: string): string
```

Encodes `text` so it can be one part of a URL: a path's segment, or a query's name or value.

Each byte but letters, digits and `-._~` is written as `%` and two hex digits, a space as
`%20`.

```duckstruct
use url

print(url::encode("bread & jam/é"))      // bread%20%26%20jam%2F%C3%A9
```

### `encode_query`

```duckstruct nocheck
f encode_query(pairs: [Pair]): string
```

Writes names and values as a query string, as a browser's form does: `name=value` joined by
`&`, each encoded as [`encode`](#encode) does, but with a space as `+`. There's no `?` before
it.

```duckstruct
use url

print(url::encode_query([Pair { name: "q", value: "bread & jam" }, Pair { name: "page", value: "2" }]))
// q=bread+%26+jam&page=2
```

### `join`

```duckstruct nocheck
f join(base: Url, reference: string): Result<Url, UrlError>
```

Resolves `reference`, a link, against `base`, as a browser does.

That's what a browser does with an `href` on a page or a redirect's `location`. `reference`
can be:

| `reference` | From `https://example.com/a/b?q=1` |
| --- | --- |
| a whole URL, `https://other.org/x` | `https://other.org/x` |
| `//` and a host, `//cdn.example.com/x` | `https://cdn.example.com/x` |
| a path from `/`, `/c` | `https://example.com/c` |
| a path from where the base's ends, `c`, `./c` or `../c` | `https://example.com/a/c`, `https://example.com/a/c`, `https://example.com/c` |
| a query, `?q=2` | `https://example.com/a/b?q=2` |
| a fragment, `#top` | `https://example.com/a/b?q=1#top` |
| `""` | `https://example.com/a/b?q=1` |

The path's `.` and `..` segments are taken out. A `..` at the top stays there: `../../../x`
from `/a/b` is `/x`.

**Errors:** a `reference` with a space or a control character, or a whole URL that
[`parse`](#parse) would refuse.

### `parse`

```duckstruct nocheck
f parse(text: string): Result<Url, UrlError>
```

Takes a URL apart into a [`Url`](#url).

A URL needs a scheme: letters, digits, `+`, `-` and `.`, starting with a letter, then `:`.
Any scheme will do, so `mailto:duck@example.com` and `postgres://db.local/app` parse too.
After the scheme, `//` starts the host, with a `user:password@` before it and a `:port` after
it if the URL has them. Characters outside ASCII in the path, query and fragment are kept as
they are; a host must be ASCII.

**Errors:**

- no scheme: `/docs` or `example.com/docs`, which only [`join`](#join) takes;
- a space or a control character anywhere: encode it first;
- a host with a character a host can't have, or an IPv6 address without its `]`;
- a port that isn't a number from 0 to 65535.

```duckstruct
use url

match url::parse("HTTPS://Ana:p%40ss@Example.COM/a%2Fb?x=1") {
  Result::Ok { value } => {
    print(value.user + " " + value.password)   // Ana p@ss
    print(value.path)                          // /a%2Fb
    print(value.to_string())                   // https://Ana:p%40ss@example.com/a%2Fb?x=1
  },
  Result::Err { error } => print(error.message()),
}
print(url::parse("example.com/docs"))
// Result::Err { error: UrlError { reason: "no scheme", url: "example.com/docs" } }
```

### `parse_query`

```duckstruct nocheck
f parse_query(text: string): [Pair]
```

Reads a query string's names and values, decoded, in order. `text` can start with a `?` or
not.

A `+` is a space. A name without `=` has the value `""`, and empty pieces (`a=1&&b=2`) are
skipped.

```duckstruct
use url

for p in url::parse_query("?q=bread+%26+jam&page=2&raw") {
  print(p.name + " = " + p.value)
}
// q = bread & jam
// page = 2
// raw =
```

## Types

### `Pair`

```duckstruct nocheck
pub struct Pair {
  name: string,
  value: string,
}
```

A query's name and value, or a header's. It's the [`http`](../http/) module's `Pair`, the
type of a request's `query` and `headers`. It comes with `url`, `http` and
[`mime`](../mime/), so a program that uses any of them can write `Pair` without importing it.

### `Url`

```duckstruct nocheck
pub struct Url {
  scheme: string,        // https (in lowercase)
  user: string,          // decoded, "" if it has none
  password: string,      // decoded, "" if it has none
  host: string,          // example.com, or [::1] (in lowercase), "" if it has none
  port: Option<number>,
  path: string,          // as written, still encoded
  query: string,         // as written, still encoded, without its ?
  fragment: string,      // as written, without its #
}
```

A URL taken apart, as [`parse`](#parse) and [`join`](#join) return it.

The path, query and fragment are kept as written, so written back, a URL is the text it was
parsed from, and an encoded `/` (`%2F`) in a path stays apart from a real one, which decoding
would lose. Decode a part when you need it, with [`decode`](#decode) or
[`query_pairs`](#urlquery_pairs).

#### `Url.query_pairs`

```duckstruct nocheck
f query_pairs(self): [Pair]
```

Returns the query's names and values, decoded, in order: `url::parse_query(u.query)`.

#### `Url.to_string`

```duckstruct nocheck
f to_string(self): string
```

Returns the URL as text, which is also how `print` and a string's `${...}` write it.

The scheme and host are in lowercase, `user` and `password` are encoded again, and a `?`, `#`
or `:` with nothing after it is left out. A URL with no host is written without `//`, except
a `file:` URL, so `file:///etc/hosts` stays as it is.

### `UrlError`

```duckstruct nocheck
pub struct UrlError {
  reason: string,
  url: string,
}
```

What's wrong with a URL, and the URL. Its `message()` is `reason`, then ` in the URL ` and
`url`. The reasons are:

- `"no scheme"`
- `"a space or a control character"`
- `"a host that can't be one"`
- `"a port that isn't a number from 0 to 65535"`

## See also

- [`http`](../http/): requests and responses, whose `query` and `headers` are `Pair`s.
- [`mime`](../mime/): content-type and accept headers.
