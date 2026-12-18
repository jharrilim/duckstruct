---
title: url
description: URLs taken apart, put back together and resolved against each other, and query strings read and written.
---

```duckstruct nocheck
use url::{ parse_url, join_url, url_encode, url_decode, parse_query, encode_query, Url, UrlError, Pair }
```

`url` is a builtin module, on both backends: `use url::...` means this one, not a `url.ds`
of your own. It follows [RFC 3986](https://www.rfc-editor.org/rfc/rfc3986), and reads
queries as a browser's form writes them.

| Function | Gives |
| --- | --- |
| `parse_url(text)` | a `Result<Url, UrlError>`: `text` taken apart |
| `join_url(base, reference)` | a `Result<Url, UrlError>`: `reference`, a link, taken as from the `Url` `base` |
| `url_encode(text)` | a `string`: `text` as one part of a URL, a space as `%20` |
| `url_decode(text)` | a `string`: `text` with each `%` and two hex digits as the byte they write |
| `parse_query(text)` | a `[Pair]`: a query's names and values, decoded, a `+` as a space |
| `encode_query(pairs)` | a `string`: a query from names and values, a space as `+` |

```duckstruct
use url::{ parse_url, join_url }

match parse_url("https://example.com:8443/docs/guide?page=2#install") {
  Result::Ok { value } => {
    print(value.host)        // example.com
    print(value.port)        // Option::Some { value: 8443 }
    print(value.path)        // /docs/guide
    print(value.query)       // page=2
    match join_url(value, "../api/") {
      Result::Ok { value } => print(value.to_string()),   // https://example.com:8443/api/
      Result::Err { error } => print(error.message()),
    }
  },
  Result::Err { error } => print(error.message()),
}
```

## A URL taken apart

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

| Method | Gives |
| --- | --- |
| `u.to_string()` | the URL as text |
| `u.query_pairs()` | `parse_query(u.query)`: the query's names and values, decoded, in order |

**The path, query and fragment are kept as written.** Written back, a URL is the text it was
parsed from. An encoded `/` (`%2F`) in a path stays apart from a real one, which decoding
would lose. Decode a part when you need it, with `url_decode` or `query_pairs()`.

A URL needs a scheme: letters, digits, `+`, `-` and `.`, starting with a letter, then `:`.
Any scheme will do, so `mailto:duck@example.com` and `postgres://db.local/app` parse too.
After the scheme, `//` starts the host, with a `user:password@` before it and a `:port`
after it if the URL has them.

`parse_url` gives an error for:

- no scheme: `/docs` or `example.com/docs`, which only `join_url` takes;
- a space or a control character anywhere: encode it first;
- a host with a character a host can't have, or an IPv6 address without its `]`;
- a port that isn't a number from 0 to 65535.

Characters outside ASCII in the path, query and fragment are kept as they are. A host must be
ASCII.

**Written back,** the scheme and host are in lowercase, `user` and `password` are encoded
again, and a `?`, `#` or `:` with nothing after it is left out. A URL with no host is written
without `//`, except a `file:` URL, so `file:///etc/hosts` stays as it is.

```duckstruct
use url::{ parse_url }

match parse_url("HTTPS://Ana:p%40ss@Example.COM/a%2Fb?x=1") {
  Result::Ok { value } => {
    print(value.user + " " + value.password)   // Ana p@ss
    print(value.path)                          // /a%2Fb
    print(value.to_string())                   // https://Ana:p%40ss@example.com/a%2Fb?x=1
  },
  Result::Err { error } => print(error.message()),
}
print(parse_url("example.com/docs"))
// Result::Err { error: UrlError { reason: "no scheme", url: "example.com/docs" } }
```

## Joining

`join_url(base, reference)` resolves a link as a browser does: an `href` on a page, or a
redirect's `location`. `reference` can be:

| `reference` | From `https://example.com/a/b?q=1` |
| --- | --- |
| a whole URL, `https://other.org/x` | `https://other.org/x` |
| `//` and a host, `//cdn.example.com/x` | `https://cdn.example.com/x` |
| a path from `/`, `/c` | `https://example.com/c` |
| a path from where the base's ends, `c`, `./c` or `../c` | `https://example.com/a/c`, `https://example.com/a/c`, `https://example.com/c` |
| a query, `?q=2` | `https://example.com/a/b?q=2` |
| a fragment, `#top` | `https://example.com/a/b?q=1#top` |
| `""` | `https://example.com/a/b?q=1` |

The path's `.` and `..` segments are taken out. A `..` at the top stays there:
`../../../x` from `/a/b` is `/x`. A reference with a space or a control character is an
error.

## Encoding and decoding

`url_encode` writes each byte but letters, digits and `-._~` as `%` and two hex digits, so
its result can go anywhere in a URL: a path's segment, or a query's name or value.

`url_decode` never fails, as a browser's decoding doesn't. A `%` without two hex digits stays
as it is, and bytes that aren't UTF-8 become `�`. It leaves a `+` as it is, which is right
for a path. In a query a `+` is a space, which `parse_query` and `query_pairs()` know.

```duckstruct
use url::{ url_encode, url_decode }

print(url_encode("bread & jam/é"))      // bread%20%26%20jam%2F%C3%A9
print(url_decode("bread%20%26+jam"))    // bread &+jam
print(url_decode("100%"))               // 100%
```

## Queries

`parse_query` reads a query, with or without its `?`, as `Pair`s in order. A name without `=`
has the value `""`, and empty pieces (`a=1&&b=2`) are skipped. `encode_query` writes one as a
browser's form does: `name=value` joined by `&`, each encoded as `url_encode` does, but with
a space as `+`.

```duckstruct
use url::{ parse_query, encode_query }

for p in parse_query("?q=bread+%26+jam&page=2&raw") {
  print(p.name + " = " + p.value)
}
// q = bread & jam
// page = 2
// raw =
print(encode_query([Pair { name: "q", value: "bread & jam" }, Pair { name: "page", value: "2" }]))
// q=bread+%26+jam&page=2
```

`Pair` is the [`http`](../http/) module's `Pair`, the type of a request's `query` and
`headers`. It comes with `url`, `http` and [`mime`](../mime/), so a program that uses any of
them can write `Pair` without importing it.
