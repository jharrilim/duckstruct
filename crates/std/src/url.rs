//! Standard library `url` module (`use url::{ parse_url, join_url, url_encode, url_decode,
//! parse_query, encode_query, Url, UrlError }`): URLs taken apart, put back together and
//! resolved against each other, by RFC 3986, on both backends. Written in Duckstruct, with
//! no leaves.
//!
//! A `Url` keeps its path, query and fragment as written, still encoded: written back, it's
//! the text it was parsed from (with its scheme and host in lowercase), an encoded `/`
//! (`%2F`) in a path stays apart from a real one, and `join_url` works on the text as RFC
//! 3986 says to. `query_pairs()` and `url_decode` decode. `user` and `password` are kept
//! decoded, and encoded again when written.
//!
//! Decoding never fails, as a browser's doesn't: a `%` without two hex digits stays as it
//! is, and bytes that aren't UTF-8 become `�`. `url_encode` writes a space as `%20`;
//! `encode_query` writes one as `+`, as a browser's form does, and `parse_query` reads `+`
//! as a space.
//!
//! `Pair` is the prelude's (the `url` module's part of it), so the `http` module's `Pair`,
//! declared the same, is this one.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = r##"
// A query's name and value (or a header's), decoded.
pub struct Pair { name: string, value: string }

// What's wrong with a URL, and the URL.
pub struct UrlError { reason: string, url: string }

impl Error for UrlError {
  f message(self) = self.reason + " in the URL " + self.url
}

// A URL taken apart. `path`, `query` (without its `?`) and `fragment` (without its `#`) are
// as written, still encoded; `user` and `password` are decoded. Each is "" if it has none.
pub struct Url {
  scheme: string,
  user: string,
  password: string,
  host: string,
  port: Option<number>,
  path: string,
  query: string,
  fragment: string,
}

trait UrlParts {
  // The URL as text: what it was parsed from, with its scheme and host in lowercase.
  f to_string(self): string;
  // The query's names and values, decoded, in order (a `+` as a space).
  f query_pairs(self): [Pair];
}

impl UrlParts for Url {
  f to_string(self): string = {
    let info = if self.user == "" && self.password == "" { "" }
      else if self.password == "" { url_encode(self.user) + "@" }
      else { url_encode(self.user) + ":" + url_encode(self.password) + "@" }
    let port = match self.port { Option::Some { value } => ":" + value, Option::None => "" }
    let authority = if __has_authority(self) { "//" + info + self.host + port } else { "" }
    let query = if self.query == "" { "" } else { "?" + self.query }
    let fragment = if self.fragment == "" { "" } else { "#" + self.fragment }
    self.scheme + ":" + authority + self.path + query + fragment
  }
  f query_pairs(self): [Pair] = parse_query(self.query)
}

// Whether a URL is written with `//` and a host: one with a host, a user, a password or a
// port, and any `file:` URL (`file:///etc/hosts`).
f __has_authority(u: Url): boolean =
  u.host != "" || u.user != "" || u.password != "" || u.scheme == "file"
    || match u.port { Option::Some { value } => true, Option::None => false }

// Bytes by what they are (checked a byte at a time, which makes no strings).
f __letter(b: number): boolean = (b >= 65 && b <= 90) || (b >= 97 && b <= 122)
f __digit(b: number): boolean = b >= 48 && b <= 57
// A letter, a digit, `+`, `-` or `.`.
f __scheme_byte(b: number): boolean = __letter(b) || __digit(b) || b == 43 || b == 45 || b == 46
// What a host that isn't an IP address in `[ ]` can have: a letter, a digit, or one of
// `-._~!$&'()*+,;=%`.
f __host_byte(b: number): boolean =
  __letter(b) || __digit(b) || (b >= 36 && b <= 46) || b == 33 || b == 59 || b == 61 || b == 95 || b == 126

// Where the scheme ends: at the first `:`, if what's before it is one, or -1. (A character
// outside ASCII before the `:` is at the same place in bytes as in characters, as all before
// it are ASCII: its first byte is what fails.)
f __scheme_end(text: string): number = {
  let colon = text.index_of(":")
  if colon < 1 { 0 - 1 }
  else {
    let bs = text.to_bytes()
    let ok = for i in 0..colon |__letter(bs[0])| |ok| if __scheme_byte(bs[i]) { ok } else { break false }
    if ok { colon } else { 0 - 1 }
  }
}

// Whether `text` has no spaces or control characters.
f __printable(text: string): boolean =
  for b in text.to_bytes() |true| |ok| if b <= 32 || b == 127 { break false } else { ok }

f __error(reason: string, url: string): Result<Url, UrlError> = Result::Err { error: UrlError { reason, url } }

// `text` taken apart: a scheme, then a `:`, then the rest (`//` and a host, a path, a query
// and a fragment).
pub f parse_url(text: string): Result<Url, UrlError> = {
  let end = __scheme_end(text)
  if end < 0 { __error("no scheme", text)? }
  else if !__printable(text) { __error("a space or a control character", text)? }
  else {
    let r = __split(text.slice(end + 1), text)?
    Url {
      scheme: text.slice(0, end).to_lowercase(),
      user: r.user, password: r.password, host: r.host, port: r.port,
      path: r.path, query: r.query, fragment: r.fragment,
    }
  }
}

// What follows a scheme's `:`, or a reference without a scheme, taken apart: whether it has
// a `//` and a host, a `?` and a `#`, as `join_url` needs to know.
struct Reference {
  authority: boolean,
  user: string,
  password: string,
  host: string,
  port: Option<number>,
  path: string,
  query: string,
  has_query: boolean,
  fragment: string,
}

struct Authority { user: string, password: string, host: string, port: Option<number> }

f __split(rest: string, whole: string): Result<Reference, UrlError> = {
  let hash = rest.index_of("#")
  let before = if hash < 0 { rest } else { rest.slice(0, hash) }
  let fragment = if hash < 0 { "" } else { rest.slice(hash + 1) }
  let q = before.index_of("?")
  let hier = if q < 0 { before } else { before.slice(0, q) }
  let query = if q < 0 { "" } else { before.slice(q + 1) }
  if hier.starts_with("//") {
    let after = hier.slice(2)
    let slash = after.index_of("/")
    let a = __authority(if slash < 0 { after } else { after.slice(0, slash) }, whole)?
    let path = if slash < 0 { "" } else { after.slice(slash) }
    Reference {
      authority: true, user: a.user, password: a.password, host: a.host, port: a.port,
      path, query, has_query: q >= 0, fragment,
    }
  }
  else {
    Reference {
      authority: false, user: "", password: "", host: "", port: Option::None,
      path: hier, query, has_query: q >= 0, fragment,
    }
  }
}

// `user:password@host:port`, each part but the host left out or not.
f __authority(text: string, whole: string): Result<Authority, UrlError> = {
  // The host is after the last `@`.
  let has_info = text.contains("@")
  let pieces = if has_info { text.split("@") } else { [] }
  let info = if has_info { pieces.slice(0, pieces.length() - 1).join("@") } else { "" }
  let hostport = if has_info { pieces[pieces.length() - 1] } else { text }
  let colon = info.index_of(":")
  let user = if colon < 0 { url_decode(info) } else { url_decode(info.slice(0, colon)) }
  let password = if colon < 0 { "" } else { url_decode(info.slice(colon + 1)) }
  let bracketed = hostport.starts_with("[")
  let close = hostport.index_of("]")
  let c = hostport.index_of(":")
  let host_end = if bracketed { close + 1 } else if c < 0 { hostport.length() } else { c }
  let host = hostport.slice(0, host_end).to_lowercase()
  let after = hostport.slice(host_end)
  let port_text = after.slice(1)
  let port = __digits(port_text)
  if bracketed && (close < 0 || !__ip6(host)) { Result::Err { error: UrlError { reason: "a host that can't be one", url: whole } } }
  else if !bracketed && !(for b in host.to_bytes() |true| |ok| if __host_byte(b) { ok } else { break false }) { Result::Err { error: UrlError { reason: "a host that can't be one", url: whole } } }
  else if after != "" && !after.starts_with(":") { Result::Err { error: UrlError { reason: "a host that can't be one", url: whole } } }
  else if port_text != "" && (port < 0 || port > 65535) { Result::Err { error: UrlError { reason: "a port that isn't a number from 0 to 65535", url: whole } } }
  else {
    Result::Ok { value: Authority {
      user, password, host,
      port: if port_text == "" { Option::None } else { Option::Some { value: port } },
    } }
  }
}

// Whether `host` is an IPv6 address in `[ ]` (in lowercase).
f __ip6(host: string): boolean = {
  let inner = host.slice(1, host.length() - 1)
  inner.contains(":") && for b in inner.to_bytes() |true| |ok| {
    if __digit(b) || (b >= 97 && b <= 102) || b == 58 || b == 46 { ok } else { break false }
  }
}

// A whole number written in decimal digits, or -1.
f __digits(s: string): number =
  if s == "" { 0 - 1 }
  else { for b in s.to_bytes() |0| |n| if __digit(b) { n * 10 + (b as i32) - 48 } else { break 0 - 1 } }

// `reference` (a link, or a redirect's `location`) as a URL, taken as from `base`, by RFC
// 3986: whole (with a scheme), from `//` and a host, a path from `/`, a path from where
// `base`'s ends, a query, or a fragment. The path's `.` and `..` segments are taken out.
pub f join_url(base: Url, reference: string): Result<Url, UrlError> =
  if __scheme_end(reference) > 0 {
    let u = parse_url(reference)?
    Url {
      scheme: u.scheme, user: u.user, password: u.password, host: u.host, port: u.port,
      path: __without_dots(u.path), query: u.query, fragment: u.fragment,
    }
  }
  else if !__printable(reference) { __error("a space or a control character", reference)? }
  else {
    let r = __split(reference, reference)?
    let value = if r.authority {
      Url {
        scheme: base.scheme, user: r.user, password: r.password, host: r.host, port: r.port,
        path: __without_dots(r.path), query: r.query, fragment: r.fragment,
      }
    }
    else {
      let path = if r.path == "" { base.path }
        else if r.path.starts_with("/") { __without_dots(r.path) }
        else if __has_authority(base) && base.path == "" { __without_dots("/" + r.path) }
        else {
          let parts = base.path.split("/")
          __without_dots(parts.slice(0, parts.length() - 1).push(r.path).join("/"))
        }
      let query = if r.path == "" && !r.has_query { base.query } else { r.query }
      Url {
        scheme: base.scheme, user: base.user, password: base.password, host: base.host, port: base.port,
        path, query, fragment: r.fragment,
      }
    }
    value
  }

// A path with its `.` and `..` segments taken out (a `..` at the top stays there).
f __without_dots(path: string): string =
  if !path.contains(".") { path }
  else {
    let segments = path.split("/")
    // An absolute path's first segment is the one before its `/`, which `..` never takes out.
    let keep = if path.starts_with("/") { 1 } else { 0 }
    let kept = for s in segments |[]| |acc| {
      if s == "." { acc }
      else if s == ".." { if acc.length() > keep { acc.slice(0, acc.length() - 1) } else { acc } }
      else { acc.push(s) }
    }
    let last = segments[segments.length() - 1]
    let ended = if last == "." || last == ".." { kept.push("") } else { kept }
    ended.join("/")
  }

// What `url_encode` leaves as it is.
let __PLAIN = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~"

// `text` as one part of a URL, a path's segment or a query's name or value: each byte but
// letters, digits and `-._~` as `%` and two hex digits (a space as `%20`).
pub f url_encode(text: string): string = __encode(text)

// `url_encode`, for the `http` module's.
pub f __encode(text: string): string =
  for b in text.to_bytes() |""| |acc| {
    let at = if b < 128 { __PLAIN.index_of([b].to_bytes().to_text_lossy()) } else { 0 - 1 }
    if at >= 0 { acc + __PLAIN.slice(at, at + 1) } else { acc + "%" + [b].to_bytes().to_hex().to_uppercase() }
  }

// `text` with each `%` and two hex digits as the byte they write. A `%` without two hex
// digits stays, and bytes that aren't UTF-8 are `�`. A `+` stays a `+`.
pub f url_decode(text: string): string = __decode(text, false)

// A query's names and values, decoded, in order: `a=1&b=x+y` (or `?a=1&b=x+y`) is `a` with
// "1" and `b` with "x y". A name without `=` has the value "".
pub f parse_query(text: string): [Pair] = {
  let q = if text.starts_with("?") { text.slice(1) } else { text }
  for part in q.split("&") |[]| |pairs| {
    if part == "" { pairs }
    else {
      let eq = part.index_of("=")
      let pair = if eq < 0 { Pair { name: __decode(part, true), value: "" } }
        else { Pair { name: __decode(part.slice(0, eq), true), value: __decode(part.slice(eq + 1), true) } }
      pairs.push(pair)
    }
  }
}

// A query from names and values, as a form sends it: `name=value` joined by `&`, each
// encoded as `url_encode` does, but a space as `+`.
pub f encode_query(pairs: [Pair]): string =
  (for p in pairs { __form(p.name) + "=" + __form(p.value) }).join("&")

f __form(text: string): string = url_encode(text).replace("%20", "+")

struct Decoding { data: bytes, skip: number }

// `%41` as `A`, and if `plus`, `+` as a space. A `%` without two hex digits stays.
f __decode(s: string, plus: boolean): string =
  // Most text has nothing to decode.
  if !s.contains("%") && !(plus && s.contains("+")) { s } else { __decoded(s, plus) }

f __decoded(s: string, plus: boolean): string = {
  let cs = s.chars()
  let count = cs.length()
  let decoded = for i in 0..count |Decoding { data: b"", skip: 0 }| |acc, n| {
    if acc.skip > 0 { Decoding { data: acc.data, skip: acc.skip - 1 } }
    else {
      let c = cs[i]
      let hi = if c == "%" && i + 2 < count { __hex(cs[i + 1]) } else { 0 - 1 }
      let lo = if hi >= 0 { __hex(cs[i + 2]) } else { 0 - 1 }
      if hi >= 0 && lo >= 0 { Decoding { data: acc.data + [hi * 16 + lo].to_bytes(), skip: 2 } }
      else if plus && c == "+" { Decoding { data: acc.data + " ".to_bytes(), skip: 0 } }
      else { Decoding { data: acc.data + c.to_bytes(), skip: 0 } }
    }
  }
  decoded.data.to_text_lossy()
}

f __hex(c: string): number = "0123456789abcdef".index_of(c.to_lowercase())
"##;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "url",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
