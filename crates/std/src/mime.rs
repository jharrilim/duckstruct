//! Standard library `mime` module (`use mime`, then `mime::type_of`, `mime::parse`,
//! `mime::parse_list`, `mime::MediaType`, `mime::MimeError`): the media type a file name says, and
//! `content-type` and `accept` headers taken apart (RFC 9110), on both backends. Written in
//! Duckstruct, with no leaves.
//!
//! `type_of` looks the file's extension up, ignoring case, in a table of about 100 common
//! ones; text types say `; charset=utf-8`, as strings are UTF-8. An extension it doesn't
//! have is `Option::None`, not a guess.
//!
//! `parse` takes one media type: its type and subtype in lowercase, then its
//! parameters in order, each name in lowercase and each value as written (a quoted one
//! unquoted). Space around `/` isn't allowed; around `;` and `=`'s parameter it is. An empty
//! parameter (`;;`, or a `;` at the end) is skipped; one named twice is an error.
//! `parse_list` takes a list of them, as an `accept` header has it: split at commas
//! outside quotes, empty entries skipped. `q` is a parameter like any other.

use crate::registry::{BackendSet, ModuleDescriptor};

const SOURCE: &str = r##"
use url::{ Pair }

// What's wrong with a media type, at which character of `text` (counted from 0).
pub struct MimeError { reason: string, text: string, at: number }

impl Error for MimeError {
  f message(self) = self.reason + " at character " + self.at + " of " + self.text
}

// A media type: `kind` (`text/html`), and its parameters (`charset`) in order.
pub struct MediaType { kind: string, params: [Pair] }

trait MediaTypeParts {
  // The value of the parameter named `name` (in any case).
  f param(self, name: string): Option<string>;
  // As a header writes it: `text/html; charset=utf-8`, a value quoted if it has to be.
  f to_string(self): string;
}

impl MediaTypeParts for MediaType {
  f param(self, name: string): Option<string> = {
    let lower = name.to_lowercase()
    match self.params.find(f (p: Pair) = p.name == lower) {
      Option::Some { value } => Option::Some { value: value.value },
      Option::None => Option::None,
    }
  }
  f to_string(self): string =
    self.kind + (for p in self.params { "; " + p.name + "=" + __quoted(p.value) }).join("")
}

// What can be in a type, a subtype, a parameter's name, or a value without quotes.
let __TOKEN = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!#$%&'*+-.^_`|~"

// `value` as it is if it's a token, or in quotes (with `\` before each `"` and `\`).
f __quoted(value: string): string =
  if value != "" && value.chars().all(f (c: string) = __TOKEN.contains(c)) { value }
  else { "\"" + value.replace("\\", "\\\\").replace("\"", "\\\"") + "\"" }

let __TYPES = [
  "html": "text/html; charset=utf-8",
  "htm": "text/html; charset=utf-8",
  "css": "text/css; charset=utf-8",
  "js": "text/javascript; charset=utf-8",
  "mjs": "text/javascript; charset=utf-8",
  "txt": "text/plain; charset=utf-8",
  "text": "text/plain; charset=utf-8",
  "csv": "text/csv; charset=utf-8",
  "tsv": "text/tab-separated-values; charset=utf-8",
  "md": "text/markdown; charset=utf-8",
  "markdown": "text/markdown; charset=utf-8",
  "ics": "text/calendar; charset=utf-8",
  "vcf": "text/vcard; charset=utf-8",
  "vtt": "text/vtt; charset=utf-8",
  "json": "application/json",
  "map": "application/json",
  "jsonld": "application/ld+json",
  "ndjson": "application/x-ndjson",
  "webmanifest": "application/manifest+json",
  "xml": "application/xml",
  "xhtml": "application/xhtml+xml",
  "rss": "application/rss+xml",
  "atom": "application/atom+xml",
  "yaml": "application/yaml",
  "yml": "application/yaml",
  "toml": "application/toml",
  "sql": "application/sql",
  "wasm": "application/wasm",
  "pdf": "application/pdf",
  "rtf": "application/rtf",
  "epub": "application/epub+zip",
  "zip": "application/zip",
  "gz": "application/gzip",
  "tgz": "application/gzip",
  "tar": "application/x-tar",
  "bz2": "application/x-bzip2",
  "xz": "application/x-xz",
  "zst": "application/zstd",
  "7z": "application/x-7z-compressed",
  "rar": "application/vnd.rar",
  "jar": "application/java-archive",
  "deb": "application/vnd.debian.binary-package",
  "bin": "application/octet-stream",
  "sh": "application/x-sh",
  "pem": "application/x-pem-file",
  "torrent": "application/x-bittorrent",
  "sqlite": "application/vnd.sqlite3",
  "db": "application/vnd.sqlite3",
  "parquet": "application/vnd.apache.parquet",
  "doc": "application/msword",
  "docx": "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
  "xls": "application/vnd.ms-excel",
  "xlsx": "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
  "ppt": "application/vnd.ms-powerpoint",
  "pptx": "application/vnd.openxmlformats-officedocument.presentationml.presentation",
  "odt": "application/vnd.oasis.opendocument.text",
  "ods": "application/vnd.oasis.opendocument.spreadsheet",
  "odp": "application/vnd.oasis.opendocument.presentation",
  "eml": "message/rfc822",
  "png": "image/png",
  "apng": "image/apng",
  "jpg": "image/jpeg",
  "jpeg": "image/jpeg",
  "gif": "image/gif",
  "webp": "image/webp",
  "avif": "image/avif",
  "jxl": "image/jxl",
  "heic": "image/heic",
  "heif": "image/heif",
  "bmp": "image/bmp",
  "ico": "image/vnd.microsoft.icon",
  "tif": "image/tiff",
  "tiff": "image/tiff",
  "svg": "image/svg+xml",
  "psd": "image/vnd.adobe.photoshop",
  "mp3": "audio/mpeg",
  "wav": "audio/wav",
  "ogg": "audio/ogg",
  "oga": "audio/ogg",
  "opus": "audio/opus",
  "flac": "audio/flac",
  "aac": "audio/aac",
  "m4a": "audio/mp4",
  "weba": "audio/webm",
  "mid": "audio/midi",
  "midi": "audio/midi",
  "mp4": "video/mp4",
  "m4v": "video/mp4",
  "webm": "video/webm",
  "ogv": "video/ogg",
  "mov": "video/quicktime",
  "avi": "video/x-msvideo",
  "mkv": "video/x-matroska",
  "mpeg": "video/mpeg",
  "mpg": "video/mpeg",
  "3gp": "video/3gpp",
  "woff": "font/woff",
  "woff2": "font/woff2",
  "ttf": "font/ttf",
  "otf": "font/otf",
  "eot": "application/vnd.ms-fontobject",
  "gltf": "model/gltf+json",
  "glb": "model/gltf-binary",
  "stl": "model/stl",
  "obj": "model/obj",
]

// The media type a file's name says, by its extension (in any case): `photo.PNG` is
// `image/png`. `Option::None` for an extension it doesn't know, or a name without one.
pub f type_of(path: string): Option<string> = {
  let parts = path.split("/")
  let pieces = parts[parts.length() - 1].split(".")
  if pieces.length() < 2 { Option::None } else { __TYPES.get(pieces[pieces.length() - 1].to_lowercase()) }
}

// The first character from `i` that isn't a space or a tab.
f __skip(cs: [string], i: number): number =
  while at < cs.length() && (cs[at] == " " || cs[at] == "\t") |i| |at| at + 1

// The first character from `i` that can't be in a token.
f __token_end(cs: [string], i: number): number =
  while at < cs.length() && __TOKEN.contains(cs[at]) |i| |at| at + 1

f __text(cs: [string], from: number, to: number): string = cs.slice(from, to).join("")

// A media type, and where it stopped: at the end, or at a `,` outside quotes.
struct Parsed { media: MediaType, end: number }

// Where parsing parameters is: at `at`, with `params`; or the `problem` at `at`.
struct Scan { at: number, params: [Pair], problem: string }

// A quoted string's value, and the character after its closing `"` (-1 if it has none).
struct Quoted { value: string, end: number }

f __error(reason: string, cs: [string], at: number): MimeError = MimeError { reason, text: cs.join(""), at }

// The media type at `start` in `cs`.
f __media(cs: [string], start: number): Result<Parsed, MimeError> = {
  let n = cs.length()
  let i = __skip(cs, start)
  let type_end = __token_end(cs, i)
  let sub_end = if type_end < n && cs[type_end] == "/" { __token_end(cs, type_end + 1) } else { type_end }
  if type_end == i { Result::Err { error: __error("no media type", cs, i) } }
  else if type_end >= n || cs[type_end] != "/" { Result::Err { error: __error("no `/` after the type", cs, type_end) } }
  else if sub_end == type_end + 1 { Result::Err { error: __error("no subtype", cs, sub_end) } }
  else {
    let scan = __params(cs, sub_end)
    if scan.problem != "" { Result::Err { error: __error(scan.problem, cs, scan.at) } }
    else { Result::Ok { value: Parsed { media: MediaType { kind: __text(cs, i, sub_end).to_lowercase(), params: scan.params }, end: scan.at } } }
  }
}

// The parameters from `at`, each after a `;`: up to the end, or a `,` outside quotes.
f __params(cs: [string], at: number): Scan = {
  let n = cs.length()
  while true |Scan { at, params: [], problem: "" }| |s| {
    let j = __skip(cs, s.at)
    let k = __skip(cs, j + 1)
    if j >= n || cs[j] == "," { break Scan { at: j, params: s.params, problem: "" } }
    else if cs[j] != ";" { break Scan { at: j, params: s.params, problem: "no `;` before a parameter" } }
    else if k >= n || cs[k] == ";" || cs[k] == "," { Scan { at: k, params: s.params, problem: "" } }
    else {
      let next = __param(cs, k, s.params)
      if next.problem != "" { break next } else { next }
    }
  }
}

// A token and its parameters, as a `content-disposition` header has them
// (`form-data; name="file"`): the token in lowercase as `kind`, and the parameters as
// `parse` reads a media type's. For modules (`http`'s multipart forms).
pub f __token_params(text: string): Result<MediaType, MimeError> = {
  let cs = text.chars()
  let i = __skip(cs, 0)
  let end = __token_end(cs, i)
  let scan = __params(cs, end)
  if end == i { Result::Err { error: __error("no value", cs, i) } }
  else if scan.problem != "" { Result::Err { error: __error(scan.problem, cs, scan.at) } }
  else if scan.at < cs.length() { Result::Err { error: __error("more than one value", cs, scan.at) } }
  else { Result::Ok { value: MediaType { kind: __text(cs, i, end).to_lowercase(), params: scan.params } } }
}

// The parameter at `k`, after `params`: where parsing goes on from, or the problem.
f __param(cs: [string], k: number, params: [Pair]): Scan = {
  let n = cs.length()
  let name_end = __token_end(cs, k)
  let name = __text(cs, k, name_end).to_lowercase()
  let v = name_end + 1
  let quoted = v < n && cs[v] == "\""
  let q = if quoted { __quoted_at(cs, v + 1) } else { Quoted { value: __text(cs, v, __token_end(cs, v)), end: __token_end(cs, v) } }
  if name_end == k { Scan { at: k, params, problem: "no parameter name" } }
  else if name_end >= n || cs[name_end] != "=" { Scan { at: name_end, params, problem: "no `=` after a parameter's name" } }
  else if quoted && q.end < 0 { Scan { at: n, params, problem: "no closing `\"`" } }
  else if !quoted && q.end == v { Scan { at: v, params, problem: "no parameter value" } }
  else if params.any(f (p: Pair) = p.name == name) { Scan { at: k, params, problem: "a second `" + name + "` parameter" } }
  else { Scan { at: q.end, params: params.push(Pair { name, value: q.value }), problem: "" } }
}

// The quoted string whose value starts at `i`: up to the next `"` not after a `\`, each `\`
// taken out (keeping the character after it).
f __quoted_at(cs: [string], i: number): Quoted =
  while true |Quoted { value: "", end: i }| |q| {
    if q.end >= cs.length() { break Quoted { value: q.value, end: 0 - 1 } }
    else if cs[q.end] == "\"" { break Quoted { value: q.value, end: q.end + 1 } }
    else if cs[q.end] == "\\" && q.end + 1 < cs.length() { Quoted { value: q.value + cs[q.end + 1], end: q.end + 2 } }
    else { Quoted { value: q.value + cs[q.end], end: q.end + 1 } }
  }

// One media type, as a `content-type` header has it: `multipart/form-data; boundary=x`.
pub f parse(text: string): Result<MediaType, MimeError> = {
  let cs = text.chars()
  match __media(cs, 0) {
    Result::Ok { value } =>
      if value.end < cs.length() { Result::Err { error: __error("more than one media type", cs, value.end) } }
      else { Result::Ok { value: value.media } },
    Result::Err { error } => Result::Err { error },
  }
}

// Where parsing a list is: at `at`, with `list`; or the `error`.
struct Listing { at: number, list: [MediaType], error: Option<MimeError> }

// Media types split at commas, as an `accept` header has them, in order.
pub f parse_list(text: string): Result<[MediaType], MimeError> = {
  let cs = text.chars()
  let done = while true |Listing { at: 0, list: [], error: Option::None }| |l| {
    let j = __skip(cs, l.at)
    if j >= cs.length() { break l }
    else if cs[j] == "," { Listing { at: j + 1, list: l.list, error: Option::None } }
    else {
      match __media(cs, j) {
        Result::Ok { value } => Listing { at: value.end, list: l.list.push(value.media), error: Option::None },
        Result::Err { error } => break Listing { at: j, list: l.list, error: Option::Some { value: error } },
      }
    }
  }
  match done.error {
    Option::Some { value } => Result::Err { error: value },
    Option::None => Result::Ok { value: done.list },
  }
}
"##;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "mime",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[],
};
