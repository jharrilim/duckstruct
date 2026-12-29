---
title: compress
description: DEFLATE, the zlib and gzip formats around it, zip and tar archives, and CRC-32 and Adler-32 checksums.
tableOfContents:
  maxHeadingLevel: 4
---

Compressing bytes and getting them back, in raw DEFLATE (RFC 1951) and the zlib (RFC 1950)
and gzip (RFC 1952) formats built on it; reading and writing zip and tar archives; and the
CRC-32 and Adler-32 checksums those use.

```duckstruct nocheck
use compress::{ Gzip, Zlib, Deflate, CompressError, Decompressed, crc32, adler32,
  Zip, ZipEntry, ZipFile, ZipError, Tar, TarEntry, TarFile, TarKind, TarError }
```

**Backends:** both, and both compress to the same bytes. `compress` is a builtin module:
`use compress::...` means this one, not a `compress.ds` of your own.

A native program calls [zlib](https://zlib.net), which is built into it, so there's nothing to
install where it runs. The first build of a program that uses `compress` compiles zlib, which
takes a second or two; later builds reuse it. In a page it's JavaScript that does what zlib does,
which takes about 10 milliseconds for 128 KB of program text, and 2 to get it back.

`Gzip`, `Zlib` and `Deflate` each have a `compress` and a `decompress`, called on the type:
`Gzip::compress(data)`. A `decompress_at` reads a stream that has other data around it. They take and return `bytes`, so compress text as its UTF-8 bytes,
with `to_bytes()`. Compressing can't fail. Decompressing returns a `Result`, as what it's
given may not be in that format, or may be broken.

```duckstruct
use compress::{ Gzip }

let text = "duck ".repeat(1000).to_bytes()
let packed = Gzip::compress(text)
print(packed.length())                                       // 49
print(Gzip::decompress(packed)? == text)                     // true
```

A zip archive is read with [`Zip::open`](#zipopen) and written with
[`Zip::create`](#zipcreate):

```duckstruct
use compress::{ Zip, ZipFile }

let archive = Zip::create([
  ZipFile { name: "ducks/daisy.txt", data: "quack".to_bytes() },
  ZipFile { name: "ducks/donald.txt", data: "QUACK".to_bytes() },
])
let zip = Zip::open(archive)?
for e in zip.entries() { print(e.name + " " + e.size) }      // ducks/daisy.txt 5, then ducks/donald.txt 5
print(zip.read("ducks/daisy.txt")?.to_text_lossy())         // quack
```

A tar archive works the same way, with [`Tar::open`](#taropen) and
[`Tar::create`](#tarcreate). A `.tar.gz` is a tar archive in gzip: decompress it first.

```duckstruct
use compress::{ Tar, TarFile, Gzip }

let packed = Gzip::compress(Tar::create([TarFile { name: "notes.txt", data: "quack".to_bytes() }]))
let tar = Tar::open(Gzip::decompress(packed)?)?
print(tar.read("notes.txt")?.to_text_lossy())   // quack
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`adler32`](#adler32) | Returns the Adler-32 checksum of `data`, as zlib checks it. |
| [`crc32`](#crc32) | Returns the CRC-32 checksum of `data`, as gzip, zip and PNG check it. |

### Types

| Name | Description |
| --- | --- |
| [`CompressError`](#compresserror) | Why `decompress` couldn't decompress what it was given. |
| [`Decompressed`](#decompressed) | What `decompress_at` read: the bytes, and how long the stream that held them is. |
| [`Deflate`](#deflate) | Raw DEFLATE (RFC 1951), with no header or checksum of its own. |
| [`Gzip`](#gzip) | The gzip format (RFC 1952): DEFLATE with a 10-byte header and a CRC-32 checksum. |
| [`Tar`](#tar) | A tar archive that has been read: its bytes, and the list of what it holds. |
| [`TarEntry`](#tarentry) | A file, folder or link in a tar archive. |
| [`TarError`](#tarerror) | Why a tar archive couldn't be read. |
| [`TarFile`](#tarfile) | A file or folder to put in a tar archive. |
| [`TarKind`](#tarkind) | What a tar entry is: a file, a folder, a link, or something else. |
| [`Zip`](#zip) | A zip archive that has been read: its bytes, and the list of what it holds. |
| [`ZipEntry`](#zipentry) | A file or folder in a zip archive, as its central directory lists it. |
| [`ZipError`](#ziperror) | Why a zip archive, or a file in one, couldn't be read. |
| [`ZipFile`](#zipfile) | A file or folder to put in a zip archive. |
| [`Zlib`](#zlib) | The zlib format (RFC 1950): DEFLATE with a 2-byte header and an Adler-32 checksum. |

## Functions

### `adler32`

```duckstruct nocheck
f adler32(data: bytes): number
```

Returns the Adler-32 checksum of `data`, as zlib checks it.

It's a whole number from 0 to 2<sup>32</sup> - 1. Empty `data` has a checksum of 1.

```duckstruct
use compress::{ adler32 }

print(adler32("123456789".to_bytes()))   // 152961502
```

### `crc32`

```duckstruct nocheck
f crc32(data: bytes): number
```

Returns the CRC-32 checksum of `data`, as gzip, zip and PNG check it.

It's a whole number from 0 to 2<sup>32</sup> - 1. Empty `data` has a checksum of 0.

```duckstruct
use compress::{ crc32 }

print(crc32("123456789".to_bytes()))   // 3421780262
```

## Types

### `CompressError`

```duckstruct nocheck
pub struct CompressError {
  reason: string,
  truncated: boolean,   // whether the data only ended too soon
}
```

Why `decompress` couldn't decompress what it was given.

It implements `Error`: `message()` returns `reason`, which starts with the format's name, then
says what zlib found. The common ones:

- `incorrect header check`: it isn't in that format, such as zlib data given to
  `Gzip::decompress`.
- `incorrect data check`: it decompressed, but its checksum doesn't match, so it's corrupt.
- `the data ends before the compressed stream does`: it was cut short, or is empty. Then, and
  only then, `truncated` is `true`: what's there is right as far as it goes, so a program that
  reads a file in parts can read more of it and try again.
- `it decompresses to more than N bytes`: it's larger than the `limit` it was given.
- `N bytes come after the end of the compressed data`: something follows it (`Zlib` and
  `Deflate`; see [`Gzip.decompress`](#gzipdecompress) for gzip).
- `invalid block type`, `invalid distance too far back` and others: it's corrupt.

```duckstruct
use compress::{ Gzip, Zlib }

let packed = Zlib::compress("duck".to_bytes())
match Gzip::decompress(packed) {
  Result::Ok(value) => print(value.length()),
  Result::Err(error) => print(error.message()),   // Gzip: incorrect header check
}
```

### `Decompressed`

```duckstruct nocheck
pub struct Decompressed {
  data: bytes,   // what was compressed
  used: i64,     // how many bytes it was compressed to
}
```

What `decompress_at` read: the bytes, and how long the stream that held them is.

A stream read from `at` ends at `at + used`, where whatever comes after it starts. `used` counts
the format's header and checksum too.

### `Deflate`

```duckstruct nocheck
pub struct Deflate {}
```

Raw DEFLATE (RFC 1951), with no header or checksum of its own.

It's what zip files hold, and other formats that frame it themselves. Without a checksum, a
corrupt stream can decompress to the wrong bytes without an error: prefer
[`Zlib`](#zlib) or [`Gzip`](#gzip) unless a format asks for this.

#### `Deflate::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

#### `Deflate::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory).

**Errors:** a [`CompressError`](#compresserror) when `data` is corrupt, ends too soon, has
bytes after its end, or decompresses to more than `limit` bytes.

#### `Deflate::decompress_at`

```duckstruct nocheck
f decompress_at(data: bytes, at: i64 = 0, limit: i64 = -1): Result<Decompressed, CompressError>
```

Returns the bytes the stream that starts at `at` in `data` was compressed from, and how long it is.

As [`Zlib::decompress_at`](#zlibdecompress_at), for raw DEFLATE.

**Errors:** a [`CompressError`](#compresserror) when the stream is corrupt, `data` ends before
it does, or it decompresses to more than `limit` bytes.

**Stops the program** when `at` is below 0.

### `Gzip`

```duckstruct nocheck
pub struct Gzip {}
```

The gzip format (RFC 1952): DEFLATE with a 10-byte header and a CRC-32 checksum.

It's what `.gz` files hold, and HTTP's `Content-Encoding: gzip`. The header `compress` writes
has no file name and a time of 0, so the same bytes always compress the same.

#### `Gzip::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

```duckstruct
use compress::{ Gzip }

print(Gzip::compress("".to_bytes()).length())   // 20
```

#### `Gzip::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from, once its checksum matches them.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory). The header's
optional parts, such as a file name, are read and skipped. Several gzip members
one after another, as `cat a.gz b.gz` makes, return their bytes one after another, as
`gzip -d` does.

**Errors:** a [`CompressError`](#compresserror) when `data` isn't gzip, is corrupt, ends too
soon, decompresses to more than `limit` bytes, or its checksum doesn't match. Bytes after the
last member must be another member.

```duckstruct
use compress::{ Gzip }

let both = Gzip::compress("duck".to_bytes()) + Gzip::compress("goose".to_bytes())
print(Gzip::decompress(both)?.to_text_lossy())   // duckgoose
```

#### `Gzip::decompress_at`

```duckstruct nocheck
f decompress_at(data: bytes, at: i64 = 0, limit: i64 = -1): Result<Decompressed, CompressError>
```

Returns the bytes the member that starts at `at` in `data` was compressed from, and how long it is.

As [`Zlib::decompress_at`](#zlibdecompress_at), for gzip. It reads one member, where
[`Gzip::decompress`](#gzipdecompress) goes on to those after it.

**Errors:** a [`CompressError`](#compresserror) when there's no member there, it's corrupt,
`data` ends before it does, it decompresses to more than `limit` bytes, or its checksum doesn't
match.

**Stops the program** when `at` is below 0.

### `Tar`

```duckstruct nocheck
pub opaque struct Tar
```

A tar archive that has been read: its bytes, and the list of what it holds.

[`Tar::open`](#taropen) makes one. Tar archives are POSIX's ustar and pax formats and GNU's,
as `tar`, Python's `tarfile` and most other tools write them. Long names, from pax headers,
GNU's long name entries or ustar's prefix, are read whole, as are GNU's base-256 numbers. Tar
doesn't compress: a `.tar.gz` is decompressed with [`Gzip::decompress`](#gzipdecompress)
first.

#### `Tar::create`

```duckstruct nocheck
f create(files: [TarFile]): bytes
```

Returns a tar archive holding `files`, in that order.

It's POSIX ustar: a name over 100 bytes is split at a `/` into ustar's prefix and name, or
written in a pax header when it can't be. Owners are 0, times are to the second, and the
archive ends with two blocks of zeros. Nothing about it depends on when or where it's made,
so the same files always give the same bytes.

**Stops the program** when a name is empty, or a folder (a name ending in `/`) has data.

```duckstruct
use compress::{ Tar }

print(Tar::create([]).length())   // 1024
```

#### `Tar.entries`

```duckstruct nocheck
f entries(self): [TarEntry]
```

Returns the archive's files, folders and links, in order.

A name can be in the archive more than once: a later entry replaces an earlier one, as when
`tar` extracts them.

#### `Tar::open`

```duckstruct nocheck
f open(data: bytes): Result<Tar, TarError>
```

Returns the archive in `data`, with the list of what it holds.

It reads each header and skips its data, up to two blocks of zeros or the end of `data`.
Empty `data` is an empty archive.

**Errors:** a [`TarError`](#tarerror) when a header doesn't match its checksum (it isn't a
tar archive, or is corrupt), or `data` ends partway through a header or a file's data.

```duckstruct
use compress::{ Tar }

match Tar::open("not a tar archive".repeat(40).to_bytes()) {
  Result::Ok(value) => print(value.entries().length()),
  Result::Err(error) => print(error.message()),   // tar: the header at byte 0 doesn't match its checksum
}
```

#### `Tar.read`

```duckstruct nocheck
f read(self, name: string): Result<bytes, TarError>
```

Returns what the last entry named `name` holds.

Names are compared exactly, as [`entries`](#tarentries) has them: an archive made with
`tar -C dir .` has names starting `./`.

**Errors:** a [`TarError`](#tarerror) when there's no such entry.

#### `Tar.read_entry`

```duckstruct nocheck
f read_entry(self, entry: TarEntry): Result<bytes, TarError>
```

Returns what `entry` holds: one of those [`entries`](#tarentries) returns.

A folder, link or other entry holds nothing, so it returns empty bytes.

**Errors:** a [`TarError`](#tarerror) when the entry is past the end of the archive.

### `TarEntry`

```duckstruct nocheck
pub struct TarEntry {
  name: string,         // its path, with `/` between folders
  kind: TarKind,
  size: i64,            // how many bytes it holds: 0 for all but a file
  mode: i32,            // its Unix permissions, such as 420 (0o644)
  modified: DateTime,   // when it was last changed, in UTC
  link: string,         // what a link points to; "" for the rest
  offset: i64,          // where its data starts in the archive
}
```

A file, folder or link in a tar archive.

`name` is as the archive has it: it may hold `..` or start with `/`, so check it before using
it as a path on disk. A folder's name usually ends with `/`.

### `TarError`

```duckstruct nocheck
pub struct TarError { reason: string }
```

Why a tar archive couldn't be read.

It implements `Error`: `message()` returns `reason`, which starts with `tar: `.

### `TarFile`

```duckstruct nocheck
pub struct TarFile {
  name: string,
  data: bytes,
  modified: DateTime = DateTime::utc(0),   // 1970-01-01
  mode: i32 = -1,                          // -1: 0o644 for a file, 0o755 for a folder
}
```

A file or folder to put in a tar archive.

A folder's `name` ends with `/` and its `data` is empty. Tar keeps `modified` to the second;
a time before 1970 is written as 1970. Only the permission bits of `mode` are kept.

### `TarKind`

```duckstruct nocheck
pub enum TarKind {
  File,
  Dir,
  Symlink,                  // a symbolic link, to the entry's `link`
  HardLink,                 // the same file as the earlier entry named its `link`
  Other { flag: string },   // a device, a FIFO, or a type flag this module doesn't know
}
```

What a tar entry is: a file, a folder, a link, or something else.

### `Zip`

```duckstruct nocheck
pub opaque struct Zip
```

A zip archive that has been read: its bytes, and the list of what it holds.

[`Zip::open`](#zipopen) makes one, reading only the archive's central directory: each file
is decompressed when it's read. Zip archives are PKWARE's format (APPNOTE.TXT), as `zip`,
Windows, macOS and Python's `zipfile` write them. Files are stored or deflated (methods 0 and
8); zip64 archives, data descriptors and comments are read. Encrypted files, other
compression methods (bzip2, LZMA, zstd) and archives split over several disks aren't.

#### `Zip::create`

```duckstruct nocheck
f create(files: [ZipFile]): bytes
```

Returns a zip archive holding `files`, in that order.

Each is deflated at its `level`, or stored when that wouldn't make it smaller. Names are
written as UTF-8, and marked so. Each has its time to the second, in an extended timestamp
field, besides zip's own 2-second DOS time. Files get permissions 644 and folders 755 where
`unzip` sets them. Nothing about the archive depends on when or where it's made, so the same
files always give the same bytes.

**Stops the program** when a name is empty, a folder (a name ending in `/`) has data, a level
is below 0 or above 9, there are more than 65535 files, or the archive would be over 4 GiB:
zip64 isn't written.

```duckstruct
use compress::{ Zip, ZipFile }

print(Zip::create([]).length())                                          // 22
print(Zip::create([ZipFile { name: "a", data: "x".to_bytes() }]).length())   // 119
```

#### `Zip.entries`

```duckstruct nocheck
f entries(self): [ZipEntry]
```

Returns the archive's files and folders, in the order its central directory lists them.

#### `Zip::open`

```duckstruct nocheck
f open(data: bytes): Result<Zip, ZipError>
```

Returns the archive in `data`, with the list of what it holds.

It reads the end of central directory record, at the end of `data` (before a comment of up
to 64 KiB), then the central directory it points to. Files aren't read until
[`read`](#zipread) or [`read_entry`](#zipread_entry).

**Errors:** a [`ZipError`](#ziperror) when `data` isn't a zip archive or is cut short, its
central directory is broken, or it's on more than one disk.

```duckstruct
use compress::{ Zip }

match Zip::open("not a zip".to_bytes()) {
  Result::Ok(value) => print(value.entries().length()),
  Result::Err(error) => print(error.message()),   // zip: it isn't a zip archive: there's no end of central directory
}
```

#### `Zip.read`

```duckstruct nocheck
f read(self, name: string, limit: i64 = -1): Result<bytes, ZipError>
```

Returns what the first entry named `name` holds, decompressed and checked.

Names are compared exactly: `docs/a.txt`, with `/` between folders. It stops at `limit`
bytes, unless `limit` is below 0: see [Memory](#memory).

**Errors:** a [`ZipError`](#ziperror) when there's no such entry, or as
[`Zip.read_entry`](#zipread_entry) says.

#### `Zip.read_entry`

```duckstruct nocheck
f read_entry(self, entry: ZipEntry, limit: i64 = -1): Result<bytes, ZipError>
```

Returns what `entry` holds, decompressed and checked: one of those [`entries`](#zipentries)
returns.

It's checked against the size and CRC-32 the archive lists for it. It stops at `limit`
bytes, unless `limit` is below 0: an entry that lists more is an error before anything is
decompressed.

**Errors:** a [`ZipError`](#ziperror) when the entry is encrypted, uses a compression method
other than stored or deflated, is past the end of the archive, is corrupt, holds more than
`limit` bytes, or doesn't match its size or CRC-32.

```duckstruct
use compress::{ Zip, ZipFile }

let zip = Zip::open(Zip::create([ZipFile { name: "a.txt", data: "duck".repeat(100).to_bytes() }]))?
for e in zip.entries() {
  match zip.read_entry(e, limit = 100) {
    Result::Ok(value) => print(value.length()),
    Result::Err(error) => print(error.message()),   // zip: a.txt: it holds 400 bytes, more than 100
  }
}
```

### `ZipEntry`

```duckstruct nocheck
pub struct ZipEntry {
  name: string,            // its path, with `/` between folders; a folder's ends with `/`
  size: i64,               // how many bytes it holds
  compressed_size: i64,    // how many bytes it takes in the archive
  method: i32,             // 0 when stored as it is, 8 when deflated
  crc32: number,           // the CRC-32 of what it holds
  modified: DateTime,      // when it was last changed, in UTC
  is_dir: boolean,         // whether it's a folder
  comment: string,         // usually ""
  offset: i64,             // where its local header starts in the archive
  encrypted: boolean,      // whether it's encrypted, which `read` can't undo
}
```

A file or folder in a zip archive, as its central directory lists it.

`name` is as the archive has it: it may hold `..` or start with `/`, so check it before
using it as a path on disk. Names that aren't UTF-8 (older archives' code page 437) are read
as UTF-8 with [`to_text_lossy`](../bytes/#to_text_lossy). `modified` is from an extended
timestamp field when there's one; otherwise it's zip's DOS time, which has no time zone, read
as UTC.

### `ZipError`

```duckstruct nocheck
pub struct ZipError { reason: string }
```

Why a zip archive, or a file in one, couldn't be read.

It implements `Error`: `message()` returns `reason`, which starts with `zip: `, then the
entry's name when it's about one.

### `ZipFile`

```duckstruct nocheck
pub struct ZipFile {
  name: string,
  data: bytes,
  modified: DateTime = DateTime::utc(315532800000),   // 1980-01-01, the earliest zip has
  level: i32 = 6,
}
```

A file or folder to put in a zip archive.

A folder's `name` ends with `/` and its `data` is empty; an archive doesn't need one for each
folder its files are in. Zip keeps `modified` to the second, from 1980 to 2106: earlier or
later times are written as the nearest it has. `level` is as for
[`Deflate::compress`](#deflatecompress): 0 stores the file without compressing it.

### `Zlib`

```duckstruct nocheck
pub struct Zlib {}
```

The zlib format (RFC 1950): DEFLATE with a 2-byte header and an Adler-32 checksum.

It's what PNG images hold, and HTTP's `Content-Encoding: deflate`.

#### `Zlib::compress`

```duckstruct nocheck
f compress(data: bytes, level: i32 = 6): bytes
```

Returns `data` compressed, at `level` from 0 to 9. See [Levels](#levels).

**Stops the program** when `level` is below 0 or above 9.

```duckstruct
use compress::{ Zlib }

print(Zlib::compress("duck".to_bytes(), level = 9).to_hex())   // 78da4b294dce0600042401a8
```

#### `Zlib::decompress`

```duckstruct nocheck
f decompress(data: bytes, limit: i64 = -1): Result<bytes, CompressError>
```

Returns the bytes `data` was compressed from, once its checksum matches them.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory).

**Errors:** a [`CompressError`](#compresserror) when `data` isn't zlib, is corrupt, ends too
soon, has bytes after its end, decompresses to more than `limit` bytes, or its checksum
doesn't match. Data that needs a preset
dictionary isn't read.

#### `Zlib::decompress_at`

```duckstruct nocheck
f decompress_at(data: bytes, at: i64 = 0, limit: i64 = -1): Result<Decompressed, CompressError>
```

Returns the bytes the stream that starts at `at` in `data` was compressed from, and how long it is.

Whatever comes after the stream isn't looked at, and nothing is copied, so it takes no longer in
the middle of a gigabyte than on its own. It's for formats that hold streams one after another
without saying how long each is, as git's packs do.

It stops at `limit` bytes, unless `limit` is below 0: see [Memory](#memory). When a format says
how many bytes a stream holds, give that as the `limit`: room is then made for just that many.

**Errors:** a [`CompressError`](#compresserror) when there's no stream there, it's corrupt,
`data` ends before it does, it decompresses to more than `limit` bytes, or its checksum doesn't
match. An `at` past the end of `data` is `data` ending too soon.

**Stops the program** when `at` is below 0.

```duckstruct
use compress::{ Zlib }

let pack = Zlib::compress(b"duck") + Zlib::compress(b"goose") + b"the end"
let first = Zlib::decompress_at(pack)?
print(first.data.to_text_lossy())                         // duck
let second = Zlib::decompress_at(pack, first.used)?
print(second.data.to_text_lossy())                        // goose
print(pack.slice(first.used + second.used).to_text_lossy())   // the end

match Zlib::decompress_at(pack.slice(0, 5)) {
  Result::Ok(value) => print(value.used),
  Result::Err(error) => print(error.truncated),           // true
}
```

## Notes

### Levels

`level` trades time for size, as zlib's does: 0 stores the bytes without compressing them (so
the result is a little larger), 1 is fastest, and 9 is smallest. The default, 6, is zlib's
and `gzip`'s. Every level decompresses the same way, and as fast.

The bytes a level gives depend on zlib's version, which `ds` carries: they don't change
between builds of one `ds`, but another release may compress the same data differently,
though always to something every version decompresses.

### Memory

Each call takes all of its data and returns all of its result at once: there's no stream to
feed in parts. A [`Zip`](#zip) keeps its archive's bytes, and decompresses a file each time
it's read.

A few kilobytes can decompress to gigabytes. When the data comes from someone you don't
trust, such as a request's body, pass `decompress` a `limit`: it stops there, having
allocated little more than that, and returns an error.

```duckstruct
use compress::{ Gzip }

let bomb = Gzip::compress("0".repeat(1000000).to_bytes())
print(bomb.length())                                          // 1004
match Gzip::decompress(bomb, limit = 65536) {
  Result::Ok(value) => print(value.length()),
  Result::Err(error) => print(error.message()),   // Gzip: it decompresses to more than 65536 bytes
}
```

## See also

- [Bytes](../bytes/), which these take and return.
- [`gfx`](../gfx/), whose PNGs are zlib streams, written uncompressed so they work in a page too.
