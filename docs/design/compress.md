# The `compress` module: DEFLATE, zlib and gzip

Status: built, all three steps: `Deflate`, `Zlib` and `Gzip` with `compress` and
`decompress`, `CompressError`, `crc32` and `adler32` (`crates/std/src/compress.rs`,
`crates/std/ds/compress.ds`, `crates/codegen/src/llvm/compress.c`, and the reference page);
zip archives, `Zip`, `ZipEntry`, `ZipFile` and `ZipError`; and tar archives, `Tar`,
`TarEntry`, `TarFile`, `TarKind` and `TarError`, both in Duckstruct. Issue #34.

## Goal

Programs can compress bytes and get them back in the three formats everything else
uses: raw DEFLATE (RFC 1951, inside zip), zlib (RFC 1950, inside PNG and HTTP's `deflate`)
and gzip (RFC 1952, `.gz` files and HTTP's `gzip`). Then they can read and write zip and tar
archives over them.

Not goals, for now: streaming (see Later), and formats other
than DEFLATE's (zstd, xz; unpacking Brotli is a module of its own, `brotli`, for web fonts).

```duckstruct nocheck
use compress::{ Gzip, CompressError }

f main(): Result<number, CompressError> {
  let packed = Gzip::compress(body.to_bytes(), level = 9)
  let back = Gzip::decompress(packed, limit = 1048576)?
  0
}
```

## Decisions

1. **Over zlib natively, and a port of it on JavaScript.** Natively, zlib is the reference
   implementation, small, and fast, so the module calls it rather than reimplementing it. A
   DEFLATE written in Duckstruct would run on both backends, but measured it's too slow in
   JavaScript: a bit reader over 1 MB took ~0.9 s there and ~35 ms natively. The browser's own
   `CompressionStream` only gives what it makes later, and the module's functions return it, as
   PNGs need too ([image.md](image.md)). So on JavaScript the leaves are
   `crates/std/src/js/compress.js`, by hand:
   - **Compressing does what zlib's `deflate.c` and `trees.c` do,** so it gives the same bytes at
     every level: checked on 63 inputs of up to 500 KB at all ten. (Without what those have for
     being called again: all of the data is there at once.)
   - **Decompressing is its own,** and says what zlib says of damaged data. Of 120,000 small
     streams, most of them damaged, both gave the same but for two, which had two faults each and
     were refused for one or the other.
2. **zlib is bundled**, like SQLite and Mbed TLS: `crates/codegen/vendor/zlib` holds the
   library's own files from the 1.4 release, unchanged (no `gz*.c` file API, which the
   module doesn't use). `link.rs` compiles them the first time a program uses `compress`,
   into the library cache, and links them only into programs that use it.
3. **Types as namespaces.** Module namespaces are flat, so three formats with the same two
   functions are three empty structs with associated functions: `Gzip::compress`. They're
   named `compress` and `decompress`, not `encode` and `decode`: every struct already has
   `encode` and `decode` for JSON.
4. **Seven leaves.** `__compress_deflate(data, level, format)`,
   `__compress_inflate(data, format, limit)`, `__compress_failure()`, `__compress_crc32` and
   `__compress_adler32`. A format is 0, 1 or 2. `inflate` returns empty bytes when it fails,
   and `failure` then returns why (else ""): a `Result` is built in Duckstruct from the two,
   so the C side never makes a Duckstruct value other than bytes and a string.
   `__compress_inflate_at(data, at, format, limit)` reads the one stream at `at`, and
   `__compress_used()` then says how many bytes it took, or whether the data only ended too soon.
5. **Levels 0 to 9**, default 6 as zlib's. Another level is a bug in the program, so it stops.
   The gzip header written has no name and a time of 0, so output depends only on the input,
   the level and zlib's version.
6. **Decompressing is strict.** Bytes after a zlib or raw stream are an error, as is a stream
   cut short (zlib alone would only say "needs more input"). Gzip members one after another
   are decompressed one after another, as `gzip -d` does; anything else after the last is an
   error, where `gzip -d` warns about "trailing garbage".
7. **`limit`** on `decompress`: a few kilobytes can decompress to gigabytes, and a server
   decompressing a request body must be able to refuse that. Over the limit is a
   `CompressError`; the output buffer starts at most one byte over it, so little more is
   allocated. The default, -1, is no limit.
   `decompress_at` can't size its buffer by the data's length, as most of that may be other
   streams (a git pack's objects are zlib streams back to back). It starts at `limit` if that's
   under a MiB, or 4 KiB with none. A small stream takes 1.3 µs in the middle of 70 MB, all of it
   zlib's own: keeping a `z_stream` for the next one saved 0.1 µs, so each has a new one.
   **`start_of`** gives only the first bytes of a stream, and stops there. What a git commit leads to is in its first lines,
   and unpacking no more than those took 40% less time on the commits of QEMU's repository, of 1 KB on average. The price is
   that what comes after isn't checked, so it's a function of its own rather than a way to call `decompress`.
8. **Zip is written in Duckstruct**, over `Deflate` and `crc32`: the format is headers to
   read and write, which `read_u16_le` and `to_le_bytes` do, and the compressing is zlib's.
   - **Reading:** `Zip::open` finds the end of central directory record (scanning back over
     a comment of up to 64 KiB) and reads the central directory into `ZipEntry`s, with
     zip64's record and extra field when the classic fields say `0xFFFF...`, and an extended
     timestamp field's time over the DOS time. The local header is only read for where the
     data starts, so data descriptors don't matter: the central directory has the sizes. A
     file's bytes are checked against its listed size and CRC-32. Stored and deflated only;
     encrypted entries and multi-disk archives are errors.
   - **Writing:** `Zip::create(files)` takes every file at once, rather than a builder
     (`new` is a keyword, and values can't change). Names are UTF-8 (flag bit 11). Each file
     carries an extended timestamp field besides its DOS time, and Unix permissions (644,
     755). It's deterministic: the default time is 1980-01-01. No zip64 is written, so it
     stops past 65535 files or 4 GiB.
   - **Joining:** the parts are joined once they're all made, with `join`, which copies each byte once. 2000 files and
     a 20 MB one are archived in ~130 ms and read back in ~40 ms.
   - **Methods** are on the opaque `Zip` (`zip.read(name)`), and the archive's bytes stay in
     it, so a file is decompressed only when it's read.
9. **Tar is written in Duckstruct too**, with the same shape as zip: `Tar::open`,
   `entries`, `read`, `read_entry`, and `Tar::create(files)`.
   - **Reading:** there's no directory, so `open` reads every header, skipping data, until
     two zero blocks or the end (which tools that don't write the zero blocks rely on). Each
     header's checksum is checked, unsigned or signed, which is also how data that isn't tar
     is told apart. Pax `x` headers (`path`, `linkpath`, `size`, `mtime`), GNU `L` and `K`
     long names, ustar's prefix, and GNU base-256 numbers are read; pax `g` global headers
     are skipped. The kind is an enum, `TarKind`, as tar has links and devices zip doesn't.
     `read` finds the last entry with a name, as extracting does.
   - **Writing:** ustar, splitting a long name at a `/` into prefix and name, or a pax `path`
     record when it can't be split. Owners are 0 and names empty, so output is
     deterministic.
   - **Linking:** a program that uses only tar calls none of zlib, so `Needs::compress` is
     set only when a `ds_compress_*` function is called, and `compress.c` and zlib are
     linked only then (a program using `compress` without one failed to link before).

10. **What zlib works with is kept** from one decompression to the next, for each thread (`inflating` in
    `compress.c`), and freed when the thread ends. Making it takes 0.2 µs, which matters only to many small
    streams, as a git pack's: 50 bytes take 0.36 µs rather than 0.6.

## Steps

1. Done: DEFLATE, zlib and gzip, CRC-32 and Adler-32 (`tests/programs/compress_formats.ds`,
   `compress_level.ds`).
2. Done: zip archives, reading and writing (`tests/programs/compress_zip.ds`, with archives
   from Python's `zipfile`, a streamed one and a zip64 one; `compress_zip_folder.ds`).
3. Done: tar archives, reading and writing (`tests/programs/compress_tar.ds`, with archives
   from GNU tar in its GNU and POSIX formats, a `.tar.gz`, and Python's base-256 numbers).

## Later

- **Streaming**: a decompressor that keeps its state between calls, for the Discord
  gateway's `zlib-stream` frames, or bodies too large to hold. A handle into a table of
  `z_stream`s, as `sqlite` keeps databases.
- **HTTP**: `Accept-Encoding: gzip` in the client, and gzipping responses in the server.
  **Fixed after:** `Client.decompress` (on by default) and the `http::gzip` finisher for
  `Server.after`: see "Compression" in [http.md](http.md).
- Preset dictionaries for zlib.
- Writing zip64, for archives over 4 GiB or 65535 files; reading zip files a part at a time
  from a file, rather than whole.
