# Bytes: a primitive type for raw data

Status: done. Comes before the `net` module ([net.md](net.md)), which needs it.

## Goal

A `bytes` value is an immutable sequence of numbers from 0 to 255: what files, sockets
and binary formats hold before anything says it's text. Programs can build bytes, take
them apart, turn them into text and back, and read and write them with files and the
network, the same on both backends.

## Why strings can't do it

- **A string is text.** Its methods count characters (Unicode code points), and both
  backends keep it as well-formed Unicode: JavaScript strings can't hold arbitrary bytes
  at all, and on LLVM a string is UTF-8 that every method assumes is valid. Bytes that
  aren't UTF-8 (an image, a compressed body, a binary protocol) have no faithful string.
- **Text arrives in pieces.** A socket gives whatever has arrived, and a chunk can end in
  the middle of a character's bytes. Only a byte type can hold the piece until the rest
  comes.
- **Protocols count bytes.** HTTP's `Content-Length`, length-prefixed frames, and
  offsets in binary formats are all in bytes. With text alone, `"é".length()` is 1 but
  it's 2 bytes on the wire.
- **`[number]` isn't it either.** On LLVM each element is an 8-byte float, so a 1 MB
  read would take 8 MB, and nothing would stop a 256 or a 1.5 from getting in.

So bytes come first, as their own type, and `net` is built on them.

## The type

`bytes` is a primitive type, written in lowercase as `number`, `string` and `boolean`
are. It's immutable: every operation gives a new value (updated in place on LLVM when
nothing else holds it, as strings and arrays are).

```duckstruct nocheck
let greeting = "héllo".to_bytes()           // UTF-8: [104, 195, 169, 108, 108, 111]
print(greeting.length())                     // 6
print(greeting[1])                           // 195
let header = [202, 254].to_bytes() + greeting.slice(0, 2)
match header.slice(2).to_text() {
  Result::Ok(value) => print(value),      // h + the first byte of é: an error
  Result::Err(error) => print(error.message()),   // not UTF-8: byte 1 (195) starts a character that doesn't finish
}
```

### Making bytes

| Expression | Gives |
|---|---|
| `s.to_bytes()` | A string's UTF-8 bytes. Never fails. |
| `xs.to_bytes()` | An array of numbers as bytes. Each must be a whole number from 0 to 255; any other stops the program saying which, as an index out of range does. |
| `a + b` | The two joined. |

No bytes at all is `b""`.

### Byte literals

`b"..."` writes bytes directly, as Rust's byte strings do:

```duckstruct nocheck
let request = b"GET / HTTP/1.0\r\n\r\n"
let magic = b"\x89PNG\r\n\x1a\n"
let accented = b"é"          // [195, 169]: a character gives its UTF-8 bytes
let empty = b""
```

- **Escapes** are a string's (`\n`, `\t`, `\r`, `\0`, `\"`, `\\`, `\$`, `\xNN`), but
  `\xNN` is any byte from `\x00` to `\xff` (a string's stops at `\x7f`, as it's UTF-8)
  and there's no `\u{N}`. A `\x` without two hex digits after it
  is an error, as is any other escape: a byte literal is often binary data, so a typo
  shouldn't quietly become a different byte.
- **Other characters** give their UTF-8 bytes, as `to_bytes()` does. Rust allows only
  ASCII here; Duckstruct's strings are UTF-8 everywhere already, so there's nothing
  ambiguous about which bytes `é` is.
- **No values in them**: `${` in a byte literal is an error saying to join with `+`
  (`b"id=" + "${id}".to_bytes()`), since a value would have to become text, then bytes,
  and the program should say how. `\$` writes a `$` as in strings, and a `$` not
  followed by `{` is just a `$`.
- **In `match`**, a byte literal is a case, as string literals are:
  `b"GET" => ...`.
- **Known while compiling**, like a string literal: `b"abc".length()` is folded to 3.
- `b` followed by a space and a string is still the name `b` and a string; only `b"`
  with nothing between is a byte literal.

### Reading bytes

| Method | Gives |
|---|---|
| `b.length()` | How many bytes |
| `b[i]` | The byte at `i`, a number; out of range stops the program, as for arrays |
| `b.slice(start, end)` | The bytes from `start` up to `end` (clamped; `end` defaults to the end) |
| `b.index_of(x)` | Where the bytes `x` first start, or `-1` (one byte is `b"\n"`, say) |
| `b.contains(x)`, `b.starts_with(x)`, `b.ends_with(x)` | Whether it does |
| `b.split(sep)` | The pieces between each `sep` (`bytes`; each byte alone for `b""`) |
| `b.to_text()` | `Result<string, TextError>`: the bytes as UTF-8 text, or where they aren't |
| `b.to_text_lossy()` | Text, with each invalid sequence replaced by `�` (U+FFFD), as browsers do |
| `b.to_array()` | The bytes as `[number]` |
| `b.to_hex()` | Lowercase hex, two digits a byte: `"cafe"` |
| `for x in b` | Each byte, as a number |

`TextError` is `{ at: number, byte: number }`: the first byte that isn't part of a valid
character, and its value. It implements `Error`: `message()` says `not UTF-8: the
character at byte 1 (195) isn't valid`. It's in every program's prelude, as `Result`
is, and so is `to_text` itself: `impl ToText for bytes`, written with `to_text_lossy`
and a built-in `__text_error_at` (where the bytes stop being UTF-8, or -1), so neither
backend builds a `Result` itself.

An invalid part of UTF-8 is a "maximal subpart", as the Unicode standard defines it: the
longest start of a valid character there, or else one byte. `to_text_lossy` puts one
U+FFFD for each, as `TextDecoder` and Rust's `String::from_utf8_lossy` do, so the
backends and the checker's folding agree.

### Everything else

- **`==`** compares byte by byte. `<` and friends put bytes in order as `memcmp` and then the
  lengths would, and so does `sort` (they didn't apply at first; a program that keeps paths as
  bytes needs it).
- **`match`**: `bytes b =>` is a type case, as `string s =>` is.
- **`print(b)`** isn't allowed, as for arrays on LLVM: print `b.to_hex()` or
  `b.to_text_lossy()` instead. Text written from bytes is a choice the program makes.
- **In strings**, `${b}` is an error for the same reason.
- **JSON** has no form for bytes: `Type::encode` and `Type::decode` of a type with a
  `bytes` field are the usual "JSON has no form for" error. Base64 in JSON can come with
  a base64 helper later.

## Representation

- **JavaScript:** a `Uint8Array`, never changed once made. `+` and `slice` copy (with
  `slice()`, not `subarray()`, so two values never share memory that one could change).
  `to_bytes()` uses `TextEncoder`, and `to_text_lossy()` `TextDecoder`;
  `__text_error_at` checks each character itself.
- **LLVM:** a counted block laid out exactly as a string's: the header
  `{ count, length, capacity }`, the bytes, and a NUL after them that nothing reads
  (bytes may hold a 0 of their own: the length is the header's). The value is a pointer
  past the header (`Kind::Bytes`). Since the layouts match, `+`, `dup`, `drop` and reuse
  are the string ones, `s.to_bytes()` shares the string's block, and so does
  `to_text_lossy()` of bytes that are valid UTF-8. Equality is `memcmp`, searching
  `memmem`; the methods are generated functions (`bytes_methods.rs`), as strings' are.
  Files are written by the header's length, not `strlen`, so a 0 byte is written too.
- **Memory report:** byte buffers count as allocations, like strings, so tests can keep
  showing `live=0`.

## The checker

- `Ty::Bytes(Option<Vec<u8>>)`: known bytes fold as known strings do, so
  `"GET".to_bytes()` is a constant and `.length()` on it is known while compiling. Known
  values up to a size limit (as for strings) so huge constants aren't copied around.
- The methods are primitive methods (`crates/std/src/primitive_methods/bytes.rs`), each
  with an `_evaluate` for known arguments, as strings' are.
- `TypeExpr` gains the `bytes` name; LLVM's `Kind` gains `Bytes`.

## Files

`file` gains `read_bytes(path): Task<Result<bytes, FileError>>` and
`write_bytes(path, data: bytes): Task<Result<number, FileError>>`, alongside `read` and
`write`. `read` keeps giving text, and now reports a file that isn't UTF-8 as
`FileError::NotText { path, at }` rather than whatever the backend did before.

## Steps

1. The type: byte literals (lexer, parser, AST, escapes and their errors), the checker's
   names, `Ty::Bytes`, type cases and `match` literals, `==`, `+`, `for`, errors for
   `print` and `${}`.
2. JavaScript backend and runtime helpers; the playground's `console.log` stand-in.
3. LLVM: `Kind::Bytes`, the buffer, `dup`/`drop`/reuse, the methods, UTF-8 functions.
4. Methods with folding (`primitive_methods/bytes.rs`), `TextError` in the prelude.
5. `file::read_bytes`, `file::write_bytes`, `FileError::NotText`.
6. Docs: a `bytes` section in core types, a reference page, the file page; byte
   literals in the site's highlighting grammar and the tree-sitter grammar.

Program tests for each method on both backends, with the memory snapshot at `live=0`,
and error snapshots for `print(b)`, `${b}`, and an out-of-range byte.

## Decisions

- **A primitive type, not `[number]`**, for size, range and speed.
- **Named `bytes`**, lowercase like the other primitives.
- **`b"..."` literals**, with `\xNN` escapes, strict about unknown escapes, and taking
  UTF-8 for other characters.
- **Bad bytes from an array stop the program** rather than giving a `Result`, as an index
  out of range does: they're a mistake in the program, not something the world did.
- **Text from bytes is a `Result`** (`to_text`), since bytes from outside may not be text;
  `to_text_lossy` for when any text will do.
- **Not printable**: the program chooses hex or text.
