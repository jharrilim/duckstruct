---
title: path
description: /-separated paths taken apart, put together and tidied, and wildcards matched, as text.
tableOfContents:
  maxHeadingLevel: 4
---

Paths taken apart, put together and tidied, and wildcards matched. It works on paths as text,
with `/` between their parts, as Linux, macOS and URLs have them. Nothing in it reads the
disk: [`os::absolute`](../os/#absolute) and
[`file::glob`](../file/#glob) are the parts that do.

```duckstruct nocheck
use path
```

**Backends:** both. `path` is a builtin module: `use path` means this one, not a `path.ds` of
your own. Its functions are written with the module's name, `path::join(a, b)`, as other
modules have a `join` too.

```duckstruct
use path

let config = path::join("/home/duck", ".config/pond/settings.toml")
print(path::parent(config))      // /home/duck/.config/pond
print(path::filename(config))    // settings.toml
print(path::stem(config))        // settings
print(path::extension(config))   // toml
```

## Index

### Functions

| Name | Description |
| --- | --- |
| [`extension`](#extension) | Returns the filename after its last `.`, or `""` when it has no extension. |
| [`filename`](#filename) | Returns the last part of `p`. |
| [`is_absolute`](#is_absolute) | Returns whether `p` starts with `/`. |
| [`join`](#join) | Returns `rest` after `base`, with one `/` between them. |
| [`matches`](#matches) | Returns whether `name` fits the wildcard `pattern`. |
| [`normalize`](#normalize) | Returns `p` without `.` parts, doubled `/`s, a `/` at the end, or a `..` after a name it takes off. |
| [`parent`](#parent) | Returns `p` without its last part. |
| [`stem`](#stem) | Returns the filename before its extension's `.`. |

## Functions

### `extension`

```duckstruct nocheck
f extension(p: string): string
```

Returns the filename after its last `.`, or `""` when it has no extension.

A name that starts with its only `.`, as `.bashrc` does, has no extension, and nor has `..`.
See [Parts of a path](#parts-of-a-path) for more cases.

```duckstruct
use path

print(path::extension("b.tar.gz"))   // gz
print(path::extension(".bashrc") == "")   // true
```

### `filename`

```duckstruct nocheck
f filename(p: string): string
```

Returns the last part of `p`. A `/` at the end doesn't make another part, so
`filename("a/b/")` is `"b"`. The root's filename is `""`. See
[Parts of a path](#parts-of-a-path).

### `is_absolute`

```duckstruct nocheck
f is_absolute(p: string): boolean
```

Returns whether `p` starts with `/`. Such a path starts at the root.

### `join`

```duckstruct nocheck
f join(base: string, rest: string): string
```

Returns `rest` after `base`, with one `/` between them.

A `rest` that's absolute replaces `base`, as joining a path a user gave onto a default should,
and so does any `rest` when `base` is `""`. An empty `rest` leaves `base` as it is.

`join` doesn't tidy what it returns: [`normalize`](#normalize) does.

```duckstruct
use path

print(path::join("logs", "today.txt"))     // logs/today.txt
print(path::join("logs/", "today.txt"))    // logs/today.txt
print(path::join("logs", "/var/log"))      // /var/log
print(path::join("", "today.txt"))         // today.txt
```

### `matches`

```duckstruct nocheck
f matches(name: string, pattern: string): boolean
```

Returns whether `name` fits the wildcard `pattern`. It fits as a shell's wildcards have it,
a part (between `/`s) at a time:

| In `pattern` | Fits |
| --- | --- |
| `*` | any run of characters but `/`, none included |
| `?` | one character but `/` |
| `[abc]`, `[a-z]` | one of the characters in the set, or in the range |
| `[!abc]` | one character not in the set |
| `**`, as a whole part | any number of parts, none included |
| `\` | the character after it, as itself |

A part of `name` that starts with `.` fits only a part of `pattern` that starts with `.`, so
`*` doesn't fit `.git`, as in a shell. A `]` first in a set (after a `!`, if that's first) is
one of its characters.

[`file::glob`](../file/#glob) finds the files on disk that fit a pattern.

```duckstruct
use path

print(path::matches("report.txt", "*.txt"))          // true
print(path::matches("src/main.ds", "*.ds"))          // false: * doesn't go past a /
print(path::matches("src/deep/er/main.ds", "src/**/*.ds"))   // true
print(path::matches("src/main.ds", "src/**/*.ds"))   // true
print(path::matches("v2", "v[0-9]"))                 // true
print(path::matches(".hidden", "*"))                 // false
print(path::matches("what?", "what\\?"))             // true
```

### `normalize`

```duckstruct nocheck
f normalize(p: string): string
```

Returns `p` without `.` parts, doubled `/`s, a `/` at the end, or a `..` after a name it takes
off.

Each `..` takes the name before it off with it. A `..` at the start of a relative path stays,
and one at the root is the root. `normalize("")` is `"."`.

As it works on the text, `normalize("link/..")` is `.` even when `link` is a link to a folder
somewhere else, where the system would go to that folder's parent.

```duckstruct
use path

print(path::normalize("a//b/./c/"))       // a/b/c
print(path::normalize("a/b/../../c"))     // c
print(path::normalize("../a/./.."))       // ..
print(path::normalize("/../etc"))         // /etc
print(path::normalize("./"))              // .
```

### `parent`

```duckstruct nocheck
f parent(p: string): string
```

Returns `p` without its last part: `""` for a lone name, and `"/"` for the root or a part just
under it.

It takes the last part off as it's written, so [`normalize`](#normalize) first for the folder
a path means: `parent("./a/./b")` is `"./a/."`. See [Parts of a path](#parts-of-a-path).

### `stem`

```duckstruct nocheck
f stem(p: string): string
```

Returns the filename before its extension's `.`: the whole filename when it has no
[`extension`](#extension). See [Parts of a path](#parts-of-a-path).

## Notes

### Parts of a path

A `/` at the end doesn't make another part, so `"a/b/"` is in `"a"` and named `"b"`.
[`parent`](#parent) takes the last part off as it's written, so normalize first for the folder
a path means:

| `p` | `parent(p)` | `filename(p)` | `stem(p)` | `extension(p)` |
| --- | --- | --- | --- | --- |
| `"a/b.txt"` | `"a"` | `"b.txt"` | `"b"` | `"txt"` |
| `"a/b/"` | `"a"` | `"b"` | `"b"` | `""` |
| `"b.tar.gz"` | `""` | `"b.tar.gz"` | `"b.tar"` | `"gz"` |
| `".bashrc"` | `""` | `".bashrc"` | `".bashrc"` | `""` |
| `"notes."` | `""` | `"notes."` | `"notes"` | `""` |
| `"/a"` | `"/"` | `"a"` | `"a"` | `""` |
| `"/"` | `"/"` | `""` | `""` | `""` |
| `"./a/./b"` | `"./a/."` | `"b"` | `"b"` | `""` |

A name that starts with its only `.`, as `.bashrc` does, has no extension.

## See also

- [`file`](../file/#glob): `glob`, for the files on disk that fit a pattern.
- [`os`](../os/#absolute): `absolute`, and where things go on disk.
