---
title: path
description: /-separated paths taken apart, put together and tidied, and wildcards matched, as text.
---

```duckstruct nocheck
use path
```

`path` is a builtin module, on both backends: `use path` means this one, not a `path.ds` of
your own. Its functions are written with the module's name, `path::join(a, b)`, as other
modules have a `join` too. It works on paths as text, with `/` between their parts, as Linux,
macOS and URLs have them. Nothing in it reads the disk: [`os::absolute`](../os/#paths-and-where-things-go)
and [`file::glob`](../file/#wildcards) are the parts that do.

| Function | Gives |
| --- | --- |
| `path::join(base, rest)` | `rest` after `base`, with one `/` between them; `rest` itself when it's absolute |
| `path::parent(p)` | `p` without its last part |
| `path::filename(p)` | the last part of `p` |
| `path::stem(p)`, `path::extension(p)` | the filename before and after its last `.` |
| `path::is_absolute(p)` | whether `p` starts with `/` |
| `path::normalize(p)` | `p` without `.` parts, doubled `/`s, a `/` at the end, or a `..` after a name it takes off |
| `path::matches(name, pattern)` | whether `name` fits the wildcard `pattern` |

```duckstruct
use path

let config = path::join("/home/duck", ".config/pond/settings.toml")
print(path::parent(config))      // /home/duck/.config/pond
print(path::filename(config))    // settings.toml
print(path::stem(config))        // settings
print(path::extension(config))   // toml
```

## Putting paths together

`join` puts one `/` between its two paths. A `rest` that's absolute replaces `base`, as joining
a path a user gave onto a default should, and an empty one leaves `base` as it is:

```duckstruct
use path

print(path::join("logs", "today.txt"))     // logs/today.txt
print(path::join("logs/", "today.txt"))    // logs/today.txt
print(path::join("logs", "/var/log"))      // /var/log
print(path::join("", "today.txt"))         // today.txt
```

`join` doesn't tidy what it gives: `normalize` does. It takes out `.` parts, doubled `/`s and
a `/` at the end, and takes a `..` and the name before it off. A `..` at the start of a
relative path stays, and one at the root is the root:

```duckstruct
use path

print(path::normalize("a//b/./c/"))       // a/b/c
print(path::normalize("a/b/../../c"))     // c
print(path::normalize("../a/./.."))       // ..
print(path::normalize("/../etc"))         // /etc
print(path::normalize("./"))              // .
```

As it works on the text, `normalize("link/..")` is `.` even when `link` is a link to a folder
somewhere else, where the system would go to that folder's parent.

## Taking paths apart

A `/` at the end doesn't make another part, so `"a/b/"` is in `"a"` and named `"b"`. `parent`
takes the last part off as it's written, so normalize first for the folder a path means:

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

## Wildcards

`matches(name, pattern)` is whether `name` fits `pattern`, as a shell's wildcards have it:

| In `pattern` | Fits |
| --- | --- |
| `*` | any run of characters but `/`, none included |
| `?` | one character but `/` |
| `[abc]`, `[a-z]` | one of the characters in the set, or in the range |
| `[!abc]` | one character not in the set |
| `**`, as a whole part | any number of parts, none included |
| `\` | the character after it, as itself |

A part of `name` that starts with `.` fits only a part of `pattern` that starts with `.`, so
`*` doesn't fit `.git`, as in a shell.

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

[`file::glob`](../file/#wildcards) finds the files on disk that fit a pattern.
