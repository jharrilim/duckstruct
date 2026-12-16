---
title: os
description: A program's arguments, its exit status, and the environment variables it runs with.
---

```duckstruct nocheck
use os::{ args, exit, env }
```

`os` is a builtin module: `use os::...` means this one, not an `os.ds` of your own. It
gives what a command-line program needs: its arguments, its exit status and its environment
variables.
It needs a native build: see [Targets](../../cli/#targets).

| Function | Gives |
|---|---|
| `args()` | `[string]`: the arguments the program was started with |
| `exit(status)` | nothing: the program ends there, with `status` |
| `env(name)` | `Option<string>`: an environment variable's value |

## Arguments

`args()` is an array of strings, without the program's own name. It's empty when there are
none.

```duckstruct
use os::{ args }

let name = match args().get(0) {
  Option::Some { value } => value,
  Option::None => "duck",
}
print("hello, " + name)   // hello, duck, without arguments
```

Run a program with `ds run`, and its arguments go after `--`:

```bash
ds run hello.ds -- Daisy
```

An argument is given as it was passed, spaces and all. Bytes in one that aren't UTF-8 are
replaced with `�`, as a `string` is always UTF-8.

## Exit status

A program ends with status 0, or 1 if it fails. `exit(status)` ends it at once with another:

```duckstruct
use os::{ args, exit }

f usage() = {
  print("usage: greet <name>")
  exit(2)
}

let name = match args().get(0) {
  Option::Some { value } => value,
  Option::None => usage(),
}
print("hello, " + name)
```

`exit` never comes back, and nor does a function that ends with it. So `usage()` fits where a
`string` is needed, and `name` is a `string`.

A status is a whole number from 0 to 255. Anything else stops the program with an error, and
status 1.

What's been printed is kept, and open databases are closed. But a
[`with let`](../../syntax/#closing-what-you-open-with-let) around the `exit` doesn't call
`close()`, and tasks that are still running stop where they are.

## Environment variables

`env(name)` is `Option::Some { value }` with the variable's value, or `Option::None` when it
isn't set.

A variable set to `""` is `Option::Some` with an empty value, not `Option::None`. A name
that's empty or holds `=` is never set.

The environment is the one the program runs in, so `env` is never worked out when the
program is compiled.

A server takes the port to listen on from `PORT`, as hosts like Heroku set it, and uses
its own when it isn't set:

```duckstruct
use os::{ env }

let port = match env("PORT") {
  Option::Some { value } => value,
  Option::None => "8080",
}
print("would listen on 0.0.0.0:" + port)   // would listen on 0.0.0.0:8080, without PORT
```
