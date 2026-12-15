---
title: os
description: Reading the environment variables of the system a program runs on.
---

```duckstruct nocheck
use os::{ env }
```

`os` is a builtin module: `use os::...` means this one, not an `os.ds` of your own. It
gives what a program can learn from the system it runs on, which for now is its
environment variables.

## Environment variables

| Function | Gives |
|---|---|
| `env(name)` | `Option::Some { value }` with the variable's value, or `Option::None` when it isn't set |

A variable set to `""` is `Option::Some` with an empty value, not `Option::None`. A name
that's empty or holds `=` is never set.

The environment is the one the program runs in, so `env` is never worked out when the
program is compiled. In the browser playground there's no environment, and every
variable is `Option::None`.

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
