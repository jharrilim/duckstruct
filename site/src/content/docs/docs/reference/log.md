---
title: log
description: Lines on stderr with a level and fields, chosen by whoever runs the program with LOG.
---

```duckstruct nocheck
use log::{ Logger, Level, Record, trace, debug, info, warn, error, enabled }
```

`log` is a builtin module, on both backends: `use log::...` means this one, not a `log.ds`
of your own. It writes lines to stderr, apart from what the program prints, each with how
much it matters (its level) and any fields you give it. Whoever runs the program chooses
which levels they see, with the `LOG` environment variable, without a rebuild.

```duckstruct
use log::{ Logger, Level }

let log = Logger::named("pengy")
log.info("server listening", { port: 5020, addr: "0.0.0.0" })
log.warn("slow query", { ms: 812 })
log.debug(f() = "state: " + [1, 2, 3].length())   // made only if debug lines are shown
log::info("no logger needed")                     // the process's own logger
```

```text
2026-12-16T21:47:23.123Z INFO  pengy: server listening addr=0.0.0.0 port=5020
2026-12-16T21:47:23.124Z WARN  pengy: slow query ms=812
2026-12-16T21:47:23.124Z INFO  no logger needed
```

## Levels

```duckstruct nocheck
pub enum Level { Trace, Debug, Info, Warn, Error, Off }
```

A logger writes lines at its level and above: `Info` unless set, so `trace` and `debug`
lines are left out. `Off` writes none.

| Method | Does |
| --- | --- |
| `Logger::named(name)` | a logger whose lines carry `name` |
| `log.trace(message, fields = {})`, `.debug`, `.info`, `.warn`, `.error` | a line at that level |
| `log.level(level)` | the logger, writing from `level` up (unless `LOG` says otherwise) |
| `log.with(fields)` | the logger, putting `fields` on each line |
| `log.json()`, `log.text()` | the logger, writing JSON lines or text ones (unless `LOG_FORMAT` says otherwise) |
| `log.to(handler)` | the logger, giving each line to `handler` in place of writing it |
| `log.enabled(level)` | whether a line at `level` would be written |
| `log::trace(...)` ... `log::error(...)`, `log::enabled(level)` | the same, on the process's own logger, whose lines have no name |

A logger is a value, like a [`Server`](../http/): `level`, `with`, `json`, `text` and `to`
each give a new one, and the one they were called on stays as it was. Hand a library the
logger it should use, or let it make one named after itself.

## Messages and fields

A message is a string, or a function giving one, `f() = "..."`, which is called only when
the line is written: put what's costly to work out in one. `enabled` guards work that isn't
one message.

Fields are any object: each field's name and value go on the line, written as
[`json::encode`](../json/#writing-any-value) writes them, in the order of their names. A
logger's fields (from `with`) come first, then the line's; a name given twice keeps the
later value.

```duckstruct
use log::{ Logger }

let log = Logger::named("api")
let req = log.with({ request_id: "f3a9" })
req.info("handled", { status: 200, ms: 4.5 })
req.error("failed", { error: "no such user", user: { id: 7 } })
```

```text
2026-12-16T21:47:23.123Z INFO  api: handled request_id=f3a9 ms=4.5 status=200
2026-12-16T21:47:23.124Z ERROR api: failed request_id=f3a9 error="no such user" user={"id":7}
```

Fields are worked out before the call, as any arguments are, even for a line that isn't
written.

## Text and JSON lines

A text line is the time in UTC, the level, the logger's name, the message, then
`name=value` for each field. A string value is written bare when it's only letters, digits
and `-._/:@`, and in quotes otherwise, so a line can always be split up again (it's
[logfmt](https://brandur.org/logfmt)). Line breaks in a message are written as `\n`, so each
line is one record.

A JSON line is one object, for a log collector: `time`, `level` (lower case), `logger` (left
out for the process's own), `msg`, then the fields. A field named like one of those four
gets a `_` before it.

```text
{"time":"2026-12-16T21:47:23.123Z","level":"info","logger":"api","msg":"handled","request_id":"f3a9","ms":4.5,"status":200}
```

## `LOG` and `LOG_FORMAT`

Both are read once, when the program starts, and win over what the code says, so whoever
runs it can always see more, or less:

| `LOG=` | Does |
| --- | --- |
| `debug` | every logger writes from `debug` up |
| `pengy=debug,http=warn` | those loggers, by their whole names |
| `pengy=debug,warn` | `pengy` from `debug`, every other logger from `warn` |
| `off` | no lines at all |

```bash
LOG=pengy=debug,warn LOG_FORMAT=json ./server
```

Levels are matched in any case (`warning` is `warn` too); a logger's own level (from
`level`) counts only when `LOG` says nothing for it. `LOG_FORMAT` is `text` or `json`, for
every logger. A part of either that can't be read is said once, on stderr, and left out.

In a page, there's no environment: `LOG` and `LOG_FORMAT` are empty, and lines go to the
browser's console.

## Handlers

`log.to(handler)` gives each line to `handler` as a `Record`, to write it anywhere else,
count it, or keep it for a test. Only lines at the logger's level reach it.

```duckstruct nocheck
pub struct Record {
  time: number,      // milliseconds since 1970, UTC
  level: Level,
  logger: string,    // "" for the process's own
  message: string,
  fields: [Field],   // json's Field: a key and a Json
}
```

```duckstruct
use log::{ Logger, Record }

let seen = Logger::named("test").to(f(r: Record) = print("saw: " + r.message))
seen.info("hello")    // saw: hello
seen.debug("hidden")
```

To keep lines in a file, send stderr there (`./server 2>> app.log`), or write them from a
handler.
