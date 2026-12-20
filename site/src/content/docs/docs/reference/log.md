---
title: log
description: Lines on stderr with a level and fields, chosen by whoever runs the program with LOG.
tableOfContents:
  maxHeadingLevel: 4
---

Lines written to stderr, apart from what the program prints, each with how much it matters
(its level) and any fields you give it. Whoever runs the program chooses which levels they
see, with the `LOG` environment variable, without a rebuild.

```duckstruct nocheck
use log::{ Logger, Level, Record, trace, debug, info, warn, error, enabled }
```

**Backends:** both. `log` is a builtin module: `use log::...` means this one, not a `log.ds`
of your own.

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

## Index

### Functions

| Name | Description |
| --- | --- |
| [`debug`](#debug) | Writes a line at `Debug` from the process's own logger. |
| [`enabled`](#enabled) | Returns whether the process's own logger writes lines at `level`. |
| [`error`](#error) | Writes a line at `Error` from the process's own logger. |
| [`info`](#info) | Writes a line at `Info` from the process's own logger. |
| [`trace`](#trace) | Writes a line at `Trace` from the process's own logger. |
| [`warn`](#warn) | Writes a line at `Warn` from the process's own logger. |

### Types

| Name | Description |
| --- | --- |
| [`Level`](#level) | How much a line matters, least first. |
| [`Logger`](#logger) | A logger: a name, a level, fields, a format and where its lines go. |
| [`Record`](#record) | A line, as a handler gets it. |

## Functions

### `debug`

```duckstruct nocheck
f debug(message: string | f(): string, fields = {})
```

Writes a line at `Debug` from the process's own logger. Its lines have no name. It's
[`Logger.debug`](#loggerdebug) on that logger; see [Messages and fields](#messages-and-fields).

### `enabled`

```duckstruct nocheck
f enabled(level: Level): boolean
```

Returns whether the process's own logger writes lines at `level`. It's
[`Logger.enabled`](#loggerenabled) on that logger.

### `error`

```duckstruct nocheck
f error(message: string | f(): string, fields = {})
```

Writes a line at `Error` from the process's own logger. Its lines have no name. It's
[`Logger.error`](#loggererror) on that logger; see [Messages and fields](#messages-and-fields).

### `info`

```duckstruct nocheck
f info(message: string | f(): string, fields = {})
```

Writes a line at `Info` from the process's own logger. Its lines have no name. It's
[`Logger.info`](#loggerinfo) on that logger; see [Messages and fields](#messages-and-fields).

```duckstruct
use log

log::info("no logger needed")
log::warn("disk nearly full", { free_mb: 120 })
```

```text
2026-12-16T21:47:23.124Z INFO  no logger needed
2026-12-16T21:47:23.124Z WARN  disk nearly full free_mb=120
```

### `trace`

```duckstruct nocheck
f trace(message: string | f(): string, fields = {})
```

Writes a line at `Trace` from the process's own logger. Its lines have no name. It's
[`Logger.trace`](#loggertrace) on that logger; see [Messages and fields](#messages-and-fields).

### `warn`

```duckstruct nocheck
f warn(message: string | f(): string, fields = {})
```

Writes a line at `Warn` from the process's own logger. Its lines have no name. It's
[`Logger.warn`](#loggerwarn) on that logger; see [Messages and fields](#messages-and-fields).

## Types

### `Level`

```duckstruct nocheck
pub enum Level { Trace, Debug, Info, Warn, Error, Off }
```

How much a line matters, least first.

A logger writes lines at its level and above: `Info` unless set, so `trace` and `debug`
lines are left out. `Off`, as a logger's level, writes none. Whoever runs the program can
choose other levels with [`LOG`](#log-and-log_format).

### `Logger`

```duckstruct nocheck
pub struct Logger {
  name: string,
  threshold: Option<Level> = Option::None,
  fields: [Field] = [],
  format: string = "",
  handler: Option<f(Record)> = Option::None,
}
```

A logger: a name, a level, fields, a format and where its lines go. Make one with
[`Logger::named`](#loggernamed), and set it up with [`level`](#loggerlevel),
[`with`](#loggerwith), [`json`](#loggerjson), [`text`](#loggertext) and [`to`](#loggerto).

A logger is a value, like a [`Server`](../http/): `level`, `with`, `json`, `text` and `to`
each return a new one, and the one they were called on stays as it was. Hand a library the
logger it should use, or let it make one named after itself.

#### `Logger.debug`

```duckstruct nocheck
f debug(self, message: string | f(): string, fields = {})
```

Writes a line at `Debug`, if the logger writes lines at that level. See
[Messages and fields](#messages-and-fields).

#### `Logger.enabled`

```duckstruct nocheck
f enabled(self, level: Level): boolean
```

Returns whether a line at `level` would be written. It guards work that isn't one message;
for one message, pass a function (see [Messages and fields](#messages-and-fields)).

```duckstruct
use log::{ Logger, Level }

let log = Logger::named("pengy")
if log.enabled(Level::Debug) {
  for n in [1, 2, 3] log.debug("item", { n })
}
print(log.enabled(Level::Info))   // true (unless LOG says otherwise)
```

#### `Logger.error`

```duckstruct nocheck
f error(self, message: string | f(): string, fields = {})
```

Writes a line at `Error`, if the logger writes lines at that level. See
[Messages and fields](#messages-and-fields).

#### `Logger.info`

```duckstruct nocheck
f info(self, message: string | f(): string, fields = {})
```

Writes a line at `Info`, if the logger writes lines at that level. See
[Messages and fields](#messages-and-fields).

#### `Logger.json`

```duckstruct nocheck
f json(self): Logger
```

Returns the logger, writing JSON lines, unless [`LOG_FORMAT`](#log-and-log_format) says
otherwise. See [Text and JSON lines](#text-and-json-lines).

#### `Logger.level`

```duckstruct nocheck
f level(self, level: Level): Logger
```

Returns the logger, writing lines from `level` up, unless [`LOG`](#log-and-log_format) says
otherwise.

#### `Logger.named`

```duckstruct nocheck
f named(name: string): Logger
```

Returns a logger whose lines carry `name`, at `Info` unless [`LOG`](#log-and-log_format) says
otherwise. It's a function of the type, called as `Logger::named(name)`.

#### `Logger.text`

```duckstruct nocheck
f text(self): Logger
```

Returns the logger, writing text lines, unless [`LOG_FORMAT`](#log-and-log_format) says
otherwise. See [Text and JSON lines](#text-and-json-lines).

#### `Logger.to`

```duckstruct nocheck
f to(self, handler: f(Record)): Logger
```

Returns the logger, giving each line to `handler` as a [`Record`](#record) in place of
writing it, to write it anywhere else, count it, or keep it for a test. Only lines at the
logger's level reach it.

To keep lines in a file, send stderr there (`./server 2>> app.log`), or write them from a
handler.

```duckstruct
use log::{ Logger, Record }

let seen = Logger::named("test").to(f(r: Record) = print("saw: " + r.message))
seen.info("hello")    // saw: hello
seen.debug("hidden")
```

#### `Logger.trace`

```duckstruct nocheck
f trace(self, message: string | f(): string, fields = {})
```

Writes a line at `Trace`, if the logger writes lines at that level. See
[Messages and fields](#messages-and-fields).

#### `Logger.warn`

```duckstruct nocheck
f warn(self, message: string | f(): string, fields = {})
```

Writes a line at `Warn`, if the logger writes lines at that level. See
[Messages and fields](#messages-and-fields).

#### `Logger.with`

```duckstruct nocheck
f with(self, fields): Logger
```

Returns the logger, putting `fields`, an object, on each of its lines, after its own. See
[Messages and fields](#messages-and-fields).

### `Record`

```duckstruct nocheck
pub struct Record {
  time: number,      // milliseconds since 1970, UTC
  level: Level,
  logger: string,    // "" for the process's own
  message: string,
  fields: [Field],   // json's Field: a key and a Json; the logger's, then the line's
}
```

A line, as a handler gets it. [`Logger.to`](#loggerto) sets the handler.

## Notes

### Messages and fields

A message is a string, or a function returning one, `f() = "..."`, which is called only when
the line is written: put what's costly to work out in one. [`enabled`](#loggerenabled) guards
work that isn't one message.

Fields are any object: each field's name and value go on the line, written as
[`json::encode`](../json/#writing-any-value) writes them, in the order of their names. A
logger's fields (from [`with`](#loggerwith)) come first, then the line's; a name given twice
keeps the later value.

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

### Text and JSON lines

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

### `LOG` and `LOG_FORMAT`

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
[`level`](#loggerlevel)) counts only when `LOG` says nothing for it. `LOG_FORMAT` is `text`
or `json`, for every logger. A part of either that can't be read is said once, on stderr,
and left out.

In a page, there's no environment: `LOG` and `LOG_FORMAT` are empty, and lines go to the
browser's console.

## See also

- [`json`](../json/#writing-any-value): how field values are written.
- [`os`](../os/): environment variables.
