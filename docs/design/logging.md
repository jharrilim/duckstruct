# Logging: the `log` module

Status: built, all three steps. Users' docs: the reference page (`site/.../reference/log.md`).

Asked for in [jharrilim/duckstruct#61](https://github.com/jharrilim/duckstruct/issues/61): levels, structured
fields and a stderr default, so a program can say "this is a warning" and let whoever runs it
choose what to see, apart from what it prints.

## Goal

```duckstruct nocheck
use log::{ Logger, Level }

let log = Logger::new("pengy")
log.info("server listening", { port: 5020, addr: "0.0.0.0" })
log.warn("slow query: " + ms + " ms")
log.debug(f() = "state: " + expensive_dump())   // the closure runs only if debug is on
let req_log = log.with({ request_id: id })      // its lines carry request_id too
req_log.error("request failed", { code: 42 })

log::info("no logger needed")                   // the process's own, named ""
```

```text
$ LOG=debug ./server
2026-12-16T21:47:23.123Z INFO  pengy: server listening port=5020 addr=0.0.0.0
$ LOG=pengy=debug,http=warn LOG_FORMAT=json ./server
{"time":"2026-12-16T21:47:23.123Z","level":"info","logger":"pengy","msg":"server listening","port":5020,"addr":"0.0.0.0"}
```

## The API

```duckstruct nocheck
pub enum Level { Trace, Debug, Info, Warn, Error, Off }

// What a handler gets.
pub struct Record { time: number, level: Level, logger: string, message: string, fields: [Field] }

Logger::new(name: string): Logger
log.level(l: Level): Logger       // the level when LOG doesn't say; Info if never set
log.with(fields): Logger          // fields every line carries, after its parents'
log.json(): Logger, log.text(): Logger
log.to(handler: f(Record)): Logger   // lines go to `handler` in place of stderr
log.enabled(l: Level): boolean
log.trace(message, fields = {}), .debug, .info, .warn, .error
// message: a string, or `f(): string`, called only when the level is on
// fields: any object, written as json::to_json writes it

log::trace(...) ... log::error(...), log::enabled(l)   // the process's logger, named ""
```

## Decisions

- **No mutable state.** Values are never reassigned, so there's no `log::set_level`. The
  process's own settings come from the environment, read once when the program starts (a
  module's top-level `let`, as `http`'s limits are). Anything else is a `Logger` value, built
  by chained calls like a `Server`, and handed to the code that uses it. A library takes a
  `Logger` (or makes its own, named after itself) and can't change the program's.
- **`LOG` wins over the code.** `LOG=debug` sets every logger's level; `LOG=pengy=debug,http=warn`
  sets those named, and a bare level among them the rest. `.level(...)` is only the level when
  `LOG` says nothing for that logger, so whoever runs the program can always turn on debug
  output without a rebuild, as with Rust's `RUST_LOG`. Names match a logger's whole name.
  Levels are matched without regard to case; a part of `LOG` that can't be read is reported
  once, on stderr, and left out.
- **Fields are any object**, `{ port: 5020 }`, written through `json::to_json` (step 1). A
  program can't look at an arbitrary object's fields itself; only code the compiler writes for
  each type can, as for `print`. A generic `to_json` is useful beyond logging too:
  `http::json(200, { ok: true })` without declaring a struct. A logger's fields come first, then
  the line's; a name given twice keeps the later value.
- **Text by default, JSON by a switch**: `LOG_FORMAT=json` or `.json()`, with `LOG_FORMAT` winning
  as `LOG` does. Text is `<time> <LEVEL> <logger>: <message> <name>=<value>...`, the time in UTC
  to the millisecond, the level padded to five, `<logger>: ` left out for the process's own.
  A value is as JSON writes it; a string is written bare when it's only letters, digits and
  `-._/:@`, and as a JSON string otherwise, so a line can always be split again (logfmt). A
  message's line breaks are written as `\n`, so one record is one line. JSON is one object per
  line: `time`, `level` (lower case), `logger`, `msg`, then the fields; a field named like one of
  those four is written with a `_` before it.
- **stderr, or a handler.** Lines go to stderr, apart from whatever the program prints. A file:
  `2>> app.log`, or a handler. A file sink of its own would mean either a task to await on every
  log call, or blocking writes on the main thread; neither is worth it yet. A handler gets the
  `Record`, unformatted, so it can write it anywhere, count it, or keep it for a test.
- **Laziness**: a message can be `f(): string`, called only when the level is on, and
  `enabled(level)` guards work that isn't one string. Fields are worked out before the call, as
  arguments are: put costly ones under `enabled`.
- **One write per line.** Each record is written with one call, so lines can't interleave. There
  are no threads yet ([jharrilim/duckstruct#32](https://github.com/jharrilim/duckstruct/issues/32));
  when there are, the write is where the lock goes.
- **Both backends.** In a page, stderr is the console (`console.error`, as `eprint` is), and `LOG`
  is read as `os::env` reads it there.
- **The name `log`** sits beside `math::log`, the logarithm. They're reached by different paths,
  so they don't clash.

## `json::to_json(value)` for any value

Step 1, its own piece of work:

- `json::to_json(value): Json` and `json::encode(value): string` (JSON text) for a value of any
  type JSON can write: numbers, strings, booleans, arrays, maps with string keys, `Option`s, plain
  objects, structs and enums, nested.
- **Written by the compiler, from the value's kind**, as `print`'s text is
  (`crates/codegen/src/llvm/mir/lower/text.rs`, and `text` in the JavaScript runtime's
  `values.js`): one writer per kind of value, giving JSON text; `to_json` parses that. The
  encoders `T::encode` gives are written while linking, from a type named in the code, and can't
  see a plain object's type; these can.
- **The same rules as `T::encode`** ([json.md](json.md)): struct fields in declared order, a plain
  object's in the order of their names (as `print` writes them), `None` as `null`, enums tagged
  with `"type"`, an enum of names alone as strings; `nan` and the infinities as `null`, as
  `JSON.stringify` does. `T::encode(x)` and `json::encode(x)` give the same text.
- **A value JSON can't write is a compile error** where it's passed: a function, a task, bytes, a
  map whose keys aren't strings, anywhere inside it, naming where, as `T::encode` reports.
- This changes json.md's decision "an associated function, not `json::encode(value)`": that held
  for encoders written while linking; the codegen writers don't need the type named.

## Tests

- `to_json`: plain objects, structs, enums, options, maps, nesting, odd numbers and strings with
  quotes and line breaks; the same text as `T::encode` for the same values; the compile errors.
- `log`: each level against each threshold; `LOG` with one level, with names, with a bad part, and
  over `.level()`; text and JSON lines, with fields from a logger and a line, and clashing names;
  a closure not called when filtered; a handler getting records. On both backends; stderr is
  checked with the `.err` files the program tests already compare.

## Steps

1. `json::to_json` and `json::encode` for any value, on both backends. *(Done:
   `tests/programs/json_any.ds`, and `tests/cli_check.rs` for the errors. Strings are
   quoted by a new leaf, `__json_quote` (a table of each byte's escape natively,
   `JSON.stringify` in JavaScript), which `stringify` uses too. A `Json` is written as what it
   holds. `{}` was an empty block then; it's the empty object since
   [jharrilim/duckstruct#98](https://github.com/jharrilim/duckstruct/pull/98), so `fields = {}`
   is the methods' default.)*
2. The `log` module. *(Done: `tests/programs/log.ds`, through a handler, and
   `tests/log_lines.rs` for stderr, `LOG` and `LOG_FORMAT`, on both backends. `Logger::new`
   was first `Logger::named`, while `new` was a reserved word. Two leaves of its own, `__log_env` and
   `__log_write`, as `os` (whose are the same natively) is native only: `process.env` and
   `console.error` in JavaScript. A field that isn't an object is one field, `value`. The
   JSON line leaves `logger` out for the process's own, as the text line does.)*
3. Docs: a reference page for `log`; `json`'s page for `to_json`; `http::json` with a plain object.
   *(Done.)*

## Later

- A file sink, once there's a way to write without a task (or a background writer thread).
- Sampling, rate limits, and per-module levels by prefix (`LOG=http*=debug`).
- `log.with(...)` carried through tasks implicitly (a context), as `tracing`'s spans are.
