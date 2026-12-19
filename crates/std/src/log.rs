//! Standard library `log` module (`use log::{ Logger, Level, Record, trace, debug, info,
//! warn, error, enabled }`): levels, structured fields, and lines on stderr (see
//! docs/design/logging.md).
//!
//! Written in Duckstruct, on both backends. Nothing changes once made: a `Logger` is a value
//! built by chained calls, and the process's settings come from `LOG` and `LOG_FORMAT`, read
//! once when the program starts (`__from_env`). Fields are any object, written through
//! `json::to_json`. Two leaves the backends implement by name:
//!
//! - `__log_env(name)`: an environment variable, `""` when it isn't set. `getenv` natively;
//!   `process.env` in JavaScript, `""` in a page.
//! - `__log_write(line)`: the line, and a line break, on stderr in one write. In
//!   JavaScript `console.error`, which in a page is the console.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
use time::{ now, DateTime }
use json::{ to_json, stringify, Json, Field }

// How much a line matters, least first. `Off`, as a logger's level, shows none.
pub enum Level { Trace, Debug, Info, Warn, Error, Off }

// A line, as a handler (`log.to(...)`) gets it: when (milliseconds since 1970, UTC), how
// much it matters, the logger's name (`""` for the process's own), the message, and the
// logger's fields then the line's.
pub struct Record { time: number, level: Level, logger: string, message: string, fields: [Field] }

// A logger: make one with `Logger::named(name)`, and set it up with `level`, `with`, `json`,
// `text` and `to`, each giving a new one.
pub struct Logger {
  name: string,
  threshold: Option<Level> = Option::None,
  fields: [Field] = [],
  format: string = "",
  handler: Option<f(Record)> = Option::None,
}

// A logger named `name`, at `Info` unless `LOG` says otherwise.
pub f __Logger__named(name: string): Logger = Logger { name }

f __rank(level: Level): i32 = match level {
  Level::Trace => 0,
  Level::Debug => 1,
  Level::Info => 2,
  Level::Warn => 3,
  Level::Error => 4,
  Level::Off => 5,
}

f __level_named(text: string): Option<Level> = {
  let t = text.trim().to_lowercase()
  if t == "trace" { Option::Some { value: Level::Trace } }
  else if t == "debug" { Option::Some { value: Level::Debug } }
  else if t == "info" { Option::Some { value: Level::Info } }
  else if t == "warn" || t == "warning" { Option::Some { value: Level::Warn } }
  else if t == "error" { Option::Some { value: Level::Error } }
  else if t == "off" { Option::Some { value: Level::Off } }
  else { Option::None }
}

struct __Named { name: string, level: Level }

// What `LOG` and `LOG_FORMAT` say: a level for every logger, levels for those named, and
// whether to write JSON; and the parts that couldn't be read.
struct __Settings { all: Option<Level>, named: [__Named], json: Option<boolean>, bad: [string] }

f __read_part(s: __Settings, part: string): __Settings = {
  let eq = part.index_of("=")
  if eq < 0 {
    match __level_named(part) {
      Option::Some { value } => __Settings { all: Option::Some { value }, named: s.named, json: s.json, bad: s.bad },
      Option::None => __Settings { all: s.all, named: s.named, json: s.json, bad: s.bad.push(part) },
    }
  } else {
    let name = part.slice(0, eq).trim()
    match __level_named(part.slice(eq + 1)) {
      Option::Some { value } => __Settings { all: s.all, named: s.named.push(__Named { name, level: value }), json: s.json, bad: s.bad },
      Option::None => __Settings { all: s.all, named: s.named, json: s.json, bad: s.bad.push(part) },
    }
  }
}

f __read_settings(log: string, format: string): __Settings = {
  let start = __Settings { all: Option::None, named: [], json: Option::None, bad: [] }
  let read = for part in log.split(",") |start| |s| if part.trim() == "" { s } else { __read_part(s, part.trim()) }
  let style = format.trim().to_lowercase()
  let json = if style == "json" { Option::Some { value: true } } else if style == "text" { Option::Some { value: false } } else { Option::None }
  let bad = if style == "" || style == "json" || style == "text" { read.bad } else { read.bad.push("LOG_FORMAT=" + format) }
  __Settings { all: read.all, named: read.named, json, bad }
}

// Read once, as the program starts; what can't be read is said once, on stderr.
let __from_env = {
  let s = __read_settings(__log_env("LOG"), __log_env("LOG_FORMAT"))
  if s.bad.length() > 0 { __log_write("log: left out what LOG or LOG_FORMAT says that can't be read: " + s.bad.join(", ")) }
  s
}

// The level `logger` writes from: `LOG`'s for its name (the last, if named twice), else
// `LOG`'s for every logger, else its own, else `Info`.
f __threshold(logger: Logger): Level = {
  let named = for n in __from_env.named |Option::None| |found| if n.name == logger.name { Option::Some { value: n.level } } else { found }
  match named {
    Option::Some { value } => value,
    Option::None => match __from_env.all {
      Option::Some { value } => value,
      Option::None => match logger.threshold {
        Option::Some { value } => value,
        Option::None => Level::Info,
      },
    },
  }
}

f __enabled(logger: Logger, level: Level): boolean =
  __rank(level) < 5 && __rank(level) >= __rank(__threshold(logger))

f __message(message: string | f(): string): string = if message is string { message } else { message() }

// An object's fields; anything else as one field, `value`.
f __fields_of(value): [Field] = {
  let j = to_json(value)
  match j {
    Json::Object { fields } => fields,
    _ => [Field { key: "value", value: j }],
  }
}

// `earlier`'s fields then `later`'s, a name given twice keeping its later value.
f __merged(earlier: [Field], later: [Field]): [Field] = {
  let all = earlier + later
  for field in all |[]| |kept, i| {
    let again = for other in all.slice(i + 1) |false| |seen| if other.key == field.key { break true } else { seen }
    if again { kept } else { kept.push(field) }
  }
}

// Whether `text` can be written without quotes in a text line: letters, digits and `-._/:@`.
f __bare(text: string): boolean = text != "" &&
  (for c in text.chars() |true| |ok| if "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._/:@".contains(c) { ok } else { break false })

f __quoted(text: string): string = stringify(Json::String { value: text })

f __logfmt(value: Json): string = match value {
  Json::String { value } => if __bare(value) { value } else { __quoted(value) },
  _ => stringify(value),
}

f __level_text(level: Level): string = match level {
  Level::Trace => "TRACE",
  Level::Debug => "DEBUG",
  Level::Info => "INFO ",
  Level::Warn => "WARN ",
  Level::Error => "ERROR",
  Level::Off => "OFF  ",
}

// `2026-12-16T21:47:23.123Z INFO  name: message key=value ...`, on one line.
f __text_line(r: Record): string = {
  let who = if r.logger == "" { "" } else { r.logger + ": " }
  let message = r.message.replace("\r\n", "\\n").replace("\n", "\\n").replace("\r", "\\r")
  let fields = for field in r.fields |""| |out| out + " " + (if __bare(field.key) { field.key } else { __quoted(field.key) }) + "=" + __logfmt(field.value)
  DateTime::utc(r.time).to_iso() + " " + __level_text(r.level) + " " + who + message + fields
}

// `{"time":...,"level":"info","logger":...,"msg":...,<fields>}`: a field named like one of
// the first four gets a `_` before it.
f __json_line(r: Record): string = {
  let head = [
    Field { key: "time", value: Json::String { value: DateTime::utc(r.time).to_iso() } },
    Field { key: "level", value: Json::String { value: __level_text(r.level).trim().to_lowercase() } },
  ]
  let named = if r.logger == "" { head } else { head.push(Field { key: "logger", value: Json::String { value: r.logger } }) }
  let with_message = named.push(Field { key: "msg", value: Json::String { value: r.message } })
  let fields = for field in r.fields |with_message| |out| {
    let k = field.key
    let key = if k == "time" || k == "level" || k == "logger" || k == "msg" { "_" + k } else { k }
    out.push(Field { key, value: field.value })
  }
  stringify(Json::Object { fields })
}

f __writes_json(logger: Logger): boolean = match __from_env.json {
  Option::Some { value } => value,
  Option::None => logger.format == "json",
}

f __log(logger: Logger, level: Level, message: string | f(): string, fields: [Field]) = {
  if __enabled(logger, level) {
    let record = Record { time: now(), level, logger: logger.name, message: __message(message), fields: __merged(logger.fields, fields) }
    match logger.handler {
      Option::Some { value } => value(record),
      Option::None => __log_write(if __writes_json(logger) { __json_line(record) } else { __text_line(record) }),
    }
  }
}

trait Logging {
  f level(self, level: Level);
  f with(self, fields);
  f json(self);
  f text(self);
  f to(self, handler: f(Record));
  f enabled(self, level: Level);
  f trace(self, message, fields = {});
  f debug(self, message, fields = {});
  f info(self, message, fields = {});
  f warn(self, message, fields = {});
  f error(self, message, fields = {});
}

impl Logging for Logger {
  // Writes lines from `level` up, unless `LOG` says otherwise.
  f level(self, level: Level): Logger =
    Logger { name: self.name, threshold: Option::Some { value: level }, fields: self.fields, format: self.format, handler: self.handler }
  // Puts `fields` (an object) on each of its lines, after its own.
  f with(self, fields): Logger =
    Logger { name: self.name, threshold: self.threshold, fields: __merged(self.fields, __fields_of(fields)), format: self.format, handler: self.handler }
  // Writes JSON lines, unless `LOG_FORMAT` says otherwise.
  f json(self): Logger =
    Logger { name: self.name, threshold: self.threshold, fields: self.fields, format: "json", handler: self.handler }
  // Writes text lines, unless `LOG_FORMAT` says otherwise.
  f text(self): Logger =
    Logger { name: self.name, threshold: self.threshold, fields: self.fields, format: "text", handler: self.handler }
  // Gives each line to `handler`, as a `Record`, in place of writing it.
  f to(self, handler: f(Record)): Logger =
    Logger { name: self.name, threshold: self.threshold, fields: self.fields, format: self.format, handler: Option::Some { value: handler } }
  // Whether a line at `level` would be written.
  f enabled(self, level: Level): boolean = __enabled(self, level)
  // A line at each level: `message` is a string, or `f(): string`, called only when the
  // line is written; `fields` is an object.
  f trace(self, message, fields) = __log(self, Level::Trace, message, __fields_of(fields))
  f debug(self, message, fields) = __log(self, Level::Debug, message, __fields_of(fields))
  f info(self, message, fields) = __log(self, Level::Info, message, __fields_of(fields))
  f warn(self, message, fields) = __log(self, Level::Warn, message, __fields_of(fields))
  f error(self, message, fields) = __log(self, Level::Error, message, __fields_of(fields))
}

// The process's own logger, named "".
let __process = Logger { name: "" }

// A line from the process's own logger, at each level.
pub f trace(message, fields = {}) = __process.trace(message, fields)
pub f debug(message, fields = {}) = __process.debug(message, fields)
pub f info(message, fields = {}) = __process.info(message, fields)
pub f warn(message, fields = {}) = __process.warn(message, fields)
pub f error(message, fields = {}) = __process.error(message, fields)

// Whether the process's own logger writes lines at `level`.
pub f enabled(level: Level): boolean = __process.enabled(level)
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "log",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__log_env",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
    ExternalDescriptor {
      name: "__log_write",
      backends: BackendSet::ALL,
      signature: write_ty,
    },
  ],
};

/// `__log_env(name)`: the variable's value, or `""`.
fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

/// `__log_write(line)`: the line on stderr.
fn write_ty() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: None,
  }
}
