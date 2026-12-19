//! Standard library `json` module (`use json::{ parse, stringify, pretty, encode, to_json,
//! Json, Field, JsonError, Access }`): JSON text to `Json` values and back.
//!
//! Written in Duckstruct, as two folds with no recursion to overflow on long input: one
//! over the text's characters, giving tokens (strings with their escapes decoded, numbers,
//! words, punctuation), and one over the tokens, with a stack of the arrays and objects
//! still open. Five leaves the backends implement by name do what the language can't yet:
//!
//! - `__parse_number(text)`: a JSON number's text (already checked against JSON's grammar)
//!   as a number. JavaScript's `Number`, C's `strtod` on LLVM.
//! - `__code_of(text)`: the code point of its first character, `-1` for `""`.
//! - `__from_code(n)`: the character with code point `n`.
//! - `__json_text(value)`: any value as JSON text, for `encode` and `to_json`: written by
//!   each backend from the value's type, as `print`'s text is (`values.js`'s `json`, and
//!   `mir/lower/json.rs` on LLVM). The checker rejects a value JSON can't hold.
//! - `__json_quote(text)`: the text as a JSON string, in quotes and escaped: JavaScript's
//!   `JSON.stringify`, a loop over a table of each byte's escape on LLVM.
//!
//! Parsing follows RFC 8259: anything else at the top level is an error, and so is a
//! lone surrogate (`"\ud800"`), which no string can hold everywhere. An object keeps
//! its fields in order, repeated keys included; `get` finds the last. `stringify` writes
//! numbers as `print` does, a number that isn't finite as `null` (as JavaScript's
//! `JSON.stringify` does), and escapes `"`, `\` and control characters.

use tycheck::typed_hir::Ty;

use crate::registry::{BackendSet, ExternalDescriptor, ModuleDescriptor};

const SOURCE: &str = r#"
pub enum Json {
  Null,
  Bool { value: boolean },
  Number { value: f64 },
  String { value: string },
  Array { items: [Json] },
  Object { fields: [Field] },
}

pub struct Field { key: string, value: Json }

// What went wrong: in the text, at which character (counted from 0); or reading a value
// into a type (`Shape::decode`), where in the value (`points[2].x`), `at` being -1.
pub struct JsonError { reason: string, at: number, path: string }

impl Error for JsonError {
  f message(self) =
    if self.at >= 0 { self.reason + " at character " + self.at }
    else if self.path == "" { self.reason }
    else { self.reason + " at " + self.path }
}

// The lexer's tokens and state, and the parser's (see `__lex` and `__step`).
struct Tok { kind: string, text: string, at: number }

struct Lex { tokens: [Tok], mode: number, text: string, hex: string, high: number, start: number, error: string, at: number }

struct Open { object: boolean, items: [Json], fields: [Field], key: string }

struct Parse { stack: [Open], done: [Json], want: string, error: string, at: number }

f __digit(c: string): boolean = c >= "0" && c <= "9" && c.length() == 1

f __letter(c: string): boolean = c >= "a" && c <= "z" && c.length() == 1

f __number_char(c: string): boolean = __digit(c) || c == "-" || c == "+" || c == "." || c == "e" || c == "E"

f __hex_value(c: string): number =
  if __digit(c) { __code_of(c) - 48 }
  else if c >= "a" && c <= "f" && c.length() == 1 { __code_of(c) - 87 }
  else if c >= "A" && c <= "F" && c.length() == 1 { __code_of(c) - 55 }
  else { -1 }

f __hex_number(h: string): number = for c in h.chars() |0| |n, i| n * 16 + __hex_value(c)

f __number_state(s: number, c: string): number =
  if s == 0 && c == "-" { 1 }
  else if (s == 0 || s == 1) && c == "0" { 2 }
  else if (s == 0 || s == 1) && __digit(c) { 3 }
  else if s == 3 && __digit(c) { 3 }
  else if (s == 2 || s == 3) && c == "." { 4 }
  else if (s == 4 || s == 5) && __digit(c) { 5 }
  else if (s == 2 || s == 3 || s == 5) && (c == "e" || c == "E") { 6 }
  else if s == 6 && (c == "+" || c == "-") { 7 }
  else if (s == 6 || s == 7 || s == 8) && __digit(c) { 8 }
  else { -1 }

// Whether `t` is a number by JSON's grammar: `-`, then `0` or digits not starting with
// `0`, then maybe `.` and digits, then maybe `e` or `E`, a sign and digits. The states:
// 0 the start, 1 after `-`, 2 after a leading `0`, 3 in the whole digits, 4 after `.`,
// 5 in the fraction's digits, 6 after `e`, 7 after its sign, 8 in its digits, -1 wrong.
f __is_number(t: string): boolean = {
  let s = for c in t.chars() |0| |s, i| __number_state(s, c)
  s == 2 || s == 3 || s == 5 || s == 8
}

f __lex_fail(l: Lex, why: string, at: number): Lex =
  Lex { tokens: l.tokens, mode: l.mode, text: l.text, hex: l.hex, high: l.high, start: l.start, error: why, at }

// `l` in `mode`, with `more` added to the token so far. (Taken apart first, so the text
// is its only owner's and grows in place.)
f __append(l: Lex, mode: number, more: string): Lex = {
  let { tokens, text, hex, high, start } = l
  Lex { tokens, mode, text: text + more, hex, high, start, error: "", at: 0 }
}

// The number or word `l` is in, ended before character `i`.
f __lex_end(l: Lex, i: number): Lex =
  if l.mode == 4 {
    if __is_number(l.text) {
      Lex { tokens: l.tokens.push(Tok { kind: "number", text: l.text, at: l.start }), mode: 0, text: "", hex: "", high: 0, start: i, error: "", at: 0 }
    } else { __lex_fail(l, "malformed number `" + l.text + "`", l.start) }
  } else if l.mode == 5 {
    if l.text == "true" || l.text == "false" || l.text == "null" {
      Lex { tokens: l.tokens.push(Tok { kind: "word", text: l.text, at: l.start }), mode: 0, text: "", hex: "", high: 0, start: i, error: "", at: 0 }
    } else { __lex_fail(l, "unexpected `" + l.text + "`", l.start) }
  } else { l }

// Between tokens: whitespace, punctuation, or the start of one.
f __between(l: Lex, c: string, i: number): Lex =
  if l.error != "" { l }
  else if c == " " || c == "\t" || c == "\n" || c == "\r" { l }
  else if c == "{" || c == "}" || c == "[" || c == "]" || c == ":" || c == "," {
    Lex { tokens: l.tokens.push(Tok { kind: c, text: c, at: i }), mode: 0, text: "", hex: "", high: 0, start: i, error: "", at: 0 }
  }
  else if c == "\"" { Lex { tokens: l.tokens, mode: 1, text: "", hex: "", high: 0, start: i, error: "", at: 0 } }
  else if c == "-" || __digit(c) { Lex { tokens: l.tokens, mode: 4, text: c, hex: "", high: 0, start: i, error: "", at: 0 } }
  else if __letter(c) { Lex { tokens: l.tokens, mode: 5, text: c, hex: "", high: 0, start: i, error: "", at: 0 } }
  else { __lex_fail(l, "unexpected `" + c + "`", i) }

f __in_string(l: Lex, c: string, i: number): Lex =
  if l.high != 0 && c != "\\" { __lex_fail(l, "lone surrogate in a \\u escape", i) }
  else if c == "\"" {
    Lex { tokens: l.tokens.push(Tok { kind: "string", text: l.text, at: l.start }), mode: 0, text: "", hex: "", high: 0, start: i, error: "", at: 0 }
  }
  else if c == "\\" { __append(l, 2, "") }
  else if __code_of(c) < 32 { __lex_fail(l, "control character in a string", i) }
  else { __append(l, 1, c) }

f __escape(l: Lex, c: string, i: number): Lex =
  if c == "u" { Lex { tokens: l.tokens, mode: 3, text: l.text, hex: "", high: l.high, start: l.start, error: "", at: 0 } }
  else if l.high != 0 { __lex_fail(l, "lone surrogate in a \\u escape", i) }
  else if c == "\"" || c == "\\" || c == "/" { __append(l, 1, c) }
  else if c == "n" { __append(l, 1, "\n") }
  else if c == "t" { __append(l, 1, "\t") }
  else if c == "r" { __append(l, 1, "\r") }
  else if c == "b" { __append(l, 1, __from_code(8)) }
  else if c == "f" { __append(l, 1, __from_code(12)) }
  else { __lex_fail(l, "unknown escape `\\" + c + "`", i) }

// `l` with its `\u` escape done.
f __unescaped(l: Lex): Lex = {
  let { tokens, text, start } = l
  Lex { tokens, mode: 1, text, hex: "", high: 0, start, error: "", at: 0 }
}

f __hex_digit(l: Lex, c: string, i: number): Lex = {
  let d = __hex_value(c)
  if d < 0 { __lex_fail(l, "malformed \\u escape", i) }
  else if l.hex.length() < 3 {
    Lex { tokens: l.tokens, mode: 3, text: l.text, hex: l.hex + c, high: l.high, start: l.start, error: "", at: 0 }
  } else {
    let code = __hex_number(l.hex + c)
    let high = l.high
    if code >= 55296 && code < 56320 {
      // A high surrogate: its low one must come next.
      if high != 0 { __lex_fail(l, "lone surrogate in a \\u escape", i) }
      else { Lex { tokens: l.tokens, mode: 1, text: l.text, hex: "", high: code, start: l.start, error: "", at: 0 } }
    } else if code >= 56320 && code < 57344 {
      if high == 0 { __lex_fail(l, "lone surrogate in a \\u escape", i) }
      else { __append(__unescaped(l), 1, __from_code(65536 + (high - 55296) * 1024 + (code - 56320))) }
    } else if high != 0 { __lex_fail(l, "lone surrogate in a \\u escape", i) }
    else { __append(__unescaped(l), 1, __from_code(code)) }
  }
}

f __lex_char(l: Lex, c: string, i: number): Lex =
  if l.mode == 1 { __in_string(l, c, i) }
  else if l.mode == 2 { __escape(l, c, i) }
  else if l.mode == 3 { __hex_digit(l, c, i) }
  else if l.mode == 4 && __number_char(c) { __append(l, 4, c) }
  else if l.mode == 5 && __letter(c) { __append(l, 5, c) }
  else { __between(__lex_end(l, i), c, i) }

// Lexing: one character at a time. `mode` is where the lexer is: 0 between tokens, 1 in
// a string, 2 just after a `\` in one, 3 in a `\u` escape's hex digits, 4 in a number,
// 5 in a word (`true`, `false`, `null`). `text` is the token so far; `high` a `\u`
// escape's high surrogate, waiting for its low one (or 0).

f __lex(text: string): Lex = {
  let first = Lex { tokens: [], mode: 0, text: "", hex: "", high: 0, start: 0, error: "", at: 0 }
  let lexed = for c in text.chars() |first| |l, i| if l.error != "" { l } else { __lex_char(l, c, i) }
  if lexed.error != "" { lexed }
  else if lexed.mode == 1 || lexed.mode == 2 || lexed.mode == 3 { __lex_fail(lexed, "unterminated string", lexed.start) }
  else { __lex_end(lexed, text.length()) }
}

// Parsing: one token at a time, with the arrays and objects still open in `stack` (the
// innermost last) and the finished value in `done`. `want` is what may come next:
// "value", "value or ]", "key", "key or }", ":", ", or close", or "end".

f __start(): Parse = Parse { stack: [], done: [], want: "value", error: "", at: 0 }

f __wanted(want: string): string =
  if want == "value or ]" { "a value or `]`" }
  else if want == "key" { "a string key" }
  else if want == "key or }" { "a string key or `}`" }
  else if want == ":" { "`:`" }
  else if want == ", or close" { "`,` or a closing bracket" }
  else if want == "end" { "the end of the text" }
  else { "a value" }

f __fail(p: Parse, t: Tok): Parse = {
  let what = if t.kind == "end" { "end of text" } else if t.kind == "string" { "a string" } else if t.kind == "number" { "a number" } else { "`" + t.text + "`" }
  Parse { stack: p.stack, done: p.done, want: p.want, error: "expected " + __wanted(p.want) + ", found " + what, at: t.at }
}

// `v` finished: the whole value, or the next of the innermost array or object.
f __add(p: Parse, v: Json): Parse =
  if p.stack.length() == 0 { Parse { stack: [], done: [v], want: "end", error: "", at: 0 } }
  else {
    // Taken apart first, so the innermost array's items have one owner and grow in place.
    let { stack, done } = p
    let [...below, top] = stack
    let { object, items, fields, key } = top
    Parse {
      stack: below.push(Open {
        object,
        items: if object { items } else { items.push(v) },
        fields: if object { fields.push(Field { key, value: v }) } else { fields },
        key: "",
      }),
      done, want: ", or close", error: "", at: 0,
    }
  }

f __open(p: Parse, object: boolean, want: string): Parse = {
  let { stack, done } = p
  Parse { stack: stack.push(Open { object, items: [], fields: [], key: "" }), done, want, error: "", at: 0 }
}

// (A key is only wanted inside an object.)
f __set_key(p: Parse, key: string): Parse = {
  let { stack, done } = p
  let [...below, top] = stack
  let { object, items, fields } = top
  Parse { stack: below.push(Open { object, items, fields, key }), done, want: ":", error: "", at: 0 }
}

// The innermost array or object, closed, as a value of the one around it. (Only called
// with one open.)
f __close(p: Parse): Parse = {
  let [...below, top] = p.stack
  __add(
    Parse { stack: below, done: p.done, want: p.want, error: "", at: 0 },
    if top.object { Json::Object { fields: top.fields } } else { Json::Array { items: top.items } },
  )
}

f __step(p: Parse, t: Tok): Parse =
  if p.error != "" { p }
  else if p.want == "value" || p.want == "value or ]" {
    if t.kind == "string" { __add(p, Json::String { value: t.text }) }
    else if t.kind == "number" { __add(p, Json::Number { value: __parse_number(t.text) }) }
    else if t.kind == "word" {
      __add(p, if t.text == "null" { Json::Null } else { Json::Bool { value: t.text == "true" } })
    }
    else if t.kind == "[" { __open(p, false, "value or ]") }
    else if t.kind == "{" { __open(p, true, "key or }") }
    else if t.kind == "]" && p.want == "value or ]" { __close(p) }
    else { __fail(p, t) }
  }
  else if p.want == "key" || p.want == "key or }" {
    if t.kind == "string" { __set_key(p, t.text) }
    else if t.kind == "}" && p.want == "key or }" { __close(p) }
    else { __fail(p, t) }
  }
  else if p.want == ":" {
    if t.kind == ":" { Parse { stack: p.stack, done: p.done, want: "value", error: "", at: 0 } } else { __fail(p, t) }
  }
  else if p.want == ", or close" {
    // Only ever wanted inside an array or object.
    let [..., top] = p.stack
    if t.kind == "," { Parse { stack: p.stack, done: p.done, want: if top.object { "key" } else { "value" }, error: "", at: 0 } }
    else if (t.kind == "]" && !top.object) || (t.kind == "}" && top.object) { __close(p) }
    else { __fail(p, t) }
  }
  else if t.kind == "end" { p }
  else { __fail(p, t) }

f __quote(s: string): string = __json_quote(s)

f __write_at(j: Json, indent: string, line: string, at: string): string = match j {
  Json::Null => "null",
  Json::Bool { value } => if value { "true" } else { "false" },
  Json::Number { value } => if value == value && value - value == 0 { "${value}" } else { "null" },
  Json::String { value } => __quote(value),
  Json::Array { items } =>
    if items.length() == 0 { "[]" }
    else {
      let inner = at + indent
      let body = for v in items |""| |out, i| out + (if i > 0 { "," + line } else { line }) + inner + __write_at(v, indent, line, inner)
      "[" + body + line + at + "]"
    },
  Json::Object { fields } =>
    if fields.length() == 0 { "{}" }
    else {
      let inner = at + indent
      let colon = if indent == "" { ":" } else { ": " }
      let body = for p in fields |""| |out, i| out + (if i > 0 { "," + line } else { line }) + inner + __quote(p.key) + colon + __write_at(p.value, indent, line, inner)
      "{" + body + line + at + "}"
    },
}

// Writing. `indent` is one level's (`""` for none) and `line` what ends a line.
f __write(j: Json, indent: string, line: string): string = __write_at(j, indent, line, "")

// The last field named `key`, as JavaScript's `JSON.parse` keeps.
f __get(j: Json, key: string): Option<Json> = match j {
  Json::Object { fields } => {
    let last = for p in fields |-1| |found, i| if p.key == key { i } else { found }
    match fields.get(last) {
      Option::Some { value } => Option::Some { value: value.value },
      Option::None => Option::None,
    }
  },
  _ => Option::None,
}

f __at(j: Json, index: number): Option<Json> = match j {
  Json::Array { items } => items.get(index),
  _ => Option::None,
}

// Reading a value's parts: each gives `Option::None` when the value isn't of that kind.
pub trait Access {
  f get(self, key: string): Option<Json>;
  f at(self, index: number): Option<Json>;
  f as_number(self): Option<number>;
  f as_string(self): Option<string>;
  f as_bool(self): Option<boolean>;
  f as_array(self): Option<[Json]>;
  f as_object(self): Option<[Field]>;
  f is_null(self): boolean;
}

impl Access for Json {
  f get(self, key: string) = __get(self, key)
  f at(self, index: number) = __at(self, index)
  f as_number(self) = match self { Json::Number { value } => Option::Some { value }, _ => Option::None }
  f as_string(self) = match self { Json::String { value } => Option::Some { value }, _ => Option::None }
  f as_bool(self) = match self { Json::Bool { value } => Option::Some { value }, _ => Option::None }
  f as_array(self) = match self { Json::Array { items } => Option::Some { value: items }, _ => Option::None }
  f as_object(self) = match self { Json::Object { fields } => Option::Some { value: fields }, _ => Option::None }
  f is_null(self) = match self { Json::Null => true, _ => false }
}

// The parser itself. (On JavaScript, `parse` calls the engine's `JSON.parse` and comes
// here only where that could differ: see `crates/std/src/js/json.js`.)
f __parse_text(text: string): Result<Json, JsonError> = {
  let lexed = __lex(text)
  if lexed.error != "" { Result::Err { error: JsonError { reason: lexed.error, at: lexed.at, path: "" } } }
  else {
    let end = Tok { kind: "end", text: "", at: text.length() }
    let read = for t in lexed.tokens.push(end) |__start()| |p, i| __step(p, t)
    if read.error != "" { Result::Err { error: JsonError { reason: read.error, at: read.at, path: "" } } }
    else {
      match read.done.get(0) {
        Option::Some { value } => Result::Ok { value },
        Option::None => Result::Err { error: JsonError { reason: "no value", at: 0, path: "" } },
      }
    }
  }
}

pub f parse(text: string): Result<Json, JsonError> = __parse_text(text)

pub f stringify(value: Json): string = __write(value, "", "")

pub f pretty(value: Json): string = __write(value, "  ", "\n")

// Any value as JSON text, as `T::encode` writes a struct or enum: a struct's fields in the
// order it declares them, a plain object's in the order of their names, `None` as `null`, an
// enum's variant as an object with its name as `"type"` (or the name alone, when no variant
// has fields), a map as an object. A value JSON can't hold (a function, a task, bytes, a map
// whose keys aren't strings), anywhere in it, is a compile error.
pub f encode(value): string = __json_text(value)

// Any value as a `Json`, as `encode` writes it.
pub f to_json(value): Json = match parse(__json_text(value)) {
  Result::Ok { value } => value,
  Result::Err { error } => Json::Null,
}
"#;

pub const DESCRIPTOR: ModuleDescriptor = ModuleDescriptor {
  name: "json",
  backends: BackendSet::ALL,
  source: SOURCE,
  js_source: None,
  globals: &[],
  externals: &[
    ExternalDescriptor {
      name: "__parse_number",
      backends: BackendSet::ALL,
      signature: string_to_number,
    },
    ExternalDescriptor {
      name: "__code_of",
      backends: BackendSet::ALL,
      signature: string_to_code,
    },
    ExternalDescriptor {
      name: "__from_code",
      backends: BackendSet::ALL,
      signature: number_to_string,
    },
    ExternalDescriptor {
      name: "__json_text",
      backends: BackendSet::ALL,
      signature: any_to_string,
    },
    ExternalDescriptor {
      name: "__json_quote",
      backends: BackendSet::ALL,
      signature: string_to_string,
    },
  ],
};

fn string_to_number() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::f64())),
  }
}

fn string_to_code() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::i32())),
  }
}

/// `__json_text(value)`: any value as JSON text, written as the compiler knows its type to be.
fn any_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::Generic],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn string_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::String(None)],
    ret: Some(Box::new(Ty::String(None))),
  }
}

fn number_to_string() -> Ty {
  Ty::Function {
    params: vec![Ty::number()],
    ret: Some(Box::new(Ty::String(None))),
  }
}
