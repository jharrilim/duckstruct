#![allow(dead_code, unused)]

pub mod builtins;
mod crossing;
mod function_values;
mod hosts;
mod owned;
mod versions;

/// Generate javascript code from the typed hir
use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};

use tycheck::{
  primitive_methods::PrimitiveReceiverKind,
  typed_db::TypedDatabaseIdx,
  typed_hir::{
    ArrayTy, BinaryOp, FunctionDef, Num, NumTy, Operator, Ty, TypeTest, TypedCaseStep, TypedExpr,
    TypedStmt, UnaryOp, NEGATE,
  },
  ComparedStructs, FxIndexMap, ImplMethod, TyCheck,
};

use crate::CodeGenerator;

/// Constant [`Ty`] as a JS literal. [`Ty::Display`] uses duckstruct surface syntax for objects (`new` + braces);
/// JS object literals must use plain `{ ... }`, including when nested in arrays.
/// The JavaScript trait runtime (in `duckstruct_std::JS_RUNTIMES`): its id, and the object
/// programs call.
const TRAIT_RUNTIME_ID: &str = "traits";
const TRAITS: &str = "Duckstruct.Lib.Traits";
const VALUES_RUNTIME_ID: &str = "values";
const MAPS: &str = "Duckstruct.Lib.Primitive.Map";
const JSON_RUNTIME_ID: &str = "json";
/// What ends the program: `Duckstruct.Lib.stop`.
const STOP_RUNTIME_ID: &str = "stop";
const TIME_RUNTIME_ID: &str = "time";
/// `Duckstruct.Lib.Testing`: whose turn it is among a file's tests.
const TESTING_RUNTIME_ID: &str = "testing";
const TASKS_RUNTIME_ID: &str = "tasks";
const WEBSOCKET_RUNTIME_ID: &str = "websocket";
const GFX_RUNTIME_ID: &str = "gfx";
const WINDOW_RUNTIME_ID: &str = "window";
const AUDIO_RUNTIME_ID: &str = "audio";
const BASE64_RUNTIME_ID: &str = "base64";
const COMPRESS_RUNTIME_ID: &str = "compress";
const RANDOM_RUNTIME_ID: &str = "random";
const CRYPTO_RUNTIME_ID: &str = "crypto";
const SHA1DC_RUNTIME_ID: &str = "sha1dc";
const BIG_RUNTIME_ID: &str = "big";
const MATH_RUNTIME_ID: &str = "math";
/// The runtime of tasks that can be cancelled, and the running one in an async function.
const TASKS: &str = "Duckstruct.Lib.Tasks";
const TASK: &str = "__ds_task";

/// What's written for the keyword an `await` starts with, until the function it's in is ([`JsGenerator::pausing`]).
const PAUSE: &str = "\u{1c}pause ";
/// The start and end of a part of such a function that's a function of its own in the output, and pauses it all.
const PART: &str = "\u{1c}part(yield* (function* (";
/// What marks one, and any other generator that's gone through there.
const IN_PARTS: &str = "\u{1c}part";
const PART_BODY: &str = ") { ";
const VALUES: &str = "Duckstruct.Lib.Values";

/// `s` as a JavaScript string literal in `quote`s, with the quote, backslashes and
/// Whether a value of type `ty` may be one `pred` holds for: a union by any member, and a
/// type not known yet (a parameter's) always.
fn may_be(ty: &Ty, pred: fn(&Ty) -> bool) -> bool {
  match ty {
    Ty::Union(members) => members.iter().any(|m| may_be(m, pred)),
    Ty::Generic | Ty::Error | Ty::Trait(_) => true,
    t => pred(t),
  }
}

fn is_compound(ty: &Ty) -> bool {
  matches!(
    ty,
    Ty::Array(_) | Ty::Tuple(_) | Ty::Bytes(_) | Ty::Map(..) | Ty::Object(_) | Ty::Instance(..)
  )
}

/// Whether `+` on it isn't JavaScript's own: arrays and bytes join with the runtime's.
fn is_array(ty: &Ty) -> bool {
  matches!(ty, Ty::Array(_) | Ty::Bytes(_))
}

/// Whether `<` on it isn't JavaScript's own, which compares strings by UTF-16 units, and
/// bytes as the text of their numbers.
fn has_own_order(ty: &Ty) -> bool {
  matches!(ty, Ty::String(_) | Ty::Bytes(_))
}

/// Bytes as a JavaScript expression: a new `Uint8Array` each time it runs, so no two
/// values share one.
fn js_bytes(bytes: &[u8]) -> String {
  let list: Vec<String> = bytes.iter().map(|b| b.to_string()).collect();
  format!("new Uint8Array([{}])", list.join(", "))
}

/// control characters escaped.
fn js_string(s: &str, quote: char) -> String {
  let mut out = String::with_capacity(s.len() + 2);
  out.push(quote);
  for c in s.chars() {
    match c {
      c if c == quote => {
        out.push('\\');
        out.push(c);
      }
      '\\' => out.push_str("\\\\"),
      '\n' => out.push_str("\\n"),
      '\r' => out.push_str("\\r"),
      '\t' => out.push_str("\\t"),
      c if (c as u32) < 0x20 || c == '\u{2028}' || c == '\u{2029}' => {
        out.push_str(&format!("\\u{:04x}", c as u32))
      }
      c => out.push(c),
    }
  }
  out.push(quote);
  out
}

/// Names duckstruct allows that a binding can't have in the JavaScript output.
/// (JavaScript's other reserved words, such as `await` and `enum`, are duckstruct's too.)
const RESERVED_NAMES: &[&str] = &[
  // Reserved words, strict mode's and modules' included.
  "arguments",
  "case",
  "catch",
  "class",
  "const",
  "continue",
  "debugger",
  "default",
  "delete",
  "do",
  "eval",
  "export",
  "extends",
  "finally",
  "function",
  "implements",
  "import",
  "instanceof",
  "interface",
  "new",
  "null",
  "package",
  "private",
  "protected",
  "public",
  "return",
  "static",
  "super",
  "switch",
  "this",
  "throw",
  "try",
  "typeof",
  "var",
  "void",
  "with",
  "yield",
  // Globals a script can't declare again: everywhere, and in a page.
  "Infinity",
  "NaN",
  "undefined",
  "document",
  "location",
  "top",
  "window",
  // Parameters of the function Node runs a file in.
  "__dirname",
  "__filename",
  "exports",
  "module",
  "require",
  // What the generated code and its runtime use.
  "Array",
  "ArrayBuffer",
  "BigInt",
  "Boolean",
  "DataView",
  "Date",
  "Duckstruct",
  "Error",
  "Int32Array",
  "JSON",
  "Map",
  "Math",
  "Number",
  "Object",
  "Promise",
  "Set",
  "String",
  "Symbol",
  "TextDecoder",
  "TextEncoder",
  "URL",
  "Uint32Array",
  "Uint8Array",
  "WeakSet",
  "WebSocket",
  "atob",
  "btoa",
  "clearTimeout",
  "console",
  "crypto",
  "isFinite",
  "isNaN",
  "performance",
  "process",
  "setTimeout",
];

/// The JavaScript identifier for a binding (a function, parameter, variable or name in a
/// pattern), wherever it's bound or used. Not for fields, which keep their names. No name
/// a program writes has a `$`, so these can't clash with another:
///
/// - a linked module's item (`lib/shapes/square`) has `$` for `/` (`lib$shapes$square`);
/// - a type's function (`Point::origin`) has `$$` for `::` (`Point$$origin`);
/// - a module named for the folder it's in, which can have any name, has `$$$2d$` for `-`;
/// - a name JavaScript reserves (`with`) starts with `$` (`$with`). Nothing else does: the
///   compiler's own names with a `$` in them (`__ds_default_arg$connect$port`) start with
///   `__ds_`, or with their module's name.
fn js_name(name: &str) -> String {
  if RESERVED_NAMES.contains(&name) {
    return format!("${}", name);
  }
  let name = name.replace("::", "$$").replace('/', "$");
  let fits = |c: char| c.is_alphanumeric() || c == '_' || c == '$';
  if name.chars().all(fits) {
    return name;
  }
  let mut js = String::with_capacity(name.len() + 8);
  for c in name.chars() {
    match fits(c) {
      true => js.push(c),
      false => js.push_str(&format!("$$${:x}$", c as u32)),
    }
  }
  js
}

/// A field's name in an object literal. `{ __proto__: v }` would set what the object
/// inherits from, where `{ ["__proto__"]: v }` makes a field, read as any other is.
fn js_field(name: &str) -> &str {
  if name == "__proto__" {
    "[\"__proto__\"]"
  } else {
    name
  }
}

/// `object`'s field or method `name`, read: a tuple's (or tuple struct's) are by position.
fn js_member(object: &str, name: &str) -> String {
  if name.parse::<usize>().is_ok() {
    format!("{}[{}]", object, name)
  } else {
    format!("{}.{}", object, name)
  }
}

/// A function's parameters, as JavaScript identifiers separated by commas.
fn js_params<'a>(names: impl Iterator<Item = &'a String>) -> String {
  names.map(|n| js_name(n)).collect::<Vec<_>>().join(", ")
}

/// The number type a value of type `t` (with value `v`, if known) is when the program runs.
fn runtime_num(t: NumTy, v: Option<Num>) -> NumTy {
  tycheck::typed_hir::settle(t, v).concrete()
}

/// `i64` and `u64` are `BigInt`s; the others, JavaScript numbers.
fn is_big(t: NumTy) -> bool {
  matches!(t, NumTy::I64 | NumTy::U64)
}

/// Whether a value of type `l` and one of type `r` may be numbers of which only one is a
/// `BigInt` (`u == 1`, `u` an `i64 | string`).
fn may_differ_in_size(l: &Ty, r: &Ty) -> bool {
  let sizes = |ty: &Ty| {
    let mut sizes = (false, false);
    for t in ty.members().iter().filter_map(Ty::num_ty) {
      sizes.0 |= is_big(t) || t == NumTy::Any;
      sizes.1 |= !is_big(t);
    }
    sizes
  };
  let (l_ty, r_ty) = (l, r);
  let (l, r) = (sizes(l), sizes(r));
  // (Two of any type are the same one, as the checker has it.)
  let of_some = |ty: &Ty| matches!(ty, Ty::Union(_));
  (of_some(l_ty) || of_some(r_ty)) && (l.0 && r.1 || l.1 && r.0)
}

/// A known number as a JavaScript literal: `5`, `2.5`, `NaN`, or `5n` for a `BigInt`.
fn js_number(t: NumTy, v: Num) -> String {
  let t = runtime_num(t, Some(v));
  match v {
    Num::Int(i) if is_big(t) => format!("{}n", i),
    v => v.text(),
  }
}

/// `code`, a number of type `from`, as one of type `to` (`as`): written as it is where
/// JavaScript holds both alike and every value of `from` is one of `to`.
fn js_cast(code: &str, from: NumTy, to: NumTy) -> Option<String> {
  let same = from == to
    || (to == NumTy::F64 && !is_big(from))
    || (to == NumTy::F32
      && matches!(
        from,
        NumTy::I8 | NumTy::I16 | NumTy::U8 | NumTy::U16 | NumTy::F16 | NumTy::BF16 | NumTy::F32
      ))
    || (matches!(to, NumTy::F16 | NumTy::BF16) && matches!(from, NumTy::I8 | NumTy::U8))
    || (from.is_int() && to.is_int() && !is_big(from) && !is_big(to) && {
      let (a, b) = (from.int_range(), to.int_range());
      b.0 <= a.0 && a.1 <= b.1
    });
  (!same).then(|| format!("{}.cast({}, \"{}\", \"{}\")", VALUES, code, from, to))
}

fn ty_as_js_literal(ty: &Ty) -> Option<String> {
  match ty {
    // Values worked out at compile time are written in single quotes, literals in double.
    Ty::String(Some(s)) => Some(js_string(s, '\'')),
    Ty::Bytes(Some(b)) => Some(js_bytes(b)),
    Ty::Number(t, Some(v)) => Some(js_number(*t, *v)),
    Ty::Boolean(Some(_)) => Some(ty.to_string()),
    Ty::Array(ArrayTy::Elements(elts)) => {
      let mut parts = Vec::new();
      for t in elts.iter() {
        parts.push(ty_as_js_literal(t)?);
      }
      Some(format!("[{}]", parts.join(", ")))
    }
    Ty::Object(Some(o)) => {
      let mut parts = Vec::new();
      for (k, t) in o.iter() {
        parts.push(format!("{}: {}", js_field(k), ty_as_js_literal(t)?));
      }
      Some(format!("{{ {} }}", parts.join(", ")))
    }
    _ => None,
  }
}

pub struct JsGenerator<'tycheck> {
  tycheck: &'tycheck TyCheck,
  /// Builtin names (e.g. print) that are not emitted as defs; calls are emitted as console.log etc.
  external_functions: Option<std::collections::HashSet<String>>,
  /// Ids of the runtime files the generated code calls into (`builtins`, traits, values).
  /// The compile driver reads this after `generate_js` to assemble the prepended runtime.
  used_runtime_ids: RefCell<HashSet<&'static str>>,
  /// Whether the program reads what only a page has: see [`JsGenerator::needs_a_page`].
  needs_a_page: std::cell::Cell<bool>,
  /// Pushes in loops' bodies that may append in place (see `owned`), with the name of the
  /// token of the loop's run they mark arrays with. Filled as each loop is generated.
  owned_pushes: RefCell<HashMap<TypedDatabaseIdx, String>>,
  /// Expressions whose value nothing uses (statements): a plain loop there builds no
  /// array of its body's values.
  discarded: RefCell<std::collections::HashSet<TypedDatabaseIdx>>,
  /// Calls of a function by itself that hand on the arrays it may append to in place:
  /// what they call instead (its body, keeping the token; see `owned`).
  owned_self_calls: RefCell<HashMap<TypedDatabaseIdx, String>>,
  /// Whether the program can cancel tasks (`js/tasks.js`): its async functions are then
  /// tasks that can be stopped. Set as it's generated.
  cancels: Cell<bool>,
  /// In such a program, the expressions whose value, if it's a task, nobody will wait for.
  let_go: RefCell<std::collections::HashSet<TypedDatabaseIdx>>,
  /// In a blocking version, the call being generated next, if its value is what's wanted.
  awaited: Cell<Option<TypedDatabaseIdx>>,
  /// Expressions worked out already, for a call that's written in two ways, by the names they
  /// have in it (see `hosts.rs`).
  stand_ins: RefCell<HashMap<TypedDatabaseIdx, String>>,
  /// The browser's options whose names are being written, as those in them are.
  within_options: RefCell<Vec<String>>,
  /// How many `with let` bodies are around what's being generated.
  closing_depth: Cell<usize>,
  /// How many labelled statements what's being written is in (see `statements`).
  labels: Cell<usize>,
  /// How many functions have their own tokens, for naming them.
  own_counter: Cell<usize>,
  /// Trait methods called on a value whose type is only known at run time
  /// (`Duckstruct.Lib.Traits.call`), and traits tested with `is`: a prelude trait
  /// (`Search`) is registered only when one of these needs it.
  dynamic_trait_uses: RefCell<HashSet<String>>,
  /// Trait methods called so in a blocking version, which calls theirs.
  blocking_trait_uses: RefCell<HashSet<String>>,
  /// Generating a blocking version of a function (`name__sync`, for `sync`): `await` is
  /// direct, and calls to async functions call their blocking versions.
  sync_mode: Cell<bool>,
  /// And whether it's only an argument of a `sync` call, in code that isn't blocking: an
  /// `await` there waits as ever.
  in_sync_argument: Cell<bool>,
  /// Functions the generated code calls beside the program's definitions, in the order
  /// first needed; each is emitted once.
  wanted: RefCell<Vec<Wanted>>,
  /// The names of the linked modules' items in what's been written (`math$sin_of`): only a function of theirs
  /// that's one of them is.
  mentioned: RefCell<HashSet<String>>,
  /// What each trait method called or registered so far goes by in the output.
  method_names: RefCell<HashMap<TypedDatabaseIdx, String>>,
  /// The versions of functions that calls run (see `version_of`).
  versions: RefCell<versions::Versions>,
  /// Of the versions of function values, those there are and those asked for.
  value_numbers: RefCell<function_values::Numbers>,
  /// The top level's functions that are used as values.
  named_values: RefCell<Vec<TypedDatabaseIdx>>,
  /// Whether the program has any maps: a value whose type isn't known may be one.
  has_maps: bool,
  /// Whether the program makes a channel: a method called by name may then be one of its.
  has_channels: bool,
  /// The structs `==` may have to tell apart.
  compared_structs: ComparedStructs,
  /// Whether it writes a value that isn't a number, string or boolean.
  writes: Cell<bool>,
  /// The type each trait method's impl is for (an enum, rather than its variants).
  method_types: HashMap<TypedDatabaseIdx, String>,
}

/// A function the output needs beside the program's definitions.
#[derive(Debug, Clone, PartialEq)]
enum Wanted {
  /// The blocking version of the top-level function of this name.
  Blocking(String),
  /// A trait method, as a top-level function.
  Method(TypedDatabaseIdx),
  /// A trait method's blocking version.
  BlockingMethod(TypedDatabaseIdx),
}

/// The traits and impls registered with the trait runtime so far.
#[derive(Default)]
struct Registrations {
  js: Vec<String>,
  traits: HashSet<String>,
  impls: HashSet<(String, String, String)>,
  /// Those of `impls` whose blocking versions are.
  blocking: HashSet<(String, String, String)>,
  /// Of those, what each registers, and which of `js` does: it still wants the versions it's
  /// asked for, and its end.
  methods: Vec<Registered>,
}

/// A trait's method that's registered.
struct Registered {
  at: usize,
  key: ImplMethod,
  def: TypedDatabaseIdx,
  blocking: bool,
  /// What's registered, for a function that does what the method does.
  as_registered: Box<dyn Fn(&str) -> String>,
  own: String,
  versions: Vec<(usize, String)>,
}

impl<'tycheck> CodeGenerator for JsGenerator<'tycheck> {
  fn generate(&self) -> String {
    self.generate_js()
  }
}

impl<'tycheck> JsGenerator<'tycheck> {
  pub fn new(tycheck: &'tycheck TyCheck) -> Self {
    let method_types = tycheck
      .trait_impls()
      .into_iter()
      .map(|(for_type, _, fn_idx, ..)| {
        let own = for_type.split("::").next().unwrap_or_default();
        (fn_idx, own.to_string())
      })
      .collect();
    Self {
      tycheck,
      external_functions: None,
      used_runtime_ids: RefCell::new(HashSet::new()),
      needs_a_page: std::cell::Cell::new(false),
      owned_pushes: RefCell::new(HashMap::new()),
      discarded: RefCell::new(std::collections::HashSet::new()),
      owned_self_calls: RefCell::new(HashMap::new()),
      own_counter: Cell::new(0),
      closing_depth: Cell::new(0),
      labels: Cell::new(0),
      cancels: Cell::new(false),
      let_go: RefCell::new(std::collections::HashSet::new()),
      awaited: Cell::new(None),
      stand_ins: RefCell::default(),
      within_options: RefCell::default(),
      dynamic_trait_uses: RefCell::new(HashSet::new()),
      blocking_trait_uses: RefCell::new(HashSet::new()),
      sync_mode: Cell::new(false),
      in_sync_argument: Cell::new(false),
      wanted: RefCell::new(Vec::new()),
      mentioned: RefCell::default(),
      method_names: RefCell::new(HashMap::new()),
      versions: RefCell::default(),
      value_numbers: RefCell::default(),
      named_values: RefCell::default(),
      has_maps: tycheck
        .ty_db
        .exprs()
        .any(|e| matches!(e, TypedExpr::Map { .. })),
      has_channels: tycheck.hir_db.uses_item_of("task", "channel")
        || tycheck.hir_db.uses_item_of("task", "group"),
      compared_structs: tycheck.compared_structs(),
      writes: Cell::new(false),
      method_types,
    }
  }

  /// Whether evaluating `idx` pauses, in the code being generated: never in a blocking
  /// version.
  fn awaits(&self, idx: &TypedDatabaseIdx) -> bool {
    (!self.sync_mode.get() || self.in_sync_argument.get()) && self.tycheck.ty_db.contains_await(idx)
  }

  /// `((params) => body)(args)`, the immediately-called function expressions use to
  /// evaluate statements inside an expression; async and awaited when `body` pauses.
  /// Whether every `break` in `e`, a loop's body, is where it gives its value: reached
  /// only through `if`s and the last expressions of blocks, with none in a condition, a
  /// statement or a `break`'s own value. Such a body is written as statements by
  /// [`Self::tail_statements`].
  fn breaks_at_tails(&self, e: &TypedDatabaseIdx) -> bool {
    let db = &self.tycheck.ty_db;
    match db.expr(e) {
      TypedExpr::Break { value, .. } => value.as_ref().is_none_or(|v| !db.contains_break(v)),
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        !db.contains_break(condition)
          && self.breaks_at_tails(then_branch)
          && self.breaks_at_tails(else_branch)
      }
      TypedExpr::Block { stmts, .. } => match stmts.split_last() {
        Some((TypedStmt::Expr(last), rest)) => {
          rest.iter().all(|s| !self.stmt_breaks(s)) && self.breaks_at_tails(last)
        }
        _ => !db.contains_break(e),
      },
      _ => !db.contains_break(e),
    }
  }

  /// Whether the statement `s` has a `break` in it.
  fn stmt_breaks(&self, s: &TypedStmt) -> bool {
    match s {
      TypedStmt::Expr(v) | TypedStmt::VariableDef { value: v, .. } => {
        self.tycheck.ty_db.contains_break(v)
      }
      _ => false,
    }
  }

  /// `e`, a loop's body whose `break`s are all where it gives its value
  /// ([`Self::breaks_at_tails`]), as statements: `if`s and blocks as JavaScript's, a
  /// `break` as `breaking` of its value, and any other value given to `step`.
  fn tail_statements(
    &self,
    e: &TypedDatabaseIdx,
    step: &dyn Fn(&str) -> String,
    breaking: &dyn Fn(Option<&str>) -> String,
  ) -> String {
    let db = &self.tycheck.ty_db;
    if !db.contains_break(e) {
      return step(&self.generate_expr(e));
    }
    match db.expr(e) {
      TypedExpr::Break { value, .. } => {
        let value = value.as_ref().map(|v| self.generate_expr(v));
        breaking(value.as_deref())
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => format!(
        "if ({}) {{ {} }} else {{ {} }}",
        self.generate_expr(condition),
        self.tail_statements(then_branch, step, breaking),
        self.tail_statements(else_branch, step, breaking)
      ),
      TypedExpr::Block { stmts, .. } => {
        let mut parts = self.versions_of_locals(stmts);
        for (i, stmt) in stmts.iter().enumerate() {
          match stmt {
            TypedStmt::Expr(last) if i + 1 == stmts.len() => {
              parts.push(self.tail_statements(last, step, breaking))
            }
            TypedStmt::VariableDef { name, .. } | TypedStmt::FunctionDef { name, .. } => {
              parts.push(self.generate_stmt(name, stmt))
            }
            _ => parts.push(self.generate_stmt("", stmt)),
          }
        }
        format!("{{ {} }}", parts.join(" "))
      }
      _ => self.statements(e, step),
    }
  }

  /// A `match`, a loop or a `with`: what it's done with and the name that has there, and the statements that do it. `give`
  /// writes what's done with its value, which goes no further in them.
  fn compound(
    &self,
    expr_idx: &TypedDatabaseIdx,
    give: &dyn Fn(&str) -> String,
  ) -> (&'static str, String, String) {
    match self.tycheck.ty_db.expr(expr_idx) {
      TypedExpr::Match {
        subject,
        cases,
        fallback,
        ..
      } => {
        let mut body = String::new();
        for case in cases {
          let binding = case
            .binding
            .as_ref()
            .map(|name| format!("const {} = __ds_m; ", js_name(name)))
            .unwrap_or_default();
          // The guard is checked after the names are bound; when false, the next case.
          let returned = self.written_out(&case.body, give);
          let mut inner = match &case.guard {
            Some(g) => format!("if ({}) {{ {} }}", self.generate_expr(g), returned),
            None => returned,
          };
          // A pattern's names and tests, in order: a test that fails goes on to the next
          // case, so the steps after it go inside its `if`.
          for step in case.steps.iter().rev() {
            inner = match step {
              TypedCaseStep::Let(stmt @ TypedStmt::VariableDef { name, .. }) => {
                format!("{} {}", self.generate_stmt(name, stmt), inner)
              }
              TypedCaseStep::Let(_) => inner,
              TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => {
                format!("if ({}) {{ {} }}", self.generate_expr(check), inner)
              }
            };
          }
          let value = format!("{}{}", binding, inner);
          let mut tests: Vec<String> = Vec::new();
          if !case.tests.is_empty() {
            let any: Vec<String> = case
              .tests
              .iter()
              .map(|t| self.type_test("__ds_m", t))
              .collect();
            tests.push(format!("({})", any.join(" || ")));
          }
          // A literal case: equal to one of its literals.
          let equal: Vec<String> = case
            .literals
            .iter()
            .map(|lit| {
              if matches!(self.tycheck.ty_db.expr(lit).ty(), Ty::Bytes(_)) {
                self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
                format!("{}.equals(__ds_m, {})", VALUES, self.generate_expr(lit))
              } else {
                format!("__ds_m === {}", self.generate_expr(lit))
              }
            })
            .collect();
          match equal.as_slice() {
            [] => {}
            [one] => tests.push(one.clone()),
            _ => tests.push(format!("({})", equal.join(" || "))),
          }
          // An array pattern matches only arrays with at least that many elements (`[]`:
          // exactly none).
          if let Some(n) = case.min_len {
            let op = if case.exact_len { "===" } else { ">=" };
            tests.push(format!("__ds_m.length {} {}", op, n));
          }
          if tests.is_empty() {
            body.push_str(&format!("{{ {} }}", value));
          } else {
            body.push_str(&format!("if ({}) {{ {} }} ", tests.join(" && "), value));
          }
        }
        if *fallback {
          body.push_str("throw new Error(\"no case of this `match` matches the value\");");
        }
        ("__ds_m", self.generate_expr(subject), body)
      }
      TypedExpr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        from_first,
        fold_acc,
        fold_index,
        body,
        ..
      } => {
        // Over a range written there (`0..n`), the loop counts from one end to the other,
        // rather than going through an array of every number in it: `__ds_iter` is the two
        // ends, and the element `__ds_x` counts as the range would (`++`, so an `i64`'s
        // `BigInt`s count too).
        let range = match self.tycheck.ty_db.expr(iterable) {
          TypedExpr::Range {
            start,
            end,
            inclusive,
            ..
          } => Some((*start, *end, *inclusive)),
          _ => None,
        };
        let iter_e = match range {
          Some((start, end, _)) => format!(
            "[{}, {}]",
            self.generate_expr(&start),
            self.generate_expr(&end)
          ),
          None => self.generate_expr(iterable),
        };
        let element = if range.is_some() {
          "__ds_x"
        } else {
          "__ds_iter[__ds_k]"
        };
        // One whose type isn't known may be a map, whose entries it goes through.
        let is_map = |t: &Ty| matches!(t, Ty::Map(..));
        let iter_e = if range.is_some() {
          iter_e
        } else if self.has_maps && may_be(&self.tycheck.ty_db.expr(iterable).ty(), is_map) {
          self
            .used_runtime_ids
            .borrow_mut()
            .insert(builtins::MAP_RUNTIME_ID);
          format!("{}.items({})", MAPS, iter_e)
        } else {
          iter_e
        };
        let where_guard = match where_clause.as_ref() {
          Some(w) => {
            let w_e = self.generate_expr(w);
            format!("if (!({})) continue;\n          ", w_e)
          }
          None => String::new(),
        };
        // Pushes in the body that may append in place, with a token of this run of the
        // loop to mark the arrays it makes.
        let mut own_setup = String::new();
        if let (Some(acc), Some(init)) = (fold_acc, acc_init) {
          let acc_ty = self.tycheck.ty_db.expr(init).ty();
          let pushes = owned::owned_pushes(
            &self.tycheck.ty_db,
            &|t| self.tycheck.holds_no_array(t),
            body,
            acc,
            &acc_ty,
          );
          if !pushes.is_empty() {
            // A fold the enclosing loop hands its array to builds it under that loop's
            // token (see `owned::owned_pushes`).
            let handed = self.owned_pushes.borrow().get(expr_idx).cloned();
            let token = handed.unwrap_or_else(|| {
              let token = format!("__ds_own{}", self.owned_pushes.borrow().len());
              own_setup = format!("const {} = {{}};\n        ", token);
              token
            });
            let mut owned = self.owned_pushes.borrow_mut();
            for p in pushes {
              owned.insert(p, token.clone());
            }
          }
        }
        // A body whose `break`s are all where it gives its value is written as statements,
        // each `break` a `return` of the loop's value (see `breaks_at_tails`); others throw.
        let tail_breaks = self.tycheck.ty_db.contains_break(body) && self.breaks_at_tails(body);
        let body_e = if tail_breaks || self.awaits(body) {
          String::new()
        } else {
          self.generate_expr(body)
        };
        // A plain loop builds an array of its body's values, unless nothing uses it or the
        // body gives nothing.
        let maps = fold_acc.is_none()
          && !self.discarded.borrow().contains(expr_idx)
          && !matches!(self.tycheck.ty_db.expr(expr_idx).ty(), Ty::Void);
        // The loop counts in `__ds_k` and keeps what it's building in `__ds_acc` (or
        // `__ds_out`, with no accumulator). Each iteration names the element, then the
        // accumulator, then the index, as the checker does: a later name shadows an earlier
        // one it shares (in `for i in xs |0| |acc, i|`, `i` is the index), so an earlier
        // one is only declared when nothing shadows it.
        let (setup, ret_name) = if from_first.is_some() {
          // `__ds_has`: whether an element has started the accumulator yet.
          (
            "let __ds_acc;\n        let __ds_has = false;".to_string(),
            "__ds_acc".to_string(),
          )
        } else if fold_acc.is_some() {
          let init_e = acc_init
            .as_ref()
            .map(|i| self.generate_expr(i))
            .unwrap_or_else(|| "undefined".to_string());
          (
            format!("let __ds_acc = {};", init_e),
            "__ds_acc".to_string(),
          )
        } else if maps {
          // A plain loop: an array of the body's values.
          ("const __ds_out = [];".to_string(), "__ds_out".to_string())
        } else {
          // One whose value nothing uses, or whose body gives nothing: just the body.
          (String::new(), "undefined".to_string())
        };
        let mut names = String::new();
        let shadowed = |name: &str, later: &[Option<&String>]| {
          later.iter().any(|l| l.map(String::as_str) == Some(name))
        };
        if !shadowed(binding, &[fold_acc.as_ref(), fold_index.as_ref()]) {
          names += &format!("const {} = {};\n          ", js_name(binding), element);
        }
        if let Some(acc_n) = fold_acc
          .as_ref()
          .filter(|a| !shadowed(a, &[fold_index.as_ref()]))
        {
          names += &format!("const {} = __ds_acc;\n          ", js_name(acc_n));
        }
        if let Some(idx_n) = fold_index {
          names += &format!("const {} = __ds_k;\n          ", js_name(idx_n));
        }
        // With no starting value, the first element kept starts the accumulator.
        let start_here = if from_first.is_some() {
          format!(
            "if (!__ds_has) {{ __ds_acc = {}; __ds_has = true; continue; }}\n          ",
            element
          )
        } else {
          String::new()
        };
        let step_with = |v: &str| {
          if fold_acc.is_some() {
            format!("{} = {};", ret_name, v)
          } else if maps {
            format!("{}.push({});", ret_name, v)
          } else {
            format!("{};", v)
          }
        };
        let header = match range {
          Some((_, _, inclusive)) => format!(
            "for (let __ds_k = 0, __ds_x = __ds_iter[0]; __ds_x {} __ds_iter[1]; __ds_k++, __ds_x++)",
            if inclusive { "<=" } else { "<" }
          ),
          None => "for (let __ds_k = 0; __ds_k < __ds_iter.length; __ds_k++)".to_string(),
        };
        // What the loop gives: with no starting value, `Option::Some` of it, or
        // `Option::None` when no element started it.
        let (some, none) = if let Some(option) = from_first {
          self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
          (
            format!("{}.tag({{ 0: ", TRAITS),
            format!(" }}, {})", js_string(&format!("{option}::Some"), '"')),
          )
        } else {
          (String::new(), String::new())
        };
        let gives = |v: &str| format!("{}{}{}", some, v, none);
        let finished = if let Some(option) = from_first {
          format!(
            "__ds_has ? {} : {}.tag({{}}, {})",
            gives(&ret_name),
            TRAITS,
            js_string(&format!("{option}::None"), '"')
          )
        } else {
          ret_name.to_string()
        };
        let step = if tail_breaks {
          self.tail_statements(body, &step_with, &|v: Option<&str>| {
            give(&gives(v.unwrap_or(&ret_name)))
          })
        } else if self.awaits(body) {
          self.statements(body, &step_with)
        } else {
          step_with(&body_e)
        };
        let for_loop = format!(
          "{} {{\n          {}{}{}{}\n        }}",
          header, names, where_guard, start_here, step,
        );
        // Otherwise a `break` in the body is thrown (it may be inside the functions blocks
        // and `match`es are generated as) and caught here: the innermost loop catches
        // first, and it's the one a `break` ends. A bare one keeps the value so far.
        let for_loop = if !tail_breaks && self.tycheck.ty_db.contains_break(body) {
          format!(
            "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) {{ {} }} throw __ds_e; }}",
            for_loop,
            give(&gives(&format!("(\"value\" in __ds_e ? __ds_e.value : {})", ret_name)))
          )
        } else {
          for_loop
        };
        let loop_body = format!(
          "\n        {}{}\n        {}\n        {}\n      ",
          own_setup,
          setup,
          for_loop,
          give(&finished),
        );
        ("__ds_iter", iter_e, loop_body)
      }
      TypedExpr::Closing { body, close, .. } => {
        let depth = self.closing_depth.get();
        self.closing_depth.set(depth + 1);
        let value = self.written_out(body, give);
        self.closing_depth.set(depth);
        let close = self.statements(close, &|v| format!("{v};"));
        // A `?` at the top level that fails in it ends the program, once all it's in has
        // been closed (see `generate_try`).
        let ends = if depth == 0 && self.ends_program_in(body) {
          "catch (__ds_e) { if (__ds_e && __ds_e.__ds_end !== undefined) __ds_end = __ds_e.__ds_end; else throw __ds_e; } "
        } else {
          ""
        };
        let code = format!("try {{ {} }} {}finally {{ {} }}", value, ends, close);
        let code = if ends.is_empty() {
          code
        } else {
          format!("let __ds_end; {} {};", code, self.stop("__ds_end"))
        };
        ("", String::new(), code)
      }
      TypedExpr::While {
        condition,
        state,
        init,
        body,
        ..
      } => {
        let condition_e = self.generate_expr(condition);
        let breaks = self.tycheck.ty_db.contains_break(body);
        let Some(name) = state else {
          let lp = format!(
            "while ({}) {{ {} }}",
            condition_e,
            self.statements(body, &|v| format!("{v};"))
          );
          let lp = if breaks {
            format!(
              "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) {{ {} }} throw __ds_e; }}",
              lp,
              give("undefined")
            )
          } else {
            lp
          };
          return ("", String::new(), lp);
        };
        // Pushes onto the state that may append in place, as in a fold.
        let mut own_setup = String::new();
        if init.is_some() {
          let ty = self.tycheck.ty_db.expr(expr_idx).ty();
          let pushes = owned::owned_pushes(
            &self.tycheck.ty_db,
            &|t| self.tycheck.holds_no_array(t),
            body,
            name,
            &ty,
          );
          if !pushes.is_empty() {
            let token = format!("__ds_own{}", self.owned_pushes.borrow().len());
            own_setup = format!("const {} = {{}};\n        ", token);
            let mut owned = self.owned_pushes.borrow_mut();
            for p in pushes {
              owned.insert(p, token.clone());
            }
          }
        }
        let init_e = init
          .as_ref()
          .map(|i| self.generate_expr(i))
          .unwrap_or_else(|| "undefined".to_string());
        let body_e = self.statements(body, &|v| format!("__ds_state = {v};"));
        // The state is in `__ds_state`; each time round it's named afresh, so a function
        // made in the body keeps the value it had then.
        let lp = format!(
          "while (true) {{\n          const {} = __ds_state;\n          if (!({})) break;\n          {}\n        }}",
          js_name(name), condition_e, body_e
        );
        let lp = if breaks {
          format!(
            "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) {{ {} }} throw __ds_e; }}",
            lp,
            give("\"value\" in __ds_e ? __ds_e.value : __ds_state")
          )
        } else {
          lp
        };
        let loop_body = format!(
          "\n        {}{}\n        {}\n      ",
          own_setup,
          lp,
          give("__ds_state")
        );
        ("__ds_state", init_e, loop_body)
      }
      e => unreachable!("not a `match`, a loop or a `with`: {e:?}"),
    }
  }

  /// `e` as statements, and then what `give` writes for what's done with its value. What doesn't pause is an expression in
  /// them, as anywhere. What does has its parts written out, so that the function they're in can `await` there.
  fn statements(&self, e: &TypedDatabaseIdx, give: &dyn Fn(&str) -> String) -> String {
    if !self.is_written_out(e) {
      return give(&self.generate_expr(e));
    }
    // What returns it, or drops it, can do so inside. Anything else may be to a name that means something else there, so it
    // has one of its own until the end, by how deep it is: what does the same has to be written the same.
    let inside = give("");
    if inside.starts_with("return") || inside == ";" {
      return self.written_out(e, give);
    }
    let depth = self.labels.get();
    self.labels.set(depth + 1);
    let value = format!("__ds_value{depth}");
    let code = self.written_out(e, &|v| format!("{value} = {v};"));
    self.labels.set(depth);
    // (A `var`, as there can be several in a row. Each is read before the next is set.)
    format!("var {value}; {code} {}", give(&value))
  }

  /// [`Self::statements`] of what has parts to write out, with `give` in each place that has its value.
  fn written_out(&self, e: &TypedDatabaseIdx, give: &dyn Fn(&str) -> String) -> String {
    if !self.is_written_out(e) {
      return give(&self.generate_expr(e));
    }
    match self.tycheck.ty_db.expr(e) {
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => format!(
        "if ({}) {{ {} }} else {{ {} }}",
        self.generate_expr(condition),
        self.written_out(then_branch, give),
        self.written_out(else_branch, give)
      ),
      TypedExpr::Block { stmts, .. } => {
        let mut parts = self.versions_of_locals(stmts);
        for (i, stmt) in stmts.iter().enumerate() {
          match stmt {
            TypedStmt::Expr(last) if i + 1 == stmts.len() => {
              parts.push(self.written_out(last, give));
              return format!("{{ {} }}", parts.join(" "));
            }
            TypedStmt::VariableDef { name, .. } | TypedStmt::FunctionDef { name, .. } => {
              parts.push(self.generate_stmt(name, stmt))
            }
            _ => parts.push(self.generate_stmt("", stmt)),
          }
        }
        parts.push(give("undefined"));
        format!("{{ {} }}", parts.join(" "))
      }
      TypedExpr::Match { .. }
      | TypedExpr::For { .. }
      | TypedExpr::Closing { .. }
      | TypedExpr::While { .. } => {
        // (Named by how deep they are, as what does the same has to be written the same.)
        let depth = self.labels.get();
        self.labels.set(depth + 1);
        let label = format!("__ds_out{depth}");
        let returns = give("").starts_with("return");
        let (param, args, body) = self.compound(e, &|v| match returns {
          true => give(v),
          false => format!("{} break {label};", give(v)),
        });
        self.labels.set(depth);
        let named = match param {
          "" => String::new(),
          _ => format!("let {param} = {args}; "),
        };
        let label = if returns {
          String::new()
        } else {
          format!("{label}: ")
        };
        format!("{label}{{ {named}{body} }}")
      }
      _ => give(&self.generate_expr(e)),
    }
  }

  /// Whether [`Self::statements`] writes `e` as more than an expression.
  fn is_written_out(&self, e: &TypedDatabaseIdx) -> bool {
    self.awaits(e)
      && matches!(
        self.tycheck.ty_db.expr(e),
        TypedExpr::Conditional { .. }
          | TypedExpr::Block { .. }
          | TypedExpr::Match { .. }
          | TypedExpr::For { .. }
          | TypedExpr::Closing { .. }
          | TypedExpr::While { .. }
      )
  }

  ///
  /// One that `awaits` is a generator, which the function around it goes through (see [`Self::pausing`]). An `async` function
  /// would be a task of its own, and going on after it take a turn that the program doesn't have there.
  fn iife(&self, awaits: bool, params: &str, body: &str, args: &str) -> String {
    if awaits {
      format!("{PART}{params}{PART_BODY}{body} }})({args}))")
    } else {
      format!("(({}) => {{ {} }})({})", params, body, args)
    }
  }

  /// The runtime of values, noting that it's used.
  fn values_runtime(&self) -> &'static str {
    self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
    VALUES
  }

  /// Whether a promise can't keep a value of type `ty` as it is, or may not: JavaScript takes a
  /// task, or anything with a function `then`, for a promise, which it waits for.
  fn is_waited_for(&self, ty: &Ty) -> bool {
    match ty {
      Ty::Task(_) | Ty::Generic | Ty::Param(_) | Ty::Trait(_) | Ty::Object(None) => true,
      Ty::Object(Some(fields)) => fields.contains_key("then"),
      Ty::Union(members) => members.iter().any(|m| self.is_waited_for(m)),
      Ty::Instance(name, ..) => {
        let fields = self.tycheck.struct_fields.get(name.as_ref());
        fields.is_some_and(|fields| fields.iter().any(|(f, _)| f == "then"))
      }
      _ => false,
    }
  }

  /// `js`, a value of type `ty` that an async function returns, so that the promise of it gives it
  /// as it is (`js/values.js`): a task of a task gives a task, as it does natively.
  fn kept(&self, ty: &Ty, js: &str) -> String {
    if !self.is_waited_for(ty) {
      return js.to_string();
    }
    format!("{}.kept({})", self.values_runtime(), js)
  }

  /// `js`, what a promise of a value of type `ty` gave, as the value.
  fn given(&self, ty: &Ty, js: String) -> String {
    if !self.is_waited_for(ty) {
      return js;
    }
    format!("{}.given({})", self.values_runtime(), js)
  }

  /// The async function with these `params` and `body`, whose `await`s are written as [`PAUSE`]. JavaScript only has
  /// `await` in the function itself. So one with parts that are functions ([`Self::iife`]) is a generator that gives each promise
  /// it waits for, and `Values.task` does the waiting, which takes as many turns as `await`.
  fn pausing(&self, head: &str, params: &str, body: &str, arrow: bool) -> String {
    let (head, body) = match body.contains(IN_PARTS) {
      true => {
        let body = body.replace(PAUSE, "yield ").replace(IN_PARTS, "");
        let values = self.values_runtime();
        let body = format!("return {values}.task(function* () {{ {body} }});");
        (head.to_string(), body)
      }
      false => (format!("async {head}"), body.replace(PAUSE, "await ")),
    };
    let arrow = if arrow { " =>" } else { "" };
    format!("{head}({params}){arrow} {{ {body} }}")
  }

  /// `await` of a task's JavaScript `promise`, which a cancelled task leaves at.
  fn waiting(&self, promise: String) -> String {
    if self.cancels.get() {
      format!("{TASKS}.on({TASK}, {PAUSE}{TASKS}.wait({TASK}, {promise}))")
    } else {
      format!("({PAUSE}{promise})")
    }
  }

  /// `[async ]function name(params) { body }`. An async one, in a program that can cancel
  /// tasks, runs its body as one.
  fn function(&self, is_async: bool, name: &str, params: &str, body: &str) -> String {
    if is_async && self.cancels.get() {
      let run = self.pausing("", TASK, body, true);
      format!("function {name}({params}) {{ return {TASKS}.run({run}); }}")
    } else if is_async {
      self.pausing(&format!("function {name}"), params, body, false)
    } else {
      format!("function {}({}) {{ {} }}", name, params, body)
    }
  }

  /// Notes that nothing uses `idx`'s value.
  fn discard(&self, idx: TypedDatabaseIdx) {
    self.discarded.borrow_mut().insert(idx);
    if self.cancels.get() {
      self.tycheck.ty_db.values_of(&idx, &mut |v| {
        self.let_go.borrow_mut().insert(v);
      });
    }
  }

  /// `await e`: a task's value; for an array (or object) of tasks, each one's value in
  /// the same shape. In a blocking version, values are already there.
  fn generate_await(&self, expr: &TypedDatabaseIdx) -> String {
    if self.in_sync_argument.get() {
      return self.in_mode(false, false, || self.generate_await(expr));
    }
    if self.sync_mode.get() {
      if self.gives_value(expr) {
        self.awaited.set(Some(*expr));
      }
      return self.finished(expr, self.generate_expr(expr));
    }
    let inner = self.generate_expr(expr);
    let ty = self.tycheck.ty_db.expr(expr).ty();
    // What `await` gives for each part of an array or an object that's written there.
    let each = |ty: &Ty| match ty {
      Ty::Task(of) => !self.is_waited_for(of),
      Ty::Array(_) | Ty::Object(_) | Ty::Union(_) => {
        !self.is_waited_for(ty) && !self.tycheck.holds_task(ty)
      }
      ty => !self.is_waited_for(ty),
    };
    // (One after another, as natively, so that it takes as many turns.)
    let each_in = || {
      let task = if self.cancels.get() {
        format!(", {TASK}")
      } else {
        String::new()
      };
      format!(
        "{IN_PARTS}(yield* {}.waitEach({inner}{task}))",
        self.values_runtime()
      )
    };
    match &ty {
      Ty::Array(ArrayTy::Of(of)) if each(of) => each_in(),
      Ty::Array(ArrayTy::Elements(of)) if of.iter().all(each) => each_in(),
      Ty::Object(Some(fields)) if fields.values().all(each) => each_in(),
      Ty::Task(of) => self.given(of, self.waiting(inner)),
      ty if self.is_waited_for(ty) || self.tycheck.holds_task(ty) => {
        let values = self.values_runtime();
        let waited = self.waiting(format!("{}.wait({})", values, inner));
        format!("{}.given({})", values, waited)
      }
      _ => self.waiting(inner),
    }
  }

  /// What `await e` gives in a blocking version, and `sync e` anywhere, where `js` is what `e` is
  /// generated as: a call's value, where it's to a blocking version, and otherwise what's in the
  /// tasks it gives, which must be done.
  fn finished(&self, e: &TypedDatabaseIdx, js: String) -> String {
    let ty = self.tycheck.ty_db.expr(e).ty();
    if self.gives_value(e) {
      js
    } else if self.is_waited_for(&ty) || self.tycheck.holds_task(&ty) {
      format!("{}.finished({})", self.values_runtime(), js)
    } else {
      js
    }
  }

  /// Whether `e`, in a blocking version, is a call that gives the value of the task it's typed as:
  /// of an async function's blocking version, or of a built-in's.
  fn gives_value(&self, e: &TypedDatabaseIdx) -> bool {
    let db = &self.tycheck.ty_db;
    let TypedExpr::FunctionCall {
      def,
      ty: Ty::Task(_),
      ..
    } = db.expr(e)
    else {
      return false;
    };
    match db.expr(def) {
      TypedExpr::VariableRef { var, .. } => match db.definition(var) {
        Some(TypedStmt::FunctionDef { value, .. }) => self.is_async_def(value),
        _ => true,
      },
      TypedExpr::FunctionDef(_) => self.is_async_def(def),
      _ => true,
    }
  }

  /// What `generate` gives in a blocking version (`blocking`), or in an argument of a
  /// `sync` call (`argument` too), or in neither.
  fn in_mode<T>(&self, blocking: bool, argument: bool, generate: impl FnOnce() -> T) -> T {
    let outer = (
      self.sync_mode.replace(blocking),
      self.in_sync_argument.replace(argument),
    );
    let out = generate();
    self.sync_mode.set(outer.0);
    self.in_sync_argument.set(outer.1);
    out
  }

  /// The arguments of a call that `sync` runs: a task is made by its call's blocking
  /// version, which gives its value.
  fn sync_arguments(&self, args: &[TypedDatabaseIdx]) -> Vec<String> {
    let generate = |a: &TypedDatabaseIdx| {
      let holds_task = self.tycheck.holds_task(&self.tycheck.ty_db.expr(a).ty());
      if holds_task && !self.sync_mode.get() {
        self.in_mode(true, true, || self.generate_expr(a))
      } else {
        self.generate_expr(a)
      }
    };
    args.iter().map(generate).collect()
  }

  /// The top-level name of the function `def` is, when it's a top-level function: named,
  /// and the program's definition of that name is the same function (the same body). A
  /// function of another kind with the same name, a trait method `size` beside a
  /// `let size`, say, isn't it.
  fn top_level_function(&self, def: &TypedDatabaseIdx) -> Option<&str> {
    let TypedExpr::FunctionDef(FunctionDef {
      name: Some(n),
      body_hir,
      ..
    }) = self.tycheck.ty_db.expr(def)
    else {
      return None;
    };
    match self.tycheck.ty_db.definition(n) {
      Some(TypedStmt::FunctionDef { value, .. }) => match self.tycheck.ty_db.expr(value) {
        TypedExpr::FunctionDef(own) if own.body_hir == *body_hir => Some(n.as_str()),
        _ => None,
      },
      _ => None,
    }
  }

  /// Has `wanted` emitted, once.
  fn want(&self, wanted: Wanted) {
    let mut all = self.wanted.borrow_mut();
    if !all.contains(&wanted) {
      all.push(wanted);
    }
  }

  /// The JavaScript function that `def` is, when it's a trait's method, queued to be
  /// emitted: a top-level one, as the method's names mean what they do where it's written,
  /// not where it's called. It's called `P$up$1`: its type, its name and a number, which
  /// no other name has (a `$` from a module's path has a name after it).
  fn method_name(&self, def: &TypedDatabaseIdx) -> Option<String> {
    let for_type = self.method_types.get(def)?;
    let TypedExpr::FunctionDef(FunctionDef { name, .. }) = self.tycheck.ty_db.expr(def) else {
      return None;
    };
    self.want(Wanted::Method(*def));
    let mut names = self.method_names.borrow_mut();
    let n = names.len() + 1;
    let js = names.entry(*def).or_insert_with(|| {
      let method = name.as_deref().unwrap_or_default();
      format!("{}${}${}", for_type.replace('/', "$"), method, n)
    });
    Some(js.clone())
  }

  /// The version of `def`, a top-level function or a trait's method, that `call` runs:
  /// one made for the number types of its arguments, from its body as the checker
  /// checked it for them (an integer's `/` truncates; a float's doesn't), queued to be
  /// written. Given as a mark that `generate_js` replaces with its name, which is the
  /// function's own where that does the same. `None` where the call can't have one.
  ///
  /// `by`: what the call has the function by, where that isn't its name. `blocking`: whether
  /// it's its blocking version that's called.
  fn version_of(
    &self,
    call: &TypedDatabaseIdx,
    def: &TypedDatabaseIdx,
    by: Option<&str>,
    blocking: bool,
  ) -> Option<String> {
    let db = &self.tycheck.ty_db;
    let ret = self.tycheck.number_versions.get(call)?;
    let def = match db.expr(def) {
      TypedExpr::VariableRef { var, .. } => match db.definition(var) {
        Some(TypedStmt::FunctionDef { value, .. }) => *value,
        _ => return None,
      },
      _ => *def,
    };
    self.version(&def, ret, by, blocking)
  }

  /// The version of `def` whose body is `body`, as [`Self::version_of`] gives it.
  fn version(
    &self,
    def: &TypedDatabaseIdx,
    body: &TypedDatabaseIdx,
    by: Option<&str>,
    blocking: bool,
  ) -> Option<String> {
    if let Some(known) = self.versions.borrow().mark_of(body, blocking, by) {
      return Some(known);
    }
    let mut base = if self.method_types.contains_key(def) {
      if self.tycheck.uses_block_names(def) {
        return None;
      }
      if blocking {
        self.want(Wanted::BlockingMethod(*def));
      }
      self.method_name(def)?
    } else {
      let name = self.top_level_function(def)?;
      let base = js_name(name);
      match blocking {
        true => self.want(Wanted::Blocking(name.to_string())),
        // (The version may turn out to be the function itself.)
        false => self.mention(&base),
      }
      base
    };
    if blocking {
      base.push_str("__sync");
    }
    let of = versions::Of {
      def: *def,
      blocking,
    };
    Some(self.versions.borrow_mut().add(of, base, *body, by))
  }

  /// Writes the versions wanted from the `from`th on, and the functions' own bodies to
  /// compare them with: writing one may need more. How many have been written.
  fn write_versions(&self, from: usize) -> usize {
    let write = |body: &TypedDatabaseIdx, blocking: bool| {
      self.in_mode(blocking, false, || self.returning(body))
    };
    let write = |body: &TypedDatabaseIdx, blocking: bool| {
      let js = write(body, blocking);
      self.mention(&js);
      js
    };
    let mut from = from;
    loop {
      let Some(next) = self.versions.borrow().unwritten(from) else {
        return from;
      };
      let (versions::Unwritten::Shared { of } | versions::Unwritten::Version { of, .. }) = next;
      let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) =
        self.tycheck.ty_db.expr(&of.def)
      else {
        unreachable!("a version is of a function");
      };
      match next {
        // (Emitting the function itself brings the runtimes it needs.)
        versions::Unwritten::Shared { .. } => {
          let (text, _) = self.with_runtimes(|| write(body, of.blocking));
          self.versions.borrow_mut().write_shared(of, text);
        }
        versions::Unwritten::Version { n, body, .. } => {
          let (text, runtimes) = self.with_runtimes(|| write(&body, of.blocking));
          let params = js_params(params.keys());
          self.versions.borrow_mut().write(n, text, params, runtimes);
          from = n + 1;
        }
      }
    }
  }

  /// Notes the names in `js` that may be of a linked module's items: those with a `$`.
  fn mention(&self, js: &str) {
    let mut mentioned = self.mentioned.borrow_mut();
    for name in js.split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '$')) {
      if name.contains('$') && !mentioned.contains(name) {
        mentioned.insert(name.to_string());
      }
    }
  }

  /// What `generate` gives, and the runtimes it needs beside those used so far, which
  /// aren't counted as used yet.
  fn with_runtimes(&self, generate: impl FnOnce() -> String) -> (String, HashSet<&'static str>) {
    let before = self.used_runtime_ids.borrow().clone();
    let js = generate();
    let after = self.used_runtime_ids.replace(before);
    let used = self.used_runtime_ids.borrow();
    (js, after.difference(&used).copied().collect())
  }

  /// A trait method as the function `name`, or its blocking version as `name__sync`.
  fn generate_method(&self, name: &str, def: &TypedDatabaseIdx, blocking: bool) -> String {
    if blocking {
      return self.generate_blocking_fn(name, def);
    }
    let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = self.tycheck.ty_db.expr(def)
    else {
      return String::new();
    };
    let (body_js, is_async) =
      self.in_mode(false, false, || (self.returning(body), self.awaits(body)));
    self.function(is_async, name, &js_params(params.keys()), &body_js)
  }

  /// An impl in a block: those of its methods that use the block's names are made there,
  /// and kept in the top-level variables they're called by.
  fn generate_local_methods(&self, methods: &[TypedDatabaseIdx]) -> String {
    let mut out = Vec::new();
    for def in methods {
      if !self.tycheck.uses_block_names(def) {
        continue;
      }
      let Some(name) = self.method_name(def) else {
        continue;
      };
      out.push(format!(
        "{} = {};",
        name,
        self.generate_method("", def, false)
      ));
      if self.has_blocking_version(def) {
        self.want(Wanted::BlockingMethod(*def));
        let blocking = self.generate_method("", def, true);
        out.push(format!("{}__sync = {};", name, blocking));
      }
    }
    out.join(" ")
  }

  /// Emits what's wanted from the `from`th on into `body`: emitting one may need more.
  /// How many have been emitted.
  fn generate_wanted(&self, from: usize, body: &mut Vec<String>) -> usize {
    let mut i = from;
    loop {
      let Some(wanted) = self.wanted.borrow().get(i).cloned() else {
        return i;
      };
      i += 1;
      let (def, blocking) = match wanted {
        Wanted::Blocking(name) => {
          if let Some(TypedStmt::FunctionDef { value, .. }) = self.tycheck.ty_db.definition(&name) {
            body.push(self.generate_blocking_fn(&js_name(&name), value));
          }
          continue;
        }
        Wanted::Method(def) => (def, false),
        Wanted::BlockingMethod(def) => (def, true),
      };
      // One that uses its block's names is made there.
      if !self.tycheck.uses_block_names(&def) {
        let name = self.method_name(&def).unwrap_or_default();
        body.push(self.generate_method(&name, &def, blocking));
      }
    }
  }

  /// The variables holding the methods made in blocks (see `generate_local_methods`):
  /// until the block runs, a function that stops the program, saying so.
  fn local_method_variables(&self) -> Option<String> {
    let wanted = self.wanted.borrow().clone();
    let variables: Vec<String> = wanted
      .iter()
      .filter_map(|wanted| {
        let (def, blocking) = match wanted {
          Wanted::Method(def) => (def, ""),
          Wanted::BlockingMethod(def) => (def, "__sync"),
          Wanted::Blocking(_) => return None,
        };
        let TypedExpr::FunctionDef(FunctionDef { name, .. }) = self.tycheck.ty_db.expr(def) else {
          return None;
        };
        if !self.tycheck.uses_block_names(def) {
          return None;
        }
        Some(format!(
          "{}{} = {}.unmade({})",
          self.method_name(def)?,
          blocking,
          TRAITS,
          js_string(name.as_deref().unwrap_or_default(), '"')
        ))
      })
      .collect();
    if variables.is_empty() {
      return None;
    }
    self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
    Some(format!("let {};", variables.join(", ")))
  }

  /// `receiver.method(args)` where the receiver's type isn't known: an async trait
  /// method's blocking version when `blocking`.
  fn generate_dynamic_call(
    &self,
    call: &TypedDatabaseIdx,
    receiver: &TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    trait_name: Option<&str>,
    blocking: bool,
  ) -> String {
    // The checker didn't know the receiver's type (a parameter, say), so it may be an
    // array: an array satisfies a duck type through its built-in methods.
    let otherwise =
      || self.generate_dynamic_call(call, receiver, method, args, trait_name, blocking);
    if let Some(js) = self.host_call_at_runtime(receiver, method, args, otherwise) {
      return js;
    }
    let recv = self.generate_operand(receiver);
    if let Some(js) = self.array_method_at_runtime(call, &recv, method, args, trait_name, blocking)
    {
      return js;
    }
    let args: Vec<String> = args.iter().map(|a| self.generate_expr(a)).collect();
    if self.tycheck.function_values.calls.contains_key(call)
      && !self.tycheck.is_trait_method(method)
    {
      let function = js_member(&recv, method);
      return format!(
        "{}({})",
        self.value_called(call, &function),
        args.join(", ")
      );
    }
    self.own_method(call, &recv, method, &args, trait_name, blocking)
  }

  /// `recv.method(args)` where the method isn't a built-in one.
  fn own_method(
    &self,
    call: &TypedDatabaseIdx,
    recv: &str,
    method: &str,
    args: &[String],
    trait_name: Option<&str>,
    blocking: bool,
  ) -> String {
    // A trait method: the implementation for the value's type, found when the program
    // runs (or else the value's own method).
    if self.tycheck.is_trait_method(method) {
      self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
      self
        .dynamic_trait_uses
        .borrow_mut()
        .insert(method.to_string());
      if blocking {
        self
          .blocking_trait_uses
          .borrow_mut()
          .insert(method.to_string());
      }
      let asks = self.tycheck.function_values.calls.get(call).copied();
      self.value_numbers.borrow_mut().asked.extend(asks);
      // Within its trait, when that's known: another may give the type a method of
      // the same name.
      let within = match (trait_name, blocking) {
        (Some(t), _) => format!(", {}", js_string(t, '"')),
        (None, true) => ", undefined".to_string(),
        (None, false) => String::new(),
      };
      return format!(
        "{}.{}{}, {}, [{}]{}{})",
        TRAITS,
        function_values::dispatch(asks),
        recv,
        js_string(method, '"'),
        args.join(", "),
        within,
        if blocking { ", true" } else { "" }
      );
    }
    format!("{}({})", js_member(recv, method), args.join(", "))
  }

  /// An operator on a value that may be of one of the program's types that has it, or a built-in
  /// one: found when the program runs (docs/design/operators.md).
  fn own_operator(&self, operator: Option<Operator>, operands: &[&TypedDatabaseIdx]) -> String {
    let (trait_name, method) = self.tycheck.own_operator(operator).unwrap_or_default();
    let blocking = self.sync_mode.get();
    let mut used = self.used_runtime_ids.borrow_mut();
    used.extend([TRAIT_RUNTIME_ID, VALUES_RUNTIME_ID]);
    drop(used);
    let mut uses = self.dynamic_trait_uses.borrow_mut();
    uses.insert(trait_name.to_string());
    drop(uses);
    if blocking {
      let mut uses = self.blocking_trait_uses.borrow_mut();
      uses.insert(method.to_string());
    }
    let operands: Vec<String> = operands.iter().map(|o| self.generate_expr(o)).collect();
    format!(
      "{}.{}({}, {}{})",
      TRAITS,
      method,
      operands.join(", "),
      js_string(trait_name, '"'),
      if blocking { ", true" } else { "" }
    )
  }

  /// Whether a call to `def` giving `ty` is to its blocking version, in one: if it gives a
  /// task, or makes some and gives them in something else (`f both() = [work(1), work(2)]`).
  fn runs_blocking(&self, def: &TypedDatabaseIdx, ty: &Ty) -> bool {
    matches!(ty, Ty::Task(_))
      || (self.tycheck.holds_task(ty)
        && (self.top_level_function(def).is_some() || self.method_types.contains_key(def)))
  }

  /// A call to `def`'s blocking version (`name__sync`), queued to be emitted. Only a
  /// named top-level function or a trait's method has one; calling another async function
  /// value blocking fails when the program runs.
  fn blocking_call(&self, def: &TypedDatabaseIdx, args_str: &str) -> String {
    if let Some(name) = self.method_name(def) {
      self.want(Wanted::BlockingMethod(*def));
      return format!("{}__sync({})", name, args_str);
    }
    let name = match self.tycheck.ty_db.expr(def) {
      TypedExpr::FunctionDef(_) => self.top_level_function(def).map(str::to_string),
      TypedExpr::VariableRef { var, .. } if self.tycheck.ty_db.definition(var).is_some() => {
        Some(var.clone())
      }
      _ => None,
    };
    match name {
      Some(n) => {
        let js = js_name(&n);
        self.want(Wanted::Blocking(n));
        format!("{}__sync({})", js, args_str)
      }
      None => format!(
        "(() => {{ throw new Error({}); }})()",
        js_string(
          "`sync` can only run a named function blocking, not a function value",
          '"'
        )
      ),
    }
  }

  /// The runtime that writes values as a program does, noting that it's used: the program
  /// then starts by saying what order its structs' fields are declared in.
  fn writes_values(&self) -> &'static str {
    self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
    self.writes.set(true);
    // (By the types that say how they're written: `Traits.writeBy`.)
    if let Some((trait_name, _)) = self.tycheck.own_text() {
      self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
      let mut uses = self.dynamic_trait_uses.borrow_mut();
      uses.insert(trait_name.to_string());
    }
    VALUES
  }

  /// What the runtime needs to write instances of the structs that may be written.
  fn declared_fields(&self) -> Option<String> {
    if !self.writes.get() {
      return None;
    }
    let structs: Vec<String> = self
      .tycheck
      .struct_fields
      .iter()
      .filter(|(name, fields)| {
        fields.len() > 1
          && (self.compared_structs.contains(name) || self.tycheck.hir_db.is_prelude(name))
      })
      .map(|(name, fields)| {
        let fields: Vec<String> = fields.iter().map(|(f, _)| js_string(f, '"')).collect();
        format!("{}: [{}]", js_string(name, '"'), fields.join(", "))
      })
      .collect();
    // Variants of enums JSON writes as names, of those that may be written.
    let names: Vec<String> = self
      .tycheck
      .names_only_variants()
      .into_iter()
      .filter(|v| self.compared_structs.contains(v))
      .map(|v| js_string(&v, '"'))
      .collect();
    if structs.is_empty() && names.is_empty() {
      return None;
    }
    let names = if names.is_empty() {
      String::new()
    } else {
      format!(", [{}]", names.join(", "))
    };
    Some(format!(
      "{}.declare({{ {} }}{});",
      VALUES,
      structs.join(", "),
      names
    ))
  }

  /// Whether what `generate_js` gave reads what only a page has (`document`), so that nothing
  /// else can run it.
  pub fn needs_a_page(&self) -> bool {
    self.needs_a_page.get()
  }

  /// Snapshot of the runtime ids recorded during this generator's `generate_js`. Stable
  /// identifiers (e.g. `"primitive_list"`) keyed off `JsRuntimeAsset::id`.
  pub fn used_runtime_ids(&self) -> HashSet<&'static str> {
    self.used_runtime_ids.borrow().clone()
  }

  /// `recv.method(args)` deciding at runtime what `recv` is: an array, string, bytes or map
  /// gets its built-in `method`, anything else its own method. Evaluates `recv` once. `None`
  /// if none of them has a built-in `method`.
  fn array_method_at_runtime(
    &self,
    call: &TypedDatabaseIdx,
    recv: &str,
    method: &str,
    args: &[TypedDatabaseIdx],
    trait_name: Option<&str>,
    blocking: bool,
  ) -> Option<String> {
    let args_v: Vec<String> = args.iter().map(|a| self.generate_expr(a)).collect();
    let r = "__ds_recv";
    let on_array = self.builtin(&Ty::any_array(), method, r, &args_v);
    let on_string = self.builtin(&Ty::String(None), method, r, &args_v);
    let on_bytes = self.builtin(&Ty::Bytes(None), method, r, &args_v);
    let on_map = self
      .has_maps
      .then(|| Ty::map_of(&Ty::Generic, &Ty::Generic))
      .and_then(|map| self.builtin(&map, method, r, &args_v));
    let on_channel = self
      .has_channels
      .then(|| Ty::Channel(Box::new(Ty::Generic)))
      .and_then(|channel| self.builtin(&channel, method, r, &args_v));
    if on_array.is_none()
      && on_string.is_none()
      && on_bytes.is_none()
      && on_map.is_none()
      && on_channel.is_none()
    {
      return None;
    }
    let own = self.own_method(call, r, method, &args_v, trait_name, blocking);
    let own = match on_channel {
      Some(js) => format!(
        "{} != null && {}[Symbol.for(\"duckstruct.channel\")] ? {} : {}",
        r, r, js, own
      ),
      None => own,
    };
    let otherwise = match on_map {
      Some(js) => format!(
        "{} != null && {}[Symbol.for(\"duckstruct.map\")] ? {} : {}",
        r, r, js, own
      ),
      None => own,
    };
    let otherwise = match on_bytes {
      Some(js) => format!("{} instanceof Uint8Array ? {} : {}", r, js, otherwise),
      None => otherwise,
    };
    let otherwise = match on_string {
      Some(js) => format!("typeof {} === \"string\" ? {} : {}", r, js, otherwise),
      None => otherwise,
    };
    let body = match on_array {
      Some(js) => format!("Array.isArray({}) ? {} : {}", r, js, otherwise),
      None => otherwise,
    };
    // The arguments are evaluated inside, where one may pause.
    let awaits = args.iter().any(|a| self.awaits(a));
    Some(self.iife(awaits, r, &format!("return {};", body), recv))
  }

  /// The built-in `method` of a receiver of type `receiver_ty`, as JavaScript, recording
  /// the runtime file it needs. `None` if the type has no such built-in.
  fn builtin(&self, receiver_ty: &Ty, method: &str, recv: &str, args: &[String]) -> Option<String> {
    let receiver = match receiver_ty {
      Ty::Array(_) => PrimitiveReceiverKind::Array,
      Ty::String(_) => PrimitiveReceiverKind::String,
      Ty::Bytes(_) => PrimitiveReceiverKind::Bytes,
      Ty::Map(..) => PrimitiveReceiverKind::Map,
      Ty::Channel(_) => PrimitiveReceiverKind::Channel,
      _ => return None,
    };
    let (js, runtime) = match receiver_ty {
      // (JavaScript's own is for strings. Where it isn't known here which they are, `sep` says.)
      Ty::Array(xs)
        if method == "join" && matches!(xs.element(), Ty::Bytes(_) | Ty::Generic | Ty::Never) =>
      {
        Some(builtins::join_bytes(recv, args))
      }
      _ => builtins::call(receiver, method, recv, args),
    }?;
    if let Some(id) = runtime {
      self.used_runtime_ids.borrow_mut().insert(id);
    }
    Some(js)
  }

  /// Skip emitting defs for these names (stdlib builtins like print; calls are special-cased in generate_expr).
  pub fn with_external_functions(mut self, names: impl IntoIterator<Item = String>) -> Self {
    self.external_functions = Some(names.into_iter().collect());
    self
  }

  /// The runtime check that `subject` (JavaScript) passes `test`, for `is` and `match`.
  fn type_test(&self, subject: &str, test: &TypeTest) -> String {
    match test {
      TypeTest::Number(NumTy::Any) => format!(
        "((__ds_v) => typeof __ds_v === \"number\" || typeof __ds_v === \"bigint\")({})",
        subject
      ),
      TypeTest::Number(NumTy::I64 | NumTy::U64) => {
        format!("(typeof ({}) === \"bigint\")", subject)
      }
      TypeTest::Number(_) => format!("(typeof ({}) === \"number\")", subject),
      TypeTest::String => format!("(typeof ({}) === \"string\")", subject),
      TypeTest::Bytes => format!("(({}) instanceof Uint8Array)", subject),
      TypeTest::Boolean => format!("(typeof ({}) === \"boolean\")", subject),
      TypeTest::Array => format!("Array.isArray({})", subject),
      TypeTest::Map => format!(
        "((__ds_v) => __ds_v != null && __ds_v[Symbol.for(\"duckstruct.map\")] !== undefined)({})",
        subject
      ),
      TypeTest::Object if self.has_maps => format!(
        "((__ds_v) => __ds_v !== null && typeof __ds_v === \"object\" && !Array.isArray(__ds_v) && __ds_v[Symbol.for(\"duckstruct.map\")] === undefined)({})",
        subject
      ),
      TypeTest::Object => format!(
        "((__ds_v) => __ds_v !== null && typeof __ds_v === \"object\" && !Array.isArray(__ds_v))({})",
        subject
      ),
      TypeTest::Struct(name) => {
        self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
        format!("{}.isStruct({}, {})", TRAITS, subject, js_string(name, '"'))
      }
      TypeTest::Trait(name) => {
        self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
        self.dynamic_trait_uses.borrow_mut().insert(name.to_string());
        let built_in = self.tycheck.built_in_with(name).iter();
        let built_in: Vec<String> = built_in.map(|ty| js_string(ty, '"')).collect();
        let built_in = match built_in[..] {
          [] => String::new(),
          _ => format!(", [{}]", built_in.join(", ")),
        };
        format!(
          "{}.implements({}, {}{})",
          TRAITS,
          subject,
          js_string(name, '"'),
          built_in
        )
      }
      TypeTest::Host(lineage) => self.host_test(subject, lineage),
    }
  }

  pub fn generate_js(&self) -> String {
    if self.tycheck.hir_db.uses_item_of("time", "within")
      || self.tycheck.hir_db.uses_item_of("task", "race")
      || self.tycheck.hir_db.uses_item_of("task", "cancel")
      || self.tycheck.hir_db.uses_item_of("task", "group")
    {
      self.cancels.set(true);
      self.used_runtime_ids.borrow_mut().insert(TASKS_RUNTIME_ID);
    }
    let mut stmts: Vec<String> = Vec::new();
    let defs = self.tycheck.ty_db.defs_iter();
    // The program's own statements: run inside an async function when one pauses at the
    // top level (`await` there).
    let mut body: Vec<String> = Vec::new();
    let mut top_level_awaits = false;
    let mut prelude_defaults: Vec<(String, String, HashSet<&'static str>)> = Vec::new();
    let mut of_modules = Vec::new();
    for (name, stmt) in defs {
      // A built-in: but not a program's own function named `assert`.
      let own = name == "assert" && matches!(stmt, TypedStmt::FunctionDef { .. });
      if !own
        && self
          .external_functions
          .as_ref()
          .is_some_and(|ext| ext.contains(name))
      {
        continue;
      }
      // A built-in a module calls (`__io_read`) stands for itself: nothing to emit.
      if let TypedStmt::VariableDef { value, .. } = stmt {
        if matches!(self.tycheck.ty_db.expr(value), TypedExpr::VariableRef { var, .. } if var == name)
        {
          continue;
        }
      }
      if let TypedStmt::VariableDef { value, .. } | TypedStmt::Expr(value) = stmt {
        top_level_awaits |= self.tycheck.ty_db.contains_await(value);
      }
      // What gives a default in the prelude, and its other functions: only where something
      // uses them, and with them the runtimes they call.
      if matches!(stmt, TypedStmt::FunctionDef { .. }) && self.tycheck.hir_db.is_prelude(name) {
        let (js, runtimes) = self.with_runtimes(|| self.generate_stmt(name, stmt));
        self.mention(&js);
        prelude_defaults.push((js_name(name), js, runtimes));
        continue;
      }
      // A linked module's function: once something that's written calls it.
      if matches!(stmt, TypedStmt::FunctionDef { .. }) && name.contains('/') {
        of_modules.push((js_name(name), name, stmt));
        continue;
      }
      // Definitions with nothing to run (a struct, a trait) give nothing.
      let js = self.generate_stmt(name, stmt);
      if !js.is_empty() {
        body.push(js);
      }
    }
    // Beside the definitions: the trait methods that are called, and blocking versions of
    // the functions that `sync` (or another blocking version) calls, a linked module's
    // included. And traits and their implementations, registered first so they're in place
    // before anything runs: a call on a value whose type isn't known until then is
    // dispatched to them, and `x is Trait` checks against them. Each may need more of the
    // other.
    // All in the same scope as the program's functions, which they call: inside the async
    // function a top level that awaits runs in.
    let mut registered = Registrations::default();
    let (mut emitted, mut written) = (0, 0);
    let mut given: FxIndexMap<TypedDatabaseIdx, Vec<(usize, String)>> = FxIndexMap::default();
    // How much of `body` and of the registrations has had its names noted.
    let (mut read, mut read_registered) = (0, 0);
    loop {
      emitted = self.generate_wanted(emitted, &mut body);
      let before = written;
      written = self.write_versions(before);
      let gives = self.give_versions(&mut given);
      let gives = self.give_method_versions(&mut registered.methods) || gives;
      let any_registered = self.register_traits(&mut registered);
      for js in body[read..].iter().chain(&registered.js[read_registered..]) {
        self.mention(js);
      }
      (read, read_registered) = (body.len(), registered.js.len());
      of_modules.retain(|(js, name, stmt)| {
        let mentioned = self.mentioned.borrow().contains(js);
        if mentioned {
          body.push(self.generate_stmt(name, stmt));
        }
        !mentioned
      });
      if !any_registered && !gives && written == before && body.len() == read {
        break;
      }
    }
    let mut registrations = registered.js;
    for method in &registered.methods {
      registrations[method.at].push_str(&format!(
        "{});",
        function_values::argument(&method.own, &method.versions)
      ));
    }
    registrations.splice(0..0, self.local_method_variables());
    registrations.splice(0..0, self.declared_fields());
    let given = given.iter().map(|(def, versions)| {
      let name = js_name(self.top_level_function(def).unwrap_or_default());
      function_values::give_versions(&name, &name, versions)
    });
    body.splice(0..0, given);
    // The versions of functions, now that all are known: those that what's emitted calls.
    let taken = self.tycheck.ty_db.defs_iter();
    let taken = taken.into_iter().map(|(name, _)| js_name(name)).collect();
    let mut texts: Vec<&mut String> = registrations.iter_mut().chain(&mut body).collect();
    texts.extend(prelude_defaults.iter_mut().map(|(_, js, _)| js));
    let mut versions = self.name_versions(texts, &taken);
    body.retain(|js| !js.is_empty());
    let mut called = Vec::new();
    for js in registrations.iter_mut().chain(&mut body) {
      *js = versions.resolve(js, &mut called);
    }
    self.emit_versions(&mut called, &mut body);
    for (name, js, runtimes) in prelude_defaults {
      if registrations.iter().chain(&body).any(|s| s.contains(&name)) {
        body.push(versions.resolve(&js, &mut called));
        self.used_runtime_ids.borrow_mut().extend(runtimes);
        self.emit_versions(&mut called, &mut body);
      }
    }
    if top_level_awaits {
      let all: Vec<String> = registrations.into_iter().chain(body).collect();
      let all = all.join("\n");
      stmts.push(if self.cancels.get() {
        format!(
          "{TASKS}.top({});",
          self.pausing("", TASK, &format!("\n{all}\n"), true)
        )
      } else {
        format!("({})();", self.pausing("", "", &format!("\n{all}\n"), true))
      });
    } else {
      stmts.extend(registrations);
      stmts.extend(body);
    }
    stmts.join("\n")
  }

  /// Names the versions of functions, and writes in `texts` and in them which function values
  /// have versions and which calls ask for them.
  ///
  /// Whether a function value needs a version may be up to what the versions it calls are,
  /// and those to the function values in them. So it's done again until there are no fewer.
  fn name_versions(
    &self,
    mut texts: Vec<&mut String>,
    taken: &HashSet<String>,
  ) -> versions::NamedVersions {
    let versions = self.versions.take();
    let mut numbers = self.value_numbers.take();
    if !numbers.versions.is_empty() {
      numbers.keep_reached(texts.iter().map(|js| js.as_str()), versions.texts());
    }
    let mut values = function_values::Resolver::new(numbers);
    let mut named = None;
    loop {
      let mut versions = versions.clone();
      versions.rewrite(|js| values.resolve(js, named.as_ref()));
      let written: Vec<String> = texts
        .iter()
        .map(|js| values.resolve(js, named.as_ref()))
        .collect();
      let first = named.is_none();
      let now = versions.name(taken);
      if values.is_empty() || !(values.keep_written() || first) {
        for (text, written) in texts.iter_mut().zip(written) {
          **text = written;
        }
        return now;
      }
      named = Some(now);
    }
  }

  /// Adds to `given` the versions that each function of the top level, used as a value, is
  /// asked for: whether there are more.
  fn give_versions(&self, given: &mut FxIndexMap<TypedDatabaseIdx, Vec<(usize, String)>>) -> bool {
    let mut more = false;
    let values = self.named_values.borrow().clone();
    for def in values {
      let versions = self.tycheck.function_values.versions.get(&def);
      for (n, body) in versions.into_iter().flatten() {
        let has = given
          .get(&def)
          .is_some_and(|had| had.iter().any(|(m, _)| m == n));
        if has || !self.value_numbers.borrow().asked.contains(n) {
          continue;
        }
        if let Some(version) = self.version(&def, body, None, false) {
          self.value_numbers.borrow_mut().versions.insert(*n);
          given.entry(def).or_default().push((*n, version));
          more = true;
        }
      }
    }
    more
  }

  /// Moves `versions` to `body`, as functions.
  fn emit_versions(&self, versions: &mut Vec<versions::NamedVersion>, body: &mut Vec<String>) {
    for v in versions.drain(..) {
      let is_async = !v.of.blocking && self.is_async_def(&v.of.def);
      body.push(self.function(is_async, &v.name, &v.params, &v.body));
      self.used_runtime_ids.borrow_mut().extend(v.runtimes);
    }
  }

  /// Registers with the trait runtime the program's traits and impls that aren't yet; a
  /// prelude trait and its impls only when the generated code dispatches one of its
  /// methods at run time (or tests for it with `is`): calls on a known type call the
  /// method directly. A linked module's methods from its own traits, or from none (`math`'s for
  /// numbers, `Json`'s), are registered one by one, each for the same reasons. Whether there were any.
  fn register_traits(&self, done: &mut Registrations) -> bool {
    let needed = |trait_name: &str, methods: &[String]| {
      let uses = self.dynamic_trait_uses.borrow();
      !self.tycheck.hir_db.is_prelude(trait_name)
        || uses.contains(trait_name)
        || methods.iter().any(|m| uses.contains(m))
    };
    let traits = self.tycheck.trait_methods_by_name();
    let methods_of = |trait_name: &str| {
      traits
        .iter()
        .find(|(t, _)| t == trait_name)
        .map(|(_, ms)| ms.clone())
        .unwrap_or_default()
    };
    let before = done.js.len();
    for (trait_name, methods) in &traits {
      if done.traits.contains(trait_name) || !needed(trait_name, methods) {
        continue;
      }
      done.traits.insert(trait_name.clone());
      let methods: Vec<String> = methods.iter().map(|m| js_string(m, '"')).collect();
      done.js.push(format!(
        "{}.trait({}, [{}]);",
        TRAITS,
        js_string(trait_name, '"'),
        methods.join(", ")
      ));
      if self
        .tycheck
        .own_text()
        .is_some_and(|(t, _)| t == trait_name)
      {
        done.js.push(format!(
          "{}.writeBy({});",
          TRAITS,
          js_string(trait_name, '"')
        ));
      }
    }
    for (for_type, method, fn_idx, takes_receiver, trait_name) in self.tycheck.trait_impls() {
      let key = (for_type.clone(), method.clone(), trait_name.clone());
      if done.impls.contains(&key)
        && !done.blocking.contains(&key)
        && self.has_blocking_version(&fn_idx)
        && self.blocking_trait_uses.borrow().contains(&method)
      {
        let name = self.method_name(&fn_idx).unwrap_or_default();
        self.want(Wanted::BlockingMethod(fn_idx));
        // (A method that isn't async gives a task itself, so one that is does too.)
        let values = self.is_async_def(&fn_idx).then(|| self.values_runtime());
        let as_registered = move |f: &str| match values {
          Some(values) => format!("(...args) => {}.done({}(...args))", values, f),
          None => format!("(...args) => {}(...args)", f),
        };
        let own = self
          .own_method_version(&key, &fn_idx, true)
          .unwrap_or_else(|| format!("{}__sync", name));
        let own = as_registered(&own);
        done.methods.push(Registered {
          at: done.js.len(),
          key: key.clone(),
          def: fn_idx,
          blocking: true,
          as_registered: Box::new(as_registered),
          own: own.clone(),
          versions: Vec::new(),
        });
        done.js.push(format!(
          "{}.blocking({}, {}, {}, {}",
          TRAITS,
          js_string(&for_type, '"'),
          js_string(&method, '"'),
          own,
          js_string(&trait_name, '"')
        ));
        done.blocking.insert(key);
        continue;
      }
      // A built-in type's, only where it's called on a value whose type isn't known.
      let dispatched = {
        let uses = self.dynamic_trait_uses.borrow();
        uses.contains(&method) || uses.contains(&trait_name)
      };
      if done.impls.contains(&key)
        || !needed(&trait_name, &methods_of(&trait_name))
        || (trait_name.contains('/') && !dispatched)
      {
        continue;
      }
      done.impls.insert(key.clone());
      let name = self
        .own_method_version(&key, &fn_idx, false)
        .unwrap_or_else(|| self.method_name(&fn_idx).unwrap_or_default());
      let defaults = self.tycheck.method_defaults(&trait_name, &method);
      let bigs = self.big_params(&fn_idx);
      // One made in a block isn't there yet.
      let as_registered: Box<dyn Fn(&str) -> String> =
        if defaults.iter().any(Option::is_some) || bigs.contains(&true) {
          // Called with what the call leaves out filled in, and with a number that's written
          // without a type as the one it's for.
          let count = defaults.len().max(bigs.len());
          let params: Vec<String> = (0..count).map(|i| format!("a{}", i)).collect();
          let defaulted = params.iter().enumerate();
          let defaulted = defaulted.map(|(i, param)| match defaults.get(i) {
            Some(Some(function)) => format!("{} = {}()", param, js_name(function)),
            _ => param.clone(),
          });
          let given = params.iter().enumerate();
          let given = given.map(|(i, param)| match bigs.get(i) {
            Some(true) => self.as_big(param),
            _ => param.clone(),
          });
          let defaulted = defaulted.collect::<Vec<_>>().join(", ");
          let given = given.collect::<Vec<_>>().join(", ");
          Box::new(move |f| format!("({}) => {}({})", defaulted, f, given))
        } else if self.tycheck.uses_block_names(&fn_idx) {
          Box::new(|f| format!("(...args) => {}(...args)", f))
        } else {
          Box::new(str::to_string)
        };
      let function = as_registered(&name);
      done.methods.push(Registered {
        at: done.js.len(),
        key,
        def: fn_idx,
        blocking: false,
        as_registered,
        own: function.clone(),
        versions: Vec::new(),
      });
      done.js.push(format!(
        "{}.impl({}, {}, {}, {}, {}",
        TRAITS,
        js_string(&for_type, '"'),
        js_string(&method, '"'),
        function,
        takes_receiver,
        js_string(&trait_name, '"')
      ));
    }
    let added = done.js.len() > before;
    if added {
      self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
    }
    added
  }

  /// What the method `def`, the implementation `key`, is for a `self` of its type, where that's
  /// a version of it.
  fn own_method_version(
    &self,
    key: &ImplMethod,
    def: &TypedDatabaseIdx,
    blocking: bool,
  ) -> Option<String> {
    let body = self.tycheck.function_values.methods.get(key)?.own?;
    self.version(def, &body, None, blocking)
  }

  /// Adds to `methods`, those registered, the versions each is asked for: whether there are
  /// more.
  fn give_method_versions(&self, methods: &mut [Registered]) -> bool {
    let mut more = false;
    for method in methods {
      let versions = self.tycheck.function_values.methods.get(&method.key);
      for (n, body) in versions.into_iter().flat_map(|v| &v.asked) {
        let has = method.versions.iter().any(|(m, _)| m == n);
        if has || !self.value_numbers.borrow().asked.contains(n) {
          continue;
        }
        if let Some(version) = self.version(&method.def, body, None, method.blocking) {
          self.value_numbers.borrow_mut().versions.insert(*n);
          let function = (method.as_registered)(&version);
          method.versions.push((*n, function));
          more = true;
        }
      }
    }
    more
  }

  /// Which of the parameters of `def` are declared an `i64` or a `u64`.
  fn big_params(&self, def: &TypedDatabaseIdx) -> Vec<bool> {
    let TypedExpr::FunctionDef(FunctionDef { params, .. }) = self.tycheck.ty_db.expr(def) else {
      return Vec::new();
    };
    let is_big = |ty: Ty| matches!(ty, Ty::Number(t, _) if is_big(t));
    let params = params.values().map(|p| self.tycheck.ty_db.expr(p).ty());
    params.map(is_big).collect()
  }

  /// `code`, whose type isn't known, where an `i64` or a `u64` is needed: a `BigInt`, also when it's
  /// a number that was written without a type.
  fn as_big(&self, code: &str) -> String {
    self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
    format!("{}.big({})", VALUES, code)
  }

  /// Whether `def` (a function definition) is async: its body contains `await`.
  fn is_async_def(&self, def: &TypedDatabaseIdx) -> bool {
    match self.tycheck.ty_db.expr(def) {
      TypedExpr::FunctionDef(FunctionDef { body, .. }) => self.tycheck.ty_db.contains_await(body),
      _ => false,
    }
  }

  /// Whether the method `def` has a blocking version: it's async, or gives tasks that it starts.
  fn has_blocking_version(&self, def: &TypedDatabaseIdx) -> bool {
    self.is_async_def(def)
      || match self.tycheck.ty_db.expr(def) {
        TypedExpr::FunctionDef(FunctionDef { body, .. }) => {
          self.tycheck.holds_task(&self.tycheck.ty_db.expr(body).ty())
        }
        _ => false,
      }
  }

  /// Whether evaluating `idx` may end the program, at a `?` at the top level.
  fn ends_program_in(&self, idx: &TypedDatabaseIdx) -> bool {
    match self.tycheck.ty_db.expr(idx) {
      TypedExpr::Try {
        top_level: true, ..
      } => true,
      e => e.children().iter().any(|c| self.ends_program_in(c)),
    }
  }

  /// A function body's statements returning `body_js`: when it uses `?`, inside a `try`
  /// that returns what a `?` gave up with (thrown as `{ __ds_bail: value }`, since blocks
  /// and `match`es inside are functions of their own).
  fn returning(&self, body: &TypedDatabaseIdx) -> String {
    let statements = if self.awaits(body) {
      let ty = self.tycheck.ty_db.expr(body).ty();
      self.statements(body, &|v| format!("return {};", self.kept(&ty, v)))
    } else {
      format!("return {};", self.generate_expr(body))
    };
    if self.tycheck.ty_db.contains_try(body) {
      format!(
        "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_bail !== undefined) return __ds_e.__ds_bail; throw __ds_e; }}",
        statements
      )
    } else {
      statements
    }
  }

  /// `expr?`: the `Ok` (`Some`) value, or else the `Err` (`None`) given up with; at the top
  /// level, the error's message on stderr and the program ended with status 1.
  fn generate_try(&self, expr: &TypedDatabaseIdx, fails: &str, top_level: bool) -> String {
    let inner = self.generate_expr(expr);
    let failed = TypeTest::Struct(fails.into());
    let test = self.type_test("__ds_v", &failed);
    let on_failure = if top_level {
      self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
      self
        .dynamic_trait_uses
        .borrow_mut()
        .insert("message".to_string());
      let message = format!("{}.call(__ds_v[0], \"message\", [])", TRAITS);
      if self.closing_depth.get() > 0 {
        format!("throw {{ __ds_end: {} }};", message)
      } else {
        format!("{};", self.stop(&message))
      }
    } else {
      "throw { __ds_bail: __ds_v };".to_string()
    };
    format!(
      "((__ds_v) => {{ if ({}) {{ {} }} return __ds_v[0]; }})({})",
      test, on_failure, inner
    )
  }

  /// A call that ends the program with `message` (JavaScript).
  fn stop(&self, message: &str) -> String {
    self.used_runtime_ids.borrow_mut().insert(STOP_RUNTIME_ID);
    format!("Duckstruct.Lib.stop({})", message)
  }

  /// The function with these `params` and `body`, as an expression.
  fn arrow(
    &self,
    params: &FxIndexMap<String, TypedDatabaseIdx>,
    body: &TypedDatabaseIdx,
  ) -> String {
    let params_str = if params.len() == 1 {
      js_params(params.keys())
    } else {
      format!("({})", js_params(params.keys()))
    };
    // `x => ...` for one parameter, `(a, b) => ...` / `() => ...` otherwise; `async`
    // when the body pauses.
    let awaits = self.awaits(body);
    if awaits {
      let params = js_params(params.keys());
      let body = self.returning(body);
      return match self.cancels.get() {
        true => {
          let run = self.pausing("", TASK, &body, true);
          format!("({params}) => {TASKS}.run({run})")
        }
        false => self.pausing("", &params, &body, true),
      };
    }
    let body_ty = self.tycheck.ty_db.expr(body).ty();

    if self.tycheck.ty_db.contains_try(body) {
      format!("{} => {{ {} }}", params_str, self.returning(body))
    } else {
      let body = self.generate_expr(body);
      match body_ty {
        Ty::Object(_) => format!("{} => ({})", params_str, body),
        _ => format!("{} => {}", params_str, body),
      }
    }
  }

  /// The versions of the function value `def`, for what it's called with (see
  /// `function_values`), by the number of that: those that don't do the same as `own`, the
  /// function itself.
  fn value_versions(
    &self,
    def: &TypedDatabaseIdx,
    params: &FxIndexMap<String, TypedDatabaseIdx>,
    own: &str,
  ) -> Vec<(usize, String)> {
    let bodies = self.tycheck.function_values.versions.get(def);
    let mut versions = Vec::new();
    for (n, body) in bodies.into_iter().flatten() {
      let (js, runtimes) = self.with_runtimes(|| self.arrow(params, body));
      if js != own {
        self.used_runtime_ids.borrow_mut().extend(runtimes);
        self.value_numbers.borrow_mut().versions.insert(*n);
        versions.push((*n, js));
      }
    }
    versions
  }

  /// Statements that give the functions defined in a block, `stmts`, their versions (see
  /// [`Self::value_versions`]). They go first, as a function may be used above where it is.
  fn versions_of_locals(&self, stmts: &[TypedStmt]) -> Vec<String> {
    let mut given = Vec::new();
    for stmt in stmts {
      let TypedStmt::FunctionDef { name, value, .. } = stmt else {
        continue;
      };
      let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = self.tycheck.ty_db.expr(value)
      else {
        continue;
      };
      if !self.tycheck.function_values.versions.contains_key(value) {
        continue;
      }
      let (own, _) = self.with_runtimes(|| self.arrow(params, body));
      let versions = self.value_versions(value, params, &own);
      given.push(function_values::give_versions(
        &js_name(name),
        &own,
        &versions,
      ));
    }
    given
  }

  /// `function`, what `call` calls: its version for the call's arguments, if it's a function
  /// value that may have one.
  fn value_called(&self, call: &TypedDatabaseIdx, function: &str) -> String {
    match self.tycheck.function_values.calls.get(call) {
      Some(n) => {
        self.value_numbers.borrow_mut().asked.insert(*n);
        function_values::call(*n, function)
      }
      None => function.to_string(),
    }
  }

  /// [`Self::version_of`], where `call` is, of `def`.
  fn named_version(&self, call: &TypedDatabaseIdx, def: &TypedDatabaseIdx) -> Option<String> {
    // (What gives the function has to run.)
    if self.tycheck.function_values.calls.contains_key(call) {
      return None;
    }
    let gives = self.tycheck.ty_db.expr(call).ty();
    if self.sync_mode.get() && self.runs_blocking(def, &gives) {
      return self.version_of(call, def, None, true);
    }
    let by = self.called_by(call, def);
    self.version_of(call, def, by.as_deref(), false)
  }

  /// The name `call` has the function `def` by, where that isn't its own: a parameter it was
  /// given for, or a `let`.
  fn called_by(&self, call: &TypedDatabaseIdx, def: &TypedDatabaseIdx) -> Option<String> {
    let db = &self.tycheck.ty_db;
    let name = self.top_level_function(def)?;
    match db.expr(&db.callee(call)?) {
      TypedExpr::VariableRef { var, .. } if !self.is_function_of_name(var, name) => {
        Some(js_name(var))
      }
      _ => None,
    }
  }

  /// Whether `var` is the top level's function `name`, by that name or another.
  fn is_function_of_name(&self, var: &str, name: &str) -> bool {
    let value = |name: &str| match self.tycheck.ty_db.definition(name) {
      Some(TypedStmt::FunctionDef { value, .. }) => Some(*value),
      _ => None,
    };
    value(var).is_some() && value(var) == value(name)
  }

  /// `function name__sync(params) { ... }`: `def`'s blocking version, for the JavaScript
  /// name `name`.
  fn generate_blocking_fn(&self, name: &str, def: &TypedDatabaseIdx) -> String {
    let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = self.tycheck.ty_db.expr(def)
    else {
      return String::new();
    };
    let body_js = self.in_mode(true, false, || self.returning(body));
    format!(
      "function {}__sync({}) {{ {} }}",
      name,
      js_params(params.keys()),
      body_js
    )
  }

  /// `stmt`, binding the duckstruct name `name` if it's a definition.
  pub fn generate_stmt(&self, name: &str, stmt: &TypedStmt) -> String {
    let name = js_name(name);
    match stmt {
      TypedStmt::VariableDef { value, .. } => {
        self.statements(value, &|v| format!("const {name} = {v};"))
      }
      TypedStmt::StructDef { .. } => String::new(),
      TypedStmt::TraitDef { .. } => String::new(),
      TypedStmt::ImplDef { methods, .. } => self.generate_local_methods(methods),
      TypedStmt::FunctionDef { value, .. } => {
        let (stmt_name, params, body, _body_hir, _ty) = match self.tycheck.ty_db.expr(value) {
          TypedExpr::FunctionDef(FunctionDef {
            name: n,
            params,
            body,
            body_hir,
            ty,
            closure_scope: _,
          }) => (n, params, body, body_hir, ty),
          _ => unreachable!(),
        };
        let params: Vec<String> = params.iter().map(|(k, _v)| k.clone()).collect();
        let is_async = self.awaits(body);
        // Pushes onto its parameters that may append in place (see `owned`): the body
        // runs in a function of its own, which the calls handing the arrays on call, under
        // a token of this call. Only here: the body may also be written out where it's
        // called.
        let mut own = None;
        let found = match (is_async, stmt_name) {
          (false, Some(def_name)) => owned::owned_param_pushes(
            &self.tycheck.ty_db,
            &|t| self.tycheck.holds_no_array(t),
            def_name,
            &params,
            body,
          ),
          _ => owned::OwnedParams::default(),
        };
        if !found.self_calls.is_empty() {
          self.own_counter.set(self.own_counter.get() + 1);
          let n = self.own_counter.get();
          let (token, own_body) = (format!("__ds_own_f{}", n), format!("__ds_self{}", n));
          for p in &found.pushes {
            self.owned_pushes.borrow_mut().insert(*p, token.clone());
          }
          for c in &found.self_calls {
            self
              .owned_self_calls
              .borrow_mut()
              .insert(*c, own_body.clone());
          }
          own = Some((token, own_body));
        }
        let params = js_params(params.iter());
        let body_js = self.returning(body);
        for p in &found.pushes {
          self.owned_pushes.borrow_mut().remove(p);
        }
        for c in &found.self_calls {
          self.owned_self_calls.borrow_mut().remove(c);
        }
        let body_js = match own {
          Some((token, own_body)) => format!(
            "const {} = {{}}; const {} = ({}) => {{ {} }}; return {}({});",
            token, own_body, params, body_js, own_body, params
          ),
          None => body_js,
        };
        self.function(is_async, &name, &params, &body_js)
      }
      TypedStmt::Expr(expr) => {
        self.discard(*expr);
        if self.is_written_out(expr) {
          return self.statements(expr, &|v| format!("{v};"));
        }
        let expr = self.generate_expr(expr);
        if expr.starts_with('{') {
          format!("({});", expr)
        } else {
          format!("{};", expr)
        }
      }
    }
  }

  /// An operand of a binary or unary operator, or what a method or field is taken of,
  /// parenthesized when it is itself an
  /// operation, so `(n + 1) * 2` and `!(n > 5)` keep their grouping. Also when it starts
  /// with `-` (a negative literal), so `- -3` doesn't become `--3`, or is an object, which
  /// JavaScript takes for a block where a statement or a function's body starts with it.
  fn generate_operand(&self, expr: &TypedDatabaseIdx) -> String {
    let s = self.generate_expr(expr);
    let nested = matches!(
      self.tycheck.ty_db.expr(expr),
      TypedExpr::Binary { .. } | TypedExpr::Unary { .. } | TypedExpr::Conditional { .. }
    );
    if nested || s.starts_with('-') || s.starts_with('{') {
      format!("({})", s)
    } else {
      s
    }
  }

  pub fn generate_expr(&self, expr: &TypedDatabaseIdx) -> String {
    let is_awaited = self.awaited.take() == Some(*expr);
    let js = self.generate_value(expr);
    // A call that isn't awaited gives a task in a blocking version too: one that's done.
    if self.sync_mode.get()
      && !is_awaited
      && self.gives_value(expr)
      && !self.discarded.borrow().contains(expr)
    {
      return format!("{}.done({})", self.values_runtime(), js);
    }
    if self.let_go.borrow().contains(expr) {
      format!("{}.letGo({})", TASKS, js)
    } else {
      js
    }
  }

  fn generate_value(&self, expr: &TypedDatabaseIdx) -> String {
    let expr_idx = expr;
    if let Some(name) = self.stand_ins.borrow().get(expr) {
      return name.clone();
    }
    let expr_node = self.tycheck.ty_db.expr(expr);
    let ty = expr_node.ty();
    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr) {
      if let Some(s) = ty_as_js_literal(&ty) {
        return s;
      }
    }
    let expr = match expr_node {
      TypedExpr::VariableRef { var, .. } => {
        if let Some(TypedStmt::FunctionDef { value, .. }) = self.tycheck.ty_db.definition(var) {
          self.named_values.borrow_mut().push(*value);
        }
        js_name(var)
      }
      TypedExpr::FunctionParameter { name, .. } => js_name(name),
      // `x is T` decided at runtime (a known answer is written as `true`/`false` above).
      TypedExpr::Is { subject, tests, .. } => {
        let value = self.generate_expr(subject);
        if let [test] = tests.as_slice() {
          return self.type_test(&value, test);
        }
        let any = |of: &str| {
          let any: Vec<String> = tests.iter().map(|t| self.type_test(of, t)).collect();
          any.join(" || ")
        };
        // What can't be written once for each test is given to a function, to be evaluated
        // once. (Never one that awaits: what's awaited is an argument of it.)
        let is_name = matches!(
          self.tycheck.ty_db.expr(subject),
          TypedExpr::VariableRef { .. } | TypedExpr::FunctionParameter { .. }
        );
        if is_name {
          format!("({})", any(&value))
        } else {
          format!("((__ds_is) => {})({})", any("__ds_is"), value)
        }
      }
      // A function of the value, so it's evaluated once: the first case whose tests it
      // passes gives the result, binding its name, if any, to the value.
      TypedExpr::Match { .. }
      | TypedExpr::For { .. }
      | TypedExpr::Closing { .. }
      | TypedExpr::While { .. } => {
        let awaits = self.awaits(expr_idx);
        let (param, args, body) = self.compound(expr_idx, &|v| format!("return {v};"));
        self.iife(awaits, param, &body, &args)
      }
      TypedExpr::FunctionCall {
        def,
        args,
        ty: _,
        ret: _,
      } => {
        let arg_list: Vec<String> = args.iter().map(|a| self.generate_expr(a)).collect();
        let args_str = arg_list.join(", ");
        if let Some(own_body) = self.owned_self_calls.borrow().get(expr) {
          return format!("{}({})", own_body, args_str);
        }

        // A call through a variable holding a computed function value calls that value.
        if let Some(var) = self.tycheck.calls_through_variables.get(expr) {
          // (Which may be one there's a version of by name.)
          if let Some(version) = self.named_version(expr_idx, def) {
            return format!("{}({})", version, args_str);
          }
          return format!(
            "{}({})",
            self.value_called(expr, &self.generate_expr(var)),
            args_str
          );
        }

        if let TypedExpr::ObjectFieldAccess { object, field, .. } = self.tycheck.ty_db.expr(def) {
          let otherwise = || self.generate_value(expr);
          if let Some(js) = self.host_call_at_runtime(object, field, args, otherwise) {
            return js;
          }
          let recv = self.generate_operand(object);
          let recv_ty = self.tycheck.ty_db.expr(object).ty();
          let mut args_v: Vec<String> = args.iter().map(|a| self.generate_expr(a)).collect();
          if let (Ty::Array(_), "dot" | "__dot_at", Ty::Number(t, v)) =
            (&recv_ty, field.as_str(), &ty)
          {
            args_v.push(format!("\"{}\"", runtime_num(*t, *v)));
          }
          if let (Ty::Array(a), "to_le_bytes" | "to_be_bytes" | "__matmul") =
            (&recv_ty, field.as_str())
          {
            // (`[]` has no numbers, of any type.)
            let ty = match a.element() {
              Ty::Number(t, v) => runtime_num(t, v),
              _ => NumTy::F64,
            };
            args_v.push(format!("\"{}\"", ty));
          }
          // A push or a set in a loop's body that may be done in place (see `owned`).
          if let Some(token) = self.owned_pushes.borrow().get(expr) {
            self
              .used_runtime_ids
              .borrow_mut()
              .insert(builtins::LIST_RUNTIME_ID);
            if field == "set" {
              self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
              return format!(
                "{}.setOwned({}, {}, {}, {}, Duckstruct.Lib.Primitive.List.owner)",
                VALUES, recv, args_v[0], args_v[1], token
              );
            }
            return format!(
              "Duckstruct.Lib.Primitive.List.pushOwned({}, {}, {})",
              recv, args_v[0], token
            );
          }
          if let Some(js) = self.builtin(&recv_ty, field, &recv, &args_v) {
            return js;
          }
          // The receiver may be an array the checker didn't pin down (an array built in a
          // loop, or a parameter: an array satisfies a parameter's duck type through its
          // methods). A known object or struct instance can't be an array.
          let is_parameter = matches!(
            self.tycheck.ty_db.expr(object),
            TypedExpr::FunctionParameter { .. }
          );
          let may_be_array = match recv_ty {
            Ty::Array(_) | Ty::Instance(..) => false,
            Ty::Object(Some(_)) => is_parameter,
            _ => true,
          };
          if may_be_array {
            if let Some(js) =
              self.array_method_at_runtime(expr_idx, &recv, field, args, None, self.sync_mode.get())
            {
              return js;
            }
          }
          let function = js_member(&recv, field);
          return format!("{}({})", self.value_called(expr, &function), args_str);
        }

        let blocking =
          self.sync_mode.get() && self.runs_blocking(def, &self.tycheck.ty_db.expr(expr_idx).ty());
        // A version for its arguments' number types (`i32`s), where it has one.
        if let Some(version) = self.named_version(expr_idx, def) {
          return format!("{}({})", version, args_str);
        }
        // A trait's method, for a receiver of a known type (before the names below, which
        // it may have too).
        if let Some(method) = self.method_name(def) {
          return if blocking {
            self.blocking_call(def, &args_str)
          } else {
            format!("{}({})", method, args_str)
          };
        }

        // The name of a built-in or a module's leaf, which have no definition: a function
        // defined in duckstruct is called as itself, whatever it's named (a module's own
        // `__round` isn't `math`'s).
        let callee = match self.tycheck.ty_db.expr(def) {
          TypedExpr::FunctionDef(_) => "",
          TypedExpr::VariableRef { var, .. } => var.as_str(),
          TypedExpr::StructConstructor { name } => name.as_str(),
          _ => "",
        };
        // `json`'s `__parse_text`, which has a definition: its call is found to be of it.
        let parses_json = callee == "json/__parse_text"
          || match self.tycheck.ty_db.expr(def) {
            TypedExpr::FunctionDef(_) => self.top_level_function(def) == Some("json/__parse_text"),
            _ => false,
          };

        if callee == "print" {
          // What the console writes as `print` does: a number, string or boolean.
          // `i64` and `u64` are `BigInt`s, which the console writes with an `n`.
          fn big(t: &Ty) -> bool {
            match t {
              Ty::Number(n, v) => is_big(runtime_num(*n, *v)),
              _ => false,
            }
          }
          let plain =
            |t: &Ty| matches!(t, Ty::Number(..) | Ty::String(_) | Ty::Boolean(_)) && !big(t);
          fn compound(t: &Ty) -> bool {
            !matches!(t, Ty::Number(..) | Ty::String(_) | Ty::Boolean(_)) || big(t)
          }
          match args.as_slice() {
            [arg]
              if !plain(&self.tycheck.ty_db.expr(arg).ty())
                && may_be(&self.tycheck.ty_db.expr(arg).ty(), compound) =>
            {
              format!(
                "console.log({}.printed({}))",
                self.writes_values(),
                args_str
              )
            }
            // Any type of number may be one of those.
            [arg]
              if matches!(
                self.tycheck.ty_db.expr(arg).ty(),
                Ty::Number(NumTy::Any, None)
              ) =>
            {
              format!(
                "console.log(((n) => typeof n === \"bigint\" ? String(n) : n)({}))",
                args_str
              )
            }
            _ => format!("console.log({})", args_str),
          }
        } else if callee == tycheck::asserts::WRITTEN {
          format!("{}.text({})", self.writes_values(), args_str)
        } else if callee == "__json_text" {
          format!("{}.json({})", self.writes_values(), args_str)
        } else if callee == tycheck::asserts::STOP {
          self.stop(&args_str)
        } else if let ("__own" | "__own_exp", [_, y]) = (callee, &args[..]) {
          // `y`, or `exp` of it, as the type of float that the first is. (Where that isn't known
          // here, it's left an `f64`.)
          let to = match self.tycheck.ty_db.expr(expr_idx).ty() {
            Ty::Number(t, v) if t != NumTy::Any => runtime_num(t, v),
            _ => NumTy::F64,
          };
          let y = self.generate_expr(y);
          let y = match callee {
            "__own" => y,
            _ => format!("Math.exp({})", y),
          };
          match (js_cast(&y, NumTy::F64, to), to) {
            (_, NumTy::F32) => format!("Math.fround({})", y),
            (Some(cast), _) => {
              self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
              cast
            }
            (None, _) => y,
          }
        } else if let Some(f) = math_leaf(callee) {
          // The `math` module's leaves: JavaScript's own `Math` functions.
          format!("Math.{}({})", f, args_str)
        } else if let "__fma" | "__round_even" = callee {
          // (JavaScript has neither.)
          self.used_runtime_ids.borrow_mut().insert(MATH_RUNTIME_ID);
          format!("Duckstruct.Lib.Math.{}({})", &callee[2..], args_str)
        } else if callee == "__parse_number" {
          // The `json` module's leaves.
          format!("Number({})", args_str)
        } else if callee == "__scaled" {
          // (`Number` reads any as fast.)
          "-1".to_string()
        } else if callee == "__log_write" {
          format!("console.error({})", args_str)
        } else if callee == "__log_env" {
          format!(
            "((typeof process !== \"undefined\" && process.env && process.env[{}]) || \"\")",
            args_str
          )
        } else if callee == "__json_quote" {
          format!("JSON.stringify({})", args_str)
        } else if callee == "__code_of" {
          format!("(({}).codePointAt(0) ?? -1)", args_str)
        } else if callee == "__from_code" {
          format!("String.fromCodePoint({})", args_str)
        } else if let Some(f) = match callee {
          "__f16_bits" => Some("f16bits"),
          "__bf16_bits" => Some("bf16bits"),
          "__f16_of_bits" => Some("f16ofBits"),
          "__bf16_of_bits" => Some("bf16ofBits"),
          _ => None,
        } {
          self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
          format!("{}.{}({})", VALUES, f, args_str)
        } else if let Some(js) = float_bits(callee, &args_str) {
          js
        } else if callee == "__artifact" {
          format!("({})", args_str)
        } else if callee == "__fixed" {
          self
            .used_runtime_ids
            .borrow_mut()
            .insert(builtins::STRING_RUNTIME_ID);
          format!("Duckstruct.Lib.Primitive.Str.__fixed({})", args_str)
        } else if let Some(leaf) = callee.strip_prefix("__test_") {
          self
            .used_runtime_ids
            .borrow_mut()
            .insert(TESTING_RUNTIME_ID);
          format!("Duckstruct.Lib.Testing.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__random_") {
          // The `random` module's leaves.
          self.used_runtime_ids.borrow_mut().insert(RANDOM_RUNTIME_ID);
          format!("Duckstruct.Lib.Random.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__crypto_") {
          // The `crypto` module's leaves.
          self.used_runtime_ids.borrow_mut().insert(CRYPTO_RUNTIME_ID);
          if leaf == "start_checked" {
            self.used_runtime_ids.borrow_mut().insert(SHA1DC_RUNTIME_ID);
          }
          let call = format!("Duckstruct.Lib.Crypto.{}({})", leaf, args_str);
          // Password hashing gives a task, done at once (in a blocking version, its value).
          if leaf == "kdf" && !self.sync_mode.get() {
            format!("Promise.resolve({})", call)
          } else {
            call
          }
        } else if let Some(leaf) = callee.strip_prefix("__big_") {
          // The `big` module's leaves, on JavaScript's own `BigInt`s.
          self.used_runtime_ids.borrow_mut().insert(BIG_RUNTIME_ID);
          format!("Duckstruct.Lib.Big.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__b64_") {
          // The `base64` module's fast path.
          self.used_runtime_ids.borrow_mut().insert(BASE64_RUNTIME_ID);
          format!("Duckstruct.Lib.Base64.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__compress_") {
          // DEFLATE, for the `compress` module and those that read and write images.
          self
            .used_runtime_ids
            .borrow_mut()
            .insert(COMPRESS_RUNTIME_ID);
          format!("Duckstruct.Lib.Compress.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__ws_") {
          let mut used = self.used_runtime_ids.borrow_mut();
          used.insert(WEBSOCKET_RUNTIME_ID);
          // (Closing is the one that doesn't wait.)
          let leaf = if self.sync_mode.get() && leaf != "close" {
            "blocked"
          } else {
            leaf
          };
          format!("Duckstruct.Lib.WebSocket.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__gfx_") {
          self.used_runtime_ids.borrow_mut().insert(GFX_RUNTIME_ID);
          format!("Duckstruct.Lib.Gfx.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__window_") {
          self.used_runtime_ids.borrow_mut().insert(WINDOW_RUNTIME_ID);
          let leaf = if leaf == "turn" && self.sync_mode.get() {
            "turnSync"
          } else {
            leaf
          };
          format!("Duckstruct.Lib.Window.{}({})", leaf, args_str)
        } else if let Some(leaf) = callee.strip_prefix("__audio_") {
          self.used_runtime_ids.borrow_mut().insert(AUDIO_RUNTIME_ID);
          let leaf = match leaf {
            "decode" if self.sync_mode.get() => "decodeSync",
            "mic_ask" if self.sync_mode.get() => "mic_askSync",
            leaf => leaf,
          };
          format!("Duckstruct.Lib.Audio.{}({})", leaf, args_str)
        } else if callee == "__time_sleep" {
          self.used_runtime_ids.borrow_mut().insert(TIME_RUNTIME_ID);
          let sync = if self.sync_mode.get() { "Sync" } else { "" };
          format!("Duckstruct.Lib.Time.sleep{}({})", sync, args_str)
        } else if callee == "__time_now" {
          "Date.now()".to_string()
        } else if callee == tycheck::BENCH_HIDDEN {
          // (Nothing is timed in JavaScript.)
          format!("({})", args_str)
        } else if callee == "__time_monotonic" {
          "performance.now()".to_string()
        } else if callee == "__time_offset" {
          // (`- x` would give -0 for UTC.)
          format!(
            "(0 - Math.trunc(new Date({}).getTimezoneOffset()))",
            args_str
          )
        } else if callee == "__time_within" || callee == "__task_stop" {
          // (In a blocking version, what it's given is a value already.)
          if self.sync_mode.get() {
            "({ ok: true })".to_string()
          } else {
            format!("{}.within({})", TASKS, args_str)
          }
        } else if callee == "__task_channel" || callee == "__task_errors" {
          self
            .used_runtime_ids
            .borrow_mut()
            .insert(builtins::CHANNEL_RUNTIME_ID);
          "Duckstruct.Lib.Primitive.Channel.make()".to_string()
        } else if callee == "__task_race" {
          // (In a blocking version, what it's given are values already.)
          if self.sync_mode.get() {
            "({ ok: true, n: 0 })".to_string()
          } else {
            format!("{}.race({})", TASKS, args_str)
          }
        } else if parses_json {
          // `json`'s `parse`: the engine's `JSON.parse`, with the module's own parser
          // for the text where they could differ.
          let mut used = self.used_runtime_ids.borrow_mut();
          used.insert(TRAIT_RUNTIME_ID);
          used.insert(JSON_RUNTIME_ID);
          // It makes the prelude's `Result`, whatever that's called here.
          let ok = match self.tycheck.hir_db.prelude_name("Result") {
            "Result" => String::new(),
            hidden => format!(", {}", js_string(&format!("{hidden}::Ok"), '"')),
          };
          format!(
            "Duckstruct.Lib.Json.parse({}, json$__parse_text{})",
            args_str, ok
          )
        } else if blocking {
          // In a blocking version, an async call runs to completion.
          self.blocking_call(def, &args_str)
        } else {
          // As it's written, where a function's definition isn't to be had by its name: a
          // copy of it here could mean other things by the names it uses.
          let written = match self.tycheck.ty_db.expr(def) {
            TypedExpr::FunctionDef(_) => self.tycheck.ty_db.callee(expr_idx),
            _ => None,
          };
          let def = &written.unwrap_or(*def);
          let lhs = match self.tycheck.ty_db.expr(def) {
            TypedExpr::FunctionDef(_) if self.top_level_function(def).is_some() => {
              js_name(self.top_level_function(def).unwrap_or_default())
            }
            TypedExpr::VariableRef { var, .. } => js_name(var),
            TypedExpr::StructConstructor { name } => name.to_string(),
            _ => format!("({})", self.generate_expr(def)),
          };
          format!("{}({})", self.value_called(expr, &lhs), args_str)
        }
      }
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        trait_name,
        ..
      } => self.generate_dynamic_call(
        expr_idx,
        receiver,
        method,
        args,
        trait_name.as_deref(),
        self.sync_mode.get(),
      ),
      TypedExpr::Number { ty, val: Some(val) } => js_number(*ty, *val),
      // A number whose value isn't known can't be a literal; only folding produces these.
      TypedExpr::Number { val: None, .. } => "NaN".to_string(),
      // A value that's taken for any of its type.
      TypedExpr::Cast { expr, ty } if !matches!(ty, Ty::Number(..)) => self.generate_expr(expr),
      TypedExpr::Cast { expr, ty } => {
        let from = match self.tycheck.ty_db.expr(expr).ty() {
          Ty::Number(t, v) if t != NumTy::Any => Some(runtime_num(t, v)),
          // Any number, which may be a `BigInt`: decided when the program runs.
          _ => None,
        };
        let to = match ty {
          Ty::Number(t, v) => runtime_num(*t, *v),
          _ => NumTy::F64,
        };
        let code = self.generate_expr(expr);
        let cast = match from {
          Some(from) => js_cast(&code, from, to),
          None => Some(format!("{}.cast({}, null, \"{}\")", VALUES, code, to)),
        };
        match cast {
          Some(cast) => {
            self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
            cast
          }
          None => code,
        }
      }
      TypedExpr::String { val } => js_string(val.as_deref().unwrap_or(""), '"'),
      TypedExpr::Bytes { val } => js_bytes(val.as_deref().unwrap_or(&[])),
      TypedExpr::Boolean { val } => match val {
        Some(b) => b.to_string(),
        None => "undefined".to_string(),
      },
      TypedExpr::Array { vals, .. } => {
        let vals = vals
          .as_ref()
          .unwrap()
          .iter()
          .map(|a| self.generate_expr(a))
          .collect::<Vec<_>>()
          .join(", ");
        format!("[{}]", vals)
      }
      // An array, marked as a tuple so it's written as one.
      TypedExpr::Tuple { vals, .. } => {
        self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
        let vals = vals
          .iter()
          .map(|a| self.generate_expr(a))
          .collect::<Vec<_>>()
          .join(", ");
        format!("{}.tuple([{}])", VALUES, vals)
      }
      TypedExpr::Map { entries, .. } => {
        self
          .used_runtime_ids
          .borrow_mut()
          .insert(builtins::MAP_RUNTIME_ID);
        let entries = entries
          .iter()
          .map(|(k, v)| format!("[{}, {}]", self.generate_expr(k), self.generate_expr(v)))
          .collect::<Vec<_>>()
          .join(", ");
        format!("{}.of([{}])", MAPS, entries)
      }
      TypedExpr::Binary { op, lhs, rhs, .. }
        if self.tycheck.may_be_own_operator(op.operator(), lhs) =>
      {
        let call = self.own_operator(op.operator(), &[lhs, rhs]);
        match op.compares_order() {
          true => format!("{} {} 0", call, op),
          false => call,
        }
      }
      TypedExpr::Binary { op, lhs, rhs, ty } => {
        let (lhs_ty, rhs_ty) = (
          self.tycheck.ty_db.expr(lhs).ty(),
          self.tycheck.ty_db.expr(rhs).ty(),
        );
        // `==` on arrays and objects compares their contents, and `+` joins two arrays:
        // JavaScript's own operators would compare identity and join strings.
        let helper = match op {
          // An `i64` is a `BigInt`, which `===` says no number is.
          BinaryOp::Eq | BinaryOp::Neq if may_differ_in_size(&lhs_ty, &rhs_ty) => Some("equals"),
          // Otherwise, when either side is a number, string or boolean, `===` gives the same answer.
          BinaryOp::Eq | BinaryOp::Neq
            if may_be(&lhs_ty, is_compound) && may_be(&rhs_ty, is_compound) =>
          {
            Some("equals")
          }
          BinaryOp::Add if may_be(&lhs_ty, is_array) && may_be(&rhs_ty, is_array) => Some("add"),
          BinaryOp::Lt | BinaryOp::Lte | BinaryOp::Gt | BinaryOp::Gte
            if may_be(&lhs_ty, has_own_order) && may_be(&rhs_ty, has_own_order) =>
          {
            Some("compare")
          }
          _ => None,
        };
        if let Some(helper) = helper {
          self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
          let call = format!(
            "{}.{}({}, {})",
            VALUES,
            helper,
            self.generate_expr(lhs),
            self.generate_expr(rhs)
          );
          return match op {
            BinaryOp::Neq => format!("!{}", call),
            BinaryOp::Eq | BinaryOp::Add => call,
            _ => format!("{} {} 0", call, op),
          };
        }
        // Arithmetic on integers is checked to fit its type; on `f32`s, rounded to one.
        let arith = matches!(
          op,
          BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div | BinaryOp::Rem
        );
        // The type the two make (a flexible side met the other's; `number` is any).
        let num = match (&lhs_ty, &rhs_ty, &ty) {
          (Ty::Number(..), Ty::Number(..), Ty::Number(t, v)) if arith => Some(runtime_num(*t, *v)),
          // With one whose type isn't known: the checker has it be the same type. (The other
          // operators do the same on JavaScript's numbers, but for a result that doesn't fit.)
          (Ty::Number(..), Ty::Generic, Ty::Number(t, _))
          | (Ty::Generic, Ty::Number(..), Ty::Number(t, _))
            if t.is_int() && matches!(op, BinaryOp::Div | BinaryOp::Rem) =>
          {
            Some(runtime_num(*t, None))
          }
          _ => None,
        };
        // Bitwise operators on integers of a known type: JavaScript's work on 32 bits, so
        // a `u32`'s result is made unsigned again, and shifts are checked and wrapped.
        let bitwise = match (op, &ty) {
          (
            BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor | BinaryOp::Shl | BinaryOp::Shr,
            Ty::Number(t, v),
          ) => Some(runtime_num(*t, *v)).filter(|t| t.is_int()),
          _ => None,
        };
        let mut lhs = self.generate_operand(lhs);
        let mut rhs = self.generate_operand(rhs);
        let unsettled_big = matches!(&ty, Ty::Number(t, None) if is_big(*t));
        if arith && unsettled_big && matches!(lhs_ty, Ty::Generic) {
          lhs = self.as_big(&lhs);
        }
        if arith && unsettled_big && matches!(rhs_ty, Ty::Generic) {
          rhs = self.as_big(&rhs);
        }
        if let Some(t) = bitwise {
          return match op {
            BinaryOp::Shl | BinaryOp::Shr => {
              self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
              let f = if matches!(op, BinaryOp::Shl) {
                "shl"
              } else {
                "shr"
              };
              format!("{}.{}({}, {}, \"{}\")", VALUES, f, lhs, rhs, t)
            }
            _ if t == NumTy::U32 => format!("(({} {} {}) >>> 0)", lhs, op, rhs),
            _ => format!("({} {} {})", lhs, op, rhs),
          };
        }
        match num {
          Some(t) if t.is_int() => {
            self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
            match op {
              BinaryOp::Div => format!("{}.idiv({}, {}, \"{}\")", VALUES, lhs, rhs, t),
              BinaryOp::Rem => format!("{}.irem({}, {}, \"{}\")", VALUES, lhs, rhs, t),
              _ => format!("{}.fit({} {} {}, \"{}\")", VALUES, lhs, op, rhs, t),
            }
          }
          Some(NumTy::F32) => format!("Math.fround({} {} {})", lhs, op, rhs),
          Some(t @ (NumTy::F16 | NumTy::BF16)) => {
            self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
            format!("{}.{}round({} {} {})", VALUES, t, lhs, op, rhs)
          }
          _ => format!("{} {} {}", lhs, op, rhs),
        }
      }
      TypedExpr::Unary {
        op: UnaryOp::Neg,
        expr,
        ..
      } if self.tycheck.may_be_own_operator(Some(NEGATE), expr) => {
        self.own_operator(Some(NEGATE), &[expr])
      }
      TypedExpr::Unary { op, expr, .. } => {
        let num = match self.tycheck.ty_db.expr(expr).ty() {
          Ty::Number(t, v) => Some(runtime_num(t, v)),
          _ => None,
        };
        let code = self.generate_operand(expr);
        match (op, num) {
          (UnaryOp::Neg, Some(t)) if t.is_int() => {
            self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
            format!("{}.fit(-{}, \"{}\")", VALUES, code, t)
          }
          // JavaScript's `~` gives a signed 32-bit number, or a `BigInt` without bounds.
          (UnaryOp::BitNot, Some(NumTy::U8)) => format!("(~{} & 0xff)", code),
          (UnaryOp::BitNot, Some(NumTy::U16)) => format!("(~{} & 0xffff)", code),
          (UnaryOp::BitNot, Some(NumTy::U32)) => format!("(~{} >>> 0)", code),
          (UnaryOp::BitNot, Some(NumTy::U64)) => format!("BigInt.asUintN(64, ~{})", code),
          _ => format!("{}{}", op, code),
        }
      }
      TypedExpr::Block { stmts, .. } => {
        // An IIFE that runs the statements in order and returns the last one when it is an
        // expression (a block's value is its last expression).
        let mut parts = self.versions_of_locals(stmts);
        for (i, stmt) in stmts.iter().enumerate() {
          match stmt {
            TypedStmt::Expr(e) if i + 1 == stmts.len() => {
              parts.push(format!("return {};", self.generate_expr(e)));
            }
            TypedStmt::VariableDef { name, .. } | TypedStmt::FunctionDef { name, .. } => {
              parts.push(self.generate_stmt(name, stmt));
            }
            _ => parts.push(self.generate_stmt("", stmt)),
          }
        }
        self.iife(self.awaits(expr_idx), "", &parts.join(" "), "")
      }
      TypedExpr::FunctionDef(FunctionDef {
        name,
        params,
        body,
        body_hir,
        ty,
        closure_scope,
      }) => {
        let own = self.arrow(params, body);
        let versions = self.value_versions(expr_idx, params, &own);
        function_values::with_versions(&own, &versions)
      }
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        // Only another conditional needs brackets here.
        let nested = matches!(
          self.tycheck.ty_db.expr(condition),
          TypedExpr::Conditional { .. }
        );
        let condition = if nested {
          self.generate_operand(condition)
        } else {
          self.generate_expr(condition)
        };
        let then_branch = self.generate_expr(then_branch);
        let else_branch = self.generate_expr(else_branch);
        format!("{} ? {} : {}", condition, then_branch, else_branch)
      }
      TypedExpr::Object { fields, .. } => {
        let fields = fields
          .iter()
          .map(|(k, v)| format!("{}: {}", js_field(k), self.generate_expr(v)))
          .collect::<Vec<_>>()
          .join(", ");
        format!("{{ {} }}", fields)
      }
      TypedExpr::OpenObject { base, fields, .. } => {
        let base = format!("...{}", self.generate_operand(base));
        let fields = fields
          .iter()
          .map(|(k, v)| format!("{}: {}", js_field(k), self.generate_expr(v)));
        // (A struct's fields, but not its name: see `tag` in traits.js.)
        let nameless = "[Symbol.for(\"duckstruct.struct\")]: undefined".to_string();
        let all = std::iter::once(base).chain(fields).chain([nameless]);
        let all: Vec<String> = all.collect();
        format!("{{ {} }}", all.join(", "))
      }
      TypedExpr::ObjectFieldAccess { object, field, .. } => {
        if self.may_be_host(object, field) {
          return self.host_read(&self.generate_expr(object), field);
        }
        let object = self.generate_operand(object);
        js_member(&object, field)
      }
      TypedExpr::Host { .. } => self.host(expr_idx),
      TypedExpr::StructConstructor { name } => name.to_string(),
      // A plain object with the fields given; trait methods are resolved statically, so
      // the struct's name isn't needed at runtime.
      TypedExpr::StructInstance { name, fields, .. } => {
        let fields = fields
          .iter()
          .map(|(k, v)| format!("{}: {}", js_field(k), self.generate_expr(v)))
          .collect::<Vec<_>>()
          .join(", ");
        // An instance of a struct with trait impls carries its struct's name (not as a
        // field), so a trait method call on it can be dispatched at runtime.
        // So does one that an `is` or a `==` has to tell from another.
        // The prelude's enums (`Result`, ...) are told apart wherever they end up, which a
        // module building one can't know.
        if self.tycheck.has_trait_impls(name)
          || self.tycheck.tested_structs.contains(name.as_str())
          || self.compared_structs.contains(name)
          || self.tycheck.hir_db.is_prelude(name)
        {
          self.used_runtime_ids.borrow_mut().insert(TRAIT_RUNTIME_ID);
          format!("{}.tag({{ {} }}, {})", TRAITS, fields, js_string(name, '"'))
        } else {
          format!("({{ {} }})", fields)
        }
      }
      // A program with an `extern` block isn't compiled to JavaScript (`ffi::native_only`).
      TypedExpr::Foreign { symbol, .. } => format!(
        "(() => {{ throw new Error({:?}); }})()",
        format!("`{}` is a C function, which JavaScript can't call", symbol)
      ),
      TypedExpr::Unsafe { body, .. } => self.generate_expr(body),
      TypedExpr::CMemory { .. } => {
        "(() => { throw new Error(\"C's memory can't be read from JavaScript\"); })()".to_string()
      }
      TypedExpr::Await { expr, .. } => self.generate_await(expr),
      // Caught by the loop it ends (see `TypedExpr::For`).
      TypedExpr::Break { value, .. } => {
        let thrown = match value {
          Some(v) => format!(
            "throw {{ __ds_break: true, value: {} }};",
            self.generate_expr(v)
          ),
          None => "throw { __ds_break: true };".to_string(),
        };
        self.iife(self.awaits(expr_idx), "", &thrown, "")
      }
      TypedExpr::Try {
        expr,
        fails,
        top_level,
        ..
      } => self.generate_try(expr, fails, *top_level),
      // `sync f(...)`: `f`'s blocking version.
      TypedExpr::Sync { expr, .. } => {
        let js = match self.tycheck.ty_db.expr(expr) {
          TypedExpr::FunctionCall {
            def,
            args,
            ty: Ty::Task(_),
            ..
          } => {
            let args_str = self.sync_arguments(args).join(", ");
            match self.version_of(expr, def, None, true) {
              Some(version) => format!("{}({})", version, args_str),
              None => self.blocking_call(def, &args_str),
            }
          }
          TypedExpr::DynamicMethodCall {
            receiver,
            method,
            args,
            trait_name,
            ..
          } => {
            self.generate_dynamic_call(expr, receiver, method, args, trait_name.as_deref(), true)
          }
          _ => return self.generate_expr(expr),
        };
        self.finished(expr, js)
      }
      // `"a ${x} b"`: joined with `+`, which writes numbers and booleans as `print` does.
      // It starts with a string so two numbers in a row are joined, not added.
      TypedExpr::Interpolated { parts, .. } => {
        let mut out = Vec::with_capacity(parts.len() + 1);
        let starts_with_text = parts
          .first()
          .is_some_and(|p| matches!(self.tycheck.ty_db.expr(p).ty(), Ty::String(_)));
        if !starts_with_text {
          out.push("\"\"".to_string());
        }
        for part in parts {
          let ty = self.tycheck.ty_db.expr(part).ty();
          out.push(match self.tycheck.may_have_own_text(&ty) {
            true => format!(
              "{}.string({})",
              self.writes_values(),
              self.generate_expr(part)
            ),
            false => self.generate_operand(part),
          });
        }
        format!("({})", out.join(" + "))
      }
      // `a..b`, built when it runs (a short one with known ends is a literal, above).
      TypedExpr::Range {
        start,
        end,
        inclusive,
        ..
      } => {
        self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
        format!(
          "{}.range({}, {}, {})",
          VALUES,
          self.generate_expr(start),
          self.generate_expr(end),
          inclusive
        )
      }
      // `xs[i]` as written: checked when it runs.
      TypedExpr::Index { array, index, .. } => {
        self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
        // (Bytes have their own, which JavaScript's engines make faster for only being given those.)
        let index_of = match self.tycheck.ty_db.expr(array).ty() {
          Ty::Bytes(_) => "byte",
          _ => "index",
        };
        format!(
          "{}.{}({}, {})",
          VALUES,
          index_of,
          self.generate_operand(array),
          self.generate_expr(index)
        )
      }
      // `xs[i]`, from destructuring `let [a, b] = xs`.
      TypedExpr::ArrayElement { array, index, .. } => {
        format!("{}[{}]", self.generate_operand(array), index)
      }
      TypedExpr::ArrayElementFromEnd { array, back, .. } => {
        format!("{}.at(-{})", self.generate_operand(array), back)
      }
      TypedExpr::ArrayRest {
        array,
        from,
        trailing,
        ..
      } => match trailing {
        0 => format!("{}.slice({})", self.generate_operand(array), from),
        // Up to `trailing` from the end, and none when that's before `from`.
        _ => format!(
          "{}.slice({}, -{})",
          self.generate_operand(array),
          from,
          trailing
        ),
      },
      TypedExpr::Unresolved => "undefined".to_string(),
      TypedExpr::Error => panic!(
        "internal compiler error: a type error reached JavaScript generation without being reported"
      ),
    };
    expr
  }
}

/// The `Math` function a `math` module leaf is.
fn math_leaf(name: &str) -> Option<&'static str> {
  Some(match name {
    "__floor" => "floor",
    "__ceil" => "ceil",
    "__trunc" => "trunc",
    "__round" => "round",
    "__abs" => "abs",
    "__sqrt" => "sqrt",
    "__exp" => "exp",
    "__ln" => "log",
    "__log2" => "log2",
    "__log10" => "log10",
    "__pow" => "pow",
    "__sin" => "sin",
    "__cos" => "cos",
    "__tan" => "tan",
    "__asin" => "asin",
    "__acos" => "acos",
    "__atan" => "atan",
    "__atan2" => "atan2",
    "__sinh" => "sinh",
    "__cosh" => "cosh",
    "__tanh" => "tanh",
    "__asinh" => "asinh",
    "__acosh" => "acosh",
    "__atanh" => "atanh",
    "__log1p" => "log1p",
    "__expm1" => "expm1",
    "__cbrt" => "cbrt",
    "__hypot" => "hypot",
    _ => return None,
  })
}

/// The prelude's float bits leaves, through a `DataView`: `__f64_bits(x)` (a `u64`, a
/// `BigInt`), `__f32_bits(x)`, `__f64_of_bits(b)` and `__f32_of_bits(b)`. `None` for any other
/// callee.
fn float_bits(callee: &str, arg: &str) -> Option<String> {
  let view = "const d = new DataView(new ArrayBuffer(8));";
  let body = match callee {
    // Each NaN is the one native code gives too.
    "__f64_bits" => {
      "if (Number.isNaN(x)) return 0x7ff8000000000000n; d.setFloat64(0, x); return d.getBigUint64(0);"
    }
    "__f32_bits" => "if (Number.isNaN(x)) return 0x7fc00000; d.setFloat32(0, x); return d.getUint32(0);",
    "__f64_of_bits" => "d.setBigUint64(0, BigInt.asUintN(64, BigInt(x))); return d.getFloat64(0);",
    "__f32_of_bits" => "d.setUint32(0, Number(x)); return d.getFloat32(0);",
    _ => return None,
  };
  Some(format!("((x) => {{ {} {} }})({})", view, body, arg))
}
