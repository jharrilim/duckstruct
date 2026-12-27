#![allow(dead_code, unused)]

pub mod builtins;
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
  ComparedStructs, TyCheck,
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
const TIME_RUNTIME_ID: &str = "time";
/// `Duckstruct.Lib.Testing`: whose turn it is among a file's tests.
const TESTING_RUNTIME_ID: &str = "testing";
const TASKS_RUNTIME_ID: &str = "tasks";
const WEBSOCKET_RUNTIME_ID: &str = "websocket";
const BASE64_RUNTIME_ID: &str = "base64";
const RANDOM_RUNTIME_ID: &str = "random";
const CRYPTO_RUNTIME_ID: &str = "crypto";
const BIG_RUNTIME_ID: &str = "big";
const MATH_RUNTIME_ID: &str = "math";
/// The runtime of tasks that can be cancelled, and the running one in an async function.
const TASKS: &str = "Duckstruct.Lib.Tasks";
const TASK: &str = "__ds_task";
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

/// Whether `<` on it isn't JavaScript's own, which compares strings by UTF-16 units.
fn is_string(ty: &Ty) -> bool {
  matches!(ty, Ty::String(_))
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
/// (JavaScript's other reserved words, such as `new` and `await`, are duckstruct's too.)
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
  // Globals a script can't declare again.
  "Infinity",
  "NaN",
  "undefined",
  // Parameters of the function Node runs a file in.
  "__dirname",
  "__filename",
  "exports",
  "module",
  "require",
  // What the generated code and its runtime use.
  "Array",
  "Duckstruct",
  "Error",
  "JSON",
  "Map",
  "Math",
  "Number",
  "Object",
  "Promise",
  "String",
  "Symbol",
  "TextDecoder",
  "TextEncoder",
  "Uint8Array",
  "console",
  "process",
];

/// The JavaScript identifier for a binding (a function, parameter, variable or name in a
/// pattern), wherever it's bound or used. Not for fields, which keep their names. No name
/// a program writes has a `$`, so these can't clash with another:
///
/// - a linked module's item (`lib/shapes/square`) has `$` for `/` (`lib$shapes$square`);
/// - a type's function (`Point::origin`) has `$$` for `::` (`Point$$origin`);
/// - a name JavaScript reserves (`with`) starts with `$` (`$with`). Nothing else does: the
///   compiler's own names with a `$` in them (`__ds_default_arg$connect$port`) start with
///   `__ds_`, or with their module's name.
fn js_name(name: &str) -> String {
  if RESERVED_NAMES.contains(&name) {
    format!("${}", name)
  } else {
    name.replace("::", "$$").replace('/', "$")
  }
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
  /// How many `with let` bodies are around what's being generated.
  closing_depth: Cell<usize>,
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
  /// Those of `impls` that are as their bodies for the type they're for.
  typed: HashSet<(String, String, String)>,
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
      owned_pushes: RefCell::new(HashMap::new()),
      discarded: RefCell::new(std::collections::HashSet::new()),
      owned_self_calls: RefCell::new(HashMap::new()),
      own_counter: Cell::new(0),
      closing_depth: Cell::new(0),
      cancels: Cell::new(false),
      let_go: RefCell::new(std::collections::HashSet::new()),
      dynamic_trait_uses: RefCell::new(HashSet::new()),
      blocking_trait_uses: RefCell::new(HashSet::new()),
      sync_mode: Cell::new(false),
      in_sync_argument: Cell::new(false),
      wanted: RefCell::new(Vec::new()),
      mentioned: RefCell::default(),
      method_names: RefCell::new(HashMap::new()),
      versions: RefCell::default(),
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
        let mut parts = Vec::with_capacity(stmts.len());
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
      _ => step(&self.generate_expr(e)),
    }
  }

  fn iife(&self, awaits: bool, params: &str, body: &str, args: &str) -> String {
    if awaits {
      self.going_on(format!("(async ({}) => {{ {} }})({})", params, body, args))
    } else {
      format!("(({}) => {{ {} }})({})", params, body, args)
    }
  }

  /// `await` of the JavaScript `promise` of a block: part of the same task, which goes on
  /// after it.
  fn going_on(&self, promise: String) -> String {
    if self.cancels.get() {
      format!("{}.on({}, await {})", TASKS, TASK, promise)
    } else {
      format!("(await {})", promise)
    }
  }

  /// `await` of a task's JavaScript `promise`, which a cancelled task leaves at.
  fn waiting(&self, promise: String) -> String {
    if self.cancels.get() {
      self.going_on(format!("{}.wait({}, {})", TASKS, TASK, promise))
    } else {
      format!("(await {})", promise)
    }
  }

  /// `[async ]function name(params) { body }`. An async one, in a program that can cancel
  /// tasks, runs its body as one.
  fn function(&self, is_async: bool, name: &str, params: &str, body: &str) -> String {
    if is_async && self.cancels.get() {
      format!(
        "function {}({}) {{ return {}.run(async ({}) => {{ {} }}); }}",
        name, params, TASKS, TASK, body
      )
    } else {
      let keyword = if is_async { "async " } else { "" };
      format!("{}function {}({}) {{ {} }}", keyword, name, params, body)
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
    let inner = self.generate_expr(expr);
    let node = self.tycheck.ty_db.expr(expr);
    if self.sync_mode.get() {
      // Unless it's one that was running already, which nothing can wait for here.
      return if self.tycheck.holds_task(&node.ty())
        && !matches!(node, TypedExpr::FunctionCall { .. })
      {
        self.used_runtime_ids.borrow_mut().insert(VALUES_RUNTIME_ID);
        format!("{}.finished({})", VALUES, inner)
      } else {
        inner
      };
    }
    match self.tycheck.ty_db.expr(expr).ty() {
      Ty::Array(_) => self.waiting(format!("Promise.all({})", inner)),
      Ty::Object(Some(_)) => self.waiting(format!(
        "((o) => Promise.all(Object.values(o)).then((vs) => Object.fromEntries(Object.keys(o).map((k, i) => [k, vs[i]]))))({})",
        inner
      )),
      _ => self.waiting(inner),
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
  fn version_of(&self, call: &TypedDatabaseIdx, def: &TypedDatabaseIdx) -> Option<String> {
    let db = &self.tycheck.ty_db;
    if self.sync_mode.get() {
      return None;
    }
    let ret = self.tycheck.number_versions.get(call)?;
    let def = match db.expr(def) {
      TypedExpr::VariableRef { var, .. } => match db.definition(var) {
        Some(TypedStmt::FunctionDef { value, .. }) => *value,
        _ => return None,
      },
      _ => *def,
    };
    let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = db.expr(&def) else {
      return None;
    };
    if db.contains_await(body) || db.contains_await(ret) {
      return None;
    }
    if let Some(known) = self.versions.borrow().mark_of(ret) {
      return Some(known);
    }
    let base = if self.method_types.contains_key(&def) {
      if self.tycheck.uses_block_names(&def) {
        return None;
      }
      self.method_name(&def)?
    } else {
      let base = js_name(self.top_level_function(&def)?);
      // (The version may turn out to be the function itself.)
      self.mention(&base);
      base
    };
    Some(self.versions.borrow_mut().add(def, base, *ret))
  }

  /// Writes the versions wanted from the `from`th on, and the functions' own bodies to
  /// compare them with: writing one may need more. How many have been written.
  fn write_versions(&self, from: usize) -> usize {
    let write = |body: &TypedDatabaseIdx| {
      self.in_mode(false, false, || {
        let js = self.generate_expr(body);
        self.returning(body, &js)
      })
    };
    let write = |body: &TypedDatabaseIdx| {
      let js = write(body);
      self.mention(&js);
      js
    };
    let mut from = from;
    loop {
      let Some(next) = self.versions.borrow().unwritten(from) else {
        return from;
      };
      let (versions::Unwritten::Shared { def } | versions::Unwritten::Version { def, .. }) = next;
      let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = self.tycheck.ty_db.expr(&def)
      else {
        unreachable!("a version is of a function");
      };
      match next {
        // (Emitting the function itself brings the runtimes it needs.)
        versions::Unwritten::Shared { .. } => {
          let (text, _) = self.with_runtimes(|| write(body));
          self.versions.borrow_mut().write_shared(def, text);
        }
        versions::Unwritten::Version { n, body, .. } => {
          let (text, runtimes) = self.with_runtimes(|| write(&body));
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
    let (body_js, is_async) = self.in_mode(false, false, || {
      (self.generate_expr(body), self.awaits(body))
    });
    let body_js = self.returning(body, &body_js);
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
      if self.is_async_def(def) {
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
    receiver: &TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    trait_name: Option<&str>,
    blocking: bool,
  ) -> String {
    // The checker didn't know the receiver's type (a parameter, say), so it may be an
    // array: an array satisfies a duck type through its built-in methods.
    let recv = self.generate_operand(receiver);
    if let Some(js) = self.array_method_at_runtime(&recv, method, args, trait_name, blocking) {
      return js;
    }
    let args: Vec<String> = args.iter().map(|a| self.generate_expr(a)).collect();
    self.own_method(&recv, method, &args, trait_name, blocking)
  }

  /// `recv.method(args)` where the method isn't a built-in one.
  fn own_method(
    &self,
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
      // Within its trait, when that's known: another may give the type a method of
      // the same name.
      let within = match (trait_name, blocking) {
        (Some(t), _) => format!(", {}", js_string(t, '"')),
        (None, true) => ", undefined".to_string(),
        (None, false) => String::new(),
      };
      return format!(
        "{}.call({}, {}, [{}]{}{})",
        TRAITS,
        recv,
        js_string(method, '"'),
        args.join(", "),
        within,
        if blocking { ", true" } else { "" }
      );
    }
    format!("{}.{}({})", recv, method, args.join(", "))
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
    let own = self.own_method(r, method, &args_v, trait_name, blocking);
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
    // The arguments are evaluated inside; when one pauses, the function must be async.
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
    let (js, runtime) = builtins::call(receiver, method, recv, args)?;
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
    // How much of `body` and of the registrations has had its names noted.
    let (mut read, mut read_registered) = (0, 0);
    loop {
      emitted = self.generate_wanted(emitted, &mut body);
      let before = written;
      written = self.write_versions(before);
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
      if !any_registered && written == before && body.len() == read {
        break;
      }
    }
    let mut registrations = registered.js;
    registrations.splice(0..0, self.local_method_variables());
    registrations.splice(0..0, self.declared_fields());
    // The versions of functions, now that all are known: those that what's emitted calls.
    let taken = self.tycheck.ty_db.defs_iter();
    let taken = taken.into_iter().map(|(name, _)| js_name(name)).collect();
    let mut versions = self.versions.take().name(&taken);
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
        format!("{}.top(async ({}) => {{\n{}\n}});", TASKS, TASK, all)
      } else {
        format!("(async () => {{\n{}\n}})();", all)
      });
    } else {
      stmts.extend(registrations);
      stmts.extend(body);
    }
    stmts.join("\n")
  }

  /// Moves `versions` to `body`, as functions.
  fn emit_versions(&self, versions: &mut Vec<versions::NamedVersion>, body: &mut Vec<String>) {
    for v in versions.drain(..) {
      body.push(self.function(false, &v.name, &v.params, &v.body));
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
        && self.is_async_def(&fn_idx)
        && self.blocking_trait_uses.borrow().contains(&method)
      {
        let name = self.method_name(&fn_idx).unwrap_or_default();
        self.want(Wanted::BlockingMethod(fn_idx));
        done.js.push(format!(
          "{}.blocking({}, {}, (...args) => {}__sync(...args), {});",
          TRAITS,
          js_string(&for_type, '"'),
          js_string(&method, '"'),
          name,
          js_string(&trait_name, '"')
        ));
        done.blocking.insert(key);
        continue;
      }
      // Its body for the type it's for, where that's another than for any (`self.n / 2`) and
      // it's called on a value whose type isn't known.
      let dispatched = {
        let uses = self.dynamic_trait_uses.borrow();
        uses.contains(&method) || uses.contains(&trait_name)
      };
      let typed = match dispatched && !done.typed.contains(&key) {
        true => self.version_of(&fn_idx, &fn_idx),
        false => None,
      };
      if (done.impls.contains(&key) && typed.is_none())
        || !needed(&trait_name, &methods_of(&trait_name))
        || (trait_name.contains('/') && !dispatched)
      {
        continue;
      }
      if typed.is_some() {
        done.typed.insert(key.clone());
      }
      done.impls.insert(key);
      let name = typed.or_else(|| self.method_name(&fn_idx));
      let name = name.unwrap_or_default();
      let defaults = self.tycheck.method_defaults(&trait_name, &method);
      let bigs = self.big_params(&fn_idx);
      // One made in a block isn't there yet.
      let function = if defaults.iter().any(Option::is_some) || bigs.contains(&true) {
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
        format!(
          "({}) => {}({})",
          defaulted.collect::<Vec<_>>().join(", "),
          name,
          given.collect::<Vec<_>>().join(", ")
        )
      } else if self.tycheck.uses_block_names(&fn_idx) {
        format!("(...args) => {}(...args)", name)
      } else {
        name
      };
      done.js.push(format!(
        "{}.impl({}, {}, {}, {}, {});",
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
  fn returning(&self, body: &TypedDatabaseIdx, body_js: &str) -> String {
    if self.tycheck.ty_db.contains_try(body) {
      format!(
        "try {{ return {}; }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_bail !== undefined) return __ds_e.__ds_bail; throw __ds_e; }}",
        body_js
      )
    } else {
      format!("return {};", body_js)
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
      let message = format!("{}.call(__ds_v.error, \"message\", [])", TRAITS);
      if self.closing_depth.get() > 0 {
        format!("throw {{ __ds_end: {} }};", message)
      } else {
        format!("console.error({}); process.exit(1);", message)
      }
    } else {
      "throw { __ds_bail: __ds_v };".to_string()
    };
    format!(
      "((__ds_v) => {{ if ({}) {{ {} }} return __ds_v.value; }})({})",
      test, on_failure, inner
    )
  }

  /// `function name__sync(params) { ... }`: `def`'s blocking version, for the JavaScript
  /// name `name`.
  fn generate_blocking_fn(&self, name: &str, def: &TypedDatabaseIdx) -> String {
    let TypedExpr::FunctionDef(FunctionDef { params, body, .. }) = self.tycheck.ty_db.expr(def)
    else {
      return String::new();
    };
    let body_js = self.in_mode(true, false, || self.generate_expr(body));
    format!(
      "function {}__sync({}) {{ {} }}",
      name,
      js_params(params.keys()),
      self.returning(body, &body_js)
    )
  }

  /// `stmt`, binding the duckstruct name `name` if it's a definition.
  pub fn generate_stmt(&self, name: &str, stmt: &TypedStmt) -> String {
    let name = js_name(name);
    match stmt {
      TypedStmt::VariableDef { value, .. } => {
        let value = self.generate_expr(value);
        format!("const {} = {};", name, value)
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
        let body_js = self.generate_expr(body);
        for p in &found.pushes {
          self.owned_pushes.borrow_mut().remove(p);
        }
        for c in &found.self_calls {
          self.owned_self_calls.borrow_mut().remove(c);
        }
        let body_js = self.returning(body, &body_js);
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
    let js = self.generate_value(expr);
    if self.let_go.borrow().contains(expr) {
      format!("{}.letGo({})", TASKS, js)
    } else {
      js
    }
  }

  fn generate_value(&self, expr: &TypedDatabaseIdx) -> String {
    let expr_idx = expr;
    let expr_node = self.tycheck.ty_db.expr(expr);
    let ty = expr_node.ty();
    // Replace with the compile-time value only when evaluating it does nothing else.
    if ty.has_value() && self.tycheck.is_pure(expr) {
      if let Some(s) = ty_as_js_literal(&ty) {
        return s;
      }
    }
    let expr = match expr_node {
      TypedExpr::VariableRef { var, .. } => js_name(var),
      TypedExpr::FunctionParameter { name, .. } => js_name(name),
      // `x is T` decided at runtime (a known answer is written as `true`/`false` above).
      TypedExpr::Is { subject, tests, .. } => {
        let subject = self.generate_expr(subject);
        let any: Vec<String> = tests.iter().map(|t| self.type_test(&subject, t)).collect();
        if any.len() == 1 {
          any.into_iter().next().unwrap_or_default()
        } else {
          format!("({})", any.join(" || "))
        }
      }
      // A function of the value, so it's evaluated once: the first case whose tests it
      // passes gives the result, binding its name, if any, to the value.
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
          let returned = format!("return {};", self.generate_expr(&case.body));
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
        self.iife(
          self.awaits(expr_idx),
          "__ds_m",
          &body,
          &self.generate_expr(subject),
        )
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
          return format!("{}({})", self.generate_expr(var), args_str);
        }

        if let TypedExpr::ObjectFieldAccess { object, field, .. } = self.tycheck.ty_db.expr(def) {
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
              self.array_method_at_runtime(&recv, field, args, None, self.sync_mode.get())
            {
              return js;
            }
          }
          return format!("{}.{}({})", recv, field, args_str);
        }

        let blocking =
          self.sync_mode.get() && self.runs_blocking(def, &self.tycheck.ty_db.expr(expr_idx).ty());
        // A version for its arguments' number types (`i32`s), where it has one.
        if !blocking {
          let written = match self.tycheck.ty_db.expr(def) {
            TypedExpr::FunctionDef(_) => self.tycheck.ty_db.callee(expr_idx),
            _ => None,
          };
          if let Some(version) = self.version_of(expr_idx, &written.unwrap_or(*def)) {
            return format!("{}({})", version, args_str);
          }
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
          format!("(console.error({}), process.exit(1))", args_str)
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
        } else if callee == "__time_sleep" {
          self.used_runtime_ids.borrow_mut().insert(TIME_RUNTIME_ID);
          let sync = if self.sync_mode.get() { "Sync" } else { "" };
          format!("Duckstruct.Lib.Time.sleep{}({})", sync, args_str)
        } else if callee == "__time_now" {
          "Date.now()".to_string()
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
          format!("{}({})", lhs, args_str)
        }
      }
      TypedExpr::DynamicMethodCall {
        receiver,
        method,
        args,
        trait_name,
        ..
      } => self.generate_dynamic_call(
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
          // When either side is a number, string or boolean, `===` gives the same answer.
          BinaryOp::Eq | BinaryOp::Neq
            if may_be(&lhs_ty, is_compound) && may_be(&rhs_ty, is_compound) =>
          {
            Some("equals")
          }
          BinaryOp::Add if may_be(&lhs_ty, is_array) && may_be(&rhs_ty, is_array) => Some("add"),
          BinaryOp::Lt | BinaryOp::Lte | BinaryOp::Gt | BinaryOp::Gte
            if may_be(&lhs_ty, is_string) && may_be(&rhs_ty, is_string) =>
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
        let mut parts = Vec::with_capacity(stmts.len());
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
        let params_str = if params.len() == 1 {
          js_params(params.keys())
        } else {
          format!("({})", js_params(params.keys()))
        };
        // `x => ...` for one parameter, `(a, b) => ...` / `() => ...` otherwise; `async`
        // when the body pauses.
        let awaits = self.awaits(body);
        let body_str = self.generate_expr(body);
        if awaits && self.cancels.get() {
          return format!(
            "{} => {}.run(async ({}) => {{ {} }})",
            params_str,
            TASKS,
            TASK,
            self.returning(body, &body_str)
          );
        }
        let params_str = if awaits {
          format!("async {}", params_str)
        } else {
          params_str
        };

        if self.tycheck.ty_db.contains_try(body) {
          format!(
            "{} => {{ {} }}",
            params_str,
            self.returning(body, &body_str)
          )
        } else if let Ty::Object(_) = self.tycheck.ty_db.expr(body).ty() {
          format!("{} => ({})", params_str, body_str)
        } else {
          format!("{} => {}", params_str, body_str)
        }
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
        let object = self.generate_operand(object);
        // A tuple's element, `t.0`.
        if field.parse::<usize>().is_ok() {
          format!("{}[{}]", object, field)
        } else {
          format!("{}.{}", object, field)
        }
      }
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
        let body_e = if tail_breaks {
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
            format!("{}.tag({{ value: ", TRAITS),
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
          ret_name.clone()
        };
        let step = if tail_breaks {
          self.tail_statements(body, &step_with, &|v: Option<&str>| {
            format!("return {};", gives(v.unwrap_or(&ret_name)))
          })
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
            "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) return {}; throw __ds_e; }}",
            for_loop,
            gives(&format!("(\"value\" in __ds_e ? __ds_e.value : {})", ret_name))
          )
        } else {
          for_loop
        };
        let loop_body = format!(
          "\n        {}{}\n        {}\n        return {};\n      ",
          own_setup, setup, for_loop, finished,
        );
        self.iife(self.awaits(expr_idx), "__ds_iter", &loop_body, &iter_e)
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
      TypedExpr::Closing { body, close, .. } => {
        let depth = self.closing_depth.get();
        self.closing_depth.set(depth + 1);
        let value = self.generate_expr(body);
        self.closing_depth.set(depth);
        let close = self.generate_expr(close);
        // A `?` at the top level that fails in it ends the program, once all it's in has
        // been closed (see `generate_try`).
        let ends = if depth == 0 && self.ends_program_in(body) {
          "catch (__ds_e) { if (__ds_e && __ds_e.__ds_end !== undefined) __ds_end = __ds_e.__ds_end; else throw __ds_e; } "
        } else {
          ""
        };
        let code = format!(
          "try {{ return {}; }} {}finally {{ {}; }}",
          value, ends, close
        );
        let code = if ends.is_empty() {
          code
        } else {
          format!(
            "let __ds_end; {} console.error(__ds_end); process.exit(1);",
            code
          )
        };
        self.iife(self.awaits(expr_idx), "", &code, "")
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
            "while ({}) {{ {}; }}",
            condition_e,
            self.generate_expr(body)
          );
          let lp = if breaks {
            format!(
              "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) return; throw __ds_e; }}",
              lp
            )
          } else {
            lp
          };
          return self.iife(self.awaits(expr_idx), "", &lp, "");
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
        let body_e = self.generate_expr(body);
        // The state is in `__ds_state`; each time round it's named afresh, so a function
        // made in the body keeps the value it had then.
        let lp = format!(
          "while (true) {{\n          const {} = __ds_state;\n          if (!({})) break;\n          __ds_state = {};\n        }}",
          js_name(name), condition_e, body_e
        );
        let lp = if breaks {
          format!(
            "try {{ {} }} catch (__ds_e) {{ if (__ds_e && __ds_e.__ds_break) return \"value\" in __ds_e ? __ds_e.value : __ds_state; throw __ds_e; }}",
            lp
          )
        } else {
          lp
        };
        let loop_body = format!(
          "\n        {}{}\n        return __ds_state;\n      ",
          own_setup, lp
        );
        self.iife(self.awaits(expr_idx), "__ds_state", &loop_body, &init_e)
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
      TypedExpr::Sync { expr, .. } => match self.tycheck.ty_db.expr(expr) {
        TypedExpr::FunctionCall {
          def,
          args,
          ty: Ty::Task(_),
          ..
        } => {
          let args_str = self.sync_arguments(args).join(", ");
          self.blocking_call(def, &args_str)
        }
        TypedExpr::DynamicMethodCall {
          receiver,
          method,
          args,
          trait_name,
          ..
        } => self.generate_dynamic_call(receiver, method, args, trait_name.as_deref(), true),
        _ => self.generate_expr(expr),
      },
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
        format!(
          "{}.index({}, {})",
          VALUES,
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
