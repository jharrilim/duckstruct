//! What the browser has and does, by its own names (docs/design/browser.md, decision 9):
//! `el.text_content` is `el.textContent`, as the module's `extern "js"` block says.
//!
//! Where the checker doesn't know that a value is a browser object (a parameter that may be
//! anything), its members are asked for with the names they have there: what the value is tells,
//! as the program runs, which it is (`Duckstruct.Lib.Host`).

use tycheck::{
  typed_db::TypedDatabaseIdx,
  typed_hir::{HostOp, Name, Ty, TypedExpr},
};

use super::*;
use hir::host::{HostItem, HostMemberIs};
use hir::ty::TypeExpr;
use tycheck::ATTEMPT;

pub(super) const HOST_RUNTIME_ID: &str = "host";
pub(super) const HOST: &str = "Duckstruct.Lib.Host";
pub(super) const CROSS_RUNTIME_ID: &str = "cross";
pub(super) const CROSS: &str = "Duckstruct.Lib.Cross";
/// What the browser wants a class of the program's for, by what's named with a `!` in the
/// `browser` module.
const CLASSES_RUNTIME_ID: &str = "classes";
const CLASSES: &str = "Duckstruct.Lib.Classes";

/// What only a page has, and Node doesn't.
const IN_A_PAGE: &[&str] = &["document", "window"];

/// The address of a file beside the program's own.
const BESIDE: &str = "!beside";

/// A name of the browser's, in code that may have given the same name to something else.
fn global(js: &str) -> String {
  // One of a package's: see crates/compile/src/packages.rs.
  if let Some((package, name)) = js.rsplit_once('/') {
    return format!("Duckstruct.From[{}].{}", js_string(package, '"'), name);
  }
  let first = js.split('.').next().unwrap_or(js);
  match RESERVED_NAMES.contains(&first) {
    // (Which nothing else can have.)
    true => js.to_string(),
    false => format!("globalThis.{}", js),
  }
}

impl JsGenerator<'_> {
  /// Notes that the program reads `js`, if only a page has that: what's in a package is imported
  /// as one does it.
  fn uses_the_page(&self, js: &str) {
    if IN_A_PAGE.contains(&js) || js.contains('/') {
      self.needs_a_page.set(true);
    }
  }

  pub(super) fn host_runtime(&self) -> &'static str {
    self.used_runtime_ids.borrow_mut().insert(HOST_RUNTIME_ID);
    HOST
  }

  /// Where what makes a class is, up to its name.
  fn classes_runtime(&self) -> String {
    let runtimes = &mut self.used_runtime_ids.borrow_mut();
    runtimes.insert(CLASSES_RUNTIME_ID);
    format!("{}.", CLASSES)
  }

  /// Where what changes a value on its way is.
  pub(super) fn cross_runtime(&self) -> &'static str {
    self.host_runtime();
    self.used_runtime_ids.borrow_mut().insert(CROSS_RUNTIME_ID);
    CROSS
  }

  pub(super) fn host(&self, idx: &TypedDatabaseIdx) -> String {
    let TypedExpr::Host {
      op, args, types, ..
    } = self.tycheck.ty_db.expr(idx)
    else {
      return String::new();
    };
    let given = |from: usize| {
      let takes = types.takes.iter().map(Some).chain(std::iter::repeat(None));
      let args = args.iter().enumerate().skip(from).zip(takes);
      let args = args.map(|((i, a), ty)| self.host_argument(idx, i, a, ty));
      args.collect::<Vec<_>>().join(", ")
    };
    let js = match op {
      HostOp::Global(js) => {
        self.uses_the_page(js);
        global(js)
      }
      // (Reported, unless it's called: then the call is what's made.)
      HostOp::Function(_) | HostOp::Method { .. } => "undefined".to_string(),
      HostOp::Get(js) => format!("{}.{}", self.generate_operand(&args[0]), js),
      HostOp::Set(js) => {
        let object = self.generate_operand(&args[0]);
        return format!("{}.{} = {}", object, js, given(1));
      }
      HostOp::SetAny(name) => {
        return format!(
          "{}.set({}, {}, {}, {})",
          self.host_runtime(),
          self.generate_expr(&args[0]),
          js_string(name, '"'),
          self.host_names(name),
          given(1)
        )
      }
      // (The program's own function, and what it gives, cross nothing.)
      HostOp::Call(js) if js == ATTEMPT => {
        let names = types.gives.as_ref().and_then(|ty| match ty {
          TypeExpr::Named { path, args, .. } => match (path.first()?, args.get(1)?) {
            (result, TypeExpr::Named { path, .. }) => Some((result, path.first()?)),
            _ => None,
          },
          _ => None,
        });
        let (result, error) = names.map_or(("", ""), |(r, e)| (r, e));
        return format!(
          "{}.attempt({}, {}, {})",
          self.cross_runtime(),
          given(0),
          js_string(result, '"'),
          js_string(error, '"')
        );
      }
      // (Of the module that the program is.)
      HostOp::Call(js) if js == BESIDE => {
        self.needs_a_page.set(true);
        format!("new URL({}, import.meta.url).href", given(0))
      }
      HostOp::Call(js) => {
        self.uses_the_page(js);
        format!("{}({})", global(js), given(0))
      }
      HostOp::New(js) => {
        self.uses_the_page(js);
        format!("new {}({})", global(js), given(0))
      }
      HostOp::CallMethod(js) => match types.fills {
        // What it gives is one of the things it was given, which it wrote to.
        Some(at) => format!(
          "{}.fill({}, {}, [{}], {})",
          self.cross_runtime(),
          self.generate_expr(&args[0]),
          js_string(js, '"'),
          given(1),
          at
        ),
        None => {
          let object = self.generate_operand(&args[0]);
          let arg = |i: usize| self.host_argument(idx, i, &args[i], types.takes.get(i - 1));
          match js.as_str() {
            "[]" => format!("{}[{}]", object, arg(1)),
            "[]=" => format!("({}[{}] = {})", object, arg(1), arg(2)),
            "delete []" => format!("(delete {}[{}])", object, arg(1)),
            js => match js.strip_prefix("for await ") {
              Some(js) => format!("Array.fromAsync({}.{}())", object, js),
              None if js.starts_with('!') => {
                let object = self.generate_expr(&args[0]);
                format!(
                  "{}{}({}, {})",
                  self.classes_runtime(),
                  &js[1..],
                  object,
                  given(1)
                )
              }
              None => format!("{}.{}({})", object, js, given(1)),
            },
          }
        }
      },
      HostOp::Each => {
        let object = self.generate_expr(&args[0]);
        let of = match &types.gives {
          Some(TypeExpr::Array(of)) => self.came_as(of),
          _ => None,
        };
        return match of {
          Some(of) => format!("Array.from({}, {})", object, of),
          None => format!("Array.from({})", object),
        };
      }
    };
    let change = types.gives.as_ref().and_then(|ty| self.came_as(ty));
    self.changed(js, change)
  }

  /// The `at`th argument of `call`, as the browser takes it, a `ty`: an `Option`'s value or `null`,
  /// say, and the version of a function for what it's called with.
  fn host_argument(
    &self,
    call: &TypedDatabaseIdx,
    at: usize,
    arg: &TypedDatabaseIdx,
    ty: Option<&TypeExpr>,
  ) -> String {
    let given = match (self.tycheck.handler_calls.get(&(*call, at)), ty) {
      (Some(handler), ty) => self.handler(handler, arg, ty),
      (None, Some(ty)) => self.given_as(arg, ty),
      (None, None) => self.generate_expr(arg),
    };
    let is_spread = matches!(self.tycheck.ty_db.expr(call), TypedExpr::Host { op, types, .. }
      if types.spread.contains(&(at - matches!(op, HostOp::CallMethod(_)) as usize)));
    match is_spread {
      true => format!("...{}", given),
      false => given,
    }
  }

  /// `arg`, a function that the browser is to call as `handler` does, given as a `ty`.
  pub(super) fn handler(
    &self,
    handler: &TypedDatabaseIdx,
    arg: &TypedDatabaseIdx,
    ty: Option<&TypeExpr>,
  ) -> String {
    let functions = &self.tycheck.function_values;
    // A function written there is the browser's alone: only what it calls it with matters.
    if let TypedExpr::FunctionDef(f) = self.tycheck.ty_db.expr(arg) {
      let versions = functions.versions.get(arg);
      let asks = functions.calls.get(handler);
      let version = versions.zip(asks).and_then(|(versions, asks)| {
        let of = versions.iter().find(|(n, _)| n == asks);
        of.map(|(_, body)| self.arrow(&f.params, body))
      });
      let function = version.unwrap_or_else(|| self.arrow(&f.params, &f.body));
      return self.changed(function, ty.and_then(|ty| self.handler_as(ty)));
    }
    let function = self.value_called(handler, &self.generate_expr(arg));
    self.changed(function, ty.and_then(|ty| self.handler_as(ty)))
  }

  /// What makes a function what the browser calls for a `ty`.
  fn handler_as(&self, ty: &TypeExpr) -> Option<String> {
    match ty {
      TypeExpr::Function { .. } => self.to_host(ty, None),
      TypeExpr::Named { args, .. } => args.iter().find_map(|ty| self.handler_as(ty)),
      TypeExpr::Union(of) => of.iter().find_map(|ty| self.handler_as(ty)),
      _ => None,
    }
  }

  /// Whether `object`, whose `field` is wanted, may be a browser object that has one, for all
  /// the checker knows.
  pub(super) fn may_be_host(&self, object: &TypedDatabaseIdx, field: &str) -> bool {
    let ty = self.tycheck.ty_db.expr(object).ty();
    let unknown = |t: &Ty| matches!(t, Ty::Generic | Ty::Object(_) | Ty::Host(_));
    ty.each().iter().any(unknown) && !self.tycheck.host_members(field).is_empty()
  }

  /// What the browser calls `field`, for each of its types that has one: `[js, from, to]`, with how
  /// what it gives and what it takes cross (or 0, and a list), and its type's name where they
  /// aren't all alike.
  fn host_names(&self, field: &str) -> String {
    let mut members = Vec::new();
    for (class, member) in self.tycheck.host_members(field) {
      let known = &Vec::new();
      let (takes, gives): (Vec<TypeExpr>, _) = match &member.is {
        HostMemberIs::Property { ty, .. } => (vec![ty.clone()], Some(ty.clone())),
        HostMemberIs::Method(all) => {
          let params = all[0].params.iter();
          let takes = params.map(|p| self.tycheck.picked(&p.ty, known)).collect();
          let gives = all[0].ret.as_ref().map(|t| self.tycheck.picked(t, known));
          (takes, gives)
        }
      };
      let or_none = |change: Option<String>| change.unwrap_or("0".to_string());
      let gives = or_none(gives.and_then(|ty| self.came_as(&ty)));
      let takes = takes.iter().map(|ty| or_none(self.to_host(ty, None)));
      let takes: Vec<String> = takes.collect();
      if member.js.starts_with('!') {
        self.classes_runtime();
      }
      let names = format!(
        "{}, {}, [{}]",
        js_string(&member.js, '"'),
        gives,
        takes.join(", ")
      );
      members.push((class, names));
    }
    let alike = members.iter().all(|(_, names)| *names == members[0].1);
    if alike {
      return format!("[[{}]]", members[0].1);
    }
    // One that inherits from another first.
    let depth = |class: &str| match self.tycheck.host_type(class) {
      Some(Ty::Host(lineage)) => lineage.len(),
      _ => 0,
    };
    members.sort_by_key(|(class, _)| std::cmp::Reverse(depth(class)));
    let of = |(class, names): &(&str, String)| {
      let js = match self.tycheck.hosts().get(*class) {
        Some(HostItem::Type(ty)) => ty.js.as_str(),
        _ => hir::own_name(class),
      };
      format!("[{}, {}]", names, js_string(js, '"'))
    };
    let members: Vec<String> = members.iter().map(of).collect();
    format!("[{}]", members.join(", "))
  }

  /// `object.field`, of what may be a browser object.
  pub(super) fn host_read(&self, object: &str, field: &str) -> String {
    format!(
      "{}.get({}, {}, {})",
      self.host_runtime(),
      object,
      js_string(field, '"'),
      self.host_names(field)
    )
  }

  /// `receiver.method(args)`, of what may be a browser object: `otherwise` is the call where it
  /// isn't, of the same receiver and arguments, each worked out already.
  pub(super) fn host_call_at_runtime(
    &self,
    receiver: &TypedDatabaseIdx,
    method: &str,
    args: &[TypedDatabaseIdx],
    otherwise: impl FnOnce() -> String,
  ) -> Option<String> {
    if self.stand_ins.borrow().contains_key(receiver) || !self.may_be_host(receiver, method) {
      return None;
    }
    let all: Vec<&TypedDatabaseIdx> = std::iter::once(receiver).chain(args).collect();
    let given: Vec<String> = all.iter().map(|a| self.generate_expr(a)).collect();
    let depth = self.stand_ins.borrow().len();
    let names = (0..all.len()).map(|i| format!("__ds_h{}", depth + i));
    let names: Vec<String> = names.collect();
    let before = self.stand_ins.borrow().clone();
    self
      .stand_ins
      .borrow_mut()
      .extend(all.iter().zip(&names).map(|(a, name)| (**a, name.clone())));
    let otherwise = otherwise();
    self.stand_ins.replace(before);
    let body = format!(
      "return {}.is({}) ? {}.call({}, {}, [{}]) : {};",
      self.host_runtime(),
      names[0],
      HOST,
      names[0],
      self.host_names(method),
      names[1..].join(", "),
      otherwise
    );
    // (What's given may wait; the call, once it's made, gives what it gives.)
    Some(format!(
      "(({}) => {{ {} }})({})",
      names.join(", "),
      body,
      given.join(", ")
    ))
  }

  pub(super) fn host_test(&self, subject: &str, lineage: &[Name]) -> String {
    let class = match self.tycheck.hosts().get(&*lineage[0]) {
      Some(HostItem::Type(ty)) => js_string(&ty.js, '"'),
      // (Any value is a `JsValue`.)
      _ => return "true".to_string(),
    };
    format!("{}.is({}, {})", self.host_runtime(), subject, class)
  }
}
