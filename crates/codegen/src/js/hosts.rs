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
use hir::host::HostMemberIs;
use hir::ty::TypeExpr;

pub(super) const HOST_RUNTIME_ID: &str = "host";
const HOST: &str = "Duckstruct.Lib.Host";

/// What only a page has, and Node doesn't.
const IN_A_PAGE: &[&str] = &["document", "window"];

/// A name of the browser's, in code that may have given the same name to something else.
fn global(js: &str) -> String {
  let first = js.split('.').next().unwrap_or(js);
  match RESERVED_NAMES.contains(&first) {
    // (Which nothing else can have.)
    true => js.to_string(),
    false => format!("globalThis.{}", js),
  }
}

/// The enum that `ty` is, if it's an `Option`.
fn option_of(ty: &Ty) -> Option<&str> {
  ty.each().iter().find_map(|m| match m {
    Ty::Instance(name, ..) => {
      let of = name.as_str().strip_suffix("::Some")?;
      (hir::own_name(of) == "Option").then_some(of)
    }
    _ => None,
  })
}

impl JsGenerator<'_> {
  fn host_runtime(&self) -> &'static str {
    self.used_runtime_ids.borrow_mut().insert(HOST_RUNTIME_ID);
    HOST
  }

  pub(super) fn host(&self, idx: &TypedDatabaseIdx) -> String {
    let TypedExpr::Host { op, args, ty } = self.tycheck.ty_db.expr(idx) else {
      return String::new();
    };
    let given = |from: usize| {
      let args = args.iter().enumerate().skip(from);
      let args: Vec<String> = args.map(|(i, a)| self.host_argument(idx, i, a)).collect();
      args.join(", ")
    };
    let js = match op {
      HostOp::Global(js) => {
        if IN_A_PAGE.contains(&js.as_str()) {
          self.needs_a_page.set(true);
        }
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
      HostOp::Call(js) => format!("{}({})", global(js), given(0)),
      HostOp::New(js) => format!("new {}({})", global(js), given(0)),
      HostOp::CallMethod(js) => {
        format!("{}.{}({})", self.generate_operand(&args[0]), js, given(1))
      }
    };
    match option_of(ty) {
      Some(option) => format!(
        "{}.option({}, {})",
        self.host_runtime(),
        js,
        js_string(option, '"')
      ),
      None => js,
    }
  }

  /// The `at`th argument of `call`, as the browser takes it: an `Option`'s value or `null`, and
  /// the version of a function for what it's called with.
  fn host_argument(&self, call: &TypedDatabaseIdx, at: usize, arg: &TypedDatabaseIdx) -> String {
    let functions = &self.tycheck.function_values;
    let handler = self.tycheck.handler_calls.get(&(*call, at));
    // A function written there is the browser's alone: only what it calls it with matters.
    if let (Some(handler), TypedExpr::FunctionDef(f)) = (handler, self.tycheck.ty_db.expr(arg)) {
      let versions = functions.versions.get(arg);
      let asks = functions.calls.get(handler);
      let version = versions.zip(asks).and_then(|(versions, asks)| {
        let of = versions.iter().find(|(n, _)| n == asks);
        of.map(|(_, body)| self.arrow(&f.params, body))
      });
      return version.unwrap_or_else(|| self.arrow(&f.params, &f.body));
    }
    let js = self.generate_expr(arg);
    if let Some(handler) = handler {
      return self.value_called(handler, &js);
    }
    let ty = self.tycheck.ty_db.expr(arg).ty();
    let may_be_option = ty.each().iter().any(|m| match m {
      Ty::Instance(name, ..) => hir::own_name(name).starts_with("Option::"),
      Ty::Generic | Ty::Object(None) => true,
      _ => false,
    });
    match may_be_option {
      true => format!("{}.give({})", self.host_runtime(), js),
      false => js,
    }
  }

  /// Whether `object`, whose `field` is wanted, may be a browser object that has one, for all
  /// the checker knows.
  pub(super) fn may_be_host(&self, object: &TypedDatabaseIdx, field: &str) -> bool {
    let ty = self.tycheck.ty_db.expr(object).ty();
    let unknown = |t: &Ty| matches!(t, Ty::Generic | Ty::Object(_) | Ty::Host(_));
    ty.each().iter().any(unknown) && !self.tycheck.host_members(field).is_empty()
  }

  /// What the browser calls `field`, for each of its types that has one: `[js, option]`, with the
  /// `Option` it gives if it does, and its type's name where they aren't all alike.
  fn host_names(&self, field: &str) -> String {
    let mut members = Vec::new();
    for (class, member) in self.tycheck.host_members(field) {
      let gives = match &member.is {
        HostMemberIs::Property { ty, .. } => Some(ty),
        HostMemberIs::Method(signature) => signature.ret.as_ref(),
      };
      let option = match gives {
        Some(TypeExpr::Named { path, .. }) => match path.as_slice() {
          [name] if hir::own_name(name) == "Option" => js_string(name, '"'),
          _ => "0".to_string(),
        },
        _ => "0".to_string(),
      };
      let names = format!("{}, {}", js_string(&member.js, '"'), option);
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
      format!("[{}, {}]", names, js_string(hir::own_name(class), '"'))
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
    let class = js_string(hir::own_name(&lineage[0]), '"');
    format!("{}.is({}, {})", self.host_runtime(), subject, class)
  }
}
