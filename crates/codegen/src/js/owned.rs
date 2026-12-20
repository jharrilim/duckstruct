//! Which `push`es in a fold's body may append in place on JavaScript.
//!
//! `push` gives a new array, which on JavaScript means copying the old one, so a fold
//! building an array one element at a time takes quadratic time. A fold's accumulator is
//! dead once its body has run, though, so a push onto it (or onto one of its fields, when
//! it's a struct, or of its positions, when it's a tuple) can append in place when nothing else can see the array: the body uses
//! that array only there, on any path through it, and the push's result goes straight into
//! the body's result, so it isn't kept anywhere else either.
//!
//! The accumulator's first value comes from outside the loop, so it may be shared: at
//! run time such a push copies an array the first time and tags the copy with a token of
//! that run of the loop, and only appends in place to an array carrying the token
//! (`Duckstruct.Lib.Primitive.List.pushOwned`).
//!
//! A named function building an array through a parameter is a loop too:
//! `f build(n, acc) = if n == 0 { acc } else { build(n - 1, acc.push(n)) }`. When its body
//! uses the parameter at most once on any path, a push onto it may append in place when
//! it gives the function's result or goes straight back into the same parameter of a call
//! of the function itself (`owned_param_pushes`). The token is of one call from outside:
//! the calls that hand the array on keep it, and every other call starts afresh.

use std::collections::{HashMap, HashSet};

use tycheck::typed_db::{TypedDatabase, TypedDatabaseIdx};
use tycheck::typed_hir::{FunctionDef, Ty, TypedCaseStep, TypedExpr, TypedStmt};

/// How many times each part of the accumulator is used, on the path through the body that
/// uses it most: `None` for the whole value, `Some(field)` for a field read out of it.
type Uses = HashMap<Option<String>, usize>;

/// More than any count that allows appending in place.
const MANY: usize = 2;

/// The `push` calls in `body`, a fold's with accumulator `acc` of type `acc_ty`, that may
/// append in place (see the module's documentation). Empty when there are none, or when
/// `body` binds a name `acc` of its own (which the counting doesn't tell apart).
pub fn owned_pushes(
  db: &TypedDatabase,
  body: &TypedDatabaseIdx,
  acc: &str,
  acc_ty: &Ty,
) -> HashSet<TypedDatabaseIdx> {
  let fields = match acc_ty {
    Ty::Array(_) => false,
    // A struct's fields, or a tuple's positions (read as fields `0`, `1`, ...).
    Ty::Instance(..) | Ty::Object(Some(_)) | Ty::Tuple(_) => true,
    _ => return HashSet::new(),
  };
  let mut kept = HashSet::new();
  if fields {
    tails(db, body, &mut |tail| {
      if matches!(db.expr(tail), TypedExpr::VariableRef { var, .. } if var == acc) {
        kept.insert(*tail);
      }
    });
  }
  let mut counter = Counter {
    db,
    acc,
    fields,
    rebound: false,
    kept,
  };
  let uses = counter.uses(body);
  if counter.rebound {
    return HashSet::new();
  }
  let used = |part: &Option<String>| uses.get(part).copied().unwrap_or(0);
  let fits = if fields {
    used(&None) == 0 && uses.values().all(|n| *n <= 1)
  } else {
    used(&None) <= 1
  };
  let mut out = HashSet::new();
  if fits {
    tails(db, body, &mut |tail| {
      if fields {
        // A struct, object or tuple built as the result: its parts' pushes onto a part
        // of the accumulator.
        match db.expr(tail) {
          TypedExpr::StructInstance { fields, .. } | TypedExpr::Object { fields, .. } => {
            for value in fields.values() {
              mark(db, value, acc, true, &mut out);
            }
          }
          TypedExpr::Tuple { vals, .. } => {
            for value in vals {
              mark(db, value, acc, true, &mut out);
            }
          }
          _ => {}
        }
      } else if !mark(db, tail, acc, false, &mut out) && starts_from(db, tail, acc) {
        // A fold that starts from the accumulator and gives the body's result goes on
        // building the same array: its pushes keep this loop's token (`flatten`).
        out.insert(*tail);
      }
    });
  }
  out
}

/// What may append in place in a named function's body (see the module's documentation).
#[derive(Default)]
pub struct OwnedParams {
  /// Pushes onto a parameter that may append in place.
  pub pushes: HashSet<TypedDatabaseIdx>,
  /// Calls of the function itself that hand its parameters' arrays on (keeping the token).
  pub self_calls: HashSet<TypedDatabaseIdx>,
}

/// The pushes in `body`, that of the function `name` with `params`, that may append in
/// place onto its array parameters, and the calls of itself that hand those arrays on.
/// Empty unless there are some of each.
pub fn owned_param_pushes(
  db: &TypedDatabase,
  name: &str,
  params: &[String],
  body: &TypedDatabaseIdx,
) -> OwnedParams {
  let mut calls = Vec::new();
  self_calls(
    db,
    body,
    name,
    params.len(),
    &mut HashSet::new(),
    &mut calls,
  );
  // Calls by its name are of itself only when the body binds nothing else to it.
  let mut names = Counter {
    db,
    acc: name,
    fields: false,
    rebound: false,
    kept: HashSet::new(),
  };
  names.uses(body);
  if calls.is_empty() || names.rebound {
    return OwnedParams::default();
  }
  let mut pushes = HashSet::new();
  // Each parameter used at most once on any path, with pushes onto it, by position.
  let mut owned = Vec::new();
  for (i, param) in params.iter().enumerate() {
    let mut counter = Counter {
      db,
      acc: param,
      fields: false,
      rebound: false,
      kept: HashSet::new(),
    };
    let uses = counter.uses(body);
    if counter.rebound || uses.get(&None).copied().unwrap_or(0) > 1 {
      continue;
    }
    let mut marked = HashSet::new();
    tails(db, body, &mut |tail| {
      mark(db, tail, param, false, &mut marked);
    });
    for call in &calls {
      if let TypedExpr::FunctionCall { args, .. } = db.expr(call) {
        mark(db, &args[i], param, false, &mut marked);
      }
    }
    if !marked.is_empty() {
      owned.push((i, param));
      pushes.extend(marked);
    }
  }
  if owned.is_empty() {
    return OwnedParams::default();
  }
  // A call hands the arrays on when each such parameter's argument is that parameter, or
  // a push onto it: the call appends in place only onto those.
  let self_calls: HashSet<TypedDatabaseIdx> = calls
    .into_iter()
    .filter(|call| {
      let TypedExpr::FunctionCall { args, .. } = db.expr(call) else {
        return false;
      };
      owned.iter().all(|(i, param)| {
        let arg = &args[*i];
        pushes.contains(arg)
          || matches!(db.expr(arg), TypedExpr::FunctionParameter { name, .. } if name == *param)
      })
    })
    .collect();
  if self_calls.is_empty() {
    return OwnedParams::default();
  }
  OwnedParams { pushes, self_calls }
}

/// The calls in `e` of the function `name` by its name, with `arity` arguments; not
/// those in functions made in it.
fn self_calls(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  name: &str,
  arity: usize,
  seen: &mut HashSet<TypedDatabaseIdx>,
  out: &mut Vec<TypedDatabaseIdx>,
) {
  if !seen.insert(*e) {
    return;
  }
  match db.expr(e) {
    TypedExpr::FunctionDef(_) => return,
    TypedExpr::FunctionCall { def, args, .. }
      if args.len() == arity
        && matches!(db.expr(def), TypedExpr::VariableRef { var, .. } if var == name) =>
    {
      out.push(*e)
    }
    _ => {}
  }
  for child in db.expr(e).children() {
    self_calls(db, &child, name, arity, seen, out);
  }
}

/// Whether `e` is a fold whose starting value is the variable `acc`.
fn starts_from(db: &TypedDatabase, e: &TypedDatabaseIdx, acc: &str) -> bool {
  let TypedExpr::For {
    acc_init: Some(init),
    ..
  } = db.expr(e)
  else {
    return false;
  };
  matches!(db.expr(init), TypedExpr::VariableRef { var, .. } if var == acc)
}

/// Marks `e` when it's a push onto the accumulator (`acc.push(x)`, or `acc.field.push(x)`
/// with `field`), or onto such a push's result (`acc.push(x).push(y)`).
fn mark(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  field: bool,
  out: &mut HashSet<TypedDatabaseIdx>,
) -> bool {
  let TypedExpr::FunctionCall { def, args, .. } = db.expr(e) else {
    return false;
  };
  let TypedExpr::ObjectFieldAccess {
    object,
    field: method,
    ..
  } = db.expr(def)
  else {
    return false;
  };
  if method != "push" || args.len() != 1 || !matches!(db.expr(object).ty(), Ty::Array(_)) {
    return false;
  }
  let onto_acc = match db.expr(object) {
    TypedExpr::VariableRef { var, .. } | TypedExpr::FunctionParameter { name: var, .. }
      if !field =>
    {
      var == acc
    }
    TypedExpr::ObjectFieldAccess { object: inner, .. } if field => {
      matches!(db.expr(inner), TypedExpr::VariableRef { var, .. } if var == acc)
    }
    _ => false,
  };
  if onto_acc || mark(db, object, acc, field, out) {
    out.insert(*e);
    true
  } else {
    false
  }
}

/// Calls `f` with each expression `e` may give its value from: through the branches of
/// `if`s and `match`es and the last expression of blocks.
fn tails(db: &TypedDatabase, e: &TypedDatabaseIdx, f: &mut impl FnMut(&TypedDatabaseIdx)) {
  match db.expr(e) {
    TypedExpr::Conditional {
      then_branch,
      else_branch,
      ..
    } => {
      tails(db, then_branch, f);
      tails(db, else_branch, f);
    }
    TypedExpr::Match { cases, .. } => cases.iter().for_each(|c| tails(db, &c.body, f)),
    TypedExpr::Block { stmts, .. } => match stmts.last() {
      Some(TypedStmt::Expr(last)) => tails(db, last, f),
      _ => f(e),
    },
    _ => f(e),
  }
}

struct Counter<'a> {
  db: &'a TypedDatabase,
  acc: &'a str,
  /// Whether the accumulator is a struct, whose fields are counted apart.
  fields: bool,
  /// Set when the body binds a name `acc` too.
  rebound: bool,
  /// Uses not counted: the accumulator given back as it is, as the body's result. It goes
  /// on to the next step and nowhere else, so a push onto one of its parts on another path
  /// may still append in place.
  kept: HashSet<TypedDatabaseIdx>,
}

impl Counter<'_> {
  fn uses(&mut self, e: &TypedDatabaseIdx) -> Uses {
    let db = self.db;
    if self.kept.contains(e) {
      return Uses::new();
    }
    match db.expr(e) {
      TypedExpr::VariableRef { var, .. } | TypedExpr::FunctionParameter { name: var, .. }
        if var == self.acc =>
      {
        Uses::from([(None, 1)])
      }
      TypedExpr::ObjectFieldAccess { object, field, ty } if self.fields => match db.expr(object) {
        // A number, string or boolean can't be an array the body pushes onto, nor share
        // one: reading it doesn't count.
        TypedExpr::VariableRef { var, .. } if var == self.acc && scalar(ty) => Uses::new(),
        TypedExpr::VariableRef { var, .. } if var == self.acc => {
          Uses::from([(Some(field.clone()), 1)])
        }
        _ => self.uses(object),
      },
      // Only one branch runs.
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        let branches = most(self.uses(then_branch), self.uses(else_branch));
        sum(self.uses(condition), branches)
      }
      TypedExpr::Match { subject, cases, .. } => {
        let mut branches = Uses::new();
        for case in cases {
          if case.binding.as_deref() == Some(self.acc) {
            self.rebound = true;
          }
          let mut used = Uses::new();
          for step in &case.steps {
            match step {
              TypedCaseStep::Let(TypedStmt::VariableDef { name, value, .. }) => {
                self.rebound |= name == self.acc;
                used = sum(used, self.uses(value));
              }
              TypedCaseStep::Let(_) => {}
              TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => {
                used = sum(used, self.uses(check));
              }
            }
          }
          for part in case.literal.iter().chain(&case.guard).chain([&case.body]) {
            used = sum(used, self.uses(part));
          }
          branches = most(branches, used);
        }
        sum(self.uses(subject), branches)
      }
      TypedExpr::Block { stmts, .. } => {
        let mut used = Uses::new();
        for stmt in stmts {
          match stmt {
            TypedStmt::VariableDef { name, value, .. }
            | TypedStmt::FunctionDef { name, value, .. } => {
              self.rebound |= name == self.acc;
              used = sum(used, self.uses(value));
            }
            TypedStmt::Expr(value) => used = sum(used, self.uses(value)),
            _ => {}
          }
        }
        used
      }
      TypedExpr::For {
        binding,
        iterable,
        where_clause,
        acc_init,
        fold_acc,
        fold_index,
        body,
        ..
      } => {
        let names = [Some(binding), fold_acc.as_ref(), fold_index.as_ref()];
        self.rebound |= names
          .iter()
          .any(|n| n.map(String::as_str) == Some(self.acc));
        // What it goes through and its starting value are worked out once; the `where`
        // and the body run any number of times.
        let mut once = self.uses(iterable);
        if let Some(init) = acc_init {
          once = sum(once, self.uses(init));
        }
        let mut repeated = self.uses(body);
        if let Some(w) = where_clause {
          repeated = sum(repeated, self.uses(w));
        }
        let repeated = repeated
          .into_iter()
          .map(|(k, n)| (k, if n > 0 { MANY } else { 0 }))
          .collect();
        sum(once, repeated)
      }
      TypedExpr::While { state, .. } => {
        self.rebound |= state.as_deref() == Some(self.acc);
        // The condition and body run any number of times.
        let used = self.children(e);
        used
          .into_iter()
          .map(|(k, n)| (k, if n > 0 { MANY } else { 0 }))
          .collect()
      }
      // A function made in the body may keep the accumulator and use it any time.
      TypedExpr::FunctionDef(FunctionDef { body, params, .. }) => {
        if params.contains_key(self.acc) {
          return Uses::new();
        }
        let used = self.uses(body);
        used
          .into_iter()
          .map(|(k, n)| (k, if n > 0 { MANY } else { 0 }))
          .collect()
      }
      // A call follows the function it calls by name, rather than into its body.
      TypedExpr::FunctionCall { def, args, .. } => {
        let mut used = Uses::new();
        match db.expr(def) {
          // What's written there, if it isn't a name.
          TypedExpr::FunctionDef(_) => {
            if let Some(callee) = db.callee(e) {
              used = self.uses(&callee);
            }
          }
          // A method called on the accumulator is given all of it.
          TypedExpr::ObjectFieldAccess { object, .. } if matches!(db.expr(object), TypedExpr::VariableRef { var, .. } if var == self.acc) =>
          {
            used = Uses::from([(None, 1)]);
          }
          _ => used = self.uses(def),
        }
        for a in args {
          used = sum(used, self.uses(a));
        }
        used
      }
      _ => self.children(e),
    }
  }

  fn children(&mut self, e: &TypedDatabaseIdx) -> Uses {
    let mut used = Uses::new();
    for child in self.db.expr(e).children() {
      used = sum(used, self.uses(&child));
    }
    used
  }
}

/// Whether a value of type `ty` holds no array: a number, string or boolean.
fn scalar(ty: &Ty) -> bool {
  matches!(ty, Ty::Number(..) | Ty::String(_) | Ty::Boolean(_))
}

fn sum(mut a: Uses, b: Uses) -> Uses {
  for (k, n) in b {
    *a.entry(k).or_insert(0) += n;
  }
  a
}

fn most(mut a: Uses, b: Uses) -> Uses {
  for (k, n) in b {
    let e = a.entry(k).or_insert(0);
    *e = (*e).max(n);
  }
  a
}
