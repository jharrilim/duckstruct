//! Which `push`es and `set`s in a fold's body may be done in place on JavaScript.
//!
//! `push` gives a new array, which on JavaScript means copying the old one, so a fold
//! building an array one element at a time takes quadratic time. A fold's accumulator is
//! dead once its body has run, though, so a push onto it (or onto one of its fields, when
//! it's a struct, or of its positions, when it's a tuple) can append in place when nothing else can see the array: the body uses
//! that array only there, on any path through it, and the push's result goes straight into
//! the body's result, so it isn't kept anywhere else either.
//!
//! A name the body gives the accumulator, or one of its fields (`let { out, n } = acc`, or
//! `let out = acc.out`), stands for it: a use of the name is a use of that part, and a push
//! onto it is a push onto the part (`Aliases`). Reading a part's length where it's read
//! before the body's result is made (in a `let`, or an `if`'s condition) doesn't count as
//! a use of it: the pushes that may append in place are all in that result.
//!
//! `set` is the same, but for one thing: a body that sets an element nearly always reads others.
//! Reading one (`acc[i]`) doesn't count as a use of the array either, where it's read before the
//! `set`: before the result is made, or in the arguments of a `set` onto the array itself. Nor does it
//! in those of a `push` (`out.push(out[i])`, which repeats what's before). (Only where an element
//! holds no array, which might be one the loop made.)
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

/// The names that stand for the accumulator (`None`) or one of its fields (`Some`) where an
/// expression is: those `let` gives it, or its fields that hold arrays (a destructuring
/// `let` is one for each name).
type Aliases = HashMap<String, Option<String>>;

/// Which part of the accumulator `acc` the expression `e` is, by its name or the `aliases`
/// in scope: all of it (`Some(None)`), or a field (`Some(Some(field))`, only when `fields`).
fn part_of(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  fields: bool,
  aliases: &Aliases,
) -> Option<Option<String>> {
  match db.expr(e) {
    TypedExpr::VariableRef { var, .. } | TypedExpr::FunctionParameter { name: var, .. }
      if var == acc =>
    {
      Some(None)
    }
    TypedExpr::VariableRef { var, .. } => aliases.get(var).cloned(),
    TypedExpr::ObjectFieldAccess { object, field, .. }
      if fields && part_of(db, object, acc, fields, aliases) == Some(None) =>
    {
      Some(Some(field.clone()))
    }
    _ => None,
  }
}

/// `aliases` after `let name = value`: `name` stands for the part of the accumulator
/// `value` is, if it's one that may hold an array, and otherwise for nothing of it.
fn bind(
  db: &TypedDatabase,
  aliases: &mut Aliases,
  name: &str,
  value: &TypedDatabaseIdx,
  acc: &str,
  fields: bool,
) -> bool {
  match part_of(db, value, acc, fields, aliases) {
    Some(part) if !scalar(&db.expr(value).ty()) => {
      aliases.insert(name.to_string(), part);
      true
    }
    _ => {
      aliases.remove(name);
      false
    }
  }
}

/// The `push` calls in `body`, a fold's with accumulator `acc` of type `acc_ty`, that may
/// append in place (see the module's documentation). Empty when there are none, or when
/// `body` binds a name `acc` of its own (which the counting doesn't tell apart).
pub fn owned_pushes(
  db: &TypedDatabase,
  no_array: &dyn Fn(&Ty) -> bool,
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
    tails(db, body, acc, fields, &mut |tail, _| {
      if matches!(db.expr(tail), TypedExpr::VariableRef { var, .. } if var == acc) {
        kept.insert(*tail);
      }
    });
  }
  let mut counter = Counter {
    db,
    no_array,
    acc,
    fields,
    rebound: false,
    kept,
    aliases: Aliases::new(),
    lengths_free: true,
    before: false,
    on_path: true,
    setting: None,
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
    tails(db, body, acc, fields, &mut |tail, aliases| {
      if fields {
        // A struct, object or tuple built as the result: its parts' pushes onto a part
        // of the accumulator.
        match db.expr(tail) {
          TypedExpr::StructInstance { fields, .. } | TypedExpr::Object { fields, .. } => {
            for value in fields.values() {
              mark_part(db, value, acc, aliases, &mut out);
            }
          }
          TypedExpr::Tuple { vals, .. } => {
            for value in vals {
              mark_part(db, value, acc, aliases, &mut out);
            }
          }
          _ => {}
        }
      } else if !mark(db, tail, acc, false, aliases, &mut out) && starts_from(db, tail, acc) {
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
  no_array: &dyn Fn(&Ty) -> bool,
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
    no_array,
    acc: name,
    fields: false,
    rebound: false,
    kept: HashSet::new(),
    aliases: Aliases::new(),
    lengths_free: false,
    before: false,
    on_path: true,
    setting: None,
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
      no_array,
      acc: param,
      fields: false,
      rebound: false,
      kept: HashSet::new(),
      aliases: Aliases::new(),
      lengths_free: false,
      before: false,
      on_path: true,
      setting: None,
    };
    let uses = counter.uses(body);
    if counter.rebound || uses.get(&None).copied().unwrap_or(0) > 1 {
      continue;
    }
    let mut marked = HashSet::new();
    tails(db, body, param, false, &mut |tail, aliases| {
      mark(db, tail, param, false, aliases, &mut marked);
    });
    for call in &calls {
      if let TypedExpr::FunctionCall { args, .. } = db.expr(call) {
        mark(db, &args[i], param, false, &Aliases::new(), &mut marked);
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

/// Marks `e` when it's a push (or a set) onto the accumulator (`acc.push(x)`, or `acc.field.push(x)`
/// with `field`, either by a name of `aliases`), or onto such a push's result
/// (`acc.push(x).push(y)`).
fn mark(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  field: bool,
  aliases: &Aliases,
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
  let updates = matches!((method.as_str(), args.len()), ("push", 1) | ("set", 2));
  if !updates || !matches!(db.expr(object).ty(), Ty::Array(_)) {
    return false;
  }
  let onto_acc = match part_of(db, object, acc, field, aliases) {
    Some(None) => !field,
    Some(Some(_)) => field,
    None => false,
  };
  if onto_acc || mark(db, object, acc, field, aliases, out) {
    out.insert(*e);
    true
  } else {
    false
  }
}

/// Marks the pushes that `e`, a part of the result, may be: one itself, or in a branch of an
/// `if` or a `match` that gives it (`{ all: if x { acc.all } else { acc.all.push(y) } }`).
fn mark_part(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  aliases: &Aliases,
  out: &mut HashSet<TypedDatabaseIdx>,
) {
  in_tails(db, e, acc, true, aliases, &mut |tail, aliases| {
    mark(db, tail, acc, true, aliases, out);
  });
}

/// Calls `f` with each expression `e` may give its value from, through the branches of
/// `if`s and `match`es and the last expression of blocks, and the names that stand for
/// parts of the accumulator `acc` there.
fn tails(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  fields: bool,
  f: &mut impl FnMut(&TypedDatabaseIdx, &Aliases),
) {
  in_tails(db, e, acc, fields, &Aliases::new(), f)
}

fn in_tails(
  db: &TypedDatabase,
  e: &TypedDatabaseIdx,
  acc: &str,
  fields: bool,
  aliases: &Aliases,
  f: &mut impl FnMut(&TypedDatabaseIdx, &Aliases),
) {
  match db.expr(e) {
    TypedExpr::Conditional {
      then_branch,
      else_branch,
      ..
    } => {
      in_tails(db, then_branch, acc, fields, aliases, f);
      in_tails(db, else_branch, acc, fields, aliases, f);
    }
    TypedExpr::Match { cases, .. } => {
      for case in cases {
        let mut inner = aliases.clone();
        if let Some(name) = &case.binding {
          inner.remove(name);
        }
        for step in &case.steps {
          if let TypedCaseStep::Let(TypedStmt::VariableDef { name, value, .. }) = step {
            bind(db, &mut inner, name, value, acc, fields);
          }
        }
        in_tails(db, &case.body, acc, fields, &inner, f);
      }
    }
    TypedExpr::Block { stmts, .. } => match stmts.split_last() {
      Some((TypedStmt::Expr(last), before)) => {
        let mut inner = aliases.clone();
        for stmt in before {
          match stmt {
            TypedStmt::VariableDef { name, value, .. } => {
              bind(db, &mut inner, name, value, acc, fields);
            }
            TypedStmt::FunctionDef { name, .. } => {
              inner.remove(name);
            }
            _ => {}
          }
        }
        in_tails(db, last, acc, fields, &inner, f);
      }
      _ => f(e, aliases),
    },
    _ => f(e, aliases),
  }
}

struct Counter<'a> {
  db: &'a TypedDatabase,
  /// Whether a value of a type holds no array (`TyCheck::holds_no_array`).
  no_array: &'a dyn Fn(&Ty) -> bool,
  acc: &'a str,
  /// Whether the accumulator is a struct, whose fields are counted apart.
  fields: bool,
  /// Set when the body binds a name `acc` too.
  rebound: bool,
  /// Uses not counted: the accumulator given back as it is, as the body's result. It goes
  /// on to the next step and nowhere else, so a push onto one of its parts on another path
  /// may still append in place.
  kept: HashSet<TypedDatabaseIdx>,
  /// The names in scope that stand for parts of the accumulator.
  aliases: Aliases,
  /// Whether a part's length read before the body's result is made is free (when the
  /// pushes that may append in place are only in that result: not in a named function,
  /// where they're also in the arguments of its calls of itself).
  lengths_free: bool,
  /// Whether what's being counted runs before the body's result is made, and not later
  /// (in a function made there).
  before: bool,
  /// Whether what's being counted is on the way to the body's result: the body, and the
  /// branches of `if`s and `match`es and the last expressions of blocks on the way. What
  /// these run first (an `if`'s condition, a block's `let`s) runs before the result is
  /// made; what's in the result (its fields, a call's arguments) doesn't.
  on_path: bool,
  /// The part whose `set` or `push` this is in the arguments of: it's as it was until they've run.
  setting: Option<Option<String>>,
}

impl Counter<'_> {
  /// Which part of the accumulator `e` is (see `part_of`).
  fn part(&self, e: &TypedDatabaseIdx) -> Option<Option<String>> {
    part_of(self.db, e, self.acc, self.fields, &self.aliases)
  }

  fn no_array_in(&self, ty: &Ty) -> bool {
    scalar(ty) || (self.no_array)(ty)
  }

  /// The uses of `let name = value`, run first by what's on the way to the result when
  /// `path`: none, when `name` stands for a part of the accumulator (its own uses count
  /// instead).
  fn let_uses(&mut self, name: &str, value: &TypedDatabaseIdx, path: bool) -> Uses {
    self.rebound |= name == self.acc;
    if self.no_array_in(&self.db.expr(value).ty()) {
      self.aliases.remove(name);
      return self.uses_first(value, path);
    }
    if bind(
      self.db,
      &mut self.aliases,
      name,
      value,
      self.acc,
      self.fields,
    ) {
      Uses::new()
    } else {
      self.uses_first(value, path)
    }
  }

  /// The uses of `e`, which runs first in what's on the way to the result when `path`
  /// (so before the result is made).
  fn uses_first(&mut self, e: &TypedDatabaseIdx, path: bool) -> Uses {
    let first = self.before || path;
    let outer = std::mem::replace(&mut self.before, first);
    let used = self.uses(e);
    self.before = outer;
    used
  }

  /// The uses of `e`, a way on to the result when `path`.
  fn uses_on(&mut self, e: &TypedDatabaseIdx, path: bool) -> Uses {
    self.on_path = path;
    self.uses(e)
  }

  fn uses(&mut self, e: &TypedDatabaseIdx) -> Uses {
    let db = self.db;
    // What's in `e` is on the way to the result only where `uses_on` says.
    let path = std::mem::replace(&mut self.on_path, false);
    if self.kept.contains(e) {
      return Uses::new();
    }
    match db.expr(e) {
      TypedExpr::VariableRef { var, .. } | TypedExpr::FunctionParameter { name: var, .. }
        if var == self.acc =>
      {
        Uses::from([(None, 1)])
      }
      TypedExpr::VariableRef { var, .. } if self.aliases.contains_key(var) => {
        Uses::from([(self.aliases[var].clone(), 1)])
      }
      TypedExpr::ObjectFieldAccess { object, field, ty }
        if self.fields
          && matches!(db.expr(object), TypedExpr::VariableRef { .. })
          && self.part(object) == Some(None) =>
      {
        // What holds no array (a number, or a struct of them) can't be one the body pushes
        // onto, nor share one: reading it doesn't count.
        if self.no_array_in(ty) {
          Uses::new()
        } else {
          Uses::from([(Some(field.clone()), 1)])
        }
      }
      TypedExpr::ObjectFieldAccess { object, .. } if self.fields => self.uses(object),
      // Only one branch runs.
      TypedExpr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => {
        let condition = self.uses_first(condition, path);
        let then_uses = self.uses_on(then_branch, path);
        let branches = most(then_uses, self.uses_on(else_branch, path));
        sum(condition, branches)
      }
      TypedExpr::Match { subject, cases, .. } => {
        let subject = self.uses_first(subject, path);
        let mut branches = Uses::new();
        for case in cases {
          if case.binding.as_deref() == Some(self.acc) {
            self.rebound = true;
          }
          let outer = self.aliases.clone();
          if let Some(name) = &case.binding {
            self.aliases.remove(name);
          }
          let mut used = Uses::new();
          for step in &case.steps {
            match step {
              TypedCaseStep::Let(TypedStmt::VariableDef { name, value, .. }) => {
                used = sum(used, self.let_uses(name, value, path));
              }
              TypedCaseStep::Let(_) => {}
              TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => {
                used = sum(used, self.uses_first(check, path));
              }
            }
          }
          for part in case.literals.iter().chain(&case.guard) {
            used = sum(used, self.uses_first(part, path));
          }
          used = sum(used, self.uses_on(&case.body, path));
          self.aliases = outer;
          branches = most(branches, used);
        }
        sum(subject, branches)
      }
      TypedExpr::Block { stmts, .. } => {
        let outer = self.aliases.clone();
        let mut used = Uses::new();
        for (i, stmt) in stmts.iter().enumerate() {
          match stmt {
            TypedStmt::VariableDef { name, value, .. } => {
              used = sum(used, self.let_uses(name, value, path));
            }
            TypedStmt::FunctionDef { name, value, .. } => {
              self.rebound |= name == self.acc;
              self.aliases.remove(name);
              used = sum(used, self.uses(value));
            }
            // The last gives the block's value; those before it run first.
            TypedStmt::Expr(value) if i + 1 == stmts.len() => {
              used = sum(used, self.uses_on(value, path))
            }
            // A name alone does nothing. (Taking the state of a `while` apart leaves one.)
            TypedStmt::Expr(value) if matches!(db.expr(value), TypedExpr::VariableRef { .. }) => {}
            TypedStmt::Expr(value) => used = sum(used, self.uses_first(value, path)),
            _ => {}
          }
        }
        self.aliases = outer;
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
        // It may be called after the result is made.
        let outer = std::mem::replace(&mut self.before, false);
        let setting = self.setting.take();
        let used = self.uses(body);
        self.before = outer;
        self.setting = setting;
        used
          .into_iter()
          .map(|(k, n)| (k, if n > 0 { MANY } else { 0 }))
          .collect()
      }
      // An element, read before the array is changed.
      TypedExpr::Index { array, index, ty }
        if (self.no_array)(ty)
          && matches!(db.expr(array).ty(), Ty::Array(_))
          && self.part(array).is_some_and(|part| {
            self.lengths_free && self.before || self.setting.as_ref() == Some(&part)
          }) =>
      {
        self.uses(index)
      }
      // `acc.set(i, x)` or `acc.push(x)`: one use, and those of `i` and `x`.
      TypedExpr::FunctionCall { def, args, .. }
        if matches!(db.expr(def), TypedExpr::ObjectFieldAccess { object, field, .. }
            if matches!((field.as_str(), args.len()), ("push", 1) | ("set", 2))
              && matches!(db.expr(object).ty(), Ty::Array(_))
              && self.part(object).is_some()) =>
      {
        let TypedExpr::ObjectFieldAccess { object, .. } = db.expr(def) else {
          unreachable!()
        };
        let part = self.part(object).expect("a part");
        let outer = self.setting.replace(part.clone());
        let mut used = Uses::from([(part, 1)]);
        for a in args {
          used = sum(used, self.uses(a));
        }
        self.setting = outer;
        used
      }
      // A part's length, read before the result is made: what's read is a number, from
      // the array as it was.
      TypedExpr::FunctionCall { def, args, .. }
        if self.lengths_free
          && self.before
          && args.is_empty()
          && matches!(db.expr(def), TypedExpr::ObjectFieldAccess { object, field, .. }
            if field == "length"
              && matches!(db.expr(object).ty(), Ty::Array(_))
              && self.part(object).is_some()) =>
      {
        Uses::new()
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
          TypedExpr::ObjectFieldAccess { object, .. }
            if matches!(db.expr(object), TypedExpr::VariableRef { .. })
              && self.part(object) == Some(None) =>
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

/// Whether a value of type `ty` holds no array: a number, string, boolean or bytes, or a map of
/// those.
fn scalar(ty: &Ty) -> bool {
  match ty {
    Ty::Number(..) | Ty::String(_) | Ty::Boolean(_) | Ty::Bytes(_) => true,
    Ty::Map(key, value) => scalar(key) && scalar(value),
    _ => false,
  }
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
