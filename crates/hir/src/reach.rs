//! Leaving out the linked modules' items a program can't reach (see
//! docs/design/reachable-modules.md).
//!
//! After linking, each module item's name is qualified (`http/__parse_head`), and every
//! reference to it is written with that name: the program's own items and the prelude's
//! never have a `/`. So the walk follows names. It starts from what's always kept and
//! adds each module item a kept item refers to.
//!
//! It doesn't know types, so it keeps more than it has to:
//! - A local name that happens to be a module item's qualified name keeps that item. (A
//!   program can't write a `/` in a name, so only a module's own code could.)
//! - An `impl` is kept whole when its type is: a method call is resolved from the
//!   receiver's type, which the walk doesn't know. An `impl` for a type that isn't a
//!   module's own (`number`, the prelude's or the program's) is always kept.
//! - An enum's variants are kept together.

use data_structures::{FxHashMap, FxHashSet};

use crate::db::TopLevel;
use crate::expr::{CaseStep, Expr, Piece};
use crate::stmt::Stmt;
use crate::ty::TypeExpr;
use crate::{Database, DatabaseIdx};

/// Whether `name` is a linked module's item.
fn is_module_item(name: &str) -> bool {
  name.contains('/')
}

/// The enum a variant's name is of (`http/Method::Get` is of `http/Method`).
fn enum_of(name: &str) -> Option<&str> {
  name.split_once("::").map(|(e, _)| e)
}

impl Database {
  /// Leaves out the top-level statements of linked modules that nothing the program runs
  /// can reach, so they're neither checked nor generated. Kept statements keep their order.
  pub fn keep_reached(&mut self) {
    let keep = self.reached();
    if keep.iter().all(|k| *k) {
      return;
    }
    let mut new_index: Vec<Option<usize>> = Vec::with_capacity(keep.len());
    let mut next = 0;
    for k in &keep {
      new_index.push(k.then_some(next));
      next += usize::from(*k);
    }
    let mut kept = keep.iter();
    let (stmts, unreached) = std::mem::take(&mut self.stmts)
      .into_iter()
      .partition(|_| *kept.next().expect("each statement"));
    self.stmts = stmts;
    for left_out in unreached.into_iter().filter_map(|s: TopLevel| s.written) {
      let module = self.linked[left_out.module].0.clone();
      let its = self.unreached.entry(module).or_default();
      its.extend(left_out.at);
    }
    self.defs = std::mem::take(&mut self.defs)
      .into_iter()
      .filter_map(|(name, at)| new_index[at].map(|at| (name, at)))
      .collect();
  }

  /// Whether each top-level statement is kept.
  fn reached(&self) -> Vec<bool> {
    // The module items, by name (a name redefined by `let` is more than one statement),
    // and each enum's variants.
    let mut items: FxHashMap<&str, Vec<usize>> = FxHashMap::default();
    let mut variants: FxHashMap<&str, Vec<usize>> = FxHashMap::default();
    // The impls for each module type.
    let mut impls: FxHashMap<&str, Vec<usize>> = FxHashMap::default();
    let mut keep = vec![false; self.stmts.len()];
    let mut work: Vec<usize> = Vec::new();
    // What C calls, and the types it holds (docs/design/ffi.md, phase 4), are kept.
    let exported: FxHashSet<DatabaseIdx> = self.exports().iter().map(|e| e.value).collect();
    let held: FxHashSet<&str> = self.export_types().iter().map(|t| t.ty.as_str()).collect();
    for (
      i,
      TopLevel {
        name,
        stmt,
        written,
      },
    ) in self.stmts.iter().enumerate()
    {
      let asked_for = written.is_some_and(|w| {
        let its = self.kept.get(&self.linked[w.module].0);
        its.is_some_and(|its| w.at.is_some_and(|at| its.contains(&at)))
      });
      let kept = match stmt {
        _ if asked_for => true,
        Stmt::FunctionDef { value, .. } => exported.contains(value),
        Stmt::StructDef { .. } => held.contains(name.as_str()),
        _ => false,
      };
      if kept {
        keep[i] = true;
        work.push(i);
        continue;
      }
      let prunable = match stmt {
        Stmt::FunctionDef { .. }
        | Stmt::StructDef { .. }
        | Stmt::Host { .. }
        | Stmt::TraitDef { .. } => is_module_item(name),
        // A module's `let` of a value other than a function runs when the program starts.
        Stmt::VariableDef { value, .. } => {
          is_module_item(name) && matches!(self.exprs[*value], Expr::Function { .. })
        }
        Stmt::ImplDef { for_type, .. } => is_module_item(for_type),
        Stmt::Expr(_) | Stmt::Use { .. } => false,
      };
      if !prunable {
        keep[i] = true;
        work.push(i);
        continue;
      }
      if let Stmt::ImplDef { for_type, .. } = stmt {
        impls.entry(for_type.as_str()).or_default().push(i);
        continue;
      }
      items.entry(name.as_str()).or_default().push(i);
      // (A function on one of the browser's types is kept by itself.)
      if let Some(e) = enum_of(name).filter(|_| !matches!(stmt, Stmt::Host { .. })) {
        variants.entry(e).or_default().push(i);
      }
    }
    // An impl whose type is a module's, but one that isn't defined (as linked here): kept,
    // as one for a type that isn't a module's is.
    for (ty, at) in &impls {
      if !items.contains_key(ty) && !variants.contains_key(ty) {
        for &i in at {
          keep[i] = true;
          work.push(i);
        }
      }
    }

    let mut seen: FxHashSet<&str> = FxHashSet::default();
    let mut names: Vec<&str> = Vec::new();
    while let Some(i) = work.pop() {
      self.stmt_refs(&self.stmts[i].stmt, &mut names);
      for name in names.drain(..) {
        if !is_module_item(name) || !seen.insert(name) {
          continue;
        }
        let enum_name = enum_of(name).unwrap_or(name);
        let found = items
          .get(name)
          .into_iter()
          .chain(variants.get(enum_name))
          .chain(impls.get(name))
          .chain(impls.get(enum_name))
          .flatten();
        for &at in found {
          if !keep[at] {
            keep[at] = true;
            work.push(at);
          }
        }
        // A variant's impls are its enum's, and the reverse.
        if let Some(at) = variants.get(enum_name) {
          for &v in at {
            for &at in impls.get(self.stmts[v].name.as_str()).into_iter().flatten() {
              if !keep[at] {
                keep[at] = true;
                work.push(at);
              }
            }
          }
        }
      }
    }
    keep
  }

  /// The names `stmt` refers to, added to `out`.
  pub(crate) fn stmt_refs<'a>(&'a self, stmt: &'a Stmt, out: &mut Vec<&'a str>) {
    let mut exprs: Vec<DatabaseIdx> = Vec::new();
    self.stmt_parts(stmt, out, &mut exprs);
    while let Some(idx) = exprs.pop() {
      self.expr_parts(idx, out, &mut exprs);
    }
  }

  /// What `stmt` names itself, and the expressions it holds.
  fn stmt_parts<'a>(
    &'a self,
    stmt: &'a Stmt,
    out: &mut Vec<&'a str>,
    exprs: &mut Vec<DatabaseIdx>,
  ) {
    match stmt {
      Stmt::VariableDef { value, ty, .. } => {
        exprs.push(*value);
        if let Some(t) = ty {
          type_refs(t, out);
        }
      }
      Stmt::FunctionDef { value, .. } => exprs.push(*value),
      Stmt::StructDef { fields, .. } => {
        for f in fields {
          type_refs(&f.ty, out);
          out.extend(f.default.as_deref());
        }
      }
      Stmt::TraitDef { methods, .. } => {
        for m in methods {
          for t in m.param_types.iter().flatten().chain(&m.ret) {
            type_refs(t, out);
          }
          out.extend(m.defaults.iter().flatten().map(String::as_str));
        }
      }
      Stmt::ImplDef {
        trait_name,
        for_type,
        methods,
      } => {
        out.push(trait_name);
        out.push(for_type);
        exprs.extend(methods.iter().map(|m| m.value));
      }
      Stmt::Expr(e) => exprs.push(*e),
      Stmt::Host { item, .. } => item.types().into_iter().for_each(|t| type_refs(t, out)),
      Stmt::Use { .. } => {}
    }
  }

  /// What the expression `idx` names itself, and the expressions in it.
  fn expr_parts<'a>(
    &'a self,
    idx: DatabaseIdx,
    out: &mut Vec<&'a str>,
    exprs: &mut Vec<DatabaseIdx>,
  ) {
    match &self.exprs[idx] {
      Expr::Match { subject, cases, .. } => {
        exprs.push(*subject);
        for case in cases {
          if let Some(t) = &case.ty {
            type_refs(t, out);
          }
          exprs.extend(&case.literals);
          exprs.extend(case.guard);
          exprs.push(case.body);
          for step in &case.steps {
            match step {
              CaseStep::Let(stmt) => self.stmt_parts(stmt, out, exprs),
              CaseStep::Equals { read, values } => {
                exprs.push(*read);
                exprs.extend(values);
              }
              CaseStep::Is { ty, .. } => type_refs(ty, out),
            }
          }
        }
      }
      Expr::Is { subject, ty, .. } => {
        exprs.push(*subject);
        type_refs(ty, out);
      }
      Expr::Cast { value, ty, .. } => {
        exprs.push(*value);
        type_refs(ty, out);
      }
      Expr::Binary { lhs, rhs, .. } => exprs.extend([*lhs, *rhs]),
      Expr::Number { .. }
      | Expr::String { .. }
      | Expr::Bytes { .. }
      | Expr::Boolean { .. }
      | Expr::BadPattern { .. }
      | Expr::Foreign { .. }
      | Expr::Missing => {}
      Expr::Block { stmts, .. } => {
        for stmt in stmts {
          self.stmt_parts(stmt, out, exprs);
        }
      }
      Expr::Unary { expr, .. }
      | Expr::Await { expr, .. }
      | Expr::Sync { expr, .. }
      | Expr::Unsafe { body: expr, .. }
      | Expr::Try { expr, .. } => exprs.push(*expr),
      Expr::Break { value, .. } => exprs.extend(*value),
      Expr::VariableRef { var, .. } => out.push(var),
      Expr::PathRef { path, .. } => out.extend(path.first().map(String::as_str)),
      Expr::Function {
        type_params,
        param_types,
        defaults,
        ret,
        body,
        ..
      } => {
        out.extend(defaults.iter().flatten().map(String::as_str));
        out.extend(type_params.iter().filter_map(|(_, b)| b.as_deref()));
        for t in param_types.iter().flatten().chain(ret) {
          type_refs(t, out);
        }
        exprs.push(*body);
      }
      Expr::Set { target, value, .. } => exprs.extend([*target, *value]),
      Expr::FunctionCall { func, args, .. } => {
        exprs.push(*func);
        exprs.extend(args);
      }
      Expr::Array { vals, .. } | Expr::Tuple { vals, .. } => exprs.extend(vals),
      Expr::TupleShape { read, .. } => exprs.push(*read),
      Expr::KnownAs { read, ty, .. } => {
        type_refs(ty, out);
        exprs.push(*read);
      }
      Expr::Map { entries, .. } => {
        for (key, value) in entries {
          exprs.extend([*key, *value]);
        }
      }
      Expr::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => exprs.extend([*condition, *then_branch, *else_branch]),
      Expr::Object { base, fields, .. } => {
        exprs.extend(*base);
        exprs.extend(fields.values());
      }
      Expr::ObjectFieldAccess { object, .. } => exprs.push(*object),
      Expr::Interpolated { pieces, .. } => exprs.extend(pieces.iter().filter_map(|p| match p {
        Piece::Value(v) => Some(*v),
        Piece::Text(_) => None,
      })),
      Expr::Range { start, end, .. } => exprs.extend([*start, *end]),
      Expr::Index { array, index, .. } => exprs.extend([*array, *index]),
      Expr::StructLiteral {
        type_expr,
        base,
        fields,
        ..
      } => {
        exprs.push(*type_expr);
        exprs.extend(*base);
        exprs.extend(fields.values());
      }
      Expr::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        exprs.push(*iterable);
        exprs.extend(*where_clause);
        exprs.extend(*acc_init);
        exprs.push(*body);
      }
      Expr::While {
        condition,
        state,
        body,
        ..
      } => {
        exprs.extend([*condition, *body]);
        exprs.extend(state.as_ref().map(|(_, init)| *init));
      }
      Expr::Closing { body, close, .. } => exprs.extend([*body, *close]),
      Expr::PatternRead { temp, .. } => out.push(temp),
    }
  }
}

/// The names a type annotation refers to, added to `out`.
fn type_refs<'a>(ty: &'a TypeExpr, out: &mut Vec<&'a str>) {
  match ty {
    TypeExpr::Named { path, args, .. } => {
      out.extend(path.first().map(String::as_str));
      for a in args {
        type_refs(a, out);
      }
    }
    TypeExpr::Array(t) => type_refs(t, out),
    TypeExpr::Tuple(elements) => elements.iter().for_each(|t| type_refs(t, out)),
    TypeExpr::Shape(fields) => fields.iter().for_each(|(_, t)| type_refs(t, out)),
    TypeExpr::Function { params, ret } | TypeExpr::CFunction { params, ret, .. } => {
      params
        .iter()
        .filter(|t| !t.is_context())
        .for_each(|t| type_refs(t, out));
      if let Some(r) = ret {
        type_refs(r, out);
      }
    }
    TypeExpr::Union(members) => members.iter().for_each(|t| type_refs(t, out)),
    TypeExpr::Missing => {}
  }
}

#[cfg(test)]
mod tests {
  use crate::{link, Database, Imports, Module, Stmt};

  fn root(source: &str) -> ast::Root {
    let parse = parser::parse(source);
    assert!(parse.errors.is_empty(), "{:?}", parse.errors);
    ast::Root::cast(parse.syntax()).unwrap()
  }

  /// `program` linked with the module `shapes`, keeping what it reaches.
  fn reached(program: &str, module: &str) -> Database {
    let modules = vec![Module {
      name: "shapes".to_string(),
      root: root(module),
      imports: Imports::default(),
    }];
    let (mut db, problems) = link(root(program), &Imports::default(), modules);
    assert!(problems.is_empty(), "{problems:?}");
    db.keep_reached();
    db
  }

  /// The module's items left, and the types its impls are for.
  fn kept(db: &Database) -> Vec<String> {
    db.defs_iter()
      .into_iter()
      .map(|(name, stmt)| match stmt {
        Stmt::ImplDef {
          trait_name,
          for_type,
          ..
        } => format!("impl {trait_name} for {for_type}"),
        _ => name.clone(),
      })
      .filter(|n| n.contains("shapes/"))
      .collect()
  }

  #[test]
  fn only_what_the_program_calls_is_kept() {
    let module = "
f square(x) = x * x
f cube(x) = x * square(x)
pub f ring(outer, inner) = square(outer) - square(inner)
pub f unused(x) = cube(x)
";
    let db = reached("use shapes::{ ring }\nprint(ring(2, 1))", module);
    assert_eq!(kept(&db), vec!["shapes/square", "shapes/ring"]);
    let db = reached("use shapes::{ ring }\nprint(1)", module);
    assert_eq!(kept(&db), Vec::<String>::new());
  }

  #[test]
  fn what_a_module_runs_when_it_starts_is_kept() {
    let module = "
f limit() = 10
let LIMIT = limit()
f unused() = 1
print(\"loaded\")
";
    let db = reached("print(1)", module);
    assert_eq!(kept(&db), vec!["shapes/limit", "shapes/LIMIT"]);
  }

  #[test]
  fn a_type_keeps_its_impls_and_variants() {
    let module = "
pub enum Shape { Circle { r: number }, Square { side: number } }
pub trait Area { f area(self): number; }
pub trait Unused { f unused(self): number; }
f pi() = 3
impl Area for Shape {
  f area(self) = match self {
    Shape::Circle { r } => r * r * pi(),
    Shape::Square { side } => side * side,
  }
}
impl Area for number { f area(self) = self }
pub struct Point { x: number }
impl Area for Point { f area(self) = 0 }
";
    let db = reached(
      "use shapes::{ Shape }\nlet s = Shape::Circle { r: 1 }\nprint(s.area())",
      module,
    );
    assert_eq!(
      kept(&db),
      vec![
        "shapes/Shape::Circle",
        "shapes/Shape::Square",
        "shapes/Area",
        "shapes/pi",
        "impl shapes/Area for shapes/Shape",
        "impl shapes/Area for number",
      ]
    );
  }

  #[test]
  fn a_field_default_and_an_annotation_are_followed() {
    let module = "
f origin() = 0
pub struct Point { x: number = origin() }
pub struct Line { from: Point }
pub f line(): Line = Line { from: Point {} }
";
    let db = reached("use shapes::{ line }\nprint(line())", module);
    let kept = kept(&db);
    for name in [
      "shapes/origin",
      "shapes/Point",
      "shapes/Line",
      "shapes/line",
    ] {
      assert!(kept.iter().any(|k| k == name), "{name} in {kept:?}");
    }
  }
}
