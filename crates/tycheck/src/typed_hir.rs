mod operators;
mod ty;

use crate::{scope::Scope, typed_db::TypedDatabaseIdx};
use data_structures::FxIndexMap;
use hir::DatabaseIdx;
pub use operators::*;
pub use ty::*;

#[derive(Debug, Clone)]
pub enum TypedStmt {
  VariableDef {
    name: String,
    value: TypedDatabaseIdx,
    pub_vis: bool,
  },
  FunctionDef {
    name: String,
    value: TypedDatabaseIdx,
    pub_vis: bool,
  },
  StructDef {
    name: String,
    value: TypedDatabaseIdx,
    pub_vis: bool,
  },
  TraitDef {
    name: String,
    value: TypedDatabaseIdx,
    pub_vis: bool,
  },
  ImplDef {
    trait_name: String,
    for_type: String,
    value: TypedDatabaseIdx,
  },
  Expr(TypedDatabaseIdx),
}

impl TypedStmt {
  pub fn value(&self) -> &TypedDatabaseIdx {
    match self {
      TypedStmt::VariableDef { value, .. } => value,
      TypedStmt::FunctionDef { value, .. } => value,
      TypedStmt::StructDef { value, .. } => value,
      TypedStmt::TraitDef { value, .. } => value,
      TypedStmt::ImplDef { value, .. } => value,
      TypedStmt::Expr(value) => value,
    }
  }
}

/// What `x is T` tests for: the types that can be told apart at runtime.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeTest {
  Number,
  String,
  Bytes,
  Boolean,
  Array,
  /// Any object, struct instances included.
  Object,
  /// An instance of this struct.
  Struct(String),
  /// A value whose type implements this trait.
  Trait(String),
}

impl TypeTest {
  /// The type a value has when the test passes.
  pub fn ty(&self) -> Ty {
    match self {
      TypeTest::Number => Ty::Number(None),
      TypeTest::String => Ty::String(None),
      TypeTest::Bytes => Ty::Bytes(None),
      TypeTest::Boolean => Ty::Boolean(None),
      TypeTest::Array => Ty::any_array(),
      TypeTest::Object => Ty::Object(None),
      TypeTest::Struct(name) => Ty::Instance(name.clone(), Vec::new()),
      TypeTest::Trait(name) => Ty::Trait(name.clone()),
    }
  }
}

/// A step in taking a `match` case's value apart (`hir::expr::CaseStep`).
#[derive(Debug, Clone)]
pub enum TypedCaseStep {
  /// A name of the pattern (or a hidden one), read from its part of the value.
  Let(TypedStmt),
  /// A boolean that must be true for the case to match (`part == literal`).
  Check(TypedDatabaseIdx),
  /// The part bound to `var` must pass one of `tests` (`check`, a boolean); the steps
  /// after it see `var` as what passes.
  Is {
    var: String,
    tests: Vec<TypeTest>,
    check: TypedDatabaseIdx,
  },
}

/// A `match` case that can be reached.
#[derive(Debug, Clone)]
pub struct TypedMatchCase {
  /// The value matches when it passes any of these; none means it always matches (`_`).
  pub tests: Vec<TypeTest>,
  /// The name the case binds the value to, if any.
  pub binding: Option<String>,
  /// A pattern's names and tests, in order, before the guard and `body`.
  pub steps: Vec<TypedCaseStep>,
  /// The case matches only arrays with at least this many elements (an array pattern).
  pub min_len: Option<usize>,
  /// The array must have exactly `min_len` elements (the empty pattern `[]`).
  pub exact_len: bool,
  /// A literal case: the value must equal this (a number, string or boolean literal), and
  /// `tests` is empty.
  pub literal: Option<TypedDatabaseIdx>,
  /// `where condition`, evaluated after the case's names are bound.
  pub guard: Option<TypedDatabaseIdx>,
  pub body: TypedDatabaseIdx,
}

/// What a `?` takes apart: a `Result` (returning its `Err`) or an `Option` (its `None`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TryKind {
  Result,
  Option,
}

#[derive(Debug, Clone)]
pub enum TypedExpr {
  /// `match subject { cases }`. `subject_var` is the subject's name when it's a variable
  /// (narrowed in each case). `fallback` is set when no case may match at runtime (the
  /// subject's type wasn't known), which then fails.
  Match {
    subject: TypedDatabaseIdx,
    subject_var: Option<String>,
    cases: Vec<TypedMatchCase>,
    fallback: bool,
    ty: Ty,
  },
  /// `subject is <test>`: a boolean, known at compile time when the subject's type
  /// decides it.
  Is {
    subject: TypedDatabaseIdx,
    /// The value passes when it passes any of these (an enum: each of its variants).
    tests: Vec<TypeTest>,
    ty: Ty,
  },
  Number {
    val: Option<f64>,
  },
  String {
    val: Option<String>,
  },
  /// `b"..."`, or bytes worked out while checking.
  Bytes {
    val: Option<Vec<u8>>,
  },
  Boolean {
    val: Option<bool>,
  },
  Array {
    vals: Option<Vec<TypedDatabaseIdx>>,
    ty: Ty,
  },
  Binary {
    op: BinaryOp,
    lhs: TypedDatabaseIdx,
    rhs: TypedDatabaseIdx,
    ty: Ty,
  },
  Unary {
    op: UnaryOp,
    expr: TypedDatabaseIdx,
    ty: Ty,
  },
  VariableRef {
    var: String,
    ty: Ty,
  },
  Block {
    stmts: Vec<TypedStmt>,
    ty: Ty,
  },
  FunctionDef(FunctionDef),
  FunctionCall {
    args: Vec<TypedDatabaseIdx>,
    def: TypedDatabaseIdx,
    ret: TypedDatabaseIdx,
    ty: Ty,
  },
  FunctionParameter {
    name: String,
    ty: Ty,
  },
  Conditional {
    condition: TypedDatabaseIdx,
    then_branch: TypedDatabaseIdx,
    else_branch: TypedDatabaseIdx,
    ty: Ty,
  },
  Object {
    fields: FxIndexMap<String, TypedDatabaseIdx>,
    ty: Ty,
  },
  ObjectFieldAccess {
    object: TypedDatabaseIdx,
    field: String,
    ty: Ty,
  },
  /// Method-call fallback when dispatch can't be resolved statically.
  DynamicMethodCall {
    receiver: TypedDatabaseIdx,
    method: String,
    args: Vec<TypedDatabaseIdx>,
    ty: Ty,
    /// The trait the method is from, when the checker knows (a receiver that's one of
    /// an enum's variants, a trait-typed parameter): the impl is that trait's, even if
    /// another trait gives the type a method of the same name.
    trait_name: Option<String>,
  },
  For {
    binding: String,
    iterable: TypedDatabaseIdx,
    where_clause: Option<TypedDatabaseIdx>,
    acc_init: Option<TypedDatabaseIdx>,
    /// `||`: no starting value. The first element kept starts the accumulator, the body
    /// runs for the rest, and the loop gives `Option::Some` of what it built (a `break`'s
    /// value, too), or `Option::None` with no element kept.
    from_first: bool,
    fold_acc: Option<String>,
    fold_index: Option<String>,
    body: TypedDatabaseIdx,
    ty: Ty,
  },
  /// `while condition body`, giving nothing, or `while condition |init| |state| body`,
  /// giving the state: `init`, then each time the body runs (while `condition` holds),
  /// its value. Never worked out at compile time, as it may not end.
  While {
    condition: TypedDatabaseIdx,
    state: Option<String>,
    init: Option<TypedDatabaseIdx>,
    /// The state's type, which the body gives (`Void` without one).
    state_ty: Ty,
    body: TypedDatabaseIdx,
    ty: Ty,
  },
  /// Struct name in scope; construct values with `Name { }`, not `Name(...)`.
  StructConstructor {
    name: String,
  },
  /// `"text ${value} text"`: its pieces in order, text as `String`s, joined.
  Interpolated {
    parts: Vec<TypedDatabaseIdx>,
    ty: Ty,
  },
  /// `start..end` (`start..=end` when `inclusive`): an array of numbers from `start`,
  /// counting up by 1 while below `end` (or not above it).
  Range {
    start: TypedDatabaseIdx,
    end: TypedDatabaseIdx,
    inclusive: bool,
    ty: Ty,
  },
  /// `array[index]`, `index` a number: checked when the program runs, which stops with a
  /// message when it isn't a whole number in range.
  Index {
    array: TypedDatabaseIdx,
    index: TypedDatabaseIdx,
    ty: Ty,
  },
  /// Element `index` of `array` (destructuring `let [a, b] = xs`).
  ArrayElement {
    array: TypedDatabaseIdx,
    index: usize,
    ty: Ty,
  },
  /// Element `back` from the end of `array` (`1` is the last), which must have at least
  /// `needs` elements: a name after `...` (`let [a, ..., z] = xs`).
  ArrayElementFromEnd {
    array: TypedDatabaseIdx,
    back: usize,
    needs: usize,
    ty: Ty,
  },
  /// The elements of `array` from index `from` up to `trailing` from the end, as a new
  /// array (`let [a, ...rest, z] = xs`; empty when there are none).
  ArrayRest {
    array: TypedDatabaseIdx,
    from: usize,
    trailing: usize,
    ty: Ty,
  },
  /// `await expr`: the value of a task, or of each task in an array or object (others
  /// pass through).
  Await {
    expr: TypedDatabaseIdx,
    ty: Ty,
  },
  /// `sync call`: an async call run to completion, blocking; the call's value.
  Sync {
    expr: TypedDatabaseIdx,
    ty: Ty,
  },
  /// `expr?`: the `Ok` (`Some`) value of `expr`, or else its `Err` (`None`) returned from
  /// the function, or at the top level its error's message printed and the program ended.
  Try {
    expr: TypedDatabaseIdx,
    kind: TryKind,
    top_level: bool,
    ty: Ty,
  },
  /// `break value` (`value` is `None` for a bare `break`, which keeps the loop's value so
  /// far): ends the innermost loop around it. Its type is `never`.
  Break {
    value: Option<TypedDatabaseIdx>,
    ty: Ty,
  },
  /// `Name { field: value, ... }`, fields in the order they were written.
  StructInstance {
    name: String,
    fields: FxIndexMap<String, TypedDatabaseIdx>,
    /// Its type arguments (`Pair<number, string>`), worked out from the fields; empty for
    /// a struct without type parameters.
    args: Vec<Ty>,
  },
  Unresolved,
  Error,
}

impl TypedExpr {
  /// The expressions this one evaluates as part of it. A function definition has none
  /// (its body runs when called), and a call doesn't include the callee's body.
  pub fn children(&self) -> Vec<TypedDatabaseIdx> {
    let stmt_value = |s: &TypedStmt| match s {
      TypedStmt::VariableDef { value, .. }
      | TypedStmt::FunctionDef { value, .. }
      | TypedStmt::Expr(value) => Some(*value),
      _ => None,
    };
    match self {
      Self::Match { subject, cases, .. } => {
        let mut out = vec![*subject];
        for case in cases {
          out.extend(case.literal);
          for step in &case.steps {
            match step {
              TypedCaseStep::Let(stmt) => out.extend(stmt_value(stmt)),
              TypedCaseStep::Check(check) | TypedCaseStep::Is { check, .. } => out.push(*check),
            }
          }
          out.extend(case.guard);
          out.push(case.body);
        }
        out
      }
      Self::Is { subject, .. } => vec![*subject],
      Self::Array { vals, .. } => vals.clone().unwrap_or_default(),
      Self::Binary { lhs, rhs, .. } => vec![*lhs, *rhs],
      Self::Unary { expr, .. }
      | Self::Await { expr, .. }
      | Self::Sync { expr, .. }
      | Self::Try { expr, .. } => {
        vec![*expr]
      }
      Self::Break { value, .. } => value.iter().copied().collect(),
      Self::Block { stmts, .. } => stmts.iter().filter_map(stmt_value).collect(),
      Self::FunctionCall { args, def, .. } => {
        let mut out = vec![*def];
        out.extend(args.iter().copied());
        out
      }
      Self::Conditional {
        condition,
        then_branch,
        else_branch,
        ..
      } => vec![*condition, *then_branch, *else_branch],
      Self::Object { fields, .. } | Self::StructInstance { fields, .. } => {
        fields.values().copied().collect()
      }
      Self::ObjectFieldAccess { object, .. } => vec![*object],
      Self::DynamicMethodCall { receiver, args, .. } => {
        let mut out = vec![*receiver];
        out.extend(args.iter().copied());
        out
      }
      Self::For {
        iterable,
        where_clause,
        acc_init,
        body,
        ..
      } => {
        let mut out = vec![*iterable];
        out.extend(*where_clause);
        out.extend(*acc_init);
        out.push(*body);
        out
      }
      Self::While {
        condition,
        init,
        body,
        ..
      } => {
        let mut out: Vec<_> = init.iter().copied().collect();
        out.push(*condition);
        out.push(*body);
        out
      }
      Self::ArrayElement { array, .. }
      | Self::ArrayElementFromEnd { array, .. }
      | Self::ArrayRest { array, .. } => vec![*array],
      Self::Index { array, index, .. } => vec![*array, *index],
      Self::Range { start, end, .. } => vec![*start, *end],
      Self::Interpolated { parts, .. } => parts.clone(),
      Self::Number { .. }
      | Self::String { .. }
      | Self::Bytes { .. }
      | Self::Boolean { .. }
      | Self::VariableRef { .. }
      | Self::FunctionDef(_)
      | Self::FunctionParameter { .. }
      | Self::StructConstructor { .. }
      | Self::Unresolved
      | Self::Error => Vec::new(),
    }
  }

  pub fn ty(&self) -> Ty {
    match self {
      Self::Number { val } => Ty::Number(*val),
      Self::String { val } => Ty::String(val.as_ref().cloned()),
      Self::Bytes { val } => Ty::Bytes(val.as_ref().cloned()),
      Self::Boolean { val } => Ty::Boolean(*val),
      Self::Array { vals: _, ty } => ty.clone(),
      Self::Binary { ty, .. } => ty.clone(),
      Self::Unary { ty, .. } => ty.clone(),
      Self::VariableRef { ty, .. } => ty.clone(),
      Self::Block { ty, .. } => ty.clone(),
      Self::FunctionDef(FunctionDef { ty, .. }) => ty.clone(),
      Self::FunctionCall { ty, .. } => ty.clone(),
      Self::FunctionParameter { ty, .. } => ty.clone(),
      Self::Conditional { ty, .. } => ty.clone(),
      Self::Object { ty, .. } => ty.clone(),
      Self::ObjectFieldAccess { ty, .. } => ty.clone(),
      Self::DynamicMethodCall { ty, .. } => ty.clone(),
      Self::For { ty, .. } | Self::While { ty, .. } => ty.clone(),
      Self::Is { ty, .. } => ty.clone(),
      Self::Match { ty, .. } => ty.clone(),
      Self::StructConstructor { name } => Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::Instance(name.clone(), Vec::new()))),
      },
      Self::StructInstance { name, args, .. } => Ty::Instance(name.clone(), args.clone()),
      Self::ArrayElement { ty, .. } => ty.clone(),
      Self::Index { ty, .. } | Self::Range { ty, .. } | Self::Interpolated { ty, .. } => ty.clone(),
      Self::ArrayRest { ty, .. } => ty.clone(),
      Self::Await { ty, .. } | Self::Sync { ty, .. } => ty.clone(),
      Self::Try { ty, .. } => ty.clone(),
      Self::Break { ty, .. } => ty.clone(),
      Self::ArrayElementFromEnd { ty, .. } => ty.clone(),
      Self::Unresolved => Ty::Generic,
      Self::Error => Ty::Error,
    }
  }

  pub fn ty_mut(&mut self) -> &mut Ty {
    match self {
      Self::Number { val: _ } => unimplemented!(),
      Self::String { val: _ } => unimplemented!(),
      Self::Bytes { val: _ } => unimplemented!(),
      Self::Boolean { val: _ } => unimplemented!(),
      Self::Array { vals: _, ty } => ty,
      Self::Binary { ty, .. } => ty,
      Self::Unary { ty, .. } => ty,
      Self::Is { ty, .. } => ty,
      Self::Match { ty, .. } => ty,
      Self::VariableRef { ty, .. } => ty,
      Self::Block { ty, .. } => ty,
      Self::FunctionDef(FunctionDef { ty, .. }) => ty,
      Self::FunctionCall { ty, .. } => ty,
      Self::FunctionParameter { ty, .. } => ty,
      Self::Conditional { ty, .. } => ty,
      Self::Object { ty, .. } => ty,
      Self::ObjectFieldAccess { ty, .. } => ty,
      Self::DynamicMethodCall { ty, .. } => ty,
      Self::For { ty, .. } | Self::While { ty, .. } => ty,
      Self::ArrayElement { ty, .. } => ty,
      Self::Index { ty, .. } | Self::Range { ty, .. } | Self::Interpolated { ty, .. } => ty,
      Self::ArrayRest { ty, .. } => ty,
      Self::Await { ty, .. } | Self::Sync { ty, .. } => ty,
      Self::Try { ty, .. } => ty,
      Self::Break { ty, .. } => ty,
      Self::ArrayElementFromEnd { ty, .. } => ty,
      Self::StructConstructor { .. } => unimplemented!(),
      Self::StructInstance { .. } => unimplemented!(),
      Self::Unresolved => unimplemented!(),
      Self::Error => unimplemented!(),
    }
  }

  pub fn replace_ty(&mut self, ty: Ty) {
    *self.ty_mut() = ty;
  }
}

#[derive(Debug, Clone)]
pub struct FunctionDef {
  pub name: Option<String>,
  pub params: FxIndexMap<String, TypedDatabaseIdx>,
  pub body: TypedDatabaseIdx,
  pub body_hir: DatabaseIdx,
  pub closure_scope: Scope,
  pub ty: Ty,
}
