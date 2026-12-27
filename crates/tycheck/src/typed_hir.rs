use std::rc::Rc;

mod name;
mod operators;
mod ty;

use std::borrow::Cow;

use crate::{scope::Scope, typed_db::TypedDatabaseIdx};
use data_structures::FxIndexMap;
use hir::DatabaseIdx;
pub use name::Name;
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
    /// Its methods' functions.
    methods: Vec<TypedDatabaseIdx>,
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
  /// A number of this type, or any number (`NumTy::Any`).
  Number(NumTy),
  String,
  Bytes,
  Boolean,
  Array,
  /// Any map.
  Map,
  /// Any object, struct instances included.
  Object,
  /// An instance of this struct.
  Struct(Name),
  /// A value whose type implements this trait.
  Trait(Name),
  /// A browser object of this type (`Ty::Host`).
  Host(Rc<[Name]>),
}

impl TypeTest {
  /// The type a value has when the test passes.
  pub fn ty(&self) -> Ty {
    match self {
      TypeTest::Number(t) => Ty::num(*t),
      TypeTest::String => Ty::String(None),
      TypeTest::Bytes => Ty::Bytes(None),
      TypeTest::Boolean => Ty::Boolean(None),
      TypeTest::Array => Ty::any_array(),
      TypeTest::Map => Ty::map_of(&Ty::Generic, &Ty::Generic),
      TypeTest::Object => Ty::Object(None),
      TypeTest::Struct(name) => Ty::Instance(*name, Vec::new(), None),
      TypeTest::Trait(name) => Ty::Trait(*name),
      TypeTest::Host(lineage) => Ty::Host(lineage.clone()),
    }
  }
}

/// Something done with the browser (`TypedExpr::Host`), by the names JavaScript has for it.
#[derive(Debug, Clone, PartialEq)]
pub enum HostOp {
  /// A value of the browser's: `document`.
  Global(String),
  /// A function an `extern "js"` block declares, by its name there, and a method of the object
  /// that's the one argument: only as what a call calls.
  Function(String),
  Method {
    name: String,
    js: String,
  },
  /// A property of the first argument.
  Get(String),
  /// It being set to the second.
  Set(String),
  /// The same of a value that may be a browser object: the property by its declared name.
  SetAny(String),
  /// A call of a function, given the arguments.
  Call(String),
  /// The same with `new`.
  New(String),
  /// A call of a method of the first argument, given the others.
  CallMethod(String),
  /// What a loop over the first argument goes over, as an array.
  Each,
}

/// What's given to the browser in a `TypedExpr::Host`, and what it gives, as declared: how each
/// crosses.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct HostTypes {
  /// Of its arguments, but for the object it's done to.
  pub takes: Vec<hir::ty::TypeExpr>,
  pub gives: Option<hir::ty::TypeExpr>,
  /// Which of its arguments it writes to and gives, where it does: `Filled<array>`.
  pub fills: Option<usize>,
  /// Which of its arguments, counted as in `takes`, is an array whose elements are each given.
  pub spread: Vec<usize>,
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
  /// A literal case: the value must equal one of these (number, string, bytes or boolean
  /// literals), and `tests` is empty. None for any other case.
  pub literals: Vec<TypedDatabaseIdx>,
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
  /// A number literal, of its suffix's type or a flexible one.
  Number {
    ty: NumTy,
    val: Option<Num>,
  },
  /// `expr as ty`, or a flexible number the checker made the type of what it met
  /// (`x * 2` with `x` an `f64`): `expr`'s value converted to the number type `ty`. Or one that's
  /// taken for any `ty` from here on, where more was known of it (`inference/carried.rs`).
  Cast {
    expr: TypedDatabaseIdx,
    ty: Ty,
  },
  String {
    val: Option<Rc<str>>,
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
  /// `[key: value, ...]`: each entry's key and value, in order (one that comes later takes
  /// the place of one with the same key).
  Map {
    entries: Vec<(TypedDatabaseIdx, TypedDatabaseIdx)>,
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
  /// `{ ...base, field: value }` where `base` may have fields that its type doesn't say: a parameter's
  /// type may name only some, or not be known, as neither is this one's then. (Where there can't be
  /// any, it's an `Object` with each field read.)
  OpenObject {
    base: TypedDatabaseIdx,
    fields: FxIndexMap<String, TypedDatabaseIdx>,
    ty: Ty,
  },
  /// `(a, b)`: a tuple's elements, in order. Its type is a `Ty::Tuple`, and its elements are
  /// read as an `ObjectFieldAccess` of `0`, `1`, ...
  Tuple {
    vals: Vec<TypedDatabaseIdx>,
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
    /// With it, what the `Option` it gives is called.
    from_first: Option<String>,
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
  /// The body of a `with let`: gives `body`'s value, and runs `close` however `body` ends,
  /// a `?` or a `break` that leaves it included.
  Closing {
    body: TypedDatabaseIdx,
    close: TypedDatabaseIdx,
    ty: Ty,
  },
  /// A call into C: the body of a function declared in an `extern` block
  /// (docs/design/ffi.md). `args` are the function's parameters, each with how it crosses;
  /// `ret` says how the result comes back, as `ty`.
  Foreign {
    symbol: String,
    library: Option<String>,
    /// Each parameter, in C's order.
    args: Vec<ForeignArg>,
    ret: hir::CType,
    /// What C gives, as Duckstruct has it: `Void` for nothing.
    ret_ty: Ty,
    /// What the call is: `ret_ty`, or a tuple of it and the `out`s (the `out`s alone, if
    /// it gives nothing).
    ty: Ty,
    /// For a call through a C function pointer, the pointer: `symbol` then names its type.
    through: Option<TypedDatabaseIdx>,
  },
  /// What the browser has or does, as an `extern "js"` block declares it
  /// (docs/design/browser.md).
  Host {
    op: HostOp,
    args: Vec<TypedDatabaseIdx>,
    types: std::rc::Rc<HostTypes>,
    ty: Ty,
  },
  /// `unsafe { body }`: its body's value.
  Unsafe {
    body: TypedDatabaseIdx,
    ty: Ty,
  },
  /// Memory laid out as C lays it out, under the prelude's `Ptr` and `Buffer`
  /// (docs/design/ffi.md, phase 2): `elem` is the type of what's there.
  CMemory {
    op: CMemoryOp,
    args: Vec<TypedDatabaseIdx>,
    elem: Ty,
    ty: Ty,
  },
  /// Struct name in scope; construct values with `Name { }`, not `Name(...)`.
  StructConstructor {
    name: Name,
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
  /// message when it isn't a whole number in range. Or `map[key]`, which stops when it has
  /// no such key.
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
    /// The variant it gives up on: `Result::Err` or `Option::None`, or what that's called
    /// when the program has a `Result` or `Option` of its own.
    fails: String,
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
    name: Name,
    fields: FxIndexMap<String, TypedDatabaseIdx>,
    /// Its type arguments (`Pair<number, string>`), worked out from the fields; empty for
    /// a struct without type parameters.
    args: Vec<Ty>,
    /// Its fields' types, when any value is known (see `Ty::Instance`).
    known: KnownFields,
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
          out.extend(&case.literals);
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
      Self::Tuple { vals, .. } => vals.clone(),
      Self::Map { entries, .. } => entries.iter().flat_map(|(k, v)| [*k, *v]).collect(),
      Self::Binary { lhs, rhs, .. } => vec![*lhs, *rhs],
      Self::Unary { expr, .. }
      | Self::Await { expr, .. }
      | Self::Sync { expr, .. }
      | Self::Unsafe { body: expr, .. }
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
      Self::OpenObject { base, fields, .. } => {
        let mut out = vec![*base];
        out.extend(fields.values().copied());
        out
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
      Self::Closing { body, close, .. } => vec![*body, *close],
      Self::Foreign { args, through, .. } => through
        .iter()
        .copied()
        .chain(args.iter().filter_map(|a| a.value))
        .collect(),
      Self::CMemory { args, .. } | Self::Host { args, .. } => args.clone(),
      Self::ArrayElement { array, .. }
      | Self::ArrayElementFromEnd { array, .. }
      | Self::ArrayRest { array, .. } => vec![*array],
      Self::Index { array, index, .. } => vec![*array, *index],
      Self::Range { start, end, .. } => vec![*start, *end],
      Self::Cast { expr, .. } => vec![*expr],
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

  /// [`TypedExpr::ty`], where it's one the expression holds rather than made from what it
  /// holds.
  fn held_ty(&self) -> Option<&Ty> {
    match self {
      Self::Array { ty, .. }
      | Self::Tuple { ty, .. }
      | Self::Map { ty, .. }
      | Self::Binary { ty, .. }
      | Self::Unary { ty, .. }
      | Self::VariableRef { ty, .. }
      | Self::Block { ty, .. }
      | Self::FunctionDef(FunctionDef { ty, .. })
      | Self::FunctionCall { ty, .. }
      | Self::FunctionParameter { ty, .. }
      | Self::Conditional { ty, .. }
      | Self::Object { ty, .. }
      | Self::OpenObject { ty, .. }
      | Self::ObjectFieldAccess { ty, .. }
      | Self::DynamicMethodCall { ty, .. }
      | Self::For { ty, .. }
      | Self::While { ty, .. }
      | Self::Closing { ty, .. }
      | Self::Foreign { ty, .. }
      | Self::Unsafe { ty, .. }
      | Self::CMemory { ty, .. }
      | Self::Host { ty, .. }
      | Self::Is { ty, .. }
      | Self::Cast { ty, .. }
      | Self::Match { ty, .. }
      | Self::ArrayElement { ty, .. }
      | Self::Index { ty, .. }
      | Self::Range { ty, .. }
      | Self::Interpolated { ty, .. }
      | Self::ArrayRest { ty, .. }
      | Self::Await { ty, .. }
      | Self::Sync { ty, .. }
      | Self::Try { ty, .. }
      | Self::Break { ty, .. }
      | Self::ArrayElementFromEnd { ty, .. } => Some(ty),
      Self::Number { .. }
      | Self::String { .. }
      | Self::Bytes { .. }
      | Self::Boolean { .. }
      | Self::StructConstructor { .. }
      | Self::StructInstance { .. }
      | Self::Unresolved
      | Self::Error => None,
    }
  }

  /// [`TypedExpr::ty`], to look at: copied only where the expression doesn't hold it.
  pub fn ty_ref(&self) -> Cow<'_, Ty> {
    match self.held_ty() {
      Some(ty) => Cow::Borrowed(ty),
      None => Cow::Owned(self.ty()),
    }
  }

  pub fn ty(&self) -> Ty {
    if let Some(ty) = self.held_ty() {
      return ty.clone();
    }
    match self {
      Self::Number { ty, val } => Ty::Number(*ty, *val),
      Self::String { val } => Ty::String(val.clone()),
      Self::Bytes { val } => Ty::Bytes(val.as_ref().cloned()),
      Self::Boolean { val } => Ty::Boolean(*val),
      Self::StructConstructor { name } => Ty::Function {
        params: vec![],
        ret: Some(Box::new(Ty::Instance(*name, Vec::new(), None))),
      },
      Self::StructInstance {
        name, args, known, ..
      } => Ty::Instance(*name, args.clone(), known.clone()),
      Self::Error => Ty::Error,
      // `Unresolved`: any other holds its type.
      _ => Ty::Generic,
    }
  }

  pub fn ty_mut(&mut self) -> &mut Ty {
    match self {
      Self::Number { .. } => unimplemented!(),
      Self::String { val: _ } => unimplemented!(),
      Self::Bytes { val: _ } => unimplemented!(),
      Self::Boolean { val: _ } => unimplemented!(),
      Self::Array { vals: _, ty } | Self::Map { entries: _, ty } => ty,
      Self::Tuple { ty, .. } => ty,
      Self::Binary { ty, .. } => ty,
      Self::Unary { ty, .. } => ty,
      Self::Is { ty, .. } => ty,
      Self::Cast { ty, .. } => ty,
      Self::Match { ty, .. } => ty,
      Self::VariableRef { ty, .. } => ty,
      Self::Block { ty, .. } => ty,
      Self::FunctionDef(FunctionDef { ty, .. }) => ty,
      Self::FunctionCall { ty, .. } => ty,
      Self::FunctionParameter { ty, .. } => ty,
      Self::Conditional { ty, .. } => ty,
      Self::Object { ty, .. } | Self::OpenObject { ty, .. } => ty,
      Self::ObjectFieldAccess { ty, .. } => ty,
      Self::DynamicMethodCall { ty, .. } => ty,
      Self::For { ty, .. } | Self::While { ty, .. } | Self::Closing { ty, .. } => ty,
      Self::Foreign { ty, .. } | Self::Unsafe { ty, .. } | Self::CMemory { ty, .. } => ty,
      Self::ArrayElement { ty, .. } | Self::Host { ty, .. } => ty,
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
    match (self, ty) {
      // (Which keeps its type in parts.)
      (Self::StructInstance { args, known, .. }, Ty::Instance(_, now_args, now_known)) => {
        *args = now_args;
        *known = now_known;
      }
      (expr, ty) => *expr.ty_mut() = ty,
    }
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

/// A parameter of a C function, in a call (docs/design/ffi.md).
#[derive(Debug, Clone, PartialEq)]
pub struct ForeignArg {
  /// The parameter's name.
  pub name: String,
  /// What's given: none for an `out` or a `context`.
  pub value: Option<TypedDatabaseIdx>,
  pub c: hir::CType,
  pub mode: hir::ForeignMode,
  /// The name of its type, for messages (`File`).
  pub type_name: String,
  /// Its type: for an `out`, what comes back.
  pub ty: Ty,
}

/// What a [`TypedExpr::CMemory`] does, with the address of a `Ptr` (its first argument)
/// or a value (`Size`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CMemoryOp {
  /// `__c_read(p)`: the value at `p`, copied.
  Read,
  /// `__c_write(p, value)`: `value` written at `p`.
  Write,
  /// `__c_offset(p, n)`: `n` values further on.
  Offset,
  /// `__c_size(value)`: how many bytes C takes for a value of its type.
  Size,
  /// `__c_buffer(value, count)`: a `Buffer` of `count` values of `value`'s type, each 0.
  Buffer,
  /// `__c_start(buffer)`: a `Ptr` to a `Buffer`'s first value.
  Start,
}
