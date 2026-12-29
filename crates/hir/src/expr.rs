use data_structures::{arena::Idx, FxIndexMap};

use crate::{pat::Pat, Stmt};

/// One case of a `match`.
#[derive(Debug, Clone)]
pub struct MatchCase {
  /// The type the case matches; `None` for `_`, which matches anything.
  pub ty: Option<crate::ty::TypeExpr>,
  /// The name the matched value is bound to in `body`, if any (a hidden one, when the
  /// case has a pattern).
  pub binding: Option<String>,
  /// A pattern's names and tests, in order, before the guard and `body`.
  pub steps: Vec<CaseStep>,
  /// An array pattern's length: the case matches only arrays with at least this many
  /// elements.
  pub min_len: Option<usize>,
  /// The array must have exactly `min_len` elements (`[]`, which names none).
  pub exact_len: bool,
  /// A literal case's values (`ty` is then `None`): the case matches a value equal to any
  /// of them.
  pub literals: Vec<Idx<Expr>>,
  /// The case's `where` condition, checked after its names are bound.
  pub guard: Option<Idx<Expr>>,
  pub body: Idx<Expr>,
  /// Where the case is written (a `let ... else`'s pattern, or its `else` block).
  pub span: syntax::TextRange,
}

/// A step in taking a `match` case's value apart. Run in order: a test that fails sends
/// the value on to the next case.
#[derive(Debug, Clone)]
pub enum CaseStep {
  /// A `let` reading a part of the value (a `PatternRead`): a name of the pattern, or a
  /// hidden one for a part that's tested (`Is`).
  Let(crate::Stmt),
  /// A part of the value (a `PatternRead`) that must equal one of some literal values.
  Equals {
    read: Idx<Expr>,
    values: Vec<Idx<Expr>>,
  },
  /// The part bound to the hidden name `var` must have type `ty`; the steps after this
  /// read it as that type (`error: FileError::NotFound { path }`).
  Is {
    var: String,
    ty: crate::ty::TypeExpr,
    span: syntax::TextRange,
    /// Whether the part is taken apart by position, as a tuple struct: `Meters(x)`.
    positional: bool,
  },
}

/// A piece of a string with values in it.
#[derive(Debug, Clone, PartialEq)]
pub enum Piece {
  Text(String),
  Value(Idx<Expr>),
}

#[derive(Debug, Clone)]
pub enum Expr {
  /// `match subject { cases }`: the first case whose type the value has.
  Match {
    subject: Idx<Self>,
    cases: Vec<MatchCase>,
    span: syntax::TextRange,
    /// `match` and its subject, for what's said of the whole `match`.
    head: syntax::TextRange,
    /// The `let ... else` it was written as, if any: its last case is the `else`.
    guard: Option<Guard>,
  },
  /// `subject is ty`: whether `subject` has that type.
  Is {
    subject: Idx<Self>,
    ty: crate::ty::TypeExpr,
    ast: ast::expr::IsExpr,
  },
  /// `value as ty`: a number converted to another number type.
  Cast {
    value: Idx<Self>,
    ty: crate::ty::TypeExpr,
    ast: ast::expr::CastExpr,
  },
  Binary {
    op: BinaryOp,
    lhs: Idx<Self>,
    rhs: Idx<Self>,
    ast: ast::expr::BinaryExpr,
  },
  /// A number literal, with its type: its suffix's, or a flexible integer or decimal.
  /// One with a problem (`db.num_problems`) is 0.
  Number {
    n: ast::num::Num,
    ty: ast::num::NumTy,
    ast: ast::expr::Number,
  },
  /// `"..."`. One with a bad escape (`db.string_problems`) is empty.
  String {
    s: String,
    ast: ast::expr::Str,
  },
  /// `b"..."`. One with a problem (`db.byte_problems`) has no bytes.
  Bytes {
    bytes: Vec<u8>,
    ast: ast::expr::ByteStr,
  },
  Boolean {
    b: bool,
    ast: ast::expr::Boolean,
  },
  Block {
    stmts: Vec<Stmt>,
    /// Where it's written: a block, or the statements after a guard.
    span: syntax::TextRange,
  },
  Unary {
    op: UnaryOp,
    expr: Idx<Self>,
    ast: ast::expr::UnaryExpr,
  },
  /// `await expr`: the value of a task (or of each task in an array or object).
  Await {
    expr: Idx<Self>,
    ast: ast::expr::PrefixKeyword,
  },
  /// `sync call`: an async call run to completion, blocking.
  Sync {
    expr: Idx<Self>,
    ast: ast::expr::PrefixKeyword,
  },
  /// `expr?`: a `Result`'s (`Option`'s) value, or its error returned from the function.
  Try {
    expr: Idx<Self>,
    ast: ast::expr::TryExpr,
  },
  /// `break` or `break value`: ends the innermost `for` around it, giving it `value` (or
  /// the value it has so far).
  Break {
    value: Option<Idx<Self>>,
    /// Why this `break` can't be where it is, decided from where it's written.
    problem: Option<BreakProblem>,
    ast: ast::expr::BreakExpr,
  },
  VariableRef {
    var: String,
    ast: ast::expr::VariableRef,
  },
  PathRef {
    path: Vec<String>,
    ast: ast::expr::PathExpr,
  },
  Function {
    name: Option<String>,
    /// Its type parameters (`f swap<A, B>`), each with its bound if it has one.
    type_params: Vec<(String, Option<String>)>,
    params: Vec<String>,
    /// Each parameter's annotated type, lined up with `params`.
    param_types: Vec<Option<crate::ty::TypeExpr>>,
    /// For each parameter with a default, the function that gives it: lined up with
    /// `params`, or empty when none has one.
    defaults: Vec<Option<String>>,
    /// The annotated return type.
    ret: Option<crate::ty::TypeExpr>,
    body: Idx<Self>,
    ast: ast::expr::Function,
  },
  FunctionCall {
    func: Idx<Self>,
    args: Vec<Idx<Self>>,
    ast: ast::expr::FunctionCall,
  },
  Array {
    vals: Vec<Idx<Self>>,
    ast: ast::expr::Array,
  },
  /// `(a, b)`: a tuple's elements, in order.
  Tuple {
    vals: Vec<Idx<Self>>,
    ast: ast::expr::Tuple,
  },
  /// `[key: value, ...]`: each entry's key and value, in order.
  Map {
    entries: Vec<(Idx<Self>, Idx<Self>)>,
    ast: ast::expr::Map,
  },
  Conditional {
    condition: Idx<Self>,
    then_branch: Idx<Self>,
    else_branch: Idx<Self>,
    span: syntax::TextRange,
    /// The `guard ... else` it was written as, if any: `else_branch` is the `else`.
    guard: Option<Guard>,
  },
  Object {
    /// What the fields not written come from, as in a `StructLiteral`.
    base: Option<Idx<Self>>,
    fields: FxIndexMap<String, Idx<Self>>,
    ast: ast::expr::Object,
  },
  ObjectFieldAccess {
    object: Idx<Self>,
    field: String,
    ast: ast::expr::ObjectFieldAccess,
  },
  /// `"text ${value} text"`: the pieces joined into one string.
  Interpolated {
    pieces: Vec<Piece>,
    span: syntax::TextRange,
  },
  /// `start..end`, or `start..=end` (`inclusive`): an array of numbers counting up by 1.
  Range {
    start: Idx<Self>,
    end: Idx<Self>,
    inclusive: bool,
    span: syntax::TextRange,
  },
  /// `xs[i]`.
  Index {
    array: Idx<Self>,
    index: Idx<Self>,
    span: syntax::TextRange,
  },
  /// `Name { ...base, field: value }`.
  StructLiteral {
    type_expr: Idx<Self>,
    /// What the fields not written come from. It's read once for each, so it's a variable, or
    /// a field of one.
    base: Option<Idx<Self>>,
    fields: FxIndexMap<String, Idx<Self>>,
    ast: ast::expr::StructLiteral,
  },
  For {
    binding: Pat,
    iterable: Idx<Self>,
    where_clause: Option<Idx<Self>>,
    acc_init: Option<Idx<Self>>,
    /// The accumulator's name, and the index's when it's named.
    fold_params: Option<(String, Option<String>)>,
    body: Idx<Self>,
    ast: ast::expr::ForExpression,
  },
  /// `while condition body`, or with a state, `while condition |init| |state| body`.
  While {
    condition: Idx<Self>,
    /// The state's name and starting value.
    state: Option<(String, Idx<Self>)>,
    body: Idx<Self>,
    ast: ast::expr::WhileExpression,
  },
  /// The body of a `with let name = value { ... }`, which is this in a block of its own after
  /// a `let name = value`. Gives `body`'s value, and runs `close`, a call of `name.close()`,
  /// however `body` ends.
  Closing {
    body: Idx<Self>,
    close: Idx<Self>,
    /// Where the value is written.
    value: syntax::TextRange,
    span: syntax::TextRange,
  },
  /// One binding of a destructuring `let`: read the hidden variable `temp` holding the
  /// destructured value, then follow `steps` (`let { a: [_, b] } = v` reads `b` as field
  /// `a`, then element 1).
  PatternRead {
    temp: String,
    steps: Vec<PatternStep>,
    span: syntax::TextRange,
  },
  /// A tuple pattern of `arity` parts, taking apart `read` (a `PatternRead`): the value must
  /// be a tuple of that many elements, which its parts read as fields `0`, `1`, ... The
  /// checker leaves only `read`, as nothing need be tested as the program runs.
  TupleShape {
    read: Idx<Self>,
    arity: usize,
    span: syntax::TextRange,
  },
  /// A tuple struct's pattern where nothing can be tested (`let Meters(x) = m`), taking
  /// apart `read` (a `PatternRead`): the value must be known to be a `ty`, or it's `problem`.
  /// The checker leaves only `read`.
  KnownAs {
    read: Idx<Self>,
    ty: crate::ty::TypeExpr,
    problem: PatternProblem,
    span: syntax::TextRange,
  },
  /// The body of a function declared in an `extern` block (docs/design/ffi.md): a call of
  /// the C function `symbol` with the function's parameters, each crossing as its type
  /// says, giving what `ret` says.
  Foreign {
    symbol: String,
    /// The `[libraries]` table it's from, or none for libc and libm.
    library: Option<String>,
    /// Its parameters, in C's order: each one the function's parameter of its name, but an
    /// `out`, which isn't one.
    params: Vec<ForeignParam>,
    ret: CType,
    /// Its result's type, as written: none for nothing.
    ret_ty: Option<crate::ty::TypeExpr>,
    /// A call through a C function pointer (`type Name = f(...)`'s `call`): the function is
    /// the one `self` points to, not `symbol`, which names the type for messages.
    through: bool,
    span: syntax::TextRange,
  },
  /// `target = value`, which gives nothing: a property of a browser object, `target` its
  /// `ObjectFieldAccess` (docs/design/browser.md). Anything else is a mistake.
  Set {
    target: Idx<Self>,
    value: Idx<Self>,
    span: syntax::TextRange,
  },
  /// `unsafe { body }`: raw memory can be read in `body` (docs/design/ffi.md).
  Unsafe {
    body: Idx<Self>,
    span: syntax::TextRange,
  },
  /// A pattern that can't be (reported when checked).
  BadPattern {
    span: syntax::TextRange,
    problem: PatternProblem,
  },
  Missing,
}

impl Expr {
  /// Where the expression is in the source (empty for a missing one).
  pub fn span(&self) -> syntax::TextRange {
    match self {
      Expr::Match { span, .. } => *span,
      Expr::Is { ast, .. } => ast.span(),
      Expr::Cast { ast, .. } => ast.span(),
      Expr::Binary { ast, .. } => ast.span(),
      Expr::Number { ast, .. } => ast.span(),
      Expr::String { ast, .. } => ast.span(),
      Expr::Bytes { ast, .. } => ast.span(),
      Expr::Boolean { ast, .. } => ast.span(),
      Expr::Block { span, .. } | Expr::Set { span, .. } => *span,
      Expr::Index { span, .. } | Expr::Range { span, .. } | Expr::Interpolated { span, .. } => {
        *span
      }
      Expr::Unary { ast, .. } => ast.span(),
      Expr::Await { ast, .. } | Expr::Sync { ast, .. } => ast.span(),
      Expr::Try { ast, .. } => ast.span(),
      Expr::Break { ast, .. } => ast.span(),
      Expr::VariableRef { ast, .. } => ast.span(),
      Expr::PathRef { ast, .. } => ast.span(),
      Expr::Function { ast, .. } => ast.span(),
      Expr::FunctionCall { ast, .. } => ast.span(),
      Expr::Array { ast, .. } => ast.span(),
      Expr::Tuple { ast, .. } => ast.span(),
      Expr::Map { ast, .. } => ast.span(),
      Expr::Conditional { span, .. } => *span,
      Expr::Object { ast, .. } => ast.span(),
      Expr::ObjectFieldAccess { ast, .. } => ast.span(),
      Expr::StructLiteral { ast, .. } => ast.span(),
      Expr::For { ast, .. } => ast.span(),
      Expr::While { ast, .. } => ast.span(),
      Expr::PatternRead { span, .. } | Expr::Closing { span, .. } => *span,
      Expr::BadPattern { span, .. } | Expr::TupleShape { span, .. } => *span,
      Expr::KnownAs { span, .. } => *span,
      Expr::Foreign { span, .. } | Expr::Unsafe { span, .. } => *span,
      Expr::Missing => syntax::TextRange::default(),
    }
  }
}

#[derive(Debug, Clone)]
pub enum BinaryOp {
  Add,
  Sub,
  Mul,
  Div,
  /// `%`: what's left after dividing, with the sign of the left side (as in JavaScript).
  Rem,
  /// `&`, `|`, `^`: on integers, bit by bit.
  BitAnd,
  BitOr,
  BitXor,
  /// `<<`, `>>`: an integer's bits moved by an amount of any integer type. `>>` keeps a
  /// signed type's sign.
  Shl,
  Shr,

  Eq,
  Neq,
  Lt,
  Lte,
  Gt,
  Gte,

  And,
  Or,
}

#[derive(Debug, Clone)]
pub enum UnaryOp {
  Neg,
  Not,
  /// `~x`: every bit of an integer flipped.
  BitNot,
  /// `...xs`, in a call: each of an array's elements as an argument.
  Spread,
}

/// A step from a destructured value to one of its parts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PatternStep {
  Field(String),
  Element(usize),
  /// The element `back` from the end (`1` is the last): a name after `...rest`, in a
  /// pattern naming `needs` elements in all (which the array must have).
  FromEnd {
    back: usize,
    needs: usize,
  },
  /// The elements from index `from` up to `trailing` from the end, as an array
  /// (`...rest`, with `trailing` names after it).
  Rest {
    from: usize,
    trailing: usize,
  },
}

/// Why a `break` can't be where it's written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BreakProblem {
  /// No `for` around it.
  OutsideLoop,
  /// In a function value inside a loop: a `break` never leaves a function.
  InFunction,
  /// In a loop's array, starting value or `where` clause, not its body.
  InLoopHead,
}

/// A `let ... else` or `guard ... else`, lowered to the `match` or `if` it means: the
/// statements after it are the case where it holds, and its `else` block the other.
#[derive(Debug, Clone)]
pub struct Guard {
  /// From the guard's start to its `else`.
  pub span: syntax::TextRange,
  /// Its `else` block.
  pub else_span: syntax::TextRange,
  /// Why it can't be where it's written (`None` at the top of a function's body).
  pub problem: Option<GuardProblem>,
  /// A type annotation on a `let ... else`, which it can't have.
  pub annotation: Option<syntax::TextRange>,
}

/// Why a guard can't be where it's written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GuardProblem {
  /// In a block in a function's body (an `if` branch, a `match` case, a block).
  InBlock,
  /// In a loop's body.
  InLoop,
  /// Among a program's top-level statements.
  TopLevel,
}

/// Why a pattern can't be.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PatternProblem {
  /// A literal value in a `let` pattern, which has no next case to go to.
  ValueInLet,
  /// A second `...rest` in one array pattern: where the elements split is ambiguous.
  SecondRest,
  /// A pattern a value may not match (`Option::Some { value }`, `number n`) in a plain
  /// `let`, which has no `else` for the values it doesn't.
  CanFailInLet,
  /// A literal value or a type to test in a `for` loop's pattern, which takes every element
  /// apart: there's no next case for one that doesn't match.
  TestInFor,
  /// The same, in the bars that name a loop's state.
  TestInState,
  /// The same in a parameter's pattern.
  TestInParameter,
}

/// One of a C function's parameters.
#[derive(Debug, Clone)]
pub struct ForeignParam {
  pub name: String,
  pub c: CType,
  pub mode: ForeignMode,
  /// Its type, as written (an `out`'s without `out`).
  pub ty: crate::ty::TypeExpr,
}

impl ForeignParam {
  /// The name of the type it's written with, for messages: `File` of `take File`.
  pub fn type_name(&self) -> String {
    let crate::ty::TypeExpr::Named { path, args, .. } = &self.ty else {
      return String::new();
    };
    match (path.last().map(String::as_str), args.as_slice()) {
      (Some("Option"), [inner]) => ForeignParam {
        ty: inner.clone(),
        ..self.clone()
      }
      .type_name(),
      (Some(name), _) => name.to_string(),
      (None, _) => String::new(),
    }
  }
}

/// How a parameter is passed (docs/design/ffi.md, decisions 4 and 5).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ForeignMode {
  /// Given, and only read.
  In,
  /// A handle the function frees or closes: taken out of the table first.
  Take,
  /// Left out of the call: C is given a slot set to zero, and what's in it after comes
  /// back after the result.
  Out,
}

/// How a value crosses into C, or comes back (docs/design/ffi.md, decision 3).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CType {
  /// A number, as C's fixed-width type of its kind (`i32` is `int32_t`).
  Num(ast::num::NumTy),
  /// A `boolean`, as C's `bool`.
  Bool,
  /// A string going in: a `const char *`, NUL-terminated, borrowed for the call.
  Str,
  /// Bytes going in: a `const uint8_t *` to them, borrowed for the call.
  Bytes,
  /// An array of numbers going in: a pointer to its elements (`const int32_t *` for
  /// `[i32]`), borrowed for the call. NULL for `[]`.
  Array(ast::num::NumTy),
  /// A string coming back: a `const char *`, copied. NULL, or text that isn't UTF-8,
  /// stops the program.
  Text,
  /// `Option<string>` coming back: a `const char *` copied, or NULL as `Option::None`.
  OptionalText,
  /// Nothing, as C's `void`: only coming back.
  Nothing,
  /// A `type` of an `extern` block: a pointer C gives and takes back, held in the
  /// runtime's table. NULL for one coming back stops the program.
  Handle,
  /// `Option<Name>` of a `type`: NULL is `Option::None`.
  OptionalHandle,
  /// `Ptr<T>`: an address, never 0. NULL for one coming back stops the program.
  Ptr,
  /// `Option<Ptr<T>>`: NULL is `Option::None`.
  OptionalPtr,
  /// A handle's number in the table, not looked up (`h.taken()`).
  HandleId,
  /// A string a runtime function of the prelude's made itself (`Ptr`'s `text(n)`): NULL
  /// when the text wasn't UTF-8, which stops the program.
  MadeText,
  /// Bytes a runtime function of the prelude's made itself (`Ptr`'s `bytes(n)`).
  MadeBytes,
  /// A `struct` of an `extern` block, by pointer: going in, a copy in memory of the call's
  /// own, borrowed for it (`const struct tm *`); as an `out`, memory set to zero that C
  /// fills, made a value after.
  Struct,
  /// A `Buffer<T>` going in: a pointer to its elements, which C may write.
  Buffer,
  /// A Duckstruct function going in as a C function pointer (`extern f(...)`), whose
  /// signature is the HIR database's callback of this number (`Database::callback`).
  Callback(u32),
  /// `context`: the pointer to a callback's captures, which C hands back to it. The caller
  /// doesn't give it.
  Context,
}

/// What C calls a callback with, and what it gives back (docs/design/ffi.md, phase 3).
#[derive(Debug, Clone, PartialEq)]
pub struct CallbackSig {
  /// Its parameters, as C gives them: `CType::Context` for the one that's its captures.
  pub params: Vec<CType>,
  /// Their types, as written (`context`'s too).
  pub param_types: Vec<crate::ty::TypeExpr>,
  /// What it gives C: `CType::Nothing` for `void`.
  pub ret: CType,
  pub ret_type: Option<crate::ty::TypeExpr>,
  /// C keeps it after the call (`keep`): its captures are kept until the program ends.
  pub keep: bool,
}

impl CallbackSig {
  /// Whether C hands it its captures, so it can have some.
  pub fn has_context(&self) -> bool {
    self.params.contains(&CType::Context)
  }
}

/// How a field of a `struct` of an `extern` block is laid out.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CField {
  Num(ast::num::NumTy),
  /// C's `bool`, a byte.
  Bool,
  /// An address: a `Ptr`, never NULL.
  Ptr,
  /// An address that may be NULL: an `Option<Ptr>`.
  OptionalPtr,
  /// Another C struct, by its name, in place.
  Struct(String),
  /// `[T; n]`: `n` numbers in place.
  Array(ast::num::NumTy, u64),
}

impl CField {
  /// The field of type `ty`, an array of `length` if it has one (checked when it was
  /// lowered: any other type is a struct's).
  pub fn of(ty: &crate::ty::TypeExpr, length: Option<u64>) -> CField {
    use crate::ty::TypeExpr;
    let num = |t: &TypeExpr| match t {
      TypeExpr::Named { path, .. } => path.last().and_then(|n| ast::num::NumTy::from_name(n)),
      _ => None,
    };
    match (ty, length) {
      (TypeExpr::Array(element), Some(n)) => {
        CField::Array(num(element).unwrap_or(ast::num::NumTy::U8), n)
      }
      (TypeExpr::Named { path, args, .. }, _) => {
        match (path.last().map(String::as_str), args.as_slice()) {
          (Some("boolean"), []) => CField::Bool,
          (Some("Ptr"), _) => CField::Ptr,
          (Some("Option"), _) => CField::OptionalPtr,
          (Some(name), []) => match ast::num::NumTy::from_name(name) {
            Some(n) => CField::Num(n),
            None => CField::Struct(path.join("::")),
          },
          _ => CField::Struct(path.join("::")),
        }
      }
      _ => CField::Bool,
    }
  }
}

impl CType {
  /// What a value of the type `ty` is written as crosses as, going in (`going_in`) or
  /// coming back, or why it can't.
  /// `types` are the `extern` blocks' `type`s in its file, `structs` their `struct`s, and
  /// `pointers` their C function pointers' types (`type Name = f(...)`).
  pub fn of(
    ty: &crate::ty::TypeExpr,
    going_in: bool,
    types: &data_structures::FxHashSet<String>,
    structs: &data_structures::FxHashSet<String>,
    pointers: &data_structures::FxHashSet<String>,
  ) -> Result<CType, String> {
    use crate::ty::TypeExpr;
    let named = match ty {
      TypeExpr::Named { path, args, .. } if path.len() == 1 => {
        Some((path[0].as_str(), args.as_slice()))
      }
      _ => None,
    };
    let not = |what: &str| -> Result<CType, String> { Err(what.to_string()) };
    let number = |name: &str| match ast::num::NumTy::from_name(name) {
      Some(ast::num::NumTy::F16 | ast::num::NumTy::BF16) => {
        Err("C has no half-precision type to match it".to_string())
      }
      Some(ast::num::NumTy::Any) => {
        Err("`number` has no width in C: write one (`i32`, `f64`, ...)".to_string())
      }
      Some(t) => Ok(t),
      None => Err("C has no type to match it".to_string()),
    };
    if let TypeExpr::Array(element) = ty {
      if !going_in {
        return not("C doesn't say how long an array it gives is");
      }
      return match &**element {
        TypeExpr::Named { path, args, .. } if path.len() == 1 && args.is_empty() => {
          number(&path[0])
            .map(CType::Array)
            .map_err(|why| format!("its elements: {}", why))
        }
        _ => not("only an array of numbers can cross into C"),
      };
    }
    let single = |t: &TypeExpr| match t {
      TypeExpr::Named { path, args, .. } if path.len() == 1 && args.is_empty() => {
        Some(path[0].clone())
      }
      _ => None,
    };
    // `Ptr<T>`: of a number, a `type` or `struct`, or another `Ptr` (perhaps NULL).
    fn pointer(
      args: &[TypeExpr],
      types: &data_structures::FxHashSet<String>,
      structs: &data_structures::FxHashSet<String>,
      pointers: &data_structures::FxHashSet<String>,
    ) -> Result<(), String> {
      let to = "a `Ptr` is to a number type, a `type` or `struct` of an `extern` block, or a `Ptr`";
      let [t] = args else {
        return Err("a `Ptr` has one type: what it points to (`Ptr<u8>`)".to_string());
      };
      let TypeExpr::Named { path, args, .. } = t else {
        return Err(to.to_string());
      };
      match (path.as_slice(), args.as_slice()) {
        ([name], [])
          if types.contains(name) || structs.contains(name) || pointers.contains(name) =>
        {
          Ok(())
        }
        ([name], []) => match ast::num::NumTy::from_name(name) {
          Some(ast::num::NumTy::Any | ast::num::NumTy::F16 | ast::num::NumTy::BF16) | None => {
            Err(to.to_string())
          }
          Some(_) => Ok(()),
        },
        ([name], inner) if name == "Ptr" => pointer(inner, types, structs, pointers),
        ([name], [TypeExpr::Named { path, args, .. }])
          if name == "Option" && path.len() == 1 && path[0] == "Ptr" =>
        {
          pointer(args, types, structs, pointers)
        }
        _ => Err(to.to_string()),
      }
    }
    let pointer = |args: &[TypeExpr]| pointer(args, types, structs, pointers);
    match named {
      Some((name, [])) if types.contains(name) => Ok(CType::Handle),
      // A C function pointer: an address, as a `Ptr` is.
      Some((name, [])) if pointers.contains(name) => Ok(CType::Ptr),
      Some(("Option", [inner])) if single(inner).is_some_and(|n| pointers.contains(&n)) => {
        Ok(CType::OptionalPtr)
      }
      Some((name, [])) if structs.contains(name) => Ok(CType::Struct),
      Some(("Buffer", [t])) if going_in => match single(t) {
        Some(name) if structs.contains(&name) => Ok(CType::Buffer),
        Some(name) => number(&name).map(|_| CType::Buffer).map_err(|why| {
          format!(
            "a `Buffer` is of numbers or of a `struct` of an `extern` block: {}",
            why
          )
        }),
        None => not("a `Buffer` is of numbers or of a `struct` of an `extern` block"),
      },
      Some(("Buffer", _)) if going_in => {
        not("a `Buffer` has one type: what it holds (`Buffer<u8>`)")
      }
      Some(("Buffer", _)) => not("a `Buffer` is the program's: C doesn't give one"),
      Some(("Ptr", args)) => pointer(args).map(|_| CType::Ptr),
      Some(("Option", [inner])) if single(inner).is_some_and(|n| types.contains(&n)) => {
        Ok(CType::OptionalHandle)
      }
      Some(("Option", [TypeExpr::Named { path, args, .. }]))
        if path.len() == 1 && path[0] == "Ptr" =>
      {
        pointer(args).map(|_| CType::OptionalPtr)
      }
      Some(("bytes", [])) if going_in => Ok(CType::Bytes),
      Some(("bytes", [])) => not("C doesn't say how many bytes it gives"),
      Some(("boolean", [])) => Ok(CType::Bool),
      Some(("string", [])) if going_in => Ok(CType::Str),
      Some(("string", [])) => Ok(CType::Text),
      // Coming back, NULL is `None`; going in, `None` is NULL.
      Some(("Option", [TypeExpr::Named { path, args, .. }]))
        if path.len() == 1 && path[0] == "string" && args.is_empty() =>
      {
        Ok(CType::OptionalText)
      }
      Some(("Option", _)) if going_in => {
        not("an `Option` given to C is of a `type`, a `Ptr` or a `string`, which can be NULL")
      }
      Some(("number", [])) => not("`number` has no width in C: write one (`i32`, `f64`, ...)"),
      Some((name, [])) => number(name).map(CType::Num),
      _ => not("C has no type to match it"),
    }
  }
}
