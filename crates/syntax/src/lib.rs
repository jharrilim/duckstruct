use lexer::token::TokenKind;
use num_derive::{FromPrimitive, ToPrimitive};
use num_traits::{FromPrimitive, ToPrimitive};
use rowan::Language;
pub use rowan::TextRange;
pub use rowan::TextSize;
pub use rowan::WalkEvent;

#[derive(Debug, Copy, Clone, PartialEq, FromPrimitive, ToPrimitive, Eq, PartialOrd, Ord, Hash)]
pub enum SyntaxKind {
  // Literals
  Whitespace,
  Function, // the keyword
  Boolean,  // true or false
  Struct,
  Enum,
  Trait,
  Impl,
  Let,
  If,
  Else,
  For,
  In,
  Where,
  Is,
  Match,
  Await,
  Sync,
  While,
  Break,
  Guard,
  Use,
  As,
  Pub,
  Mod,
  DoubleColon,
  Identifier,
  Number,
  Plus,
  Minus,
  Asterisk,
  ForwardSlash,
  Percent,
  Ampersand,
  Caret,
  Tilde,
  ShiftLeft,
  ShiftRight,
  DoubleEquals,
  LessThan,
  LessThanOrEqual,
  GreaterThan,
  GreaterThanOrEqual,
  And,
  Or,
  Bang,
  Question,
  NotEquals,
  Equals,
  FatArrow,
  Ellipsis,
  DotDot,
  DotDotEquals,
  /// `a..b` or `a..=b`.
  RangeExpression,
  LeftParenthesis,
  RightParenthesis,
  LeftBrace,
  RightBrace,
  LeftBracket,
  RightBracket,
  String,
  /// `b"..."`.
  Bytes,
  /// `re"..."`.
  Regex,
  StringStart,
  StringMiddle,
  StringEnd,
  /// `"text ${value} text"`.
  InterpolatedString,
  Comma,
  Colon,
  Semicolon,
  Pipe,
  Period,
  Comment,
  CommentEnd,
  Error,
  Root,
  /// Keyword in use paths: `use root::...` (project root). Distinct from Root (AST root).
  RootPath,

  // Statements
  LetStatement,
  StructStatement,
  EnumStatement,
  TypeParams,
  TypeParam,
  TypeArgs,
  EnumVariant,
  TraitStatement,
  TraitMethodSignature,
  ImplStatement,
  ImplMethod,
  UseStatement,
  UsePath,
  UseList,
  /// `name as other`, in a `use`'s list.
  UseItem,

  // Expressions
  PathExpression,
  InfixExpression,
  /// `x is Type`.
  IsExpression,
  /// `x as Type`: a number converted to another number type.
  CastExpression,
  /// `match subject { pattern => value, ... }`.
  MatchExpression,
  MatchSubject,
  MatchCase,
  /// A case's type (or `_`), and the name it binds, if any.
  MatchPattern,
  /// A case that's a literal (`0`, `"quit"`, `true`).
  MatchLiteral,
  /// A case's `where condition`.
  MatchGuard,
  ParenExpression,
  /// `(a, b)`, or `(a,)`.
  TupleExpression,
  UnaryExpression,
  ConditionalExpression,
  ConditionalPredicate,
  IfCondition,
  ElseCondition,
  VariableReference,
  AnonymousFunction,
  AnonymousFunctionExpression,
  NamedFunction,
  NamedFunctionExpression,
  FunctionCallExpression,
  BlockExpression,
  ArrayExpression,
  /// `[key: value, ...]`, or `[:]`.
  MapExpression,
  /// `key: value` in one.
  MapEntry,
  ObjectExpression,
  // Objects
  ObjectField,
  ObjectFieldKey,
  ObjectFieldValue,
  ObjectFieldAccessExpression,
  /// `xs[i]`.
  IndexExpression,
  StructLiteralExpression,
  /// `...base` in one: where the fields it leaves out come from.
  StructBase,
  // Loops
  ForExpression,
  ForPattern,
  ForInExpression,
  ForWhereCondition,
  ForBody,
  ForPipePattern,
  /// `||` in a `for` head: a fold with no starting value.
  ForFromFirst,
  /// `| acc_name , index_name |` before the for-body (fold parameters).
  ForFoldParams,
  /// `with let name = value { ... }`.
  WithExpression,
  /// The name, then the value after its `=`.
  WithName,
  WithValue,
  /// `while condition [|init| |state|] body`.
  WhileExpression,
  WhileCondition,
  /// `| init |`: the state's starting value.
  WhileInit,
  /// `| state |`: the state's name.
  WhileState,
  WhileBody,
  // Patterns
  Pattern,
  StructPattern,
  ArrayPattern,
  /// `(a, b)`, taking a tuple apart.
  TuplePattern,
  RestPattern,
  AwaitExpression,
  TryExpression,
  SyncExpression,
  BreakExpression,
  /// `let <pattern> = <value> else { <block> }`.
  LetElseStatement,
  /// `guard <condition> else { <block> }`.
  GuardStatement,
  /// `test "name" { <block> }`, the block an `AnonymousFunction`; or `test <call>`.
  TestStatement,
  /// `bench "name" { <block> }`, or `bench <call>`: as a test is.
  BenchStatement,
  LiteralPattern,
  /// A type, then a name or a pattern, as a part of a pattern
  /// (`error: FileError::NotFound { path }`): the part must have that type.
  TypedPattern,
  ArgumentList,
  // Type annotations (docs/design/type-annotations.md)
  /// `: Type` after a parameter, `let` pattern, function signature or struct field name.
  TypeAnnotation,
  /// `number`, `Point`, `shapes::Point`.
  NamedType,
  /// `[Type]`.
  ArrayType,
  /// `{ x: number, y: number }`.
  ShapeType,
  /// `x: number` inside a shape type.
  ShapeTypeField,
  /// `f(number, string): boolean`.
  FunctionType,
  /// `number | string`: two or more types.
  UnionType,
  /// `(Type)`, for grouping (`(f(): number) | string`).
  ParenType,
  /// `(A, B)`, or `(A,)`.
  TupleType,
  /// `x: number` inside `struct Name { ... }`.
  StructField,
  /// A parameter's default, `= value`, after its name and type.
  ParameterDefault,
  /// An argument given by its parameter's name: `name=value`.
  NamedArgument,
  /// The `opaque` of `opaque struct Name { ... }` (a name everywhere else).
  Opaque,
  /// `extern "c" { ... }` or `extern "c" from "library" { ... }`: foreign functions
  /// (docs/design/ffi.md). `extern` and `from` are names everywhere else.
  ExternBlock,
  /// `from "library"` in one.
  ExternFrom,
  /// `f name(params): Type`, perhaps `= "symbol"`, in an `extern` block.
  ExternFunction,
  /// `= "symbol"` after one: the C symbol, when it isn't the function's name.
  ExternSymbol,
  /// `type Name` in an `extern` block: a foreign pointer type, held as a checked handle.
  ExternType,
  /// `out` or `take` before a C function's parameter's type, or `type` before a type's name.
  ExternMode,
  /// `name: Type` or `let name: Type`, perhaps `= "itsName"`, in a type of an `extern "js"`
  /// block (docs/design/browser.md).
  ExternProperty,
  /// `"name" => Type` or `_ => Type` in a `type Name = match { ... }` of one.
  ExternCase,
  /// `?` after the name of a parameter that can be left out, in one.
  ExternOptional,
  /// `...` before the type of a parameter that takes any number of arguments, in one.
  ExternVariadic,
  /// `object.property = value`: setting a property of a browser object.
  SetStatement,
  /// `unsafe { ... }`: a block in which raw memory can be read.
  UnsafeExpression,
  /// `export` before `f name(...)`: a function C calls by its name.
  Export,
  /// `export type cname = Type`: a Duckstruct type C holds as a handle.
  ExportType,
}

impl From<SyntaxKind> for rowan::SyntaxKind {
  fn from(kind: SyntaxKind) -> Self {
    Self(kind as u16)
  }
}

impl From<TokenKind> for SyntaxKind {
  fn from(token_kind: TokenKind) -> Self {
    match token_kind {
      TokenKind::Whitespace => Self::Whitespace,
      TokenKind::Boolean => Self::Boolean,
      TokenKind::Function => Self::Function,
      TokenKind::Struct => Self::Struct,
      TokenKind::Enum => Self::Enum,
      TokenKind::Trait => Self::Trait,
      TokenKind::Impl => Self::Impl,
      TokenKind::Let => Self::Let,
      TokenKind::If => Self::If,
      TokenKind::Else => Self::Else,
      TokenKind::For => Self::For,
      TokenKind::In => Self::In,
      TokenKind::Where => Self::Where,
      TokenKind::Is => Self::Is,
      TokenKind::Match => Self::Match,
      TokenKind::Await => Self::Await,
      TokenKind::Sync => Self::Sync,
      TokenKind::While => Self::While,
      TokenKind::Break => Self::Break,
      TokenKind::Guard => Self::Guard,
      TokenKind::Use => Self::Use,
      TokenKind::As => Self::As,
      TokenKind::Pub => Self::Pub,
      TokenKind::Mod => Self::Mod,
      TokenKind::DoubleColon => Self::DoubleColon,
      TokenKind::Identifier => Self::Identifier,
      TokenKind::Number => Self::Number,
      TokenKind::Plus => Self::Plus,
      TokenKind::Minus => Self::Minus,
      TokenKind::Asterisk => Self::Asterisk,
      TokenKind::ForwardSlash => Self::ForwardSlash,
      TokenKind::Percent => Self::Percent,
      TokenKind::Ampersand => Self::Ampersand,
      TokenKind::Caret => Self::Caret,
      TokenKind::Tilde => Self::Tilde,
      TokenKind::ShiftLeft => Self::ShiftLeft,
      TokenKind::ShiftRight => Self::ShiftRight,
      TokenKind::DoubleEquals => Self::DoubleEquals,
      TokenKind::LessThan => Self::LessThan,
      TokenKind::LessThanOrEqual => Self::LessThanOrEqual,
      TokenKind::GreaterThan => Self::GreaterThan,
      TokenKind::GreaterThanOrEqual => Self::GreaterThanOrEqual,
      TokenKind::And => Self::And,
      TokenKind::Or => Self::Or,
      TokenKind::NotEquals => Self::NotEquals,
      TokenKind::Bang => Self::Bang,
      TokenKind::Question => Self::Question,
      TokenKind::Equals => Self::Equals,
      TokenKind::FatArrow => Self::FatArrow,
      TokenKind::Ellipsis => Self::Ellipsis,
      TokenKind::DotDot => Self::DotDot,
      TokenKind::DotDotEquals => Self::DotDotEquals,
      TokenKind::LeftParenthesis => Self::LeftParenthesis,
      TokenKind::RightParenthesis => Self::RightParenthesis,
      TokenKind::LeftBrace => Self::LeftBrace,
      TokenKind::RightBrace => Self::RightBrace,
      TokenKind::LeftBracket => Self::LeftBracket,
      TokenKind::RightBracket => Self::RightBracket,
      TokenKind::String => Self::String,
      TokenKind::Bytes => Self::Bytes,
      TokenKind::Regex => Self::Regex,
      TokenKind::StringStart => Self::StringStart,
      TokenKind::StringMiddle => Self::StringMiddle,
      TokenKind::StringEnd => Self::StringEnd,
      TokenKind::Comma => Self::Comma,
      TokenKind::Colon => Self::Colon,
      TokenKind::Semicolon => Self::Semicolon,
      TokenKind::Pipe => Self::Pipe,
      TokenKind::Root => Self::RootPath,
      TokenKind::Period => Self::Period,
      TokenKind::Comment => Self::Comment,
      TokenKind::CommentEnd => Self::CommentEnd,
      TokenKind::Error => Self::Error,
    }
  }
}

#[derive(Debug, Copy, Clone, Ord, PartialOrd, Eq, PartialEq, Hash)]
pub struct Duckstruct {}

impl Language for Duckstruct {
  type Kind = SyntaxKind;

  fn kind_from_raw(raw: rowan::SyntaxKind) -> Self::Kind {
    Self::Kind::from_u16(raw.0).unwrap()
  }

  fn kind_to_raw(kind: Self::Kind) -> rowan::SyntaxKind {
    rowan::SyntaxKind(kind.to_u16().unwrap())
  }
}

pub type SyntaxNode = rowan::SyntaxNode<Duckstruct>;
pub type SyntaxElement = rowan::SyntaxElement<Duckstruct>;
pub type SyntaxToken = rowan::SyntaxToken<Duckstruct>;
