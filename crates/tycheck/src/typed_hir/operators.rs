use std::fmt::Display;

/// A trait of the prelude's that gives a program's types an operator, and its method
/// (docs/design/operators.md).
pub type Operator = (&'static str, &'static str);

/// `-a`'s.
pub const NEGATE: Operator = ("Neg", "neg");

/// Every operator's.
pub const OPERATORS: &[Operator] = &[
  ("Add", "add"),
  ("Sub", "sub"),
  ("Mul", "mul"),
  ("Div", "div"),
  ("Rem", "rem"),
  NEGATE,
  ("Compare", "compare"),
];

#[derive(Debug, Clone)]
pub enum BinaryOp {
  Add,
  Sub,
  Mul,
  Div,
  Rem,

  BitAnd,
  BitOr,
  BitXor,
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

impl BinaryOp {
  /// The trait that gives a program's types this operator, and its method. `None` for those that
  /// are only the built-in types', and `==`, which every type has.
  pub fn operator(&self) -> Option<Operator> {
    Some(match self {
      BinaryOp::Add => ("Add", "add"),
      BinaryOp::Sub => ("Sub", "sub"),
      BinaryOp::Mul => ("Mul", "mul"),
      BinaryOp::Div => ("Div", "div"),
      BinaryOp::Rem => ("Rem", "rem"),
      op if op.compares_order() => ("Compare", "compare"),
      _ => return None,
    })
  }

  /// Whether it's `<`, `<=`, `>` or `>=`.
  pub fn compares_order(&self) -> bool {
    matches!(
      self,
      BinaryOp::Lt | BinaryOp::Lte | BinaryOp::Gt | BinaryOp::Gte
    )
  }
}

impl Display for BinaryOp {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      BinaryOp::Add => write!(f, "+"),
      BinaryOp::Sub => write!(f, "-"),
      BinaryOp::Mul => write!(f, "*"),
      BinaryOp::Div => write!(f, "/"),
      BinaryOp::Rem => write!(f, "%"),
      BinaryOp::BitAnd => write!(f, "&"),
      BinaryOp::BitOr => write!(f, "|"),
      BinaryOp::BitXor => write!(f, "^"),
      BinaryOp::Shl => write!(f, "<<"),
      BinaryOp::Shr => write!(f, ">>"),
      BinaryOp::Eq => write!(f, "==="),
      BinaryOp::Neq => write!(f, "!=="),
      BinaryOp::Lt => write!(f, "<"),
      BinaryOp::Lte => write!(f, "<="),
      BinaryOp::Gt => write!(f, ">"),
      BinaryOp::Gte => write!(f, ">="),
      BinaryOp::And => write!(f, "&&"),
      BinaryOp::Or => write!(f, "||"),
    }
  }
}

impl From<&hir::BinaryOp> for BinaryOp {
  fn from(op: &hir::BinaryOp) -> Self {
    match op {
      hir::BinaryOp::Add => Self::Add,
      hir::BinaryOp::Sub => Self::Sub,
      hir::BinaryOp::Mul => Self::Mul,
      hir::BinaryOp::Div => Self::Div,
      hir::BinaryOp::Rem => Self::Rem,
      hir::BinaryOp::BitAnd => Self::BitAnd,
      hir::BinaryOp::BitOr => Self::BitOr,
      hir::BinaryOp::BitXor => Self::BitXor,
      hir::BinaryOp::Shl => Self::Shl,
      hir::BinaryOp::Shr => Self::Shr,
      hir::BinaryOp::Eq => Self::Eq,
      hir::BinaryOp::Neq => Self::Neq,
      hir::BinaryOp::Lt => Self::Lt,
      hir::BinaryOp::Lte => Self::Lte,
      hir::BinaryOp::Gt => Self::Gt,
      hir::BinaryOp::Gte => Self::Gte,
      hir::BinaryOp::And => Self::And,
      hir::BinaryOp::Or => Self::Or,
    }
  }
}

#[derive(Debug, Clone)]
pub enum UnaryOp {
  Neg,
  Not,
  /// `~`: every bit of an integer flipped.
  BitNot,
  /// `...`, in a call: each of an array's elements as an argument. Only while it's checked: a
  /// call of the browser's has the array, and says that it's given so (`HostTypes::spread`).
  Spread,
}

impl From<&hir::UnaryOp> for UnaryOp {
  fn from(op: &hir::UnaryOp) -> Self {
    match op {
      hir::UnaryOp::Neg => Self::Neg,
      hir::UnaryOp::Not => Self::Not,
      hir::UnaryOp::BitNot => Self::BitNot,
      hir::UnaryOp::Spread => Self::Spread,
    }
  }
}

impl Display for UnaryOp {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      UnaryOp::Neg => write!(f, "-"),
      UnaryOp::Not => write!(f, "!"),
      UnaryOp::BitNot => write!(f, "~"),
      UnaryOp::Spread => write!(f, "..."),
    }
  }
}
