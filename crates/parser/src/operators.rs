#[derive(PartialEq)]
pub(crate) enum InfixOp {
  Add,
  Sub,
  Mul,
  Div,
  Rem,
  /// `&`, `|`, `^`, `<<` and `>>`, on integers.
  BitAnd,
  BitOr,
  BitXor,
  Shl,
  Shr,
  /// `xs[i]`.
  Index,
  Lt,
  Lte,
  Gt,
  Gte,
  Eq,
  Neq,
  /// `x is Type`: its right side is a type.
  Is,
  /// `x as Type`: its right side is a type.
  As,
  And,
  Or,
  LParen, // For function calls
  Dot,
  /// `x?`, postfix.
  Try,
  /// `a..b`, and `a..=b` with the end.
  Range,
  RangeInclusive,
}

impl InfixOp {
  /// A higher binding power essentially means that the operator has
  /// lower precedence. Binding power can be thought of as "how closely the
  /// operator binds to its operands". An especially useful notion in the context
  /// of parse trees. If you want an operator to bind more tightly to its operand,
  /// that means you want it to be more "nested" in the parse tree.
  pub fn binding_power(&self) -> (u8, u8) {
    match self {
      // `||` binds loosest, then `&&`, so `a == b && c == d` groups as
      // `(a == b) && (c == d)`.
      Self::Or => (1, 2),
      Self::And => (3, 4),
      Self::Eq | Self::Neq | Self::Is => (5, 6),
      Self::Lt | Self::Lte | Self::Gt | Self::Gte => (7, 8),
      // Looser than arithmetic, so `0..n - 1` is `0..(n - 1)`.
      Self::Range | Self::RangeInclusive => (9, 10),
      // Rust's order: tighter than comparisons, so `x & mask == 0` is `(x & mask) == 0`,
      // and looser than `+`, so `1 << n - 1` is `1 << (n - 1)`.
      Self::BitOr => (11, 12),
      Self::BitXor => (13, 14),
      Self::BitAnd => (15, 16),
      Self::Shl | Self::Shr => (17, 18),
      Self::Add | Self::Sub => (19, 20),
      Self::Mul | Self::Div | Self::Rem => (21, 22),
      // Tighter than arithmetic, looser than `-` and `!`: `-x as u8 * y` is
      // `((-x) as u8) * y`, as in Rust.
      Self::As => (22, 23),
      Self::LParen => (23, 23),
      Self::Dot | Self::Try | Self::Index => (24, 25),
    }
  }
}

pub(crate) enum PrefixOp {
  Neg,
  Not,
  /// `~x`.
  BitNot,
}

impl PrefixOp {
  pub fn binding_power(&self) -> ((), u8) {
    match self {
      Self::Not | Self::BitNot => ((), 23),
      // As a prefix, negation binds the highest, as it is considered a part of the number
      Self::Neg => ((), 23),
    }
  }
}
