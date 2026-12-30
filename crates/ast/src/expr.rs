use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken, TextRange};

use crate::{pat::Pat, stmt::FunctionDef, Stmt};

#[derive(Debug, Clone)]
pub enum Expr {
  BinaryExpr(BinaryExpr),
  NumberLit(Number),
  StringLit(Str),
  BytesLit(ByteStr),
  RegexLit(RegexLit),
  Interpolated(Interpolated),
  BooleanLit(Boolean),
  ParenExpr(ParenExpr),
  UnaryExpr(UnaryExpr),
  VariableRef(VariableRef),
  PathExpr(PathExpr),
  Function(Function),
  FunctionCall(FunctionCall),
  Block(Block),
  Array(Array),
  /// `(a, b)`.
  Tuple(Tuple),
  Map(Map),
  Object(Object),
  StructLiteral(StructLiteral),
  ObjectFieldAccess(ObjectFieldAccess),
  Index(Index),
  Range(Range),
  Conditional(Conditional),
  ForExpression(ForExpression),
  While(WhileExpression),
  With(WithExpression),
  Unsafe(UnsafeExpression),
  Is(IsExpr),
  Cast(CastExpr),
  Match(MatchExpr),
  Await(PrefixKeyword),
  Sync(PrefixKeyword),
  Try(TryExpr),
  Break(BreakExpr),
}

/// `break` or `break value`: ends the innermost `for` around it, giving it `value`.
#[derive(Debug, Clone)]
pub struct BreakExpr(SyntaxNode);

impl BreakExpr {
  pub fn value(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// The `break` keyword.
  pub fn keyword_span(&self) -> TextRange {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Break)
      .map(|t| t.text_range())
      .unwrap_or_else(|| crate::span_of(&self.0))
  }
}

/// `e?`: `e`'s value if it's a `Result::Ok` (an `Option::Some`), else its error returned.
#[derive(Debug, Clone)]
pub struct TryExpr(SyntaxNode);

impl TryExpr {
  pub fn expr(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// The `?`.
  pub fn question_span(&self) -> TextRange {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Question)
      .map(|t| t.text_range())
      .unwrap_or_else(|| crate::span_of(&self.0))
  }
}

/// `await e` or `sync e`, or the postfix `e.await`.
#[derive(Debug, Clone)]
pub struct PrefixKeyword(SyntaxNode);

impl PrefixKeyword {
  pub fn expr(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// The `await` or `sync` keyword.
  pub fn keyword_span(&self) -> TextRange {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| matches!(t.kind(), SyntaxKind::Await | SyntaxKind::Sync))
      .map(|t| t.text_range())
      .unwrap_or_else(|| crate::span_of(&self.0))
  }
}

impl Expr {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    let result = match node.kind() {
      SyntaxKind::InfixExpression => Self::BinaryExpr(BinaryExpr(node)),
      SyntaxKind::Number => Self::NumberLit(Number(node)),
      SyntaxKind::String => Self::StringLit(Str(node)),
      SyntaxKind::Bytes => Self::BytesLit(ByteStr(node)),
      SyntaxKind::Regex => Self::RegexLit(RegexLit(node)),
      SyntaxKind::InterpolatedString => Self::Interpolated(Interpolated(node)),
      SyntaxKind::Boolean => Self::BooleanLit(Boolean(node)),
      SyntaxKind::ParenExpression => Self::ParenExpr(ParenExpr(node)),
      SyntaxKind::UnaryExpression => Self::UnaryExpr(UnaryExpr(node)),
      SyntaxKind::AwaitExpression => Self::Await(PrefixKeyword(node)),
      SyntaxKind::SyncExpression => Self::Sync(PrefixKeyword(node)),
      SyntaxKind::TryExpression => Self::Try(TryExpr(node)),
      SyntaxKind::BreakExpression => Self::Break(BreakExpr(node)),
      SyntaxKind::VariableReference => Self::VariableRef(VariableRef(node)),
      SyntaxKind::PathExpression => Self::PathExpr(PathExpr(node)),
      SyntaxKind::AnonymousFunction => Self::Function(Function(node)),
      SyntaxKind::AnonymousFunctionExpression => Self::Function(Function(node)),
      SyntaxKind::NamedFunction => Self::Function(Function(node)),
      SyntaxKind::NamedFunctionExpression => Self::Function(Function(node)),
      SyntaxKind::FunctionCallExpression => Self::FunctionCall(FunctionCall::new(node)),
      SyntaxKind::BlockExpression => Self::Block(Block(node)),
      SyntaxKind::ArrayExpression => Self::Array(Array(node)),
      SyntaxKind::TupleExpression => Self::Tuple(Tuple(node)),
      SyntaxKind::MapExpression => Self::Map(Map(node)),
      SyntaxKind::ConditionalExpression => Self::Conditional(Conditional(node)),
      SyntaxKind::ObjectExpression => Self::Object(Object(node)),
      SyntaxKind::StructLiteralExpression => Self::StructLiteral(StructLiteral(node)),
      SyntaxKind::ObjectFieldAccessExpression => Self::ObjectFieldAccess(ObjectFieldAccess(node)),
      SyntaxKind::IndexExpression => Self::Index(Index(node)),
      SyntaxKind::RangeExpression => Self::Range(Range(node)),
      SyntaxKind::ForExpression => Self::ForExpression(ForExpression(node)),
      SyntaxKind::WhileExpression => Self::While(WhileExpression(node)),
      SyntaxKind::WithExpression => Self::With(WithExpression(node)),
      SyntaxKind::UnsafeExpression => Self::Unsafe(UnsafeExpression(node)),
      SyntaxKind::IsExpression => Self::Is(IsExpr(node)),
      SyntaxKind::CastExpression => Self::Cast(CastExpr(node)),
      SyntaxKind::MatchExpression => Self::Match(MatchExpr(node)),
      _ => return None,
    };

    Some(result)
  }

  pub fn span(&self) -> TextRange {
    match self {
      Self::BinaryExpr(expr) => expr.span(),
      Self::NumberLit(expr) => expr.span(),
      Self::StringLit(expr) => expr.span(),
      Self::BytesLit(expr) => expr.span(),
      Self::RegexLit(expr) => expr.span(),
      Self::Interpolated(expr) => expr.span(),
      Self::BooleanLit(expr) => expr.span(),
      Self::ParenExpr(expr) => expr.span(),
      Self::UnaryExpr(expr) => expr.span(),
      Self::VariableRef(expr) => expr.span(),
      Self::PathExpr(expr) => expr.span(),
      Self::Function(expr) => expr.span(),
      Self::FunctionCall(expr) => expr.span(),
      Self::Block(expr) => expr.span(),
      Self::Array(expr) => expr.span(),
      Self::Tuple(expr) => expr.span(),
      Self::Map(expr) => expr.span(),
      Self::Object(expr) => expr.span(),
      Self::StructLiteral(expr) => expr.span(),
      Self::ObjectFieldAccess(expr) => expr.span(),
      Self::Index(expr) => expr.span(),
      Self::Range(expr) => expr.span(),
      Self::Conditional(expr) => expr.span(),
      Self::ForExpression(expr) => expr.span(),
      Self::While(expr) => expr.span(),
      Self::With(expr) => expr.span(),
      Self::Unsafe(expr) => expr.span(),
      Self::Is(expr) => crate::span_of(&expr.0),
      Self::Cast(expr) => crate::span_of(&expr.0),
      Self::Match(expr) => crate::span_of(&expr.0),
      Self::Await(expr) | Self::Sync(expr) => expr.span(),
      Self::Try(expr) => expr.span(),
      Self::Break(expr) => expr.span(),
    }
  }
}

/// `match subject { case, ... }`.
#[derive(Debug, Clone)]
pub struct MatchExpr(SyntaxNode);

impl MatchExpr {
  pub fn subject(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::MatchSubject)?
      .children()
      .find_map(Expr::cast)
  }

  pub fn cases(&self) -> impl Iterator<Item = MatchCase> {
    self
      .0
      .children()
      .filter(|n| n.kind() == SyntaxKind::MatchCase)
      .map(MatchCase)
  }

  /// `match` and its subject (`match r`), without the cases.
  pub fn head_span(&self) -> TextRange {
    let start = crate::span_of(&self.0).start();
    match self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::MatchSubject)
    {
      Some(subject) => TextRange::new(start, subject.text_range().end()),
      None => crate::span_of(&self.0),
    }
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// The values of the literal pattern in `node`, a `match` case or a `let ... else`.
pub(crate) fn literal_values(node: &SyntaxNode) -> Vec<Expr> {
  node
    .children()
    .find(|n| n.kind() == SyntaxKind::MatchLiteral)
    .map(|n| n.children().filter_map(Expr::cast).collect())
    .unwrap_or_default()
}

/// `Type name => value` in a `match`.
#[derive(Debug, Clone)]
pub struct MatchCase(SyntaxNode);

impl MatchCase {
  fn pattern(&self) -> Option<SyntaxNode> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::MatchPattern)
  }

  /// The case's type; `_` is a named type the HIR treats as matching anything.
  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self
      .pattern()?
      .children()
      .find_map(crate::ty::TypeExpr::cast)
  }

  /// The pattern taking the matched value apart (`Point { x, y }`, `[a, b]`), if any.
  pub fn destructure(&self) -> Option<crate::pat::Pat> {
    self.pattern()?.children().find_map(crate::pat::Pat::cast)
  }

  /// The name the case binds the matched value to, if any.
  pub fn binding(&self) -> Option<SyntaxToken> {
    self
      .pattern()?
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
  }

  /// A literal case's values (`0`, `"quit" | "q"`), any of which matches; none for any other.
  pub fn literals(&self) -> Vec<Expr> {
    literal_values(&self.0)
  }

  /// The condition after `where`, if any.
  pub fn guard(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|n| n.kind() == SyntaxKind::MatchGuard)?
      .children()
      .find_map(Expr::cast)
  }

  pub fn body(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `subject is Type`.
#[derive(Debug, Clone)]
pub struct IsExpr(SyntaxNode);

impl IsExpr {
  pub fn subject(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self.0.children().find_map(crate::ty::TypeExpr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `value as Type`: a number as another number type.
#[derive(Debug, Clone)]
pub struct CastExpr(SyntaxNode);

impl CastExpr {
  pub fn value(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self.0.children().find_map(crate::ty::TypeExpr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct BinaryExpr(SyntaxNode);
impl BinaryExpr {
  /// Both sides, each as a reference to a variable that stands for it.
  pub fn operand_refs(&self) -> Option<(VariableRef, VariableRef)> {
    let mut sides = self
      .0
      .children()
      .filter(|c| Expr::cast(c.clone()).is_some())
      .map(VariableRef);
    Some((sides.next()?, sides.next()?))
  }

  /// The call of the method that gives the left side's type this operator, with the right side as
  /// its argument: `a + b` as `a.add(b)`.
  pub fn as_call(&self) -> FunctionCall {
    FunctionCall {
      node: self.0.clone(),
      in_order: Some(self.rhs().into_iter().collect()),
    }
  }

  pub fn lhs(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn rhs(&self) -> Option<Expr> {
    self.0.children().filter_map(Expr::cast).nth(1)
  }

  #[rustfmt::skip] // rustfmt makes the matches ugly
  pub fn op(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| {
        matches!(
          token.kind(),
          | SyntaxKind::Plus
          | SyntaxKind::Minus
          | SyntaxKind::Asterisk
          | SyntaxKind::ForwardSlash
          | SyntaxKind::Percent
          | SyntaxKind::Ampersand
          | SyntaxKind::Pipe
          | SyntaxKind::Caret
          | SyntaxKind::ShiftLeft
          | SyntaxKind::ShiftRight
          | SyntaxKind::DoubleEquals
          | SyntaxKind::NotEquals
          | SyntaxKind::LessThan
          | SyntaxKind::GreaterThan
          | SyntaxKind::LessThanOrEqual
          | SyntaxKind::GreaterThanOrEqual
          | SyntaxKind::And
          | SyntaxKind::Or
        )
      })
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct Number(SyntaxNode);
impl Number {
  /// The literal's value and type: its suffix's (`255u8`), or a flexible integer or
  /// decimal without one. What's wrong when the suffix isn't a type or the value doesn't
  /// fit it.
  pub fn parse(&self) -> Result<(crate::num::Num, crate::num::NumTy), crate::num::NumProblem> {
    crate::num::parse_literal(self.0.first_token().unwrap().text())
  }

  /// The literal's value without its suffix, negated, when a `-` is in front of it: what
  /// may make it fit its type (`-128i8`, `-0x80i8`).
  pub fn negated_value(&self) -> Option<i128> {
    let parent = self.0.parent()?;
    let minus = parent.kind() == SyntaxKind::UnaryExpression
      && UnaryExpr(parent).op().map(|t| t.kind()) == Some(SyntaxKind::Minus);
    let text = self.0.first_token()?.text().to_string();
    minus
      .then(|| crate::num::literal_magnitude(&text))
      .flatten()
      .map(|v| -v)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `re"..."`, a regex literal.
#[derive(Debug, Clone)]
pub struct RegexLit(SyntaxNode);

impl RegexLit {
  /// The pattern: the text between `re"` and `"`, as it's written but for `\"`, which is
  /// a `"` (where the `\` isn't itself after a `\`). Each of its characters' range in the
  /// file comes with it, for errors in it.
  pub fn pattern(&self) -> (String, Vec<TextRange>) {
    let token = self.0.first_token().unwrap();
    let start = token.text_range().start() + syntax::TextSize::from(3);
    let inner = token
      .text()
      .strip_prefix("re\"")
      .unwrap()
      .strip_suffix('"')
      .unwrap_or_default();
    let at = |from: usize, len: usize| {
      let from = start + syntax::TextSize::try_from(from).unwrap();
      TextRange::at(from, syntax::TextSize::try_from(len).unwrap())
    };
    let mut pattern = String::with_capacity(inner.len());
    let mut spans = Vec::with_capacity(inner.len());
    let mut chars = inner.char_indices().peekable();
    while let Some((i, c)) = chars.next() {
      // A `\` and the character after it go together, as the lexer reads them: in
      // `\\\"`, the `\"` is the quote.
      if c == '\\' {
        match chars.next() {
          Some((_, '"')) => {
            pattern.push('"');
            spans.push(at(i, 2));
          }
          Some((j, e)) => {
            pattern.push('\\');
            spans.push(at(i, 1));
            pattern.push(e);
            spans.push(at(j, e.len_utf8()));
          }
          None => {
            pattern.push('\\');
            spans.push(at(i, 1));
          }
        }
      } else {
        pattern.push(c);
        spans.push(at(i, c.len_utf8()));
      }
    }
    (pattern, spans)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `b"..."`, a byte literal.
#[derive(Debug, Clone)]
pub struct ByteStr(SyntaxNode);

/// What's wrong in a byte literal, and where: the range of the part, in the file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ByteProblem {
  pub span: TextRange,
  pub reason: ByteProblemKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ByteProblemKind {
  /// `\x` without two hex digits after it.
  BadHex,
  /// An escape a byte literal doesn't have (`\q`).
  UnknownEscape(char),
  /// `${`: a value can't go in a byte literal.
  Value,
}

impl ByteStr {
  /// The bytes: the text between `b"` and `"`, each character as its UTF-8 bytes, with
  /// the escapes `\n`, `\t`, `\r`, `\0`, `\\`, `\"`, `\$` and `\xNN` (two hex digits, any
  /// byte) replaced. Any other escape, a bad `\x`, or a `${`, is the first problem found.
  pub fn parse(&self) -> Result<Vec<u8>, ByteProblem> {
    let token = self.0.first_token().unwrap();
    let start = token.text_range().start() + syntax::TextSize::from(2);
    let inner = token
      .text()
      .strip_prefix("b\"")
      .unwrap()
      .strip_suffix('"')
      .unwrap_or_default();
    let at = |from: usize, len: usize| {
      let from = start + syntax::TextSize::try_from(from).unwrap();
      TextRange::at(from, syntax::TextSize::try_from(len).unwrap())
    };
    let mut out = Vec::with_capacity(inner.len());
    let mut chars = inner.char_indices().peekable();
    while let Some((i, c)) = chars.next() {
      match c {
        '$' if chars.peek().map(|(_, c)| *c) == Some('{') => {
          return Err(ByteProblem {
            span: at(i, 2),
            reason: ByteProblemKind::Value,
          });
        }
        '\\' => {
          let Some((_, e)) = chars.next() else {
            break;
          };
          match e {
            'n' => out.push(b'\n'),
            't' => out.push(b'\t'),
            'r' => out.push(b'\r'),
            '0' => out.push(0),
            '\\' | '"' | '$' => out.push(e as u8),
            'x' => {
              let hex: String = inner[i + 2..].chars().take(2).collect();
              match (hex.len() == 2)
                .then(|| u8::from_str_radix(&hex, 16).ok())
                .flatten()
              {
                Some(b) => {
                  out.push(b);
                  chars.next();
                  chars.next();
                }
                None => {
                  return Err(ByteProblem {
                    span: at(i, 2 + hex.len()),
                    reason: ByteProblemKind::BadHex,
                  })
                }
              }
            }
            other => {
              return Err(ByteProblem {
                span: at(i, 1 + other.len_utf8()),
                reason: ByteProblemKind::UnknownEscape(other),
              })
            }
          }
        }
        c => {
          let mut buf = [0; 4];
          out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
        }
      }
    }
    Ok(out)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct Str(SyntaxNode);
impl Str {
  /// The string's value: the text between the quotes, with its escapes replaced (see
  /// [`unescape`]), or the first escape that isn't one.
  pub fn parse(&self) -> Result<String, StrProblem> {
    let token = self.0.first_token().unwrap();
    let start = token.text_range().start() + syntax::TextSize::from(1);
    let inner = token.text().strip_prefix('"').unwrap();
    unescape_at(inner.strip_suffix('"').unwrap_or(inner), start)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// What's wrong in a string's text, and where: the range of the escape, in the file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StrProblem {
  pub span: TextRange,
  pub reason: StrProblemKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StrProblemKind {
  /// `\x` without two hex digits after it.
  BadHex,
  /// `\x80` to `\xff`: not a character on its own in UTF-8 (the byte it gives).
  HexNotAscii(u8),
  /// `\u` without `{`, one to six hex digits, and `}` after it.
  BadUnicode,
  /// `\u{d800}` or `\u{110000}`: a number that isn't a Unicode scalar value.
  NotAChar(u32),
  /// An escape a string doesn't have (`\q`).
  UnknownEscape(char),
}

/// A string's text with its escapes replaced:
///
/// | escape | character |
/// |---|---|
/// | `\n`, `\t`, `\r` | newline, tab, carriage return |
/// | `\0` | NUL (U+0000) |
/// | `\\`, `\"`, `\$` | `\`, `"`, `$` (`\${` is text, not a value) |
/// | `\xNN` | the character U+00NN, from `\x00` to `\x7f` (ASCII) |
/// | `\u{N}` | the character U+N, one to six hex digits, any Unicode scalar value |
///
/// Any other escape is an error, the first one found: positions are byte offsets into
/// `inner`. (A byte literal's escapes are the same but for `\u`, with `\xNN` up to `\xff`:
/// see [`ByteStr::parse`].)
pub fn unescape(inner: &str) -> Result<String, StrProblem> {
  unescape_at(inner, syntax::TextSize::from(0))
}

/// [`unescape`] for text starting at `start` in the file, so a problem's span is the file's.
pub fn unescape_at(inner: &str, start: syntax::TextSize) -> Result<String, StrProblem> {
  let at = |from: usize, len: usize| {
    let from = start + syntax::TextSize::try_from(from).unwrap();
    TextRange::at(from, syntax::TextSize::try_from(len).unwrap())
  };
  let hex_digits = |from: usize, most: usize| -> &str {
    let rest = &inner[from..];
    let n = rest
      .bytes()
      .take(most)
      .take_while(u8::is_ascii_hexdigit)
      .count();
    &rest[..n]
  };
  let mut out = String::with_capacity(inner.len());
  let mut chars = inner.char_indices();
  while let Some((i, c)) = chars.next() {
    if c != '\\' {
      out.push(c);
      continue;
    }
    // A backslash at the very end can only be one the lexer read past (an unclosed
    // string), which is reported as that.
    let Some((_, e)) = chars.next() else {
      break;
    };
    match e {
      'n' => out.push('\n'),
      't' => out.push('\t'),
      'r' => out.push('\r'),
      '0' => out.push('\0'),
      '\\' | '"' | '$' => out.push(e),
      'x' => {
        let hex = hex_digits(i + 2, 2);
        if hex.len() != 2 {
          return Err(StrProblem {
            span: at(i, 2 + hex.len()),
            reason: StrProblemKind::BadHex,
          });
        }
        let b = u8::from_str_radix(hex, 16).unwrap();
        if b > 0x7f {
          return Err(StrProblem {
            span: at(i, 4),
            reason: StrProblemKind::HexNotAscii(b),
          });
        }
        out.push(b as char);
        chars.next();
        chars.next();
      }
      'u' => {
        let bad = |len| StrProblem {
          span: at(i, len),
          reason: StrProblemKind::BadUnicode,
        };
        if !inner[i + 2..].starts_with('{') {
          return Err(bad(2));
        }
        let hex = hex_digits(i + 3, 6);
        if hex.is_empty() || !inner[i + 3 + hex.len()..].starts_with('}') {
          return Err(bad(3 + hex.len()));
        }
        let n = u32::from_str_radix(hex, 16).unwrap();
        let Some(ch) = char::from_u32(n) else {
          return Err(StrProblem {
            span: at(i, 4 + hex.len()),
            reason: StrProblemKind::NotAChar(n),
          });
        };
        out.push(ch);
        // `{`, the digits and `}`: all ASCII, one char each.
        for _ in 0..hex.len() + 2 {
          chars.next();
        }
      }
      other => {
        return Err(StrProblem {
          span: at(i, 1 + other.len_utf8()),
          reason: StrProblemKind::UnknownEscape(other),
        })
      }
    }
  }
  Ok(out)
}

/// `"text ${value} text"`: a string with values in it.
#[derive(Debug, Clone)]
pub struct Interpolated(SyntaxNode);

/// A piece of an [`Interpolated`] string.
#[derive(Debug, Clone)]
pub enum Part {
  /// Text, with its escapes replaced.
  Text(String),
  /// A `${value}`; `None` for `${}`, a syntax error.
  Value(Option<Expr>),
}

impl Interpolated {
  /// The text and values in order, and the first bad escape in each piece of text (a
  /// piece with one is left out). Empty text is left out.
  pub fn parts(&self) -> (Vec<Part>, Vec<StrProblem>) {
    let mut parts = Vec::new();
    let mut problems = Vec::new();
    // Whether a `${` has been met that no value has filled yet.
    let mut awaiting = false;
    for child in self.0.children_with_tokens() {
      match child {
        SyntaxElement::Token(t) => {
          let text = t.text();
          let inner = match t.kind() {
            SyntaxKind::StringStart => text.strip_prefix('"').and_then(|s| s.strip_suffix("${")),
            SyntaxKind::StringMiddle => text.strip_prefix('}').and_then(|s| s.strip_suffix("${")),
            SyntaxKind::StringEnd => text.strip_prefix('}').and_then(|s| s.strip_suffix('"')),
            _ => continue,
          };
          if awaiting {
            parts.push(Part::Value(None));
          }
          awaiting = t.kind() != SyntaxKind::StringEnd;
          // Each piece starts with one character before its text: `"` or `}`.
          let start = t.text_range().start() + syntax::TextSize::from(1);
          match unescape_at(inner.unwrap_or(""), start) {
            Ok(inner) if !inner.is_empty() => parts.push(Part::Text(inner)),
            Ok(_) => {}
            Err(problem) => problems.push(problem),
          }
        }
        SyntaxElement::Node(n) => {
          if let Some(e) = Expr::cast(n) {
            if awaiting {
              parts.push(Part::Value(Some(e)));
              awaiting = false;
            }
          }
        }
      }
    }
    if awaiting {
      parts.push(Part::Value(None));
    }
    (parts, problems)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct Boolean(SyntaxNode);
impl Boolean {
  pub fn parse(&self) -> bool {
    self.0.first_token().unwrap().text().parse().unwrap()
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct ParenExpr(SyntaxNode);
impl ParenExpr {
  pub fn expr(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct UnaryExpr(SyntaxNode);
impl UnaryExpr {
  /// The call of the method that gives the value's type this operator: `-a` as `a.neg()`.
  pub fn as_call(&self) -> FunctionCall {
    FunctionCall {
      node: self.0.clone(),
      in_order: Some(Vec::new()),
    }
  }

  pub fn expr(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn op(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| {
        matches!(
          token.kind(),
          SyntaxKind::Minus | SyntaxKind::Bang | SyntaxKind::Tilde | SyntaxKind::Ellipsis
        )
      })
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct VariableRef(SyntaxNode);
impl VariableRef {
  /// A function without parameters written where it is, that stands for it.
  pub fn as_function(&self) -> Function {
    Function(self.0.clone())
  }

  /// The same, a call without arguments.
  pub fn as_call(&self) -> FunctionCall {
    FunctionCall::new(self.0.clone())
  }

  pub fn name(&self) -> String {
    // First token should be Identifier
    self.0.first_token().unwrap().text().to_string()
  }

  pub fn name_token(&self) -> SyntaxToken {
    self.0.first_token().unwrap()
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct PathExpr(SyntaxNode);
impl PathExpr {
  /// Path segments (e.g. `foo::bar::baz` => `["foo", "bar", "baz"]`).
  pub fn segments(&self) -> Vec<String> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|t| t.kind() == SyntaxKind::Identifier)
      .map(|t| t.text().to_string())
      .collect()
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  /// Last path segment identifier (e.g. `bar` in `foo::bar`).
  pub fn last_ident_token(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|t| t.kind() == SyntaxKind::Identifier)
      .last()
  }
}

#[derive(Debug, Clone)]
pub struct Function(pub(crate) SyntaxNode);
impl Function {
  /// Whether there's an `await` in it, or in a function made in it.
  pub fn awaits(&self) -> bool {
    let mut parts = self.0.descendants();
    parts.any(|part| part.kind() == SyntaxKind::AwaitExpression)
  }

  /// Where it's written, in terms that stay the same when other parts of its file change:
  /// a named function by its name, after where that's written (`/hello`, or
  /// `impl Show for Point/show` for a method); any other by where it's written and how many
  /// functions come before it there (`/hello#0` for the first lambda in `hello`). In a
  /// top-level statement that's not a function, an impl or a trait, the statement's text
  /// stands for where.
  pub fn place(&self) -> String {
    place_of(&self.0)
  }

  /// Each parameter's default, lined up with `params`.
  pub fn param_defaults(&self) -> Vec<Option<crate::ty::ParameterDefault>> {
    crate::ty::param_defaults(&self.0)
  }

  /// Each parameter's annotated type, lined up with [`Function::params`].
  pub fn param_types(&self) -> Vec<Option<crate::ty::TypeExpr>> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ArgumentList)
      .map(|list| crate::ty::param_types(&list))
      .unwrap_or_default()
  }

  /// Its type parameters and their bounds: `f show<T: Display, U>(...)`.
  pub fn type_params(&self) -> Vec<(String, Option<String>)> {
    crate::ty::type_params_with_bounds(&self.0)
  }

  /// Where each type parameter's bound is written, lined up with `type_params`.
  pub fn type_param_bound_spans(&self) -> Vec<Option<TextRange>> {
    crate::ty::type_param_bound_spans(&self.0)
  }

  /// The annotated return type: `f(x): number = ...`.
  pub fn return_type(&self) -> Option<crate::ty::TypeExpr> {
    crate::ty::annotation_of(&self.0)
  }

  /// Each parameter's mode (`out`), lined up with its parameters, and where.
  pub fn param_modes(&self) -> Vec<Option<(String, TextRange)>> {
    crate::stmt::param_modes(&self.0)
  }

  /// Whether it's `export f ...`: a function C calls by its name.
  pub fn is_export(&self) -> bool {
    self.0.children().any(|n| n.kind() == SyntaxKind::Export)
  }

  pub fn name(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|token| token.kind() == SyntaxKind::Identifier)
  }

  /// Where each parameter starts: its name, or its pattern's bracket.
  pub fn params(&self) -> impl Iterator<Item = SyntaxToken> {
    crate::ty::parameters(&self.0).filter_map(|p| p.first_token())
  }

  /// The parameters' names, those of patterns hidden ones.
  pub fn param_names(&self) -> Vec<String> {
    crate::ty::param_names(&self.0)
  }

  /// Every name its parameters bind, those in patterns too, and where each is written.
  pub fn param_idents(&self) -> Vec<crate::pat::Ident> {
    crate::ty::parameters(&self.0)
      .flat_map(|node| match crate::Pat::cast(node.clone()) {
        Some(pattern) => pattern.names(),
        None => {
          let name = node.first_token();
          name.iter().map(crate::pat::Ident::new).collect()
        }
      })
      .collect()
  }

  /// The names of [`Function::param_idents`].
  pub fn bound_names(&self) -> Vec<String> {
    self.param_idents().into_iter().map(|n| n.name).collect()
  }

  /// The parameters that are patterns, with their hidden names and where they are.
  pub fn param_patterns(&self) -> Vec<(String, crate::Pat, TextRange)> {
    let names = self.param_names();
    crate::ty::parameters(&self.0)
      .zip(names)
      .filter_map(|(node, name)| {
        let span = crate::span_of(&node);
        Some((name, crate::Pat::cast(node)?, span))
      })
      .collect()
  }

  /// Every name written in it: those it uses, and its own.
  pub fn identifiers(&self) -> impl Iterator<Item = SyntaxToken> {
    self
      .0
      .descendants_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|token| token.kind() == SyntaxKind::Identifier)
  }

  pub fn body(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

impl From<FunctionDef> for Function {
  fn from(function_def: FunctionDef) -> Self {
    Self(function_def.0)
  }
}

#[derive(Debug, Clone)]
pub struct FunctionCall {
  node: SyntaxNode,
  /// For a call whose arguments were put in its parameters' order: each one's expression,
  /// or the call itself for a parameter left to its default.
  in_order: Option<Vec<Expr>>,
}

/// A call's argument as written: `value`, or `name=value`.
#[derive(Debug, Clone)]
pub struct Argument {
  pub name: Option<SyntaxToken>,
  pub value: Option<Expr>,
  pub span: TextRange,
}

impl FunctionCall {
  pub(crate) fn new(node: SyntaxNode) -> Self {
    Self {
      node,
      in_order: None,
    }
  }

  /// The call with its arguments in its parameters' order, for checking them: `at` gives
  /// each parameter's argument by its place as written, or `None` for a default.
  pub fn reordered(&self, at: &[Option<usize>]) -> Self {
    let written: Vec<Expr> = self.args().collect();
    let in_order = at
      .iter()
      .map(|i| {
        i.and_then(|i| written.get(i).cloned())
          .unwrap_or_else(|| Expr::FunctionCall(Self::new(self.node.clone())))
      })
      .collect();
    Self {
      node: self.node.clone(),
      in_order: Some(in_order),
    }
  }

  /// A reference to a variable that stands for the call.
  pub fn as_reference(&self) -> VariableRef {
    VariableRef(self.node.clone())
  }

  /// The first argument as it's written, on one line.
  pub fn first_argument_text(&self) -> String {
    let first = self.arguments().into_iter().next().map(|a| a.span);
    let Some(span) = first else {
      return String::new();
    };
    let start = self.node.text_range().start();
    let text = self.node.text().slice(span - start).to_string();
    let joined = text.split_whitespace().collect::<Vec<_>>().join(" ");
    // A chain of calls written with each on its own line.
    let mut lines = text.lines().skip(1).map(str::trim_start);
    if lines.all(|l| l.starts_with('.')) {
      return joined.replace(" .", ".");
    }
    joined
  }

  pub fn func(&self) -> Option<Expr> {
    self.node.children().find_map(Expr::cast)
  }

  /// The arguments' expressions, those given by name among them.
  pub fn args(&self) -> impl Iterator<Item = Expr> {
    self
      .in_order
      .clone()
      .unwrap_or_else(|| {
        self
          .arguments()
          .into_iter()
          .filter_map(|a| a.value)
          .collect()
      })
      .into_iter()
  }

  /// The arguments as written, with their names.
  pub fn arguments(&self) -> Vec<Argument> {
    self
      .node
      .children()
      .find(|t| t.kind() == SyntaxKind::ArgumentList)
      .into_iter()
      .flat_map(|list| list.children())
      .filter_map(|child| {
        let span = child.text_range();
        if child.kind() != SyntaxKind::NamedArgument {
          return Expr::cast(child).map(|value| Argument {
            name: None,
            value: Some(value),
            span,
          });
        }
        Some(Argument {
          name: child
            .children_with_tokens()
            .filter_map(SyntaxElement::into_token)
            .find(|t| t.kind() == SyntaxKind::Identifier),
          value: child.children().find_map(Expr::cast),
          span,
        })
      })
      .collect()
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.node)
  }
}

#[derive(Debug, Clone)]
pub struct Block(SyntaxNode);
impl Block {
  pub fn stmts(&self) -> impl Iterator<Item = Stmt> {
    self.0.children().filter_map(Stmt::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct Array(SyntaxNode);
impl Array {
  pub fn elements(&self) -> impl Iterator<Item = Expr> {
    self.0.children().filter_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `(a, b)`, or `(a,)`: a tuple's elements, in order.
#[derive(Debug, Clone)]
pub struct Tuple(SyntaxNode);
impl Tuple {
  pub fn elements(&self) -> impl Iterator<Item = Expr> {
    self.0.children().filter_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `[key: value, ...]`, or `[:]` with no entries.
#[derive(Debug, Clone)]
pub struct Map(SyntaxNode);
impl Map {
  /// Each entry's key and value: `None` where a syntax error left one out.
  pub fn entries(&self) -> impl Iterator<Item = (Option<Expr>, Option<Expr>)> {
    self
      .0
      .children()
      .filter(|n| n.kind() == SyntaxKind::MapEntry)
      .map(|entry| {
        let mut parts = entry.children().filter_map(Expr::cast);
        (parts.next(), parts.next())
      })
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone)]
pub struct Conditional(SyntaxNode);
impl Conditional {
  pub fn predicate(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|t| t.kind() == SyntaxKind::ConditionalPredicate)
      .and_then(|t| t.first_child())
      .and_then(Expr::cast)
  }

  pub fn then_branch(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|t| t.kind() == SyntaxKind::IfCondition)
      .and_then(|t| t.first_child())
      .and_then(Expr::cast)
  }

  pub fn else_branch(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|t| t.kind() == SyntaxKind::ElseCondition)
      .and_then(|t| t.first_child())
      .and_then(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// A field's name: its key (`x: 1`), or for a shorthand field (`{ x, }`) the name of the
/// variable that is its value.
fn object_field_key(field: &SyntaxNode) -> String {
  field
    .children()
    .find(|c| c.kind() == SyntaxKind::ObjectFieldKey)
    .or_else(|| {
      field
        .children()
        .find(|c| c.kind() == SyntaxKind::ObjectFieldValue)
        .and_then(|v| v.first_child())
    })
    .and_then(|n| n.first_token())
    .map(|t| t.text().to_string())
    .unwrap_or_default()
}

/// The `base` of a `...base` in a struct literal or an object.
fn base_of(literal: &SyntaxNode) -> Option<Expr> {
  let base = literal
    .children()
    .find(|c| c.kind() == SyntaxKind::StructBase)?;
  base.children().find_map(Expr::cast)
}

/// `TypeName { field: expr, ... }` struct construction, or `TypeName { ...base, field: expr }`:
/// `base` with those fields replaced.
#[derive(Debug, Clone)]
pub struct StructLiteral(pub(crate) SyntaxNode);
impl StructLiteral {
  pub fn type_expr(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn fields(&self) -> impl Iterator<Item = (String, Option<Expr>)> + '_ {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::ObjectField)
      .map(|c| (Self::field_key(&c), Self::field_value(&c)))
  }

  /// What gives the fields it leaves out: `p` in `Point { ...p, x: 1 }`.
  pub fn base(&self) -> Option<Expr> {
    base_of(&self.0)
  }

  /// The literal read as a call without arguments, for the calls that give the fields it
  /// leaves out their defaults.
  pub fn as_call(&self) -> FunctionCall {
    FunctionCall::new(self.0.clone())
  }

  fn field_key(field_node: &SyntaxNode) -> String {
    object_field_key(field_node)
  }

  fn field_value(field_node: &SyntaxNode) -> Option<Expr> {
    field_node
      .children()
      .find(|c| c.kind() == SyntaxKind::ObjectFieldValue)
      .and_then(|c| c.first_child())
      .and_then(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// Anonymous object literal: `{ key: expr, ... }`.
#[derive(Debug, Clone)]
pub struct Object(SyntaxNode);
impl Object {
  /// What gives the fields it leaves out: `p` in `{ ...p, x: 1 }`.
  pub fn base(&self) -> Option<Expr> {
    base_of(&self.0)
  }

  pub fn fields(&self) -> impl Iterator<Item = (String, Option<Expr>)> + '_ {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::ObjectField)
      .map(|c| {
        let key = self.key(&c);
        let value = self.value(&c);
        (key, value)
      })
  }

  fn key(&self, object_field_node: &SyntaxNode) -> String {
    object_field_key(object_field_node)
  }

  fn value(&self, object_field_node: &SyntaxNode) -> Option<Expr> {
    object_field_node
      .children()
      .find(|c| c.kind() == SyntaxKind::ObjectFieldValue)
      .and_then(|c| c.first_child())
      .and_then(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// ObjectFieldAccessExpression@0..3
///   VariableReference@0..1
///     Identifier@0..1 "x"
///    Period@1..2 "."
///    ObjectFieldKey@2..3
///      Identifier@2..3 "y"
#[derive(Debug, Clone)]
pub struct ObjectFieldAccess(SyntaxNode);
impl ObjectFieldAccess {
  pub fn object(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  pub fn field(&self) -> String {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ObjectFieldKey)
      .unwrap()
      .first_token()
      .unwrap()
      .text()
      .to_string()
  }

  /// For a property that's set, `object.field = value`: that as a call given `value`.
  pub fn set_as_call(&self) -> FunctionCall {
    let node = self.0.parent().unwrap_or_else(|| self.0.clone());
    let value = node.children().filter_map(Expr::cast).last();
    FunctionCall {
      node,
      in_order: Some(value.into_iter().collect()),
    }
  }

  /// Where the field's (or method's) name is written: `area` in `c.area()`.
  pub fn field_span(&self) -> Option<TextRange> {
    let key = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ObjectFieldKey)?;
    Some(key.first_token()?.text_range())
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `a..b` (up to `b`) or `a..=b` (up to and including it).
#[derive(Debug, Clone)]
pub struct Range(SyntaxNode);
impl Range {
  pub fn start(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  /// The expression after `..` or `..=`.
  pub fn end(&self) -> Option<Expr> {
    let op = self.op()?.text_range().start();
    self
      .0
      .children()
      .filter(|c| c.text_range().start() > op)
      .find_map(Expr::cast)
  }

  /// Whether it's `..=`, which includes its end.
  pub fn inclusive(&self) -> bool {
    self
      .op()
      .is_some_and(|t| t.kind() == SyntaxKind::DotDotEquals)
  }

  fn op(&self) -> Option<SyntaxToken> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| matches!(t.kind(), SyntaxKind::DotDot | SyntaxKind::DotDotEquals))
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `xs[i]`: the array, then the index in brackets.
#[derive(Debug, Clone)]
pub struct Index(SyntaxNode);
impl Index {
  pub fn array(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  /// The expression after the `[`.
  pub fn index(&self) -> Option<Expr> {
    let bracket = self
      .0
      .children_with_tokens()
      .find(|c| c.kind() == SyntaxKind::LeftBracket)?
      .text_range()
      .start();
    self
      .0
      .children()
      .filter(|c| c.text_range().start() > bracket)
      .find_map(Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `unsafe { ... }`.
#[derive(Debug, Clone)]
pub struct UnsafeExpression(pub(crate) SyntaxNode);
impl UnsafeExpression {
  pub fn body(&self) -> Option<Expr> {
    self.0.children().find_map(Expr::cast)
  }

  /// Where the word `unsafe` is.
  pub fn word_span(&self) -> TextRange {
    self
      .0
      .first_token()
      .map_or(crate::span_of(&self.0), |t| t.text_range())
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `with let name = value { ... }`.
#[derive(Debug, Clone)]
pub struct WithExpression(SyntaxNode);
impl WithExpression {
  /// The name, and where it's written.
  pub fn name_token(&self) -> Option<SyntaxToken> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::WithName)?
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
  }

  pub fn name(&self) -> Option<String> {
    self.name_token().map(|t| t.text().to_string())
  }

  pub fn value(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::WithValue)?
      .children()
      .find_map(Expr::cast)
  }

  pub fn body(&self) -> Option<Block> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::BlockExpression)
      .map(Block)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// `while condition body`, or `while condition |init| |state| body`.
#[derive(Debug, Clone)]
pub struct WhileExpression(SyntaxNode);
impl WhileExpression {
  fn part(&self, kind: SyntaxKind) -> Option<SyntaxNode> {
    self.0.children().find(|c| c.kind() == kind)
  }

  pub fn condition(&self) -> Option<Expr> {
    self
      .part(SyntaxKind::WhileCondition)?
      .children()
      .find_map(Expr::cast)
  }

  /// The state's starting value, `|init|`.
  pub fn init(&self) -> Option<Expr> {
    self
      .part(SyntaxKind::WhileInit)?
      .children()
      .find_map(Expr::cast)
  }

  /// Whether `|init|` is written (its value may still be missing).
  pub fn has_init(&self) -> bool {
    self.part(SyntaxKind::WhileInit).is_some()
  }

  /// The state's name, `|state|`, and where it's written.
  pub fn state_token(&self) -> Option<SyntaxToken> {
    self
      .part(SyntaxKind::WhileState)?
      .children()
      .find(|c| c.kind() == SyntaxKind::Identifier)?
      .first_token()
  }

  /// The pattern in place of the state's name, `|(a, b)|`, and where it's written.
  pub fn state_pattern(&self) -> Option<(Pat, TextRange)> {
    state_pattern(&self.part(SyntaxKind::WhileState)?)
  }

  pub fn state(&self) -> Option<String> {
    self.state_token().map(|t| t.text().to_string())
  }

  pub fn body(&self) -> Option<Expr> {
    self
      .part(SyntaxKind::WhileBody)?
      .children()
      .find_map(Expr::cast)
  }

  /// From `while` to the end of the condition: where a mistake in the loop as a whole is
  /// shown.
  pub fn head_span(&self) -> TextRange {
    match self.part(SyntaxKind::WhileCondition) {
      Some(c) => TextRange::new(crate::span_of(&self.0).start(), c.text_range().end()),
      None => crate::span_of(&self.0),
    }
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

/// The pattern that takes a loop's state apart, in the bars of `node`.
fn state_pattern(node: &SyntaxNode) -> Option<(Pat, TextRange)> {
  let pattern = node
    .children()
    .find(|c| c.kind() != SyntaxKind::Identifier && Pat::cast(c.clone()).is_some())?;
  Some((Pat::cast(pattern.clone())?, crate::span_of(&pattern)))
}

#[derive(Debug, Clone)]
pub struct ForExpression(SyntaxNode);
impl ForExpression {
  pub fn binding_pattern(&self) -> Option<Pat> {
    let for_pat = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForPattern)?;
    if let Some(p) = for_pat.children().find_map(Pat::cast) {
      return Some(p);
    }
    // Parser may attach the loop variable as a bare identifier token (no Pat node).
    for_pat
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
      .map(|t| Pat::Ident(crate::pat::Ident::new(&t)))
  }

  /// Where the loop variable or pattern is written (without the space after it).
  pub fn binding_span(&self) -> TextRange {
    match self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForPattern)
    {
      Some(pat) => {
        let range = pat.text_range();
        let trailing = pat
          .last_token()
          .filter(|t| t.kind() == SyntaxKind::Whitespace)
          .map(|t| t.text_range().len())
          .unwrap_or_default();
        TextRange::new(range.start(), range.end() - trailing)
      }
      None => crate::span_of(&self.0),
    }
  }

  /// Loop variable identifier token (for IDE / navigation).
  pub fn binding_ident_token(&self) -> Option<SyntaxToken> {
    let for_pat = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForPattern)?;
    for_pat
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .find(|t| t.kind() == SyntaxKind::Identifier)
  }

  pub fn iterable(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForInExpression)
      .and_then(|c| c.children().find_map(Expr::cast))
  }

  pub fn body(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForBody)
      .and_then(|c| c.children().find_map(Expr::cast))
  }

  pub fn where_clause(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForWhereCondition)
      .and_then(|c| c.children().find_map(Expr::cast))
  }

  /// Accumulator initializer: `| expr |` between iterable and optional fold params.
  pub fn acc_init(&self) -> Option<Expr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForPipePattern)
      .and_then(|c| c.children().find_map(Expr::cast))
  }

  /// `||` in place of `|init|`: a fold with no starting value, which starts from the first
  /// element.
  pub fn from_first(&self) -> bool {
    self
      .0
      .children()
      .any(|c| c.kind() == SyntaxKind::ForFromFirst)
  }

  /// The pattern in place of the accumulator's name, `|(a, b)|` or `|(a, b), i|`, and where
  /// it's written.
  pub fn fold_pattern(&self) -> Option<(Pat, TextRange)> {
    let params = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForFoldParams)?;
    state_pattern(&params)
  }

  /// The index's name, `| acc , i |`.
  pub fn fold_index(&self) -> Option<String> {
    let params = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForFoldParams)?;
    let mut after = params
      .children_with_tokens()
      .skip_while(|c| c.kind() != SyntaxKind::Comma);
    after.find_map(|c| {
      let name = c
        .into_node()
        .filter(|n| n.kind() == SyntaxKind::Identifier)?;
      Some(name.first_token()?.text().to_string())
    })
  }

  /// Fold parameter names: `| acc |` or `| acc , i |` before the body, after `|init|` or
  /// `||`.
  pub fn fold_params(&self) -> Option<(String, Option<String>)> {
    let node = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForFoldParams)?;
    let mut names = node.children().filter_map(|c| {
      if c.kind() == SyntaxKind::Identifier {
        Some(c.first_token()?.text().to_string())
      } else {
        None
      }
    });
    let acc = names.next()?;
    Some((acc, names.next()))
  }

  /// Identifier token for one of `| acc , i |` fold parameters.
  pub fn fold_param_ident_token(&self, name: &str) -> Option<SyntaxToken> {
    let node = self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::ForFoldParams)?;
    node.children().find_map(|c| {
      if c.kind() == SyntaxKind::Identifier {
        let t = c.first_token()?;
        (t.text() == name).then_some(t)
      } else {
        None
      }
    })
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

fn is_function(node: &SyntaxNode) -> bool {
  matches!(
    node.kind(),
    SyntaxKind::AnonymousFunction
      | SyntaxKind::AnonymousFunctionExpression
      | SyntaxKind::NamedFunction
      | SyntaxKind::NamedFunctionExpression
  )
}

fn function_name(node: &SyntaxNode) -> Option<String> {
  match node.kind() {
    SyntaxKind::NamedFunction | SyntaxKind::NamedFunctionExpression => {
      Function(node.clone()).name().map(|t| t.text().to_string())
    }
    _ => None,
  }
}

/// See [`Function::place`].
fn place_of(function: &SyntaxNode) -> String {
  // What it's written in: the nearest named function around it, or else its top-level
  // statement.
  let around = function.ancestors().skip(1).find(|a| {
    (is_function(a) && function_name(a).is_some())
      || a.parent().is_some_and(|p| p.parent().is_none())
  });
  let (label, node) = match &around {
    Some(a) if is_function(a) && function_name(a).is_some() => (place_of(a), a),
    Some(a) => (item_label(a), a),
    None => (String::new(), function),
  };
  match function_name(function) {
    Some(name) => format!("{}/{}", label, name),
    None => {
      let before = node
        .descendants()
        .filter(|d| is_function(d) && d != node)
        .position(|d| d == *function)
        .unwrap_or(0);
      format!("{}#{}", label, before)
    }
  }
}

/// What tells a top-level statement apart from the others of its file: an impl's or a
/// trait's header (`impl Show for Point`), a function's name, or else its text.
fn item_label(item: &SyntaxNode) -> String {
  match item.kind() {
    SyntaxKind::ImplStatement | SyntaxKind::TraitStatement => item
      .children_with_tokens()
      .take_while(|e| e.kind() != SyntaxKind::LeftBrace)
      .filter(|e| {
        !matches!(
          e.kind(),
          SyntaxKind::Whitespace | SyntaxKind::Comment | SyntaxKind::CommentEnd
        )
      })
      .map(|e| e.to_string().trim().to_string())
      .collect::<Vec<_>>()
      .join(" "),
    _ if is_function(item) => format!("f {}", function_name(item).unwrap_or_default()),
    _ => match item
      .children()
      .find(is_function)
      .filter(|f| function_name(f).is_some())
    {
      Some(f) if f.text_range().start() == item.text_range().start() => {
        format!("f {}", function_name(&f).unwrap_or_default())
      }
      _ => item.text().to_string(),
    },
  }
}

#[cfg(test)]
mod tests {
  use super::{unescape, StrProblemKind};
  use syntax::{TextRange, TextSize};

  fn problem(text: &str) -> (StrProblemKind, std::ops::Range<u32>) {
    let p = unescape(text).unwrap_err();
    let r: TextRange = p.span;
    (p.reason, u32::from(r.start())..u32::from(r.end()))
  }

  #[test]
  fn escapes_give_their_characters() {
    assert_eq!(unescape(r#"a\nb\tc\rd"#).unwrap(), "a\nb\tc\rd");
    assert_eq!(unescape(r#"\\ \" \$ \${x}"#).unwrap(), "\\ \" $ ${x}");
    assert_eq!(unescape(r"ustar\0").unwrap(), "ustar\0");
    assert_eq!(unescape(r"\x00\x41\x7f").unwrap(), "\0A\x7f");
    assert_eq!(
      unescape(r"\u{0}\u{e9}\u{1F986}\u{10ffff}").unwrap(),
      "\0é🦆\u{10ffff}"
    );
    assert_eq!(unescape("é🦆").unwrap(), "é🦆");
  }

  #[test]
  fn other_escapes_are_problems_where_they_are() {
    assert_eq!(problem(r"ab\q"), (StrProblemKind::UnknownEscape('q'), 2..4));
    assert_eq!(problem(r"\é"), (StrProblemKind::UnknownEscape('é'), 0..3));
    assert_eq!(problem(r"\x4"), (StrProblemKind::BadHex, 0..3));
    assert_eq!(problem(r"\xg0"), (StrProblemKind::BadHex, 0..2));
    assert_eq!(problem(r"é\x80"), (StrProblemKind::HexNotAscii(0x80), 2..6));
    assert_eq!(problem(r"\u00e9"), (StrProblemKind::BadUnicode, 0..2));
    assert_eq!(problem(r"\u{}"), (StrProblemKind::BadUnicode, 0..3));
    assert_eq!(problem(r"\u{1234567}"), (StrProblemKind::BadUnicode, 0..9));
    assert_eq!(
      problem(r"\u{d800}"),
      (StrProblemKind::NotAChar(0xd800), 0..8)
    );
    assert_eq!(
      problem(r"\u{110000}"),
      (StrProblemKind::NotAChar(0x110000), 0..10)
    );
  }

  #[test]
  fn problems_are_placed_in_the_file() {
    let p = super::unescape_at(r"x\q", TextSize::from(10)).unwrap_err();
    assert_eq!(p.span, TextRange::at(TextSize::from(11), TextSize::from(2)));
  }
}
