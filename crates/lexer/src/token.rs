use logos::Logos;
use num_derive::{FromPrimitive, ToPrimitive};
use std::fmt;
use std::hash::Hash;

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Extras {}

#[derive(
  Logos, Debug, PartialEq, Clone, Copy, FromPrimitive, ToPrimitive, PartialOrd, Ord, Eq, Hash,
)]
#[logos(extras = Extras)]
pub enum TokenKind {
  #[token("f")]
  Function,

  #[regex(r"true|false")]
  Boolean,

  #[token("let")]
  Let,

  #[token("struct")]
  Struct,

  /// `enum Name { Variant { field: Type }, Other }`.
  #[token("enum")]
  Enum,

  #[token("trait")]
  Trait,

  #[token("impl")]
  Impl,

  #[token("if")]
  If,

  #[token("else")]
  Else,

  #[token("for")]
  For,

  #[token("in")]
  In,

  #[token("where")]
  Where,

  /// `x is number`: a type test.
  #[token("is")]
  Is,

  /// `match v { number => ..., _ => ... }`.
  #[token("match")]
  Match,

  /// `await task`: pause until a task's value is ready.
  #[token("await")]
  Await,

  /// `sync call()`: run an async call to completion, blocking.
  #[token("sync")]
  Sync,

  #[token("while")]
  While,

  #[token("break")]
  Break,

  #[token("guard")]
  Guard,

  #[token("use")]
  Use,

  #[token("as")]
  As,

  #[token("pub")]
  Pub,

  #[token("mod")]
  Mod,

  #[token("::")]
  DoubleColon,

  #[token("{")]
  LeftBrace,

  #[token("}")]
  RightBrace,

  #[token("(")]
  LeftParenthesis,

  #[token(")")]
  RightParenthesis,

  #[token("[")]
  LeftBracket,

  #[token("]")]
  RightBracket,

  #[token(".")]
  Period,

  #[token(",")]
  Comma,

  /// Number literals like `12`, `0.5`, `1_000`, `255u8` or `0xff`. A fraction needs digits
  /// on both sides of the `.`, so `1.` and `.5` are not numbers and `1.foo()` stays a
  /// method call. An exponent (`1e30`, `2.5e-7`) has digits after its `e` and sign, or it isn't
  /// one. Letters right after the digits are its suffix (`u8`), which the checker
  /// says is wrong when it isn't a number type. A `0x` or `0b` literal is a `0` with
  /// letters after it here; `ast::num` reads its digits.
  #[regex(r"[0-9][0-9_]*(\.[0-9][0-9_]*)?([eE][+-]?[0-9][0-9_]*)?([a-zA-Z][a-zA-Z0-9_]*)?")]
  Number,

  // infix ops
  #[token("+")]
  Plus,

  #[token("-")]
  Minus,

  #[token("*")]
  Asterisk,

  #[token("/")]
  ForwardSlash,

  #[token("%")]
  Percent,

  // bitwise ops, on integers
  #[token("&")]
  Ampersand,

  #[token("^")]
  Caret,

  /// `~x`: every bit of an integer flipped.
  #[token("~")]
  Tilde,

  #[token("<<")]
  ShiftLeft,

  /// `a >> b`. A type that closes two argument lists at once (`Task<Option<T>>`) has one of
  /// these: the parser reads it as two `>`s there.
  #[token(">>")]
  ShiftRight,

  // equality
  #[token("==")]
  DoubleEquals,

  #[token("!=")]
  NotEquals,

  #[token("<")]
  LessThan,

  #[token("<=")]
  LessThanOrEqual,

  #[token(">")]
  GreaterThan,

  #[token(">=")]
  GreaterThanOrEqual,

  #[token("&&")]
  And,

  #[token("||")]
  Or,

  #[token("!")]
  Bang,

  /// `x?`: a `Result`'s value, or its error returned from the function.
  #[token("?")]
  Question,

  #[token("=")]
  Equals,

  /// Between a `match` case's pattern and its value.
  #[token("=>")]
  FatArrow,

  /// `...rest` in an array pattern.
  #[token("...")]
  Ellipsis,

  /// `a..b`, a range up to `b`.
  #[token("..")]
  DotDot,

  /// `a..=b`, a range up to and including `b`.
  #[token("..=")]
  DotDotEquals,

  /// A string in double quotes. A backslash escapes the character after it (see
  /// `ast::expr::unescape` for what the escapes mean), so `\"` doesn't end the string.
  /// Logos only matches the opening quote: [`crate::Lexer`] reads the rest, and gives
  /// one with `${` in it as the pieces below.
  #[token("\"")]
  String,

  /// `b"..."`, a byte literal. Logos only matches `b"`: [`crate::Lexer`] reads the rest,
  /// to the closing `"`. A `${` in it is text here (a value can't go in one, which the
  /// compiler reports later).
  #[token("b\"")]
  Bytes,

  /// `re"..."`, a regex literal. Logos only matches `re"`: [`crate::Lexer`] reads the rest,
  /// to the closing `"` (a `\"` doesn't end it). Nothing in it is an escape of the
  /// literal's own: its backslashes are the pattern's.
  #[token("re\"")]
  Regex,

  /// `"text ${`: the start of a string with a value in it, up to the first `${`.
  StringStart,

  /// `} text ${`: a string's text between two values.
  StringMiddle,

  /// `} text"`: a string's text after its last value.
  StringEnd,

  #[token(":")]
  Colon,

  #[token(";")]
  Semicolon,

  #[token("|")]
  Pipe,

  /// Reserved keyword for use paths: `use root::...` (project root).
  #[token("root")]
  Root,

  #[regex(r"[a-zA-Z_][a-zA-Z\d_]*")]
  Identifier,

  /// `\r` too, so files with Windows line endings (`\r\n`) read the same.
  #[regex(r"[ \r\n\f\t]+")]
  Whitespace,

  /// `// to the end of the line`, or `/* between these */`, which can hold other
  /// `/* */` comments and lines.
  #[regex("//.*")]
  #[token("/*", block_comment)]
  Comment,

  /// `*/` with no comment open: never code, since `/` can't start a value.
  #[token("*/")]
  CommentEnd,

  #[error]
  Error,
}

/// Reads a `/*` comment on to its `*/`, counting the `/* */`s inside it, so commenting out
/// code that has comments in it works. One never closed is an error, to the end.
fn block_comment(lex: &mut logos::Lexer<TokenKind>) -> bool {
  let rest = lex.remainder().as_bytes();
  let mut depth = 1;
  let mut i = 0;
  while i < rest.len() {
    match (rest[i], rest.get(i + 1)) {
      (b'/', Some(b'*')) => {
        depth += 1;
        i += 2;
      }
      (b'*', Some(b'/')) => {
        depth -= 1;
        i += 2;
        if depth == 0 {
          lex.bump(i);
          return true;
        }
      }
      _ => i += 1,
    }
  }
  lex.bump(rest.len());
  false
}

impl TokenKind {
  pub fn is_trivia(self) -> bool {
    matches!(self, Self::Whitespace | Self::Comment)
  }
}

impl TokenKind {
  /// Whether it's a keyword: written as a name is.
  pub fn is_word(self) -> bool {
    matches!(
      self,
      Self::Function
        | Self::Boolean
        | Self::Let
        | Self::Struct
        | Self::Enum
        | Self::Trait
        | Self::Impl
        | Self::If
        | Self::Else
        | Self::For
        | Self::In
        | Self::Where
        | Self::Is
        | Self::Match
        | Self::Await
        | Self::Sync
        | Self::While
        | Self::Break
        | Self::Guard
        | Self::Use
        | Self::As
        | Self::Pub
        | Self::Mod
        | Self::Root
    )
  }
}

impl fmt::Display for TokenKind {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str(match self {
      Self::Whitespace => "whitespace",
      Self::Function => "`f`",
      Self::Boolean => "`true` or `false`",
      Self::Struct => "`struct`",
      Self::Enum => "`enum`",
      Self::Trait => "`trait`",
      Self::Impl => "`impl`",
      Self::Let => "`let`",
      Self::If => "`if`",
      Self::Else => "`else`",
      Self::For => "`for`",
      Self::In => "`in`",
      Self::Where => "`where`",
      Self::Is => "`is`",
      Self::Match => "`match`",
      Self::Await => "`await`",
      Self::Sync => "`sync`",
      Self::While => "`while`",
      Self::Break => "`break`",
      Self::Guard => "`guard`",
      Self::Use => "`use`",
      Self::As => "`as`",
      Self::Pub => "`pub`",
      Self::Mod => "`mod`",
      Self::DoubleColon => "`::`",
      Self::Identifier => "a name",
      Self::Period => "`.`",
      Self::Comma => "`,`",
      Self::Colon => "`:`",
      Self::Semicolon => "`;`",
      Self::Number => "a number",
      Self::Plus => "`+`",
      Self::Minus => "`-`",
      Self::Asterisk => "`*`",
      Self::ForwardSlash => "`/`",
      Self::Percent => "`%`",
      Self::Ampersand => "`&`",
      Self::Caret => "`^`",
      Self::Tilde => "`~`",
      Self::ShiftLeft => "`<<`",
      Self::ShiftRight => "`>>`",
      Self::DoubleEquals => "`==`",
      Self::NotEquals => "`!=`",
      Self::LessThan => "`<`",
      Self::LessThanOrEqual => "`<=`",
      Self::GreaterThan => "`>`",
      Self::GreaterThanOrEqual => "`>=`",
      Self::And => "`&&`",
      Self::Or => "`||`",
      Self::Bang => "`!`",
      Self::Question => "`?`",
      Self::Equals => "`=`",
      Self::FatArrow => "`=>`",
      Self::Ellipsis => "`...`",
      Self::DotDot => "`..`",
      Self::DotDotEquals => "`..=`",
      Self::LeftParenthesis => "`(`",
      Self::RightParenthesis => "`)`",
      Self::LeftBrace => "`{`",
      Self::RightBrace => "`}`",
      Self::LeftBracket => "`[`",
      Self::RightBracket => "`]`",
      Self::Pipe => "`|`",
      Self::Root => "`root`",
      Self::String | Self::StringStart => "a string",
      Self::Bytes => "a byte literal",
      Self::Regex => "a regex literal",
      Self::StringMiddle | Self::StringEnd => "a string's text",
      Self::Comment => "a comment",
      Self::CommentEnd => "`*/`",
      Self::Error => "an unknown character",
    })
  }
}

#[cfg(test)]
mod tests {
  use super::TokenKind;
  use crate::Lexer;

  fn check(input: &str, kind: TokenKind) {
    let mut lexer = Lexer::new(input);
    let token = lexer.next().unwrap();
    assert_eq!(token.kind, kind);
    assert_eq!(token.text, input);
  }

  #[test]
  fn lex_byte_literals() {
    check(r#"b"GET""#, TokenKind::Bytes);
    check(r#"b"a\"b""#, TokenKind::Bytes);
    check(r#"b"\x89PNG""#, TokenKind::Bytes);
    check(r#"b"""#, TokenKind::Bytes);
    check(r#"re"\d+""#, TokenKind::Regex);
    check(r#"re"a\"b""#, TokenKind::Regex);
    check(r#"re"""#, TokenKind::Regex);
    // `${` is text in one: no value goes in.
    check(r#"b"a ${x} b""#, TokenKind::Bytes);
  }

  #[test]
  fn lex_name_b_then_string() {
    let kinds: Vec<TokenKind> = Lexer::new(r#"b "x""#).map(|t| t.kind).collect();
    assert_eq!(
      kinds,
      [
        TokenKind::Identifier,
        TokenKind::Whitespace,
        TokenKind::String
      ]
    );
    let kinds: Vec<TokenKind> = Lexer::new("bx").map(|t| t.kind).collect();
    assert_eq!(kinds, [TokenKind::Identifier]);
  }

  #[test]
  fn lex_unclosed_byte_literal() {
    check(r#"b"abc"#, TokenKind::Error);
  }

  #[test]
  fn lex_string_with_escapes() {
    check(r#""a\"b""#, TokenKind::String);
    check(r#""back\\slash""#, TokenKind::String);
    check(r#""line\nbreak""#, TokenKind::String);
  }

  #[test]
  fn lex_interpolated_strings() {
    let got: Vec<(TokenKind, &str)> = Lexer::new(r#""a ${b("x")} c ${ {d: 1}.d }!" "\${e}""#)
      .map(|t| (t.kind, t.text))
      .filter(|(k, _)| *k != TokenKind::Whitespace)
      .collect();
    assert_eq!(
      got,
      [
        (TokenKind::StringStart, r#""a ${"#),
        (TokenKind::Identifier, "b"),
        (TokenKind::LeftParenthesis, "("),
        (TokenKind::String, r#""x""#),
        (TokenKind::RightParenthesis, ")"),
        (TokenKind::StringMiddle, "} c ${"),
        (TokenKind::LeftBrace, "{"),
        (TokenKind::Identifier, "d"),
        (TokenKind::Colon, ":"),
        (TokenKind::Number, "1"),
        (TokenKind::RightBrace, "}"),
        (TokenKind::Period, "."),
        (TokenKind::Identifier, "d"),
        (TokenKind::StringEnd, r#"}!""#),
        (TokenKind::String, r#""\${e}""#),
      ]
    );
  }

  #[test]
  fn an_unterminated_string_runs_to_the_end() {
    let got: Vec<(TokenKind, &str)> = Lexer::new("\"a ${b} c\nd")
      .map(|t| (t.kind, t.text))
      .collect();
    assert_eq!(
      got,
      [
        (TokenKind::StringStart, "\"a ${"),
        (TokenKind::Identifier, "b"),
        (TokenKind::Error, "} c\nd"),
      ]
    );
    let got: Vec<TokenKind> = Lexer::new("\"abc").map(|t| t.kind).collect();
    assert_eq!(got, [TokenKind::Error]);
    // A lone `}` outside a string is still a brace.
    let got: Vec<TokenKind> = Lexer::new("}").map(|t| t.kind).collect();
    assert_eq!(got, [TokenKind::RightBrace]);
  }

  #[test]
  fn lex_space() {
    check(" ", TokenKind::Whitespace);
  }

  #[test]
  fn lex_newline() {
    check("\n", TokenKind::Whitespace);
  }

  #[test]
  fn lex_f_keyword() {
    check("f", TokenKind::Function);
  }

  #[test]
  fn lex_let_keyword() {
    check("let", TokenKind::Let);
  }

  #[test]
  fn lex_if_keyword() {
    check("if", TokenKind::If);
  }

  #[test]
  fn lex_else_keyword() {
    check("else", TokenKind::Else);
  }

  #[test]
  fn lex_while_keyword() {
    check("while", TokenKind::While);
  }

  #[test]
  fn lex_break_keyword() {
    check("break", TokenKind::Break);
  }

  #[test]
  fn lex_guard_keyword() {
    check("guard", TokenKind::Guard);
  }

  #[test]
  fn lex_alphabetic_identifier() {
    check("abcd", TokenKind::Identifier);
  }

  #[test]
  fn lex_alphanumeric_identifier() {
    check("ab123cde456", TokenKind::Identifier);
  }

  #[test]
  fn lex_mixed_case_identifier() {
    check("ABCdef", TokenKind::Identifier);
  }

  #[test]
  fn lex_single_char_identifier() {
    check("x", TokenKind::Identifier);
  }

  #[test]
  fn lex_number() {
    check("123456", TokenKind::Number);
  }

  #[test]
  fn lex_number_with_suffix_and_separators() {
    check("255u8", TokenKind::Number);
    check("1_000_000", TokenKind::Number);
    check("1_000_i64", TokenKind::Number);
    check("2.5f32", TokenKind::Number);
    check("5x", TokenKind::Number);
    check("0xff", TokenKind::Number);
    check("0xFF_FFu16", TokenKind::Number);
    check("0b1010_0000u8", TokenKind::Number);
  }

  #[test]
  fn lex_decimal_number() {
    check("0.5", TokenKind::Number);
    check("12.75", TokenKind::Number);
    check("3.0", TokenKind::Number);
  }

  #[test]
  fn lex_number_with_an_exponent() {
    for number in ["1e30", "1E3", "2.5e-7", "1e+21", "1_0.5e1_0f32", "1e3f64"] {
      check(number, TokenKind::Number);
    }
    // Hex digits, a suffix, and a sum: no exponent.
    for (code, first) in [
      ("0xe+1", "0xe"),
      ("5e-x", "5e"),
      ("1e+x", "1e"),
      ("2.0-1e3", "2.0"),
    ] {
      assert_eq!(kinds(code)[0], (TokenKind::Number, first), "{}", code);
    }
  }

  fn kinds(input: &str) -> Vec<(TokenKind, &str)> {
    Lexer::new(input).map(|t| (t.kind, t.text)).collect()
  }

  #[test]
  fn lex_method_call_on_integer_is_not_a_decimal() {
    assert_eq!(
      kinds("1.inc"),
      vec![
        (TokenKind::Number, "1"),
        (TokenKind::Period, "."),
        (TokenKind::Identifier, "inc"),
      ]
    );
  }

  #[test]
  fn lex_method_call_on_decimal() {
    assert_eq!(
      kinds("1.5.inc"),
      vec![
        (TokenKind::Number, "1.5"),
        (TokenKind::Period, "."),
        (TokenKind::Identifier, "inc"),
      ]
    );
  }

  #[test]
  fn lex_trailing_period_is_not_part_of_number() {
    assert_eq!(
      kinds("1."),
      vec![(TokenKind::Number, "1"), (TokenKind::Period, ".")]
    );
  }

  #[test]
  fn lex_leading_period_is_not_part_of_number() {
    assert_eq!(
      kinds(".5"),
      vec![(TokenKind::Period, "."), (TokenKind::Number, "5")]
    );
  }

  #[test]
  fn lex_field_access_is_not_a_decimal() {
    assert_eq!(
      kinds("x.y"),
      vec![
        (TokenKind::Identifier, "x"),
        (TokenKind::Period, "."),
        (TokenKind::Identifier, "y"),
      ]
    );
  }

  #[test]
  fn lex_plus() {
    check("+", TokenKind::Plus);
  }

  #[test]
  fn lex_minus() {
    check("-", TokenKind::Minus);
  }

  #[test]
  fn lex_star() {
    check("*", TokenKind::Asterisk);
  }

  #[test]
  fn lex_slash() {
    check("/", TokenKind::ForwardSlash);
  }

  #[test]
  fn lex_ranges() {
    for (code, kinds) in [
      (
        "0..4",
        vec![TokenKind::Number, TokenKind::DotDot, TokenKind::Number],
      ),
      (
        "1..=n",
        vec![
          TokenKind::Number,
          TokenKind::DotDotEquals,
          TokenKind::Identifier,
        ],
      ),
      (
        "1.5..2.5",
        vec![TokenKind::Number, TokenKind::DotDot, TokenKind::Number],
      ),
      ("...", vec![TokenKind::Ellipsis]),
    ] {
      let got: Vec<TokenKind> = Lexer::new(code).map(|t| t.kind).collect();
      assert_eq!(got, kinds, "{}", code);
    }
  }

  #[test]
  fn lex_percent() {
    check("%", TokenKind::Percent);
    check("&", TokenKind::Ampersand);
    check("^", TokenKind::Caret);
    check("~", TokenKind::Tilde);
    check("<<", TokenKind::ShiftLeft);
    check(">>", TokenKind::ShiftRight);
  }

  #[test]
  fn lex_equals() {
    check("=", TokenKind::Equals);
  }

  #[test]
  fn lex_left_parenthesis() {
    check("(", TokenKind::LeftParenthesis);
  }

  #[test]
  fn lex_right_parenthesis() {
    check(")", TokenKind::RightParenthesis);
  }

  #[test]
  fn lex_left_brace() {
    check("{", TokenKind::LeftBrace);
  }

  #[test]
  fn lex_right_brace() {
    check("}", TokenKind::RightBrace);
  }

  #[test]
  fn lex_comment() {
    check("// im a comment", TokenKind::Comment);
  }

  #[test]
  fn lex_block_comments() {
    check("/* a comment */", TokenKind::Comment);
    check("/* over\ntwo lines */", TokenKind::Comment);
    check("/* outer /* inner */ still outer */", TokenKind::Comment);
    check("/**/", TokenKind::Comment);
    check("/* has // and \"quotes */", TokenKind::Comment);
    let got: Vec<TokenKind> = Lexer::new("a /* b */ / c")
      .map(|t| t.kind)
      .filter(|k| *k != TokenKind::Whitespace)
      .collect();
    assert_eq!(
      got,
      [
        TokenKind::Identifier,
        TokenKind::Comment,
        TokenKind::ForwardSlash,
        TokenKind::Identifier
      ]
    );
    // One never closed is an error running to the end.
    let got: Vec<(TokenKind, &str)> = Lexer::new("/* a /* b */ c")
      .map(|t| (t.kind, t.text))
      .collect();
    assert_eq!(got, [(TokenKind::Error, "/* a /* b */ c")]);
    // A `*/` with none open is its own token, to report plainly.
    let got: Vec<TokenKind> = Lexer::new("*/").map(|t| t.kind).collect();
    assert_eq!(got, [TokenKind::CommentEnd]);
  }

  #[test]
  fn block_comments_move_the_line_on() {
    let lines: Vec<(TokenKind, usize)> = Lexer::new("/* a\nb */ x")
      .map(|t| (t.kind, t.line))
      .filter(|(k, _)| *k != TokenKind::Whitespace)
      .collect();
    assert_eq!(lines, [(TokenKind::Comment, 0), (TokenKind::Identifier, 1)]);
  }

  #[test]
  fn lex_double_open_brace_as_two_left_braces() {
    let mut lexer = Lexer::new("{{");
    assert_eq!(lexer.next().unwrap().kind, TokenKind::LeftBrace);
    assert_eq!(lexer.next().unwrap().kind, TokenKind::LeftBrace);
  }
}
