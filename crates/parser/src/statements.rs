use lexer::token::TokenKind;
use syntax::SyntaxKind;

use super::expressions::expr;
use super::parsers;
use crate::{marker::CompletedMarker, parser::Parser};

/// Whether a statement can begin with `kind`.
fn starts_statement(kind: Option<TokenKind>) -> bool {
  matches!(
    kind,
    Some(
      TokenKind::Identifier
        | TokenKind::Number
        | TokenKind::String
        | TokenKind::Bytes
        | TokenKind::Regex
        | TokenKind::StringStart
        | TokenKind::Boolean
        | TokenKind::Let
        | TokenKind::Function
        | TokenKind::Struct
        | TokenKind::Enum
        | TokenKind::Trait
        | TokenKind::Impl
        | TokenKind::Pub
        | TokenKind::Use
        | TokenKind::If
        | TokenKind::Match
        | TokenKind::For
        | TokenKind::While
        | TokenKind::LeftBrace
        | TokenKind::LeftBracket
        | TokenKind::LeftParenthesis
        | TokenKind::Minus
        | TokenKind::Bang
        | TokenKind::Break
        | TokenKind::Guard
    )
  )
}

pub(super) fn stmt(p: &mut Parser) -> Option<CompletedMarker> {
  // (A file's own are read before this.)
  if p.source.at_test() {
    p.report(crate::parse_error::Expectations::TestInBlock);
    test_stmt(p);
    return None;
  }
  if p.source.at_bench() {
    p.report(crate::parse_error::Expectations::BenchInBlock);
    test_stmt(p);
    return None;
  }
  let r = match p.peek() {
    Some(TokenKind::Use) => Some(parsers::use_stmt(p)),
    Some(TokenKind::Pub) if p.source.opaque_struct_at(1) => Some(parsers::struct_definition(p)),
    Some(TokenKind::Identifier) if p.source.opaque_struct_at(0) => {
      Some(parsers::struct_definition(p))
    }
    Some(TokenKind::Identifier) if p.source.at_extern() => Some(parsers::extern_block(p)),
    Some(TokenKind::Identifier) if p.source.at_export() => Some(parsers::function_definition(p)),
    Some(TokenKind::Identifier) if p.source.at_export_type() => Some(parsers::export_type(p)),
    Some(TokenKind::Pub) if p.source.at_pub_extern() => Some(parsers::extern_block(p)),
    Some(TokenKind::Pub) => match p.source.peek_next_kind() {
      Some(TokenKind::Let) => Some(parsers::let_stmt(p)),
      Some(TokenKind::Function) => Some(parsers::function_definition(p)),
      Some(TokenKind::Struct) => Some(parsers::struct_definition(p)),
      Some(TokenKind::Enum) => Some(parsers::enum_definition(p)),
      Some(TokenKind::Trait) => Some(parsers::trait_definition(p)),
      _ => {
        p.error();
        None
      }
    },
    Some(TokenKind::Let) => Some(parsers::let_stmt(p)),
    Some(TokenKind::Function) => Some(parsers::function_definition(p)),
    Some(TokenKind::Struct) => Some(parsers::struct_definition(p)),
    Some(TokenKind::Enum) => Some(parsers::enum_definition(p)),
    Some(TokenKind::Trait) => Some(parsers::trait_definition(p)),
    Some(TokenKind::Impl) => Some(parsers::impl_definition(p)),
    Some(TokenKind::Guard) => Some(parsers::guard_stmt(p)),
    _ => {
      let value = expr(p);
      match value {
        Some(target) if p.at(TokenKind::Equals) => Some(set_stmt(p, target)),
        value => value,
      }
    }
  };

  end_stmt(p);
  r
}

/// The rest of `target = value`. What can be a target is for later to say: `x = 1` is a mistake
/// there's more to say of than where it is.
fn set_stmt(p: &mut Parser, target: CompletedMarker) -> CompletedMarker {
  let m = target.precede(p);
  p.bump();
  expr(p);
  m.complete(p, SyntaxKind::SetStatement)
}

/// `test "name" { ... }`, or `test describe(...)`, at a file's top level; or either of `bench`.
pub(super) fn test_stmt(p: &mut Parser) {
  parsers::test_stmt(p);
  end_stmt(p);
}

/// What's after a statement: a `;`, or another line.
fn end_stmt(p: &mut Parser) {
  if p.at(TokenKind::Semicolon) {
    p.bump();
  } else if p.next_on_same_line() && starts_statement(p.peek()) {
    // Two statements on one line need a `;` between them (a newline or `}` ends one
    // otherwise). Anything else on the line is some other mistake, reported as such.
    p.missing_separator();
  }
}
