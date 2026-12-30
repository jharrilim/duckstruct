use super::{marker::CompletedMarker, operators::InfixOp, parsers};
use crate::parser::Parser;
use lexer::token::TokenKind;
use syntax::SyntaxKind;

pub(super) fn expr(p: &mut Parser) -> Option<CompletedMarker> {
  expr_binding_power(p, 0)
}

pub(super) fn expr_binding_power(
  p: &mut Parser,
  minimum_binding_power: u8,
) -> Option<CompletedMarker> {
  let mut lhs = lhs(p)?;

  loop {
    let op = match p.peek() {
      Some(TokenKind::Plus) => InfixOp::Add,
      Some(TokenKind::Minus) => InfixOp::Sub,
      Some(TokenKind::Asterisk) => InfixOp::Mul,
      Some(TokenKind::ForwardSlash) => InfixOp::Div,
      Some(TokenKind::Percent) => InfixOp::Rem,
      Some(TokenKind::Ampersand) => InfixOp::BitAnd,
      // In a loop's head a `|` ends the expression (`for x in xs |0| |acc|`).
      Some(TokenKind::Pipe) if !p.pipes_end() => InfixOp::BitOr,
      Some(TokenKind::Caret) => InfixOp::BitXor,
      Some(TokenKind::ShiftLeft) => InfixOp::Shl,
      Some(TokenKind::ShiftRight) => InfixOp::Shr,

      Some(TokenKind::LessThan) => InfixOp::Lt,
      Some(TokenKind::LessThanOrEqual) => InfixOp::Lte,
      Some(TokenKind::GreaterThan) => InfixOp::Gt,
      Some(TokenKind::GreaterThanOrEqual) => InfixOp::Gte,
      Some(TokenKind::DoubleEquals) => InfixOp::Eq,
      Some(TokenKind::NotEquals) => InfixOp::Neq,
      Some(TokenKind::Is) => InfixOp::Is,
      Some(TokenKind::As) => InfixOp::As,
      Some(TokenKind::And) => InfixOp::And,
      // `|| |acc|` ends a `for` head (a fold with no starting value): `|acc|` can't start
      // an expression, so this `||` is never an "or".
      Some(TokenKind::Or) if !p.at_fold_from_first() => InfixOp::Or,
      // On the next line, a `(` starts a new statement in brackets, not a call.
      Some(TokenKind::LeftParenthesis) if p.next_on_same_line() => InfixOp::LParen,
      Some(TokenKind::Period) => InfixOp::Dot,
      Some(TokenKind::Question) => InfixOp::Try,
      Some(TokenKind::DotDot) => InfixOp::Range,
      Some(TokenKind::DotDotEquals) => InfixOp::RangeInclusive,
      // On the next line, a `[` starts an array, not an index.
      Some(TokenKind::LeftBracket) if p.next_on_same_line() => InfixOp::Index,
      _ => break,
    };

    let (left_binding_power, right_binding_power) = op.binding_power();

    if left_binding_power < minimum_binding_power {
      break;
    }

    match op {
      InfixOp::LParen => {
        let m = lhs.precede(p);
        parsers::argument_list(p);
        lhs = m.complete(p, SyntaxKind::FunctionCallExpression);
      }
      InfixOp::Is => {
        let m = lhs.precede(p);
        p.bump();
        parsers::tested_type(p);
        lhs = m.complete(p, SyntaxKind::IsExpression);
      }
      InfixOp::As => {
        let m = lhs.precede(p);
        p.bump();
        parsers::cast_type(p);
        lhs = m.complete(p, SyntaxKind::CastExpression);
      }
      // `xs[i]`. In brackets, a struct literal is a value even in a header.
      InfixOp::Index => {
        let m = lhs.precede(p);
        p.bump();
        p.struct_literals(true, |p| {
          expr(p);
        });
        if p.at(TokenKind::RightBracket) {
          p.bump();
        } else {
          p.expected(TokenKind::RightBracket);
        }
        lhs = m.complete(p, SyntaxKind::IndexExpression);
      }
      // `a..b`, `a..=b`: the end is required (a missing one is reported as a missing
      // expression).
      InfixOp::Range | InfixOp::RangeInclusive => {
        let m = lhs.precede(p);
        p.bump();
        if p.at_end() {
          p.error();
        } else {
          expr_binding_power(p, right_binding_power);
        }
        lhs = m.complete(p, SyntaxKind::RangeExpression);
      }
      // `x?`: a Result's value, or its error returned.
      InfixOp::Try => {
        let m = lhs.precede(p);
        p.bump();
        lhs = m.complete(p, SyntaxKind::TryExpression);
      }
      // `x.await`: the postfix form of `await x`, the same node with the operand first.
      InfixOp::Dot if p.source.peek_next_kind() == Some(TokenKind::Await) => {
        let m = lhs.precede(p);
        p.bump();
        p.bump();
        lhs = m.complete(p, SyntaxKind::AwaitExpression);
      }
      InfixOp::Dot => {
        let m = lhs.precede(p);
        p.bump();
        // A field's name, or a tuple's index: `t.0`.
        if p.at(TokenKind::Number) {
          let m = p.start();
          p.bump();
          m.complete(p, SyntaxKind::ObjectFieldKey);
        } else if p.at_any_name() {
          let m = p.start();
          p.bump_name();
          m.complete(p, SyntaxKind::ObjectFieldKey);
        } else {
          p.expect(TokenKind::Identifier);
          let m = p.start();
          p.bump();
          m.complete(p, SyntaxKind::ObjectFieldKey);
        }
        lhs = m.complete(p, SyntaxKind::ObjectFieldAccessExpression);
      }
      _ => {
        p.bump();
        if p.at_end() {
          p.error();
        } else {
          let m = lhs.precede(p);
          expr_binding_power(p, right_binding_power);
          lhs = m.complete(p, SyntaxKind::InfixExpression);
        }
      }
    }
  }
  Some(lhs)
}

fn lhs(p: &mut Parser) -> Option<CompletedMarker> {
  let completed_marker = match p.peek() {
    Some(TokenKind::Number) => parsers::number_literal(p),
    Some(TokenKind::Boolean) => parsers::boolean_literal(p),
    Some(TokenKind::String) => parsers::string_literal(p),
    Some(TokenKind::Bytes) => parsers::bytes_literal(p),
    Some(TokenKind::Regex) => parsers::regex_literal(p),
    Some(TokenKind::StringStart) => parsers::interpolated_string(p),
    // `{ name: ...`, `{ name, ...` or `{}`: an object; any other `{`, a block.
    Some(TokenKind::LeftBrace) if p.at_object_start() => parsers::object_expr(p),
    Some(TokenKind::LeftBrace) => parsers::block_expr(p),
    Some(TokenKind::LeftBracket) => parsers::array_literal(p),
    Some(TokenKind::Identifier) if p.source.at_with_let() => parsers::with_expr(p),
    // Not where `{` would open a condition's block: `if unsafe { ... }` tests a name.
    Some(TokenKind::Identifier) if p.struct_literals_allowed() && p.source.at_unsafe() => {
      parsers::unsafe_expr(p)
    }
    // The old `new P { ... }` and `new { ... }`, no longer written: reported, then read as
    // before. Anywhere else `new` is a name.
    Some(TokenKind::Identifier) if p.source.at_old_new(p.struct_literals_allowed()) => {
      p.report(crate::parse_error::Expectations::NoNew);
      parsers::new_expr(p)
    }
    Some(TokenKind::Identifier) => {
      let name = parsers::path_or_variable_ref(p);
      parsers::maybe_struct_literal(p, name)
    }
    Some(TokenKind::Minus) => parsers::negation_expr(p),
    Some(TokenKind::Bang) => parsers::not_expr(p),
    Some(TokenKind::Tilde) => parsers::bit_not_expr(p),
    Some(TokenKind::Await) => parsers::prefix_keyword_expr(p, SyntaxKind::AwaitExpression),
    Some(TokenKind::Sync) => parsers::prefix_keyword_expr(p, SyntaxKind::SyncExpression),
    Some(TokenKind::LeftParenthesis) => parsers::paren_expr(p),
    Some(TokenKind::If) => parsers::conditional_expr(p),
    Some(TokenKind::Match) => parsers::match_expr(p),
    Some(TokenKind::Function) => parsers::function_definition(p),
    Some(TokenKind::For) => parsers::for_expr(p),
    Some(TokenKind::While) => parsers::while_expr(p),
    Some(TokenKind::Break) => parsers::break_expr(p),
    None => return None,
    Some(TokenKind::Let) => return None, // handled in a parslet
    _ => {
      p.error();
      return None;
    }
  };
  Some(completed_marker)
}
