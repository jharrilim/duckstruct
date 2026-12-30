/// This is where all of the parser's parslets live. Each parslet describes
/// the structure of a particular kind of expression or statement.
use lexer::token::TokenKind;
use syntax::SyntaxKind;

use crate::expressions::{expr, expr_binding_power};
use crate::marker::{CompletedMarker, Marker};
use crate::operators::PrefixOp;
use crate::parse_error::Expectations;
use crate::parser::Parser;
use crate::statements;

/// Runs one item of a list-style loop and reports whether it consumed any tokens.
///
/// Error recovery (`Parser::error`) skips a token unless it is in the recovery set (`let`), so an
/// item can come back without consuming anything. A loop that kept going would then retry the same
/// token forever. When that happens this reports `closer` as expected (unless the item already
/// reported an error) and returns `false`, so the caller can stop the list and let the enclosing
/// parse resync from the recovery token.
fn list_item_progressed(p: &mut Parser, closer: TokenKind, item: impl FnOnce(&mut Parser)) -> bool {
  let start = p.source.position();
  let errors_before = p.parse_errors_emitted;
  item(p);
  if p.source.position() != start {
    return true;
  }
  if p.parse_errors_emitted == errors_before {
    p.expected(closer);
  }
  p.source.position() != start
}

pub(super) fn number_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Number);

  let m = p.start();
  p.bump();
  m.complete(p, SyntaxKind::Number)
}

/// `"text ${value} text"`: the lexer gives the text as pieces, each ending at a `${` or
/// starting at its `}`, with the values' tokens between them.
pub(super) fn interpolated_string(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  loop {
    if p.at(TokenKind::StringMiddle) || p.at(TokenKind::StringEnd) {
      // `${}`, with nothing in it.
      p.report(Expectations::Expression);
    } else {
      // A struct literal is fine here: the `}` closing the value can't be mistaken.
      p.struct_literals(true, expr);
    }
    if p.at(TokenKind::StringMiddle) {
      p.bump();
      continue;
    }
    if p.at(TokenKind::StringEnd) {
      p.bump();
    } else {
      p.error();
    }
    break;
  }
  m.complete(p, SyntaxKind::InterpolatedString)
}

pub(super) fn string_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::String);

  let m = p.start();
  p.bump();
  m.complete(p, SyntaxKind::String)
}

pub(super) fn regex_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Regex);

  let m = p.start();
  p.bump();
  m.complete(p, SyntaxKind::Regex)
}

pub(super) fn bytes_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Bytes);

  let m = p.start();
  p.bump();
  m.complete(p, SyntaxKind::Bytes)
}

pub(super) fn boolean_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Boolean);

  let m = p.start();
  p.bump();
  m.complete(p, SyntaxKind::Boolean)
}

/// Parse a path expression (e.g. `foo::bar::baz`) or single variable reference.
/// Produces PathExpression when there are two or more segments, else VariableReference.
pub(super) fn path_or_variable_ref(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Identifier);
  let m = p.start();
  p.bump();
  let mut segment_count = 1;
  while p.at(TokenKind::DoubleColon) {
    p.bump();
    // (As after a `.`: `CSS::in(2)`, whose name is the browser's.)
    if p.at_any_name() || p.peek().is_some_and(TokenKind::is_word) {
      p.bump_name();
    } else {
      p.expect(TokenKind::Identifier);
      p.bump();
    }
    segment_count += 1;
  }
  let kind = if segment_count > 1 {
    SyntaxKind::PathExpression
  } else {
    SyntaxKind::VariableReference
  };
  m.complete(p, kind)
}

pub(super) fn negation_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Minus);

  let m = p.start();

  let op = PrefixOp::Neg;
  let ((), right_binding_power) = op.binding_power();

  // Eat the operator’s token.
  p.bump();

  expr_binding_power(p, right_binding_power);

  m.complete(p, SyntaxKind::UnaryExpression)
}

pub(super) fn not_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::Bang);

  let m = p.start();

  let op = PrefixOp::Not;
  let ((), right_binding_power) = op.binding_power();

  // Eat the operator’s token.
  p.bump();

  expr_binding_power(p, right_binding_power);

  m.complete(p, SyntaxKind::UnaryExpression)
}

/// `~x`: every bit flipped. Binds as `!` does.
pub(super) fn bit_not_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  let ((), right_binding_power) = PrefixOp::BitNot.binding_power();
  p.bump();
  expr_binding_power(p, right_binding_power);
  m.complete(p, SyntaxKind::UnaryExpression)
}

/// `await e` or `sync e`: binds like `!`, so `await read(p).trim()` awaits the result of
/// `read(p).trim()` (calls and field reads bind tighter), and `await a + b` is
/// `(await a) + b`.
pub(super) fn prefix_keyword_expr(p: &mut Parser, kind: SyntaxKind) -> CompletedMarker {
  let m = p.start();
  let ((), right_binding_power) = PrefixOp::Not.binding_power();
  p.bump();
  expr_binding_power(p, right_binding_power);
  m.complete(p, kind)
}

/// `break`, or `break value`: the value is there when an expression starts on the same line,
/// so a bare `break` at a line's end doesn't take the next line's statement as its value. A
/// `{` after it is a value only when it starts an object: in `where break { x }`, the block
/// is the loop's body.
pub(super) fn break_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  let value_follows = p.next_on_same_line()
    && (p.at_object_with_fields()
      || matches!(
        p.peek(),
        Some(
          TokenKind::Number
            | TokenKind::Boolean
            | TokenKind::String
            | TokenKind::Bytes
            | TokenKind::Regex
            | TokenKind::StringStart
            | TokenKind::LeftBracket
            | TokenKind::Identifier
            | TokenKind::Minus
            | TokenKind::Bang
            | TokenKind::Await
            | TokenKind::Sync
            | TokenKind::LeftParenthesis
            | TokenKind::If
            | TokenKind::Match
            | TokenKind::Function
            | TokenKind::For
            | TokenKind::While
        )
      ));
  if value_follows {
    expr(p);
  }
  m.complete(p, SyntaxKind::BreakExpression)
}

pub(super) fn paren_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::LeftParenthesis);

  let m = p.start();

  p.bump();

  // Any expression, `&&` and `||` included: the parentheses bound it.
  p.struct_literals(true, |p| expr_binding_power(p, 0));

  // A `,` makes it a tuple, `(a, b)`; `(a,)` is one of one element.
  if !p.at(TokenKind::Comma) {
    p.expect(TokenKind::RightParenthesis);
    p.bump();
    return m.complete(p, SyntaxKind::ParenExpression);
  }
  while p.at(TokenKind::Comma) {
    p.bump();
    if p.at(TokenKind::RightParenthesis) {
      break;
    }
    p.struct_literals(true, |p| expr_binding_power(p, 0));
  }
  p.expect(TokenKind::RightParenthesis);
  p.bump();
  m.complete(p, SyntaxKind::TupleExpression)
}

/// Module path only (e.g. `helper`, `subdir::helper`, or `root::src::main`). Stops before `::{` for the item list.
pub(super) fn use_path(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Identifier) || p.at(TokenKind::Root) {
    p.bump();
  } else {
    p.expect(TokenKind::Identifier);
  }
  while p.at(TokenKind::DoubleColon) {
    if p.source.peek_next_kind() == Some(TokenKind::LeftBrace) {
      break;
    }
    p.bump();
    p.expect(TokenKind::Identifier);
    p.bump();
  }
  m.complete(p, SyntaxKind::UsePath)
}

/// Brace-enclosed list of imported item names: `{ ONE, double }`, each perhaps renamed
/// (`{ join as join_path }`). A trailing comma is allowed.
fn use_list(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  use_item(p);
  while p.at(TokenKind::Comma) {
    p.bump();
    if p.at(TokenKind::RightBrace) {
      break;
    }
    use_item(p);
  }
  m.complete(p, SyntaxKind::UseList)
}

/// One name in a `use`'s list: `double`, or `double as twice` (a `UseItem` node).
fn use_item(p: &mut Parser) {
  if !p.at(TokenKind::Identifier) {
    p.expect(TokenKind::Identifier);
    return;
  }
  if p.source.peek_next_kind() != Some(TokenKind::As) {
    p.bump();
    return;
  }
  let m = p.start();
  p.bump();
  p.bump();
  p.expect(TokenKind::Identifier);
  if p.at(TokenKind::Identifier) {
    p.bump();
  }
  m.complete(p, SyntaxKind::UseItem);
}

/// `use module::{ items }`, or `use module` for the module itself, its items then
/// reached as `module::item`.
pub(super) fn use_stmt(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.expect(TokenKind::Use);
  p.bump();
  use_path(p);
  if p.at(TokenKind::DoubleColon) {
    p.bump();
    p.expect(TokenKind::LeftBrace);
    p.bump();
    use_list(p);
    p.expect(TokenKind::RightBrace);
    p.bump();
  }
  if p.at(TokenKind::Semicolon) {
    p.bump();
  }
  m.complete(p, SyntaxKind::UseStatement)
}

/// `struct Name { ... }`, `struct Name(Type, ...)`, or either with `pub` (consumed here when present),
/// any perhaps `opaque`: `pub opaque struct Name { ... }`. The `opaque` is its own
/// node, so the struct's first name is still its own.
pub(super) fn struct_definition(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  if p.source.opaque_struct_at(0) {
    let o = p.start();
    p.bump();
    o.complete(p, SyntaxKind::Opaque);
  }
  p.expect(TokenKind::Struct);
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  type_params(p, false);
  if p.at(TokenKind::LeftParenthesis) {
    positional_fields(p);
    return m.complete(p, SyntaxKind::StructStatement);
  }
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(TokenKind::Identifier) => {
        struct_field(p, true);
        if p.at(TokenKind::Comma) {
          p.bump();
        }
      }
      _ => {
        p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightBrace]);
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break;
        }
      }
    }
  }
  m.complete(p, SyntaxKind::StructStatement)
}

/// `<A, B>` after a struct's, enum's or function's name: its type parameters, if it has
/// any, each a `TypeParam`. A function's may have a bound (`T: Display`).
fn type_params(p: &mut Parser, bounds: bool) {
  if !p.at(TokenKind::LessThan) {
    return;
  }
  let m = p.start();
  p.bump();
  loop {
    if !p.at(TokenKind::Identifier) {
      p.expected(TokenKind::Identifier);
      break;
    }
    let param = p.start();
    p.bump();
    if bounds && p.at(TokenKind::Colon) {
      p.bump();
      if p.at(TokenKind::Identifier) {
        p.bump();
      } else {
        p.expected(TokenKind::Identifier);
      }
    }
    param.complete(p, SyntaxKind::TypeParam);
    if p.at(TokenKind::Comma) {
      p.bump();
      continue;
    }
    break;
  }
  if p.at(TokenKind::GreaterThan) {
    p.bump();
  } else {
    p.expected(TokenKind::GreaterThan);
  }
  m.complete(p, SyntaxKind::TypeParams);
}

/// `enum Name { Variant { field: Type, ... }, Other, ... }`: variants separated by commas
/// (optional), each with fields in braces or none.
pub(super) fn enum_definition(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  p.expect(TokenKind::Enum);
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  type_params(p, false);
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(TokenKind::Identifier) => {
        enum_variant(p);
        if p.at(TokenKind::Comma) {
          p.bump();
        }
      }
      _ => {
        p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightBrace]);
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break;
        }
      }
    }
  }
  m.complete(p, SyntaxKind::EnumStatement)
}

/// `(Type, ...)` after a struct's or a variant's name: fields without names, each a
/// `StructField` holding only its type. There's at least one.
fn positional_fields(p: &mut Parser) {
  p.expect(TokenKind::LeftParenthesis);
  p.bump();
  if p.at(TokenKind::RightParenthesis) {
    p.report(Expectations::NoPositionalFields);
    p.bump();
    return;
  }
  loop {
    let field = p.start();
    type_expr(p);
    // `(x: number)`: reported, and read as the type alone.
    if p.at(TokenKind::Colon) {
      p.report(Expectations::Tokens(vec![
        TokenKind::Comma,
        TokenKind::RightParenthesis,
      ]));
      p.bump();
      type_expr(p);
    }
    field.complete(p, SyntaxKind::StructField);
    if p.at(TokenKind::Comma) {
      p.bump();
      if !p.at(TokenKind::RightParenthesis) {
        continue;
      }
    }
    break;
  }
  if p.at(TokenKind::RightParenthesis) {
    p.bump();
  } else {
    p.expected(TokenKind::RightParenthesis);
  }
}

/// `Variant`, `Variant { field: Type, ... }` or `Variant(Type, ...)` inside an enum.
fn enum_variant(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  if p.at(TokenKind::LeftParenthesis) {
    positional_fields(p);
    return m.complete(p, SyntaxKind::EnumVariant);
  }
  if p.at(TokenKind::LeftBrace) {
    p.bump();
    loop {
      match p.peek() {
        Some(TokenKind::RightBrace) => {
          p.bump();
          break;
        }
        None => {
          p.expected(TokenKind::RightBrace);
          break;
        }
        Some(TokenKind::Identifier) => {
          struct_field(p, false);
          if p.at(TokenKind::Comma) {
            p.bump();
          }
        }
        _ => {
          p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightBrace]);
          if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
            break;
          }
        }
      }
    }
  }
  m.complete(p, SyntaxKind::EnumVariant)
}

/// `name: Type` inside `struct Name { ... }`, or with a default value where `defaults`
/// allows one (a struct's field, not an enum variant's): `name: Type = value`.
fn struct_field(p: &mut Parser, defaults: bool) -> CompletedMarker {
  let m = p.start();
  p.expect(TokenKind::Identifier);
  p.bump();
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  } else {
    p.expected(TokenKind::Colon);
  }
  if defaults && p.at(TokenKind::Equals) {
    p.bump();
    expr(p);
  }
  m.complete(p, SyntaxKind::StructField)
}

/// `: Type`.
pub(crate) fn type_annotation(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.expect(TokenKind::Colon);
  p.bump();
  type_expr(p);
  m.complete(p, SyntaxKind::TypeAnnotation)
}

/// A type: one or more type atoms separated by `|` (a union, which binds loosest: a
/// function type's return type takes the whole union after it).
pub(crate) fn type_expr(p: &mut Parser) -> Option<CompletedMarker> {
  union_type(p, |_| true)
}

/// The type after `is`: in a loop's head, a union ends at the `|` of the loop's starting value
/// (`while x is E::A | E::B |0| |n| ...`).
pub(crate) fn tested_type(p: &mut Parser) -> Option<CompletedMarker> {
  union_type(p, |p| !(p.pipes_end() && p.source.at_loop_start_value()))
}

/// A type, going on after each `|` that `goes_on`.
fn union_type(p: &mut Parser, goes_on: impl Fn(&Parser) -> bool) -> Option<CompletedMarker> {
  let first = type_atom(p)?;
  // After a `>>` that closed the list around this type too, a `|` is that list's type's.
  if !p.at(TokenKind::Pipe) || p.closed_by_inner || !goes_on(p) {
    return Some(first);
  }
  let m = first.precede(p);
  while p.at(TokenKind::Pipe) && !p.closed_by_inner && goes_on(p) {
    p.bump();
    type_atom(p);
  }
  Some(m.complete(p, SyntaxKind::UnionType))
}

/// The type after `as`: one type, never a union, so `|x as f64|` (a loop's starting
/// state) ends at the `|`.
pub(crate) fn cast_type(p: &mut Parser) -> Option<CompletedMarker> {
  type_atom(p)
}

/// `f(Type, ...): Type`, from its `f`, completed in `m`.
fn function_type(p: &mut Parser, m: Marker) -> CompletedMarker {
  p.bump();
  if p.at(TokenKind::LeftParenthesis) {
    p.bump();
    loop {
      match p.peek() {
        Some(TokenKind::RightParenthesis) => {
          p.bump();
          break;
        }
        Some(TokenKind::Comma) => p.bump(),
        None => {
          p.expected(TokenKind::RightParenthesis);
          break;
        }
        _ => {
          if !list_item_progressed(p, TokenKind::RightParenthesis, |p| {
            type_expr(p);
          }) {
            break;
          }
        }
      }
    }
  } else {
    p.expected(TokenKind::LeftParenthesis);
  }
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  m.complete(p, SyntaxKind::FunctionType)
}

/// One type: `number`, `shapes::Point`, `[Type]`, `{ x: Type, ... }`, `f(Type, ...): Type`
/// or `(Type)`.
fn type_atom(p: &mut Parser) -> Option<CompletedMarker> {
  match p.peek() {
    Some(TokenKind::LeftParenthesis) => {
      let m = p.start();
      p.bump();
      type_expr(p);
      // A `,` makes it a tuple's type, `(A, B)`, or `(A,)`.
      let tuple = p.at(TokenKind::Comma);
      while p.at(TokenKind::Comma) {
        p.bump();
        if p.at(TokenKind::RightParenthesis) {
          break;
        }
        type_expr(p);
      }
      if p.at(TokenKind::RightParenthesis) {
        p.bump();
      } else {
        p.expected(TokenKind::RightParenthesis);
      }
      Some(m.complete(
        p,
        if tuple {
          SyntaxKind::TupleType
        } else {
          SyntaxKind::ParenType
        },
      ))
    }
    // `extern f(Type, ...): Type`: a C function pointer, for a C function's parameter. The
    // `extern` is the function type's first token.
    Some(TokenKind::Identifier) if p.source.at_extern_function_type() => {
      let m = p.start();
      p.bump();
      Some(function_type(p, m))
    }
    Some(TokenKind::Identifier) => {
      let m = p.start();
      p.bump();
      while p.at(TokenKind::DoubleColon) {
        p.bump();
        p.expect(TokenKind::Identifier);
        p.bump();
      }
      // `Name<Type, ...>`: type arguments.
      if p.at(TokenKind::LessThan) {
        let args = p.start();
        p.bump();
        p.type_args_depth += 1;
        loop {
          type_expr(p);
          // The list inside took a `>>` that closed this one too: what follows is after it.
          if !p.closed_by_inner && p.at(TokenKind::Comma) {
            p.bump();
            continue;
          }
          break;
        }
        p.type_args_depth -= 1;
        if p.closed_by_inner {
          // The list inside this one took a `>>` that closes both.
          p.closed_by_inner = false;
        } else if p.at(TokenKind::GreaterThan) {
          p.bump();
        } else if p.at(TokenKind::ShiftRight) && p.type_args_depth > 0 {
          p.bump();
          p.closed_by_inner = true;
        } else {
          p.expected(TokenKind::GreaterThan);
        }
        args.complete(p, SyntaxKind::TypeArgs);
      }
      Some(m.complete(p, SyntaxKind::NamedType))
    }
    Some(TokenKind::LeftBracket) => {
      let m = p.start();
      p.bump();
      type_expr(p);
      // `[u8; 16]`: a fixed length, for a field of a C struct.
      if p.at(TokenKind::Semicolon) {
        p.bump();
        p.expect(TokenKind::Number);
        p.bump();
      }
      if p.at(TokenKind::RightBracket) {
        p.bump();
      } else {
        p.expected(TokenKind::RightBracket);
      }
      Some(m.complete(p, SyntaxKind::ArrayType))
    }
    Some(TokenKind::LeftBrace) => {
      let m = p.start();
      p.bump();
      loop {
        match p.peek() {
          Some(TokenKind::RightBrace) => {
            p.bump();
            break;
          }
          Some(TokenKind::Identifier) => {
            let f = p.start();
            p.bump();
            if p.at(TokenKind::Colon) {
              type_annotation(p);
            } else {
              p.expected(TokenKind::Colon);
            }
            f.complete(p, SyntaxKind::ShapeTypeField);
            if p.at(TokenKind::Comma) {
              p.bump();
            }
          }
          None => {
            p.expected(TokenKind::RightBrace);
            break;
          }
          _ => {
            p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightBrace]);
            if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
              break;
            }
          }
        }
      }
      Some(m.complete(p, SyntaxKind::ShapeType))
    }
    Some(TokenKind::Function) => {
      let m = p.start();
      Some(function_type(p, m))
    }
    _ => {
      p.error_expected_one_of(&[
        TokenKind::Identifier,
        TokenKind::LeftBracket,
        TokenKind::LeftBrace,
        TokenKind::Function,
        TokenKind::LeftParenthesis,
      ]);
      None
    }
  }
}

/// The value of a parameter's default or a named argument, after its `=`.
fn value_after_equals(p: &mut Parser) {
  if p.at(TokenKind::Comma) || p.at(TokenKind::RightParenthesis) {
    p.report(Expectations::ValueAfterEquals);
  } else {
    p.struct_literals(true, expr);
  }
}

/// A function definition's parameters: `(a, b: Type, c: Type = value, ...)`. Produces the
/// same `ArgumentList` of `VariableReference`s as an unannotated list always has, with a
/// `TypeAnnotation` after each annotated parameter, then a `ParameterDefault` for one with
/// a default. A pattern (`(x, y)`, `{ x, y }`, `[first, ...rest]`) can take a name's place, as in a
/// `let`.
pub(crate) fn parameter_list(p: &mut Parser) -> CompletedMarker {
  parameters(p, true)
}

/// A function's parameters, or those of a trait's method, which has no body to use a pattern's names
/// (`patterns` is false).
fn parameters(p: &mut Parser, patterns: bool) -> CompletedMarker {
  p.expect(TokenKind::LeftParenthesis);
  let m = p.start();
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightParenthesis) => {
        p.bump();
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      Some(kind)
        if kind == TokenKind::Identifier
          || (patterns && at_whole_pattern(kind))
          || at_keyword_as_parameter(p) =>
      {
        if at_whole_pattern(kind) {
          whole_pattern(p, kind);
        } else if patterns && kind == TokenKind::Identifier && tuple_struct_pattern_follows(p) {
          typed_pattern(p);
        } else {
          if kind != TokenKind::Identifier {
            p.report(Expectations::Tokens(vec![TokenKind::Identifier]));
          }
          let param = p.start();
          p.bump();
          param.complete(p, SyntaxKind::VariableReference);
        }
        if p.at(TokenKind::Colon) {
          // `name: out Type`: an exported function's result C reads through a pointer;
          // `name: take Type`, what C gives it to let go of.
          let annotation = p.start();
          p.bump();
          if p.source.at_param_mode() {
            let mode = p.start();
            p.bump();
            mode.complete(p, SyntaxKind::ExternMode);
          }
          type_expr(p);
          annotation.complete(p, SyntaxKind::TypeAnnotation);
        }
        if p.at(TokenKind::Equals) {
          let default = p.start();
          p.bump();
          value_after_equals(p);
          default.complete(p, SyntaxKind::ParameterDefault);
        }
        if p.at(TokenKind::Comma) {
          p.bump();
        } else if !p.at(TokenKind::RightParenthesis) {
          p.error_expected_one_of(&[TokenKind::Comma, TokenKind::RightParenthesis]);
          if p.at_end() {
            break m.complete(p, SyntaxKind::ArgumentList);
          }
        }
      }
      None => {
        p.expected(TokenKind::RightParenthesis);
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      _ => {
        p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightParenthesis]);
        if !list_item_progressed(p, TokenKind::RightParenthesis, |p| p.error()) {
          break m.complete(p, SyntaxKind::ArgumentList);
        }
      }
    }
  }
}

/// Whether a pattern that takes a whole value apart starts with `kind`.
fn at_whole_pattern(kind: TokenKind) -> bool {
  matches!(
    kind,
    TokenKind::LeftBrace | TokenKind::LeftBracket | TokenKind::LeftParenthesis
  )
}

fn whole_pattern(p: &mut Parser, kind: TokenKind) -> CompletedMarker {
  match kind {
    TokenKind::LeftBrace => struct_pattern(p),
    TokenKind::LeftBracket => array_pattern(p),
    _ => tuple_pattern(p),
  }
}

/// Whether the name here starts a tuple struct's pattern, `Meters(x)` or `units::Meters(x)`,
/// rather than being a name for the whole value.
fn tuple_struct_pattern_follows(p: &Parser) -> bool {
  let mut n = 1;
  while p.source.peek_nth_kind(n) == Some(TokenKind::DoubleColon)
    && p.source.peek_nth_kind(n + 1) == Some(TokenKind::Identifier)
  {
    n += 2;
  }
  p.source.peek_nth_kind(n) == Some(TokenKind::LeftParenthesis)
}

/// Whether a keyword is where a parameter's name goes (`f(is) = ...`): it's read as one once
/// that's reported, so that what comes after it still makes sense.
fn at_keyword_as_parameter(p: &mut Parser) -> bool {
  p.at_keyword()
    && matches!(
      p.source.peek_next_kind(),
      Some(TokenKind::Comma | TokenKind::Colon | TokenKind::Equals | TokenKind::RightParenthesis)
    )
}

/// `trait Name { f method(...) ; ... }` or `pub trait Name { ... }`.
pub(super) fn trait_definition(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  p.expect(TokenKind::Trait);
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(TokenKind::Function) => {
        let mm = p.start();
        p.bump();
        p.expect(TokenKind::Identifier);
        p.bump();
        parameters(p, false);
        if p.at(TokenKind::Colon) {
          type_annotation(p);
        }
        mm.complete(p, SyntaxKind::TraitMethodSignature);
        if p.at(TokenKind::Semicolon) {
          p.bump();
        } else if p.at(TokenKind::Function) && p.next_on_same_line() {
          p.missing_item_separator(TokenKind::Semicolon, "method");
        }
      }
      _ => {
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break;
        }
      }
    }
  }
  m.complete(p, SyntaxKind::TraitStatement)
}

/// `impl Trait for Type { f method(...) { ... } }`, or `impl Type { f name(...) { ... } }`:
/// the type's own functions (docs/design/type-functions.md).
pub(super) fn impl_definition(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.expect(TokenKind::Impl);
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  if p.peek() == Some(TokenKind::For) {
    p.bump();
    p.expect(TokenKind::Identifier);
    p.bump();
  }
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(TokenKind::Function) => {
        let mm = p.start();
        let inner = p.start();
        function_definition_inner(p, inner);
        mm.complete(p, SyntaxKind::ImplMethod);
      }
      _ => {
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break;
        }
      }
    }
  }
  m.complete(p, SyntaxKind::ImplStatement)
}

pub(super) fn let_stmt(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  p.expect(TokenKind::Let);
  p.bump();

  // A name, `{ ... }` or `[ ... ]` as a plain `let` writes them; any other pattern
  // (`Option::Some(value)`, `number n`, a literal) as a `match` case writes it, for a
  // `let ... else`.
  let plain_name = p.at(TokenKind::Identifier)
    && matches!(
      p.source.peek_next_kind(),
      Some(TokenKind::Equals | TokenKind::Colon)
    );
  match p.peek() {
    Some(TokenKind::Identifier) if plain_name => p.bump(),
    Some(TokenKind::LeftBrace) => {
      struct_pattern(p);
    }
    Some(TokenKind::LeftBracket) => {
      array_pattern(p);
    }
    Some(TokenKind::LeftParenthesis) => {
      tuple_pattern(p);
    }
    Some(
      TokenKind::Identifier
      | TokenKind::Number
      | TokenKind::String
      | TokenKind::Bytes
      | TokenKind::Boolean
      | TokenKind::Minus,
    ) => case_pattern(p),
    None | Some(_) => {
      p.error_expected_one_of(&[
        TokenKind::Identifier,
        TokenKind::LeftBrace,
        TokenKind::LeftBracket,
      ]);
    }
  }

  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }

  p.expect(TokenKind::Equals);
  p.bump();

  let parse_errors_before = p.parse_errors_emitted;
  let value = expr(p);
  if value.is_none() {
    if !p.at_end() {
      p.error();
    } else if p.parse_errors_emitted == parse_errors_before {
      // `let x =` at EOF: no diagnostic from `expr` yet. `let b = )'(;\n` at EOF: `expr` already
      // reported the bad initializer and line recovery consumed through `;` — skip a duplicate.
      p.error();
    }
  }

  if p.at(TokenKind::Else) {
    guard_else(p, value);
    return m.complete(p, SyntaxKind::LetElseStatement);
  }
  m.complete(p, SyntaxKind::LetStatement)
}

/// `guard <condition> else { <block> }`.
pub(super) fn guard_stmt(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  let condition = expr(p);
  if p.at(TokenKind::Else) {
    guard_else(p, condition);
  } else {
    p.expected(TokenKind::Else);
  }
  m.complete(p, SyntaxKind::GuardStatement)
}

/// A guard's `else { <block> }`, after `value` (decision 8 of docs/design/guards.md: a value
/// ending in a block is an error, the `else` would read as its own).
fn guard_else(p: &mut Parser, value: Option<CompletedMarker>) {
  if value.is_some_and(|v| {
    matches!(
      v.kind(p),
      Some(
        SyntaxKind::ConditionalExpression
          | SyntaxKind::MatchExpression
          | SyntaxKind::BlockExpression
          | SyntaxKind::ForExpression
      )
    )
  }) {
    p.report(Expectations::BlockBeforeGuardElse);
  }
  p.bump();
  if p.at(TokenKind::LeftBrace) {
    block_expr(p);
  } else {
    p.expected(TokenKind::LeftBrace);
  }
}

fn function_definition_inner(p: &mut Parser, m: Marker) -> CompletedMarker {
  p.expect(TokenKind::Function);
  p.bump();

  match p.peek() {
    Some(TokenKind::Identifier) => named_f(p, m),
    Some(TokenKind::LeftParenthesis) => anonymous_f(p, m),
    _ => {
      p.error_expected_one_of(&[TokenKind::Identifier, TokenKind::LeftParenthesis]);
      m.complete(p, SyntaxKind::Error)
    }
  }
}

pub(crate) fn struct_pattern(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  // Whether the last token was a `:`, which a literal value must follow.
  let mut after_colon = false;
  loop {
    let at_colon = p.at(TokenKind::Colon);
    match p.peek() {
      Some(TokenKind::LeftBrace) => {
        struct_pattern(p); // A nested struct pattern
      }
      Some(TokenKind::RightBrace) => {
        p.bump();
        break m.complete(p, SyntaxKind::StructPattern);
      }
      Some(TokenKind::LeftBracket) => {
        array_pattern(p);
      }
      Some(TokenKind::LeftParenthesis) => {
        tuple_pattern(p);
      }
      // A field's literal value (`kind: "circle"`): the field must equal it.
      Some(
        TokenKind::Number
        | TokenKind::String
        | TokenKind::Bytes
        | TokenKind::Boolean
        | TokenKind::Minus,
      ) if after_colon => {
        literal_values(p, SyntaxKind::LiteralPattern);
      }
      Some(TokenKind::Identifier) if after_colon && typed_pattern_follows(p) => {
        typed_pattern(p);
      }
      Some(TokenKind::Identifier) => p.bump(),
      Some(TokenKind::Comma) => p.bump(),
      Some(TokenKind::Colon) => p.bump(),
      Some(TokenKind::Pipe) => pattern_after_pipe(p),
      Some(_) => {
        p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightBrace]);
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break m.complete(p, SyntaxKind::StructPattern);
        }
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break m.complete(p, SyntaxKind::StructPattern);
      }
    }
    after_colon = at_colon;
  }
}

/// Whether the name here starts a typed pattern (`FileError::NotFound { path }`,
/// `Point { x }`, `string s`, `number | string`) rather than being a name on its own.
fn typed_pattern_follows(p: &Parser) -> bool {
  matches!(
    p.source.peek_nth_kind(1),
    Some(
      TokenKind::DoubleColon
        | TokenKind::LeftBrace
        | TokenKind::LeftParenthesis
        | TokenKind::LeftBracket
        | TokenKind::Identifier
        | TokenKind::Pipe
    )
  )
}

/// A part of a pattern that must have a type: the type, then a name or a pattern for the
/// part, if any (`FileError::NotFound { path }`, `string s`, `FileError::Denied`).
fn typed_pattern(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  typed_parts(p);
  m.complete(p, SyntaxKind::TypedPattern)
}

/// array_pattern = [ ident|struct_pattern|array_pattern|tuple_pattern|typed_pattern ,* ]
pub(crate) fn array_pattern(p: &mut Parser) -> CompletedMarker {
  list_pattern(
    p,
    TokenKind::LeftBracket,
    TokenKind::RightBracket,
    SyntaxKind::ArrayPattern,
  )
}

/// tuple_pattern = ( the parts an array pattern has, but `...` ,* )
pub(crate) fn tuple_pattern(p: &mut Parser) -> CompletedMarker {
  list_pattern(
    p,
    TokenKind::LeftParenthesis,
    TokenKind::RightParenthesis,
    SyntaxKind::TuplePattern,
  )
}

/// The parts of an array or tuple pattern, between `open` and `close`.
fn list_pattern(
  p: &mut Parser,
  open: TokenKind,
  close: TokenKind,
  kind: SyntaxKind,
) -> CompletedMarker {
  p.expect(open);
  let m = p.start();
  p.bump();

  loop {
    match p.peek() {
      Some(k) if k == close => {
        p.bump();
        break m.complete(p, kind);
      }
      Some(TokenKind::LeftBrace) => {
        struct_pattern(p);
      }
      Some(TokenKind::LeftBracket) => {
        array_pattern(p); // A nested array pattern
      }
      Some(TokenKind::LeftParenthesis) => {
        tuple_pattern(p);
      }
      // A literal value (`0`, `"circle"`, `true`, `-1`): the part must equal it.
      Some(
        TokenKind::Number
        | TokenKind::String
        | TokenKind::Bytes
        | TokenKind::Boolean
        | TokenKind::Minus,
      ) => {
        literal_values(p, SyntaxKind::LiteralPattern);
      }
      Some(TokenKind::Identifier) if typed_pattern_follows(p) => {
        typed_pattern(p);
      }
      Some(TokenKind::Identifier) => p.bump(),
      Some(TokenKind::Comma) => p.bump(),
      Some(TokenKind::Pipe) => pattern_after_pipe(p),
      // `...rest`: the elements after the ones before it. It comes last.
      // `...rest` (or a bare `...`): the elements between the ones before and after it.
      // A second one is reported when checked.
      Some(TokenKind::Ellipsis) => {
        let rest = p.start();
        p.bump();
        if p.at(TokenKind::Identifier) {
          p.bump();
        }
        rest.complete(p, SyntaxKind::RestPattern);
      }
      Some(_) => {
        p.expected_kinds_extend(&[TokenKind::Identifier, close]);
        if !list_item_progressed(p, close, |p| p.error()) {
          break m.complete(p, kind);
        }
      }
      None => {
        p.expected(close);
        break m.complete(p, kind);
      }
    }
  }
}

/// `extern "c" { ... }`, or `extern "c" from "library" { ... }`: foreign functions, one a
/// line (or `;` between them), each `f name(params): Type`, perhaps `= "symbol"`; `type
/// Name`s; and `struct`s C lays out.
pub(super) fn extern_block(p: &mut Parser) -> CompletedMarker {
  if p.source.at_extern_js() {
    return extern_js_block(p);
  }
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  p.bump();
  p.expect(TokenKind::String);
  p.bump();
  extern_from(p);
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(TokenKind::Function) => {
        extern_function(p);
        if p.at(TokenKind::Semicolon) {
          p.bump();
        }
      }
      Some(TokenKind::Struct) => {
        struct_definition(p);
        if p.at(TokenKind::Semicolon) {
          p.bump();
        }
      }
      Some(TokenKind::Identifier) if p.source.at_extern_type() => {
        let m = p.start();
        let word = p.start();
        p.bump();
        word.complete(p, SyntaxKind::ExternMode);
        p.bump();
        // `= f(params): Type`: a C function pointer's type.
        if p.at(TokenKind::Equals) {
          p.bump();
          if p.at(TokenKind::Function) {
            let signature = p.start();
            p.bump();
            extern_parameter_list(p);
            if p.at(TokenKind::Colon) {
              type_annotation(p);
            }
            signature.complete(p, SyntaxKind::ExternFunction);
          } else {
            p.expected(TokenKind::Function);
          }
        }
        m.complete(p, SyntaxKind::ExternType);
        if p.at(TokenKind::Semicolon) {
          p.bump();
        }
      }
      _ => {
        p.expected_kinds_extend(&[TokenKind::Function, TokenKind::RightBrace]);
        if !list_item_progressed(p, TokenKind::RightBrace, |p| p.error()) {
          break;
        }
      }
    }
  }
  m.complete(p, SyntaxKind::ExternBlock)
}

/// `from "name"`, if it's there: the library, or package, that has what's declared.
fn extern_from(p: &mut Parser) {
  if p.source.at_extern_from() {
    let from = p.start();
    p.bump();
    p.bump();
    from.complete(p, SyntaxKind::ExternFrom);
  }
}

/// `extern "js" { ... }`, or `pub extern "js" { ... }`, for others to use what it declares: what
/// JavaScript has (docs/design/browser.md). Each is a `type`, a function, or a `let`.
fn extern_js_block(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  p.bump();
  p.bump();
  // (`from "three"`: a package's.)
  extern_from(p);
  extern_items(p, |p| match p.peek() {
    Some(TokenKind::Function) => extern_js_function(p),
    Some(TokenKind::Let) => extern_property(p),
    Some(TokenKind::Identifier) if p.source.at_extern_type() => extern_js_type(p),
    _ => p.expected_kinds_extend(&[TokenKind::Function, TokenKind::Let]),
  });
  m.complete(p, SyntaxKind::ExternBlock)
}

/// `{ ... }`: what `item` reads, any number of times, with nothing or a `;` between them.
fn extern_items(p: &mut Parser, item: fn(&mut Parser)) {
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      _ => {
        let from = p.source.position();
        item(p);
        if p.source.position() == from
          && !list_item_progressed(p, TokenKind::RightBrace, |p| p.error())
        {
          break;
        }
        if p.at(TokenKind::Semicolon) {
          p.bump();
        }
      }
    }
  }
}

/// `type Name: Parent { members }`, each part but the name perhaps left out, and perhaps with `=
/// "itsName"` before the members. Or what else can be called something:
///
/// - `type Name = match { "name" => Type, _ => Type }`: the type each of some strings stands for.
/// - `type Name = { name: Type; other?: Type }`: options.
/// - `type Name = "one" | "other"`: one of some strings.
/// - `type Name = Type`: what's a `Name` there, and crosses as a `Type`.
fn extern_js_type(p: &mut Parser) {
  let m = p.start();
  let word = p.start();
  p.bump();
  word.complete(p, SyntaxKind::ExternMode);
  p.bump();
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  if p.at(TokenKind::Equals) {
    if p.source.at_equals_string_brace() {
      extern_symbol(p);
    } else {
      p.bump();
      match p.peek() {
        Some(TokenKind::Match) => {
          p.bump();
          extern_cases(p);
        }
        Some(TokenKind::LeftBrace) => extern_items(p, extern_property),
        Some(TokenKind::String) => {
          p.bump();
          while p.at(TokenKind::Pipe) {
            p.bump();
            p.expect(TokenKind::String);
            p.bump();
          }
        }
        _ => {
          type_expr(p);
        }
      }
      m.complete(p, SyntaxKind::ExternType);
      return;
    }
  }
  if p.at(TokenKind::LeftBrace) {
    extern_items(p, |p| match p.peek() {
      // (`f: number` is a property.)
      Some(TokenKind::Function)
        if !matches!(
          p.source.peek_next_kind(),
          Some(TokenKind::Colon | TokenKind::Question)
        ) =>
      {
        extern_js_function(p)
      }
      Some(_)
        if p.at(TokenKind::Let)
          || matches!(
            p.source.peek_next_kind(),
            Some(TokenKind::Colon | TokenKind::Question)
          ) =>
      {
        extern_property(p)
      }
      _ => p.expected_kinds_extend(&[TokenKind::Function, TokenKind::Let, TokenKind::Identifier]),
    });
  }
  m.complete(p, SyntaxKind::ExternType);
}

/// `{ "name" => Type, _ => Type }`.
fn extern_cases(p: &mut Parser) {
  p.expect(TokenKind::LeftBrace);
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      _ => {
        let progressed = list_item_progressed(p, TokenKind::RightBrace, |p| {
          let case = p.start();
          if !p.at(TokenKind::String) {
            p.expect(TokenKind::Identifier);
          }
          p.bump();
          p.expect(TokenKind::FatArrow);
          p.bump();
          type_expr(p);
          case.complete(p, SyntaxKind::ExternCase);
        });
        if !progressed {
          break;
        }
        if p.at(TokenKind::Comma) {
          p.bump();
        }
      }
    }
  }
}

/// `name: Type`, or `let name: Type` for one that's only read, perhaps `= "itsName"`. `name?: Type`
/// may not be there, and `let ::name: Type` is the type's own.
fn extern_property(p: &mut Parser) {
  let m = p.start();
  if p.at(TokenKind::Let)
    && !matches!(
      p.source.peek_next_kind(),
      Some(TokenKind::Colon | TokenKind::Question)
    )
  {
    p.bump();
    if p.at(TokenKind::DoubleColon) {
      p.bump();
    }
  }
  if p.at_any_name() || p.peek().is_some_and(TokenKind::is_word) {
    p.bump_name();
  } else {
    p.expect(TokenKind::Identifier);
  }
  if p.at(TokenKind::Question) {
    let optional = p.start();
    p.bump();
    optional.complete(p, SyntaxKind::ExternOptional);
  }
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  } else {
    p.expected(TokenKind::Colon);
  }
  extern_symbol(p);
  m.complete(p, SyntaxKind::ExternProperty);
}

/// `= "itsName"`, if it's here.
fn extern_symbol(p: &mut Parser) {
  if p.at(TokenKind::Equals) {
    let symbol = p.start();
    p.bump();
    p.expect(TokenKind::String);
    p.bump();
    symbol.complete(p, SyntaxKind::ExternSymbol);
  }
}

/// `f name(params): Type`, perhaps `= "itsName"`. A parameter that can be left out is `name?:
/// Type`, and one that takes any number of arguments `name: ...Type`.
fn extern_js_function(p: &mut Parser) {
  let m = p.start();
  p.bump();
  if p.at_any_name() {
    p.bump_name();
  } else {
    p.expect(TokenKind::Identifier);
  }
  p.expect(TokenKind::LeftParenthesis);
  let list = p.start();
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightParenthesis) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightParenthesis);
        break;
      }
      _ => {
        let progressed = list_item_progressed(p, TokenKind::RightParenthesis, |p| {
          if !p.at_any_name() {
            p.expect(TokenKind::Identifier);
            return;
          }
          let param = p.start();
          p.bump_name();
          param.complete(p, SyntaxKind::VariableReference);
          if p.at(TokenKind::Question) {
            let optional = p.start();
            p.bump();
            optional.complete(p, SyntaxKind::ExternOptional);
          }
          if p.at(TokenKind::Colon) {
            let annotation = p.start();
            p.bump();
            if p.at(TokenKind::Ellipsis) {
              let variadic = p.start();
              p.bump();
              variadic.complete(p, SyntaxKind::ExternVariadic);
            }
            type_expr(p);
            annotation.complete(p, SyntaxKind::TypeAnnotation);
          }
          if p.at(TokenKind::Comma) {
            p.bump();
          } else if !p.at(TokenKind::RightParenthesis) {
            p.error_expected_one_of(&[TokenKind::Comma, TokenKind::RightParenthesis]);
          }
        });
        if !progressed {
          break;
        }
      }
    }
  }
  list.complete(p, SyntaxKind::ArgumentList);
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  extern_symbol(p);
  m.complete(p, SyntaxKind::ExternFunction);
}

/// `f name(params): Type`, perhaps `= "symbol"`, in an `extern` block: no body.
fn extern_function(p: &mut Parser) {
  let m = p.start();
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  extern_parameter_list(p);
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  if p.at(TokenKind::Equals) {
    let symbol = p.start();
    p.bump();
    p.expect(TokenKind::String);
    p.bump();
    symbol.complete(p, SyntaxKind::ExternSymbol);
  }
  m.complete(p, SyntaxKind::ExternFunction);
}

/// A C function's parameters: `(name: Type, ...)`, each type perhaps after `out` or `take`.
fn extern_parameter_list(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::LeftParenthesis);
  let m = p.start();
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightParenthesis) => {
        p.bump();
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      Some(TokenKind::Identifier) => {
        let param = p.start();
        p.bump();
        param.complete(p, SyntaxKind::VariableReference);
        if p.at(TokenKind::Colon) {
          let annotation = p.start();
          p.bump();
          if p.source.at_extern_mode() {
            let mode = p.start();
            p.bump();
            mode.complete(p, SyntaxKind::ExternMode);
          }
          type_expr(p);
          annotation.complete(p, SyntaxKind::TypeAnnotation);
        }
        if p.at(TokenKind::Comma) {
          p.bump();
        } else if !p.at(TokenKind::RightParenthesis) {
          p.error_expected_one_of(&[TokenKind::Comma, TokenKind::RightParenthesis]);
          if p.at_end() {
            break m.complete(p, SyntaxKind::ArgumentList);
          }
        }
      }
      None => {
        p.expected(TokenKind::RightParenthesis);
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      _ => {
        p.expected_kinds_extend(&[TokenKind::Identifier, TokenKind::RightParenthesis]);
        if !list_item_progressed(p, TokenKind::RightParenthesis, |p| p.error()) {
          break m.complete(p, SyntaxKind::ArgumentList);
        }
      }
    }
  }
}

/// `unsafe { ... }`: a block in which raw memory can be read.
pub(super) fn unsafe_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  block_expr(p);
  m.complete(p, SyntaxKind::UnsafeExpression)
}

/// `export type cname = Type`: the Duckstruct type `Type`, which C holds as a `cname *`.
pub(super) fn export_type(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  let word = p.start();
  p.bump();
  word.complete(p, SyntaxKind::Export);
  // `type`, then the C name.
  p.bump();
  p.expect(TokenKind::Identifier);
  p.bump();
  p.expect(TokenKind::Equals);
  p.bump();
  type_expr(p);
  m.complete(p, SyntaxKind::ExportType)
}

pub(super) fn function_definition(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  if p.at(TokenKind::Pub) {
    p.bump();
  }
  // `export f name(...)`: a function C calls by its name.
  if p.source.at_export() {
    let word = p.start();
    p.bump();
    word.complete(p, SyntaxKind::Export);
  }
  function_definition_inner(p, m)
}

fn named_f(p: &mut Parser, m: Marker) -> CompletedMarker {
  p.expect(TokenKind::Identifier);
  p.bump();
  // `f name<T, U: Trait>(...)`.
  type_params(p, true);
  parameter_list(p);
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  match p.peek() {
    Some(TokenKind::Equals) => {
      p.bump();
      expr(p);
      m.complete(p, SyntaxKind::NamedFunctionExpression)
    }
    Some(TokenKind::LeftBrace) => {
      block_expr(p);
      m.complete(p, SyntaxKind::NamedFunction)
    }
    _ => {
      p.error_expected_one_of(&[TokenKind::Equals, TokenKind::LeftBrace]);
      m.complete(p, SyntaxKind::NamedFunction)
    }
  }
}

fn anonymous_f(p: &mut Parser, m: Marker) -> CompletedMarker {
  parameter_list(p);
  if p.at(TokenKind::Colon) {
    type_annotation(p);
  }
  match p.peek() {
    Some(TokenKind::Equals) => {
      p.bump();
      expr(p);
      m.complete(p, SyntaxKind::AnonymousFunctionExpression)
    }
    Some(TokenKind::LeftBrace) => {
      block_expr(p);
      m.complete(p, SyntaxKind::AnonymousFunction)
    }
    _ => {
      p.error_expected_one_of(&[TokenKind::Equals, TokenKind::LeftBrace]);
      m.complete(p, SyntaxKind::AnonymousFunction)
    }
  }
}

pub(crate) fn argument_list(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::LeftParenthesis);
  let m = p.start();
  p.bump();
  let mut on_expr = false;

  loop {
    match p.peek() {
      Some(TokenKind::RightParenthesis) => {
        p.bump();
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      None => {
        p.expected(TokenKind::RightParenthesis);
        break m.complete(p, SyntaxKind::ArgumentList);
      }
      Some(TokenKind::Comma) => {
        if !on_expr {
          p.error_expected_one_of(&[TokenKind::Comma]);
        }
        on_expr = false;
        p.bump();
      }
      _ => {
        if on_expr {
          p.error_expected_one_of(&[TokenKind::Comma]);
        }
        on_expr = true;
        if !list_item_progressed(p, TokenKind::RightParenthesis, |p| {
          if p.at_named_argument() {
            let named = p.start();
            p.bump();
            p.bump();
            value_after_equals(p);
            named.complete(p, SyntaxKind::NamedArgument);
          } else if p.at(TokenKind::Ellipsis) {
            // `...xs`: each of an array's elements.
            let spread = p.start();
            p.bump();
            p.struct_literals(true, expr);
            spread.complete(p, SyntaxKind::UnaryExpression);
          } else {
            p.struct_literals(true, expr);
          }
        }) {
          break m.complete(p, SyntaxKind::ArgumentList);
        }
      }
    }
  }
}

pub(crate) fn block_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::LeftBrace);
  let m = p.start();
  p.bump();

  loop {
    match p.peek() {
      None => {
        p.expected(TokenKind::RightBrace);
        return m.complete(p, SyntaxKind::BlockExpression);
      }
      Some(TokenKind::RightBrace) => {
        p.bump();
        return m.complete(p, SyntaxKind::BlockExpression);
      }
      _ => {
        if !list_item_progressed(p, TokenKind::RightBrace, |p| {
          p.struct_literals(true, statements::stmt);
        }) {
          return m.complete(p, SyntaxKind::BlockExpression);
        }
      }
    }
  }
}

/// The body of an `if`, an `else` or a loop: any expression, but `{}` is an empty block here,
/// not the empty object it is where a value goes.
fn body(p: &mut Parser) -> Option<CompletedMarker> {
  if p.peek() == Some(TokenKind::LeftBrace)
    && p.source.peek_nth_kind(1) == Some(TokenKind::RightBrace)
  {
    return Some(block_expr(p));
  }
  expr(p)
}

pub(crate) fn conditional_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::If);
  let conditional_expr_marker = p.start();
  p.bump();
  {
    let m = p.start();
    p.struct_literals(false, expr);
    m.complete(p, SyntaxKind::ConditionalPredicate);
  }

  let m = p.start();
  body(p);
  m.complete(p, SyntaxKind::IfCondition);

  if p.peek() == Some(TokenKind::Else) {
    p.bump();
    let m = p.start();
    // `else` with nothing after it.
    if body(p).is_none() && p.at_end() {
      p.error();
    }
    m.complete(p, SyntaxKind::ElseCondition);
  }
  conditional_expr_marker.complete(p, SyntaxKind::ConditionalExpression)
}

/// `match subject { Type name => value, _ => value }`: cases separated by commas (a
/// trailing one allowed).
pub(crate) fn match_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  {
    let s = p.start();
    p.struct_literals(false, expr);
    s.complete(p, SyntaxKind::MatchSubject);
  }
  if !p.at(TokenKind::LeftBrace) {
    p.expected(TokenKind::LeftBrace);
    return m.complete(p, SyntaxKind::MatchExpression);
  }
  p.bump();
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None | Some(TokenKind::Let) => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      Some(
        TokenKind::Identifier
        | TokenKind::LeftParenthesis
        | TokenKind::LeftBracket
        | TokenKind::LeftBrace
        | TokenKind::Function
        | TokenKind::Number
        | TokenKind::String
        | TokenKind::Bytes
        | TokenKind::Boolean
        | TokenKind::Minus,
      ) => {
        match_case(p);
        if p.at(TokenKind::Comma) {
          p.bump();
        } else if !p.at(TokenKind::RightBrace) {
          p.expected(TokenKind::Comma);
        }
      }
      // Not the start of a case: reported, and skipped (`error` consumes it).
      _ => p.error_expected_one_of(&[TokenKind::Identifier, TokenKind::RightBrace]),
    }
  }
  m.complete(p, SyntaxKind::MatchExpression)
}

/// `Type name => value` or `Type <pattern> => value` (`Point { x, y }`), the name or
/// pattern optional; `_` as the type matches anything. Or an array pattern alone
/// (`[first, ...rest] => value`), or a literal case (`0 => value`, `"quit" | "q" => value`).
/// Any may have a guard: `... where condition =>`.
fn match_case(p: &mut Parser) {
  p.struct_literals(true, match_case_inner);
}

/// A `match` case's pattern without its literal form: a type, then a name or `{ ... }`
/// (`Option::Some(value)`, `number n`, `_`, `x`), or an array pattern alone
/// (`[a, b]`, which only an array matches). A literal is a `MatchLiteral`.
fn case_pattern(p: &mut Parser) {
  case_pattern_alone(p);
  while p.at(TokenKind::Pipe) {
    pattern_after_pipe(p);
    if p.at(TokenKind::FatArrow) || p.at(TokenKind::Where) || p.at_end() {
      break;
    }
    case_pattern_alone(p);
  }
}

/// Whether a value a pattern can test for starts here (`0`, `"quit"`, `-1`).
fn at_literal_value(p: &mut Parser) -> bool {
  starts_literal_value(p.peek())
}

fn starts_literal_value(kind: Option<TokenKind>) -> bool {
  matches!(
    kind,
    Some(
      TokenKind::Number
        | TokenKind::String
        | TokenKind::Bytes
        | TokenKind::Boolean
        | TokenKind::Minus
    )
  )
}

/// A value to test for, or several with `|` between them (`1 | 3`), any of which matches: a
/// `|` in a pattern is never the operator on integers.
fn literal_values(p: &mut Parser, kind: SyntaxKind) {
  let values = p.start();
  p.pipes_end_in(expr);
  while p.at(TokenKind::Pipe) && starts_literal_value(p.source.peek_nth_kind(1)) {
    p.bump();
    p.pipes_end_in(expr);
  }
  values.complete(p, kind);
}

/// A `|` after a pattern that can't be one of several: reported, and skipped.
fn pattern_after_pipe(p: &mut Parser) {
  p.report(Expectations::OrPattern);
  p.bump();
}

fn case_pattern_alone(p: &mut Parser) {
  if at_literal_value(p) {
    literal_values(p, SyntaxKind::MatchLiteral);
    return;
  }
  let pattern = p.start();
  if p.at(TokenKind::LeftBracket) {
    array_pattern(p);
  } else if p.at(TokenKind::LeftParenthesis) {
    tuple_pattern(p);
  } else {
    typed_parts(p);
  }
  pattern.complete(p, SyntaxKind::MatchPattern);
}

/// A type, then a name or a pattern for the value, if any. An array pattern takes no type
/// (`array [a, b]` is written `[a, b]`): one after a type is reported, and parsed.
fn typed_parts(p: &mut Parser) {
  if p.at(TokenKind::Identifier) && p.source.peek_nth_kind(1) == Some(TokenKind::LeftBracket) {
    p.report(Expectations::TypedArrayPattern);
  }
  // A `|` before a value (`string | 0`) isn't the type's: `case_pattern` reports it.
  union_type(p, |p| !starts_literal_value(p.source.peek_nth_kind(1)));
  match p.peek() {
    Some(TokenKind::Identifier) => p.bump(),
    Some(TokenKind::LeftBrace) => {
      struct_pattern(p);
    }
    Some(TokenKind::LeftBracket) => {
      array_pattern(p);
    }
    Some(TokenKind::LeftParenthesis) => {
      tuple_pattern(p);
    }
    _ => {}
  }
}

fn match_case_inner(p: &mut Parser) {
  let m = p.start();
  case_pattern(p);
  if p.at(TokenKind::Where) {
    let guard = p.start();
    p.bump();
    expr(p);
    guard.complete(p, SyntaxKind::MatchGuard);
  }
  if p.at(TokenKind::FatArrow) {
    p.bump();
    expr(p);
  } else {
    p.expected(TokenKind::FatArrow);
  }
  m.complete(p, SyntaxKind::MatchCase);
}

/// `[a, b]`, or a map: `[key: value, ...]`, and `[:]` with no entries.
pub(crate) fn array_literal(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::LeftBracket);
  let m = p.start();
  p.bump();

  if p.peek() == Some(TokenKind::Colon) {
    p.bump();
    if p.at(TokenKind::RightBracket) {
      p.bump();
    } else {
      p.expected(TokenKind::RightBracket);
    }
    return m.complete(p, SyntaxKind::MapExpression);
  }

  // Which it is, the first item says: a `:` after it makes it a key.
  let mut kind = None;
  let of = |kind: Option<SyntaxKind>| kind.unwrap_or(SyntaxKind::ArrayExpression);
  loop {
    match p.peek() {
      Some(TokenKind::RightBracket) => {
        p.bump();
        break m.complete(p, of(kind));
      }
      None => {
        p.expected(TokenKind::RightBracket);
        break m.complete(p, of(kind));
      }
      Some(TokenKind::Comma) => {
        p.bump();
      }
      _ => {
        if !list_item_progressed(p, TokenKind::RightBracket, |p| {
          p.struct_literals(true, |p| {
            let item = expr(p);
            let at_value = p.peek() == Some(TokenKind::Colon);
            if kind.is_none() && at_value {
              kind = Some(SyntaxKind::MapExpression);
            }
            let kind = *kind.get_or_insert(SyntaxKind::ArrayExpression);
            if let (SyntaxKind::MapExpression, Some(key)) = (kind, item) {
              let entry = key.precede(p);
              if at_value {
                p.bump();
              }
              if at_value && !matches!(p.peek(), Some(TokenKind::Comma | TokenKind::RightBracket)) {
                expr(p);
              } else {
                p.report(Expectations::MapValue);
              }
              entry.complete(p, SyntaxKind::MapEntry);
            }
          });
        }) {
          break m.complete(p, of(kind));
        }
        let ended = matches!(
          p.peek(),
          None | Some(TokenKind::Comma | TokenKind::RightBracket)
        );
        if kind == Some(SyntaxKind::MapExpression) && !ended && p.next_on_same_line() {
          p.missing_item_separator(TokenKind::Comma, "item");
        }
      }
    }
  }
}

/// What's in a struct literal or an object after its `{`, and the closing `}`: comma-separated
/// `key: expr` fields, and before them perhaps a `...base`, which gives the ones left out.
pub(crate) fn literal_fields(p: &mut Parser) {
  if p.at(TokenKind::Ellipsis) {
    struct_base(p);
    if p.peek() == Some(TokenKind::Comma) {
      p.bump();
    } else if p.peek() != Some(TokenKind::RightBrace) && p.next_on_same_line() {
      p.missing_item_separator(TokenKind::Comma, "field");
    }
  }
  written_fields(p);
}

/// `...base`.
fn struct_base(p: &mut Parser) {
  let m = p.start();
  p.bump();
  if matches!(p.peek(), Some(TokenKind::Comma | TokenKind::RightBrace)) {
    p.report(Expectations::StructBaseValue);
  } else {
    expr(p);
  }
  m.complete(p, SyntaxKind::StructBase);
}

/// Fields up to a closing `}`. A `...base` among them is a mistake.
fn written_fields(p: &mut Parser) {
  loop {
    match p.peek() {
      Some(TokenKind::RightBrace) => {
        p.bump();
        break;
      }
      None => {
        p.expected(TokenKind::RightBrace);
        break;
      }
      _ => {
        if !list_item_progressed(p, TokenKind::RightBrace, |p| {
          if p.at(TokenKind::Ellipsis) {
            p.report(Expectations::StructBaseFirst);
            struct_base(p);
          } else {
            object_field(p);
          }
        }) {
          break;
        }
        if p.peek() == Some(TokenKind::Comma) {
          p.bump();
        } else if p.peek() != Some(TokenKind::RightBrace) && p.next_on_same_line() {
          p.missing_item_separator(TokenKind::Comma, "field");
        }
      }
    }
  }
}

/// `{ field: expr, ... }`: an anonymous object (`at_object_start` decided it isn't a
/// block).
pub(crate) fn object_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.bump();
  p.struct_literals(true, literal_fields);
  m.complete(p, SyntaxKind::ObjectExpression)
}

/// After the name (or path) `name`: `Name { field: expr, ... }`, a struct literal, when a
/// `{` follows on the same line. In a header, where that `{` starts the body, only one that
/// looks like a struct literal is read as one, after reporting that it needs brackets.
pub(crate) fn maybe_struct_literal(p: &mut Parser, name: CompletedMarker) -> CompletedMarker {
  if p.peek() != Some(TokenKind::LeftBrace) || !p.next_on_same_line() {
    return name;
  }
  if !p.struct_literals_allowed() {
    if !p.at_object_with_fields() {
      return name;
    }
    p.report(Expectations::StructLiteralInHeader);
  }
  let m = name.precede(p);
  p.bump();
  p.struct_literals(true, literal_fields);
  m.complete(p, SyntaxKind::StructLiteralExpression)
}

/// `new { field: expr, ... }` anonymous object or `new TypeName { ... }` struct construction:
/// the old form, reported as a mistake (`new` isn't written any more) and read as before.
pub(crate) fn new_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  p.expect(TokenKind::Identifier);
  p.bump();
  if p.peek() == Some(TokenKind::LeftBrace) {
    p.bump();
    literal_fields(p);
    return m.complete(p, SyntaxKind::ObjectExpression);
  }
  path_or_variable_ref(p);
  p.expect(TokenKind::LeftBrace);
  p.bump();
  literal_fields(p);
  m.complete(p, SyntaxKind::StructLiteralExpression)
}

pub(crate) fn object_field(p: &mut Parser) -> CompletedMarker {
  // Any word can be a field's name, where a `:` says that's what it is.
  let named = p.source.peek_next_kind() == Some(TokenKind::Colon);
  if named && p.peek().is_some_and(TokenKind::is_word) {
    let m = p.start();
    let key = p.start();
    p.bump_name();
    key.complete(p, SyntaxKind::ObjectFieldKey);
    p.bump();
    let value = p.start();
    expr(p);
    value.complete(p, SyntaxKind::ObjectFieldValue);
    return m.complete(p, SyntaxKind::ObjectField);
  }
  p.expect(TokenKind::Identifier);
  let m = p.start();
  // Shorthand `x`: the variable `x` as field `x`.
  if p.at(TokenKind::Identifier)
    && matches!(
      p.source.peek_next_kind(),
      Some(TokenKind::Comma | TokenKind::RightBrace)
    )
  {
    let v = p.start();
    path_or_variable_ref(p);
    v.complete(p, SyntaxKind::ObjectFieldValue);
    return m.complete(p, SyntaxKind::ObjectField);
  }
  {
    let m = p.start();
    p.bump();
    m.complete(p, SyntaxKind::ObjectFieldKey);
  }
  p.expect(TokenKind::Colon);
  p.bump();
  {
    let m = p.start();
    expr(p);
    m.complete(p, SyntaxKind::ObjectFieldValue);
  }
  m.complete(p, SyntaxKind::ObjectField)
}

/// `test "name" { ... }`: the block is a function's body, as each test is called; or
/// `test` before a call, which a testing library's tests start with. A benchmark is the same with
/// `bench`.
pub(super) fn test_stmt(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  let kind = match p.source.at_bench() {
    true => SyntaxKind::BenchStatement,
    false => SyntaxKind::TestStatement,
  };
  // `test` or `bench`.
  p.bump();
  if p.at(TokenKind::Identifier) {
    expr(p);
    return m.complete(p, kind);
  }
  p.struct_literals(false, expr);
  if p.at(TokenKind::LeftBrace) {
    let body = p.start();
    block_expr(p);
    body.complete(p, SyntaxKind::AnonymousFunction);
  } else {
    p.expected(TokenKind::LeftBrace);
  }
  m.complete(p, kind)
}

/// `with let name = value { ... }`: the block, with `name`, which is closed as it ends.
pub(crate) fn with_expr(p: &mut Parser) -> CompletedMarker {
  let m = p.start();
  // `with`, then `let`.
  p.bump();
  p.bump();
  {
    let m = p.start();
    p.expect(TokenKind::Identifier);
    p.bump();
    m.complete(p, SyntaxKind::WithName);
  }
  p.expect(TokenKind::Equals);
  p.bump();
  {
    let m = p.start();
    p.struct_literals(false, expr);
    m.complete(p, SyntaxKind::WithValue);
  }
  if p.at(TokenKind::LeftBrace) {
    block_expr(p);
  } else {
    p.report(Expectations::WithBlock);
  }
  m.complete(p, SyntaxKind::WithExpression)
}

/// The name of a loop's state, or `(a, b)`, `{ a, b }` or `[a, b]` taking it apart, as a
/// plain `let` writes them.
fn state_name(p: &mut Parser) {
  match p.peek() {
    Some(TokenKind::LeftBrace) => {
      struct_pattern(p);
    }
    Some(TokenKind::LeftBracket) => {
      array_pattern(p);
    }
    Some(TokenKind::LeftParenthesis) => {
      tuple_pattern(p);
    }
    _ => {
      p.expect(TokenKind::Identifier);
      let m = p.start();
      p.bump();
      m.complete(p, SyntaxKind::Identifier);
    }
  }
}

/// `while condition body`, or with a state, `while condition |init| |state| body`: the
/// state starts as `init`, and while `condition` holds, the body's value replaces it.
pub(crate) fn while_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::While);
  let m = p.start();
  p.bump();
  {
    let m = p.start();
    p.pipes_end_in(|p| p.struct_literals(false, expr));
    m.complete(p, SyntaxKind::WhileCondition);
  }
  if p.at(TokenKind::Pipe) {
    {
      let m = p.start();
      p.bump();
      p.pipes_end_in(expr);
      p.expect(TokenKind::Pipe);
      p.bump();
      m.complete(p, SyntaxKind::WhileInit);
    }
    // Without `|state|`, what follows is still read as the body.
    if p.at(TokenKind::Pipe) {
      let m = p.start();
      p.bump();
      state_name(p);
      p.expect(TokenKind::Pipe);
      p.bump();
      m.complete(p, SyntaxKind::WhileState);
    } else {
      p.report(Expectations::WhileState);
    }
  }
  {
    let m = p.start();
    body(p);
    m.complete(p, SyntaxKind::WhileBody);
  }
  m.complete(p, SyntaxKind::WhileExpression)
}

pub(crate) fn for_expr(p: &mut Parser) -> CompletedMarker {
  p.expect(TokenKind::For);
  let m = p.start();
  p.bump();

  // A name, or `{ ... }` or `[ ... ]` taking each element apart, as a plain `let` writes
  // them.
  {
    let m = p.start();
    match p.peek() {
      Some(TokenKind::Identifier) if tuple_struct_pattern_follows(p) => {
        typed_pattern(p);
      }
      Some(TokenKind::Identifier) => p.bump(),
      Some(TokenKind::LeftBrace) => {
        struct_pattern(p);
      }
      Some(TokenKind::LeftBracket) => {
        array_pattern(p);
      }
      Some(TokenKind::LeftParenthesis) => {
        tuple_pattern(p);
      }
      _ => p.error_expected_one_of(&[
        TokenKind::Identifier,
        TokenKind::LeftBrace,
        TokenKind::LeftBracket,
        TokenKind::LeftParenthesis,
      ]),
    }
    m.complete(p, SyntaxKind::ForPattern);
  }

  p.expect(TokenKind::In);
  {
    let m = p.start();
    p.bump();
    p.pipes_end_in(|p| p.struct_literals(false, expr));
    m.complete(p, SyntaxKind::ForInExpression);
  }

  if p.at(TokenKind::Where) {
    let m = p.start();
    p.bump();
    p.pipes_end_in(|p| p.struct_literals(false, expr));
    m.complete(p, SyntaxKind::ForWhereCondition);
  }

  // `|| |acc|`: a fold with no starting value, which starts from the first element. (A
  // `||` with no `|` after it is an "or", read with the expression before it.)
  if p.at(TokenKind::Or) {
    let m = p.start();
    p.bump();
    m.complete(p, SyntaxKind::ForFromFirst);
  } else if p.at(TokenKind::Pipe) {
    let m = p.start();
    p.bump();

    p.pipes_end_in(expr);

    p.expect(TokenKind::Pipe);
    p.bump();

    m.complete(p, SyntaxKind::ForPipePattern);
  }

  // `|acc|` or `|acc, i|`: the index is optional.
  if p.at(TokenKind::Pipe) {
    let m = p.start();
    p.bump();

    state_name(p);
    if p.at(TokenKind::Comma) {
      p.bump();
      p.expect(TokenKind::Identifier);
      {
        let mm = p.start();
        p.bump();
        mm.complete(p, SyntaxKind::Identifier);
      }
    }
    p.expect(TokenKind::Pipe);
    p.bump();

    m.complete(p, SyntaxKind::ForFoldParams);
  }

  {
    let m = p.start();
    body(p);
    m.complete(p, SyntaxKind::ForBody);
  }

  m.complete(p, SyntaxKind::ForExpression)
}
