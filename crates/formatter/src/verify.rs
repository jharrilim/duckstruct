//! The check that formatting changed only how a program looks: its syntax tree and its
//! comments are the same before and after.
//!
//! What the formatter may change is left out of the comparison: spaces, `;`, commas, and
//! the `=` before a function's body when that body is a block (`f g() = { a }` is
//! `f g() { a }`).

use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, WalkEvent};

use crate::comments::{clean, is_trivia};

#[derive(Debug, PartialEq)]
enum Part {
  Open(SyntaxKind),
  Token(SyntaxKind, String),
  Close,
}

/// Compares two trees without errors. `Err` says where they first differ.
pub fn same_program(before: &SyntaxNode, after: &SyntaxNode) -> Result<(), String> {
  let (before_parts, before_comments) = parts(before);
  let (after_parts, after_comments) = parts(after);
  compare("code", &before_parts, &after_parts)?;
  compare("comments", &before_comments, &after_comments)
}

fn compare<T: PartialEq + std::fmt::Debug>(
  what: &str,
  before: &[T],
  after: &[T],
) -> Result<(), String> {
  let len = before.len().max(after.len());
  match (0..len).find(|&i| before.get(i) != after.get(i)) {
    None => Ok(()),
    Some(i) => Err(format!(
      "{what} differ: {:?} became {:?}",
      before.get(i),
      after.get(i)
    )),
  }
}

fn parts(root: &SyntaxNode) -> (Vec<Part>, Vec<String>) {
  let mut parts = Vec::new();
  let mut comments = Vec::new();
  for event in root.preorder_with_tokens() {
    match event {
      WalkEvent::Enter(SyntaxElement::Node(node)) => parts.push(Part::Open(kind(&node))),
      WalkEvent::Leave(SyntaxElement::Node(_)) => parts.push(Part::Close),
      WalkEvent::Enter(SyntaxElement::Token(token)) => match token.kind() {
        SyntaxKind::Comment => comments.push(clean(token.text())),
        k if is_trivia(k) => {}
        SyntaxKind::Semicolon | SyntaxKind::Comma => {}
        SyntaxKind::Equals if token.parent().is_some_and(|p| kind(&p) != p.kind()) => {}
        k => parts.push(Part::Token(k, token.text().to_string())),
      },
      WalkEvent::Leave(SyntaxElement::Token(_)) => {}
    }
  }
  (parts, comments)
}

/// The node's kind, the same for a function with a block body however it's written.
fn kind(node: &SyntaxNode) -> SyntaxKind {
  let block_body = || {
    node
      .children()
      .any(|c| c.kind() == SyntaxKind::BlockExpression)
  };
  match node.kind() {
    SyntaxKind::NamedFunctionExpression if block_body() => SyntaxKind::NamedFunction,
    SyntaxKind::AnonymousFunctionExpression if block_body() => SyntaxKind::AnonymousFunction,
    kind => kind,
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  fn same(before: &str, after: &str) -> bool {
    let tree = |source: &str| {
      let parsed = parser::parse(source);
      assert_eq!(parsed.errors, [], "{source}");
      parsed.syntax()
    };
    same_program(&tree(before), &tree(after)).is_ok()
  }

  #[test]
  fn spaces_semicolons_and_commas_may_change() {
    assert!(same("let a = 1;\nb", "let  a=1\n\nb;"));
    assert!(same("[1 2]", "[\n  1,\n  2,\n]"));
  }

  #[test]
  fn a_block_body_may_lose_its_equals() {
    assert!(same("f g() = { a }", "f g() { a }"));
    assert!(same("h(f(x): number = { x })", "h(f(x): number { x })"));
  }

  #[test]
  fn an_object_body_may_not_become_a_block() {
    assert!(!same("f g(n) = { n, m: 1 }", "f g(n) { { n, m: 1 } }"));
    assert!(!same("f g(n) = { n, }", "f g(n) { n }"));
  }

  #[test]
  fn other_equals_count() {
    assert!(!same("f g() = { let a = 1 }", "f g() { let b = 1 }"));
    assert!(!same("let a = b", "let a = c"));
  }

  #[test]
  fn losing_a_semicolon_that_matters_is_found() {
    assert!(!same("a;\n-b", "a\n-b"));
  }

  #[test]
  fn line_breaks_that_matter_are_found() {
    assert!(!same("a(b)", "a\n(b)"));
    assert!(!same("a[b]", "a\n[b]"));
    assert!(same("a.b + c", "a\n  .b\n  + c"));
  }

  #[test]
  fn comments_must_all_stay_in_order() {
    assert!(same("a // b  \n/* c */", "a // b\n\n/* c */\n"));
    assert!(!same("a // b", "a"));
    assert!(!same("a /* b */ /* c */", "a /* c */ /* b */"));
    assert!(!same("a // b\n// c", "a // b // c"));
  }

  #[test]
  fn strings_must_stay_exactly_as_they_are() {
    assert!(!same("\"a\n b\"", "\"a\nb\""));
  }
}
