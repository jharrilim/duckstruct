/// Our AST is essentially a typed version of the CST that the parser produces.
/// It isn't quite abstract per-se since the underlying CST nodes are still
/// accessible internally.
// lib.rs
pub mod expr;
pub mod num;
pub mod pat;
pub mod stmt;
pub mod ty;

pub use expr::Expr;
pub use pat::Pat;
pub use stmt::Stmt;

use syntax::{SyntaxKind, SyntaxNode, TextRange};

/// Where `node` is in the source, without the blank lines and comments after it, which the
/// parser puts in it.
pub(crate) fn span_of(node: &SyntaxNode) -> TextRange {
  let range = node.text_range();
  let mut last = node.last_token();
  while let Some(token) = last {
    if !matches!(token.kind(), SyntaxKind::Whitespace | SyntaxKind::Comment) {
      let end = token.text_range().end();
      return TextRange::new(range.start(), end.max(range.start()));
    }
    last = token.prev_token();
  }
  range
}

#[derive(Debug, Clone)]
pub struct Root(SyntaxNode);

impl Root {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    if node.kind() == SyntaxKind::Root {
      Some(Self(node))
    } else {
      None
    }
  }

  pub fn stmts(&self) -> impl Iterator<Item = Stmt> {
    self.0.children().filter_map(Stmt::cast)
  }

  /// Underlying syntax tree (e.g. for IDE trivia / position queries).
  pub fn syntax(&self) -> SyntaxNode {
    self.0.clone()
  }
}
