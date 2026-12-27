use syntax::SyntaxKind;

use crate::parse_error::ParseError;

#[derive(Debug, Clone, PartialEq)]
pub(super) enum Event {
  StartNode {
    kind: SyntaxKind,
    forward_parent: Option<usize>,
  },
  AddToken,
  /// The same, as a name: a keyword where only a name can be (`cache.match`).
  AddName,
  FinishNode,
  Placeholder,
  Error(ParseError),
}
