use syntax::{SyntaxElement, SyntaxKind, SyntaxNode};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Pat {
  Ident(Ident),
  Array(Array),
  Object(Object),
  Rest(Rest),
  Literal(Literal),
  Typed(Typed),
}

impl Pat {
  /// A pattern node: `{ x, y: alias, z: { ... } }` or `[a, _, [b]]`. Names in a pattern
  /// are tokens, nested patterns are child nodes, so this walks both in order.
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    let result = match node.kind() {
      SyntaxKind::ArrayPattern => Self::Array(Array {
        items: node
          .children_with_tokens()
          .filter_map(|el| match el {
            SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => {
              Some(Pat::Ident(Ident {
                name: t.text().to_string(),
              }))
            }
            SyntaxElement::Node(n) => Pat::cast(n),
            _ => None,
          })
          .collect(),
      }),
      SyntaxKind::LiteralPattern => Self::Literal(Literal(node)),
      SyntaxKind::TypedPattern => Self::Typed(Typed(node)),
      // `...name`: the name after the `...` (none for a bare `...`).
      SyntaxKind::RestPattern => Self::Rest(Rest {
        name: node
          .children_with_tokens()
          .filter_map(SyntaxElement::into_token)
          .find(|t| t.kind() == SyntaxKind::Identifier)
          .map(|t| t.text().to_string()),
        span: node.text_range(),
      }),
      SyntaxKind::StructPattern => {
        // `key` binds field `key` to a variable of the same name; `key: alias` to `alias`;
        // `key: <pattern>` destructures the field further.
        let mut items = Vec::new();
        let mut key: Option<String> = None;
        let mut after_colon = false;
        for el in node.children_with_tokens() {
          match el {
            SyntaxElement::Token(t) => match t.kind() {
              SyntaxKind::Identifier => {
                let name = t.text().to_string();
                match key.take() {
                  Some(k) if after_colon => items.push((k, Pat::Ident(Ident { name }))),
                  Some(k) => {
                    items.push((k.clone(), Pat::Ident(Ident { name: k })));
                    key = Some(name);
                  }
                  None => key = Some(name),
                }
                after_colon = false;
              }
              SyntaxKind::Colon => after_colon = true,
              SyntaxKind::Comma | SyntaxKind::RightBrace => {
                if let Some(k) = key.take() {
                  items.push((k.clone(), Pat::Ident(Ident { name: k })));
                }
                after_colon = false;
              }
              _ => {}
            },
            SyntaxElement::Node(n) => {
              if let (Some(k), true, Some(p)) = (key.take(), after_colon, Pat::cast(n)) {
                items.push((k, p));
              }
              after_colon = false;
            }
          }
        }
        Self::Object(Object { items })
      }
      _ => return None,
    };

    Some(result)
  }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Ident {
  pub name: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Array {
  pub items: Vec<Pat>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Object {
  pub items: Vec<(String, Pat)>,
}

/// A literal value in a pattern (`[0, y]`, `{ kind: "circle" }`): the part must equal it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Literal(SyntaxNode);

impl Literal {
  pub fn expr(&self) -> Option<crate::expr::Expr> {
    self.0.children().find_map(crate::expr::Expr::cast)
  }

  pub fn span(&self) -> syntax::TextRange {
    self.0.text_range()
  }
}

/// A part of a pattern that must have a type, then a name or a pattern for it
/// (`FileError::NotFound { path }`, `string s`, `FileError::Denied`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Typed(SyntaxNode);

impl Typed {
  pub fn ty(&self) -> Option<crate::ty::TypeExpr> {
    self.0.children().find_map(crate::ty::TypeExpr::cast)
  }

  /// The name or pattern after the type, if any.
  pub fn inner(&self) -> Option<Pat> {
    self.0.children_with_tokens().find_map(|el| match el {
      SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => Some(Pat::Ident(Ident {
        name: t.text().to_string(),
      })),
      SyntaxElement::Node(n) => Pat::cast(n),
      _ => None,
    })
  }

  pub fn span(&self) -> syntax::TextRange {
    self.0.text_range()
  }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Rest {
  /// `None` for a bare `...`, which binds nothing.
  pub name: Option<String>,
  pub span: syntax::TextRange,
}
