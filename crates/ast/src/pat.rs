use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken, TextRange};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Pat {
  Ident(Ident),
  Array(Array),
  /// `(a, b)`.
  Tuple(Array),
  Object(Object),
  Rest(Rest),
  Literal(Literal),
  Typed(Typed),
}

impl Pat {
  /// The names it binds, in order, and where each is written. `_` binds nothing.
  pub fn names(&self) -> Vec<Ident> {
    match self {
      Self::Ident(ident) if ident.name == "_" => Vec::new(),
      Self::Ident(ident) => vec![ident.clone()],
      Self::Array(array) | Self::Tuple(array) => array.items.iter().flat_map(Self::names).collect(),
      Self::Object(object) => object.items.iter().flat_map(|(_, p)| p.names()).collect(),
      Self::Rest(rest) => rest.name.iter().cloned().collect(),
      Self::Typed(typed) => typed.inner().map(|p| p.names()).unwrap_or_default(),
      Self::Literal(_) => Vec::new(),
    }
  }

  /// A pattern node: `{ x, y: alias, z: { ... } }` or `[a, _, [b]]`. Names in a pattern
  /// are tokens, nested patterns are child nodes, so this walks both in order.
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    let result = match node.kind() {
      SyntaxKind::ArrayPattern => Self::Array(Array::of(&node)),
      SyntaxKind::TuplePattern => Self::Tuple(Array::of(&node)),
      SyntaxKind::LiteralPattern => Self::Literal(Literal(node)),
      SyntaxKind::TypedPattern => Self::Typed(Typed(node)),
      // `...name`: the name after the `...` (none for a bare `...`).
      SyntaxKind::RestPattern => Self::Rest(Rest {
        name: node
          .children_with_tokens()
          .filter_map(SyntaxElement::into_token)
          .find(|t| t.kind() == SyntaxKind::Identifier)
          .map(|t| Ident::new(&t)),
        span: node.text_range(),
      }),
      SyntaxKind::StructPattern => {
        // `key` binds field `key` to a variable of the same name; `key: alias` to `alias`;
        // `key: <pattern>` destructures the field further.
        let mut items = Vec::new();
        let mut key: Option<Ident> = None;
        let mut after_colon = false;
        for el in node.children_with_tokens() {
          match el {
            SyntaxElement::Token(t) => match t.kind() {
              SyntaxKind::Identifier => {
                let name = Ident::new(&t);
                match key.take() {
                  Some(k) if after_colon => items.push((k.name, Pat::Ident(name))),
                  Some(k) => {
                    items.push((k.name.clone(), Pat::Ident(k)));
                    key = Some(name);
                  }
                  None => key = Some(name),
                }
                after_colon = false;
              }
              SyntaxKind::Colon => after_colon = true,
              SyntaxKind::Comma | SyntaxKind::RightBrace => {
                if let Some(k) = key.take() {
                  items.push((k.name.clone(), Pat::Ident(k)));
                }
                after_colon = false;
              }
              _ => {}
            },
            SyntaxElement::Node(n) => {
              if let (Some(k), true, Some(p)) = (key.take(), after_colon, Pat::cast(n)) {
                items.push((k.name, p));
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
  /// Where the name is written.
  pub span: TextRange,
}

impl Ident {
  pub(crate) fn new(token: &SyntaxToken) -> Self {
    Self {
      name: token.text().to_string(),
      span: token.text_range(),
    }
  }
}

/// The parts of an array or a tuple pattern, in order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Array {
  pub items: Vec<Pat>,
}

impl Array {
  fn of(node: &SyntaxNode) -> Self {
    Self {
      items: node
        .children_with_tokens()
        .filter_map(|el| match el {
          SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => {
            Some(Pat::Ident(Ident::new(&t)))
          }
          SyntaxElement::Node(n) => Pat::cast(n),
          _ => None,
        })
        .collect(),
    }
  }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Object {
  pub items: Vec<(String, Pat)>,
}

/// A literal value in a pattern (`[0, y]`, `{ kind: "circle" | "disc" }`): the part must equal
/// it, or one of them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Literal(SyntaxNode);

impl Literal {
  pub fn values(&self) -> impl Iterator<Item = crate::expr::Expr> {
    self.0.children().filter_map(crate::expr::Expr::cast)
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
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
      SyntaxElement::Token(t) if t.kind() == SyntaxKind::Identifier => {
        Some(Pat::Ident(Ident::new(&t)))
      }
      SyntaxElement::Node(n) => Pat::cast(n),
      _ => None,
    })
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Rest {
  /// `None` for a bare `...`, which binds nothing.
  pub name: Option<Ident>,
  pub span: TextRange,
}
