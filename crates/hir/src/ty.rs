//! Type annotations, lowered from the AST. See docs/design/type-annotations.md.

use syntax::TextRange;

/// A type written in the source.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeExpr {
  /// `number`, `Point`, `shapes::Point`, `Pair<number, string>`: the path segments and
  /// any type arguments, resolved by the type checker.
  Named {
    path: Vec<String>,
    args: Vec<TypeExpr>,
    span: TextRange,
  },
  /// `[Type]`.
  Array(Box<TypeExpr>),
  /// `{ x: Type, ... }`, in source order.
  Shape(Vec<(String, TypeExpr)>),
  /// `f(Type, ...): Type`.
  Function {
    params: Vec<TypeExpr>,
    ret: Option<Box<TypeExpr>>,
  },
  /// `Type | Type | ...`: a value of any of these types.
  Union(Vec<TypeExpr>),
  /// `(Type, Type)`: a tuple's elements' types, in order.
  Tuple(Vec<TypeExpr>),
  /// A type that failed to parse (the parser already reported it).
  Missing,
}

impl TypeExpr {
  /// Where it's written, for a named type (others don't keep theirs).
  pub fn span(&self) -> Option<TextRange> {
    match self {
      TypeExpr::Named { span, .. } => Some(*span),
      _ => None,
    }
  }

  pub(crate) fn lower(ast: Option<ast::ty::TypeExpr>) -> Self {
    use ast::ty::TypeExpr as A;
    match ast {
      None => Self::Missing,
      Some(A::Named(n)) => Self::Named {
        path: n.segments(),
        args: n.args().into_iter().map(|a| Self::lower(Some(a))).collect(),
        span: A::Named(n).span(),
      },
      Some(A::Array(a)) => Self::Array(Box::new(Self::lower(a.element()))),
      Some(A::Shape(s)) => {
        Self::Shape(s.fields().map(|(name, t)| (name, Self::lower(t))).collect())
      }
      Some(A::Function(f)) => Self::Function {
        params: f.params().map(|t| Self::lower(Some(t))).collect(),
        ret: f.ret().map(|t| Box::new(Self::lower(Some(t)))),
      },
      Some(A::Union(u)) => Self::Union(u.members().map(|t| Self::lower(Some(t))).collect()),
      Some(A::Paren(p)) => Self::lower(p.inner()),
      Some(A::Tuple(t)) => Self::Tuple(t.elements().map(|t| Self::lower(Some(t))).collect()),
    }
  }
}

/// A `name: Type` or `name: Type = default` field in `struct Name { ... }`.
#[derive(Debug, Clone, PartialEq)]
pub struct StructField {
  pub name: String,
  pub ty: TypeExpr,
  /// The name of the function that gives its default, defined next to the struct.
  pub default: Option<String>,
}
