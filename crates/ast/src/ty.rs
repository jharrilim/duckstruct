//! Type annotations (`: Type`). See docs/design/type-annotations.md for the grammar.

use syntax::{SyntaxElement, SyntaxKind, SyntaxNode, TextRange};

/// A type written in the source.
#[derive(Debug, Clone)]
pub enum TypeExpr {
  /// `number`, `Point`, `shapes::Point`.
  Named(NamedType),
  /// `[Type]`.
  Array(ArrayType),
  /// `{ x: Type, ... }`.
  Shape(ShapeType),
  /// `f(Type, ...): Type`.
  Function(FunctionType),
  /// `Type | Type | ...`.
  Union(UnionType),
  /// `(Type)`.
  Paren(ParenType),
}

impl TypeExpr {
  pub fn cast(node: SyntaxNode) -> Option<Self> {
    match node.kind() {
      SyntaxKind::NamedType => Some(Self::Named(NamedType(node))),
      SyntaxKind::ArrayType => Some(Self::Array(ArrayType(node))),
      SyntaxKind::ShapeType => Some(Self::Shape(ShapeType(node))),
      SyntaxKind::FunctionType => Some(Self::Function(FunctionType(node))),
      SyntaxKind::UnionType => Some(Self::Union(UnionType(node))),
      SyntaxKind::ParenType => Some(Self::Paren(ParenType(node))),
      _ => None,
    }
  }

  pub fn span(&self) -> TextRange {
    match self {
      Self::Named(t) => t.0.text_range(),
      Self::Array(t) => t.0.text_range(),
      Self::Shape(t) => t.0.text_range(),
      Self::Function(t) => t.0.text_range(),
      Self::Union(t) => t.0.text_range(),
      Self::Paren(t) => t.0.text_range(),
    }
  }
}

#[derive(Debug, Clone)]
pub struct UnionType(SyntaxNode);

impl UnionType {
  /// The types in the union, in order.
  pub fn members(&self) -> impl Iterator<Item = TypeExpr> + '_ {
    self.0.children().filter_map(TypeExpr::cast)
  }
}

#[derive(Debug, Clone)]
pub struct ParenType(SyntaxNode);

impl ParenType {
  /// The type in the parentheses.
  pub fn inner(&self) -> Option<TypeExpr> {
    self.0.children().find_map(TypeExpr::cast)
  }
}

#[derive(Debug, Clone)]
pub struct NamedType(SyntaxNode);

impl NamedType {
  /// `["shapes", "Point"]` for `shapes::Point`.
  pub fn segments(&self) -> Vec<String> {
    self
      .0
      .children_with_tokens()
      .filter_map(SyntaxElement::into_token)
      .filter(|t| t.kind() == SyntaxKind::Identifier)
      .map(|t| t.text().to_string())
      .collect()
  }

  /// The type arguments in `Name<A, B>`, if any.
  pub fn args(&self) -> Vec<TypeExpr> {
    self
      .0
      .children()
      .find(|c| c.kind() == SyntaxKind::TypeArgs)
      .map(|args| args.children().filter_map(TypeExpr::cast).collect())
      .unwrap_or_default()
  }
}

/// The type parameters `<A, B: Trait>` of a declaration: each name, and its bound if it
/// has one.
pub(crate) fn type_params_with_bounds(decl: &SyntaxNode) -> Vec<(String, Option<String>)> {
  decl
    .children()
    .find(|c| c.kind() == SyntaxKind::TypeParams)
    .map(|params| {
      params
        .children()
        .filter(|c| c.kind() == SyntaxKind::TypeParam)
        .filter_map(|param| {
          let mut names = param
            .children_with_tokens()
            .filter_map(SyntaxElement::into_token)
            .filter(|t| t.kind() == SyntaxKind::Identifier)
            .map(|t| t.text().to_string());
          Some((names.next()?, names.next()))
        })
        .collect()
    })
    .unwrap_or_default()
}

/// Where each type parameter's bound is written (`Display` in `T: Display`), in order.
pub(crate) fn type_param_bound_spans(decl: &SyntaxNode) -> Vec<Option<TextRange>> {
  decl
    .children()
    .find(|c| c.kind() == SyntaxKind::TypeParams)
    .map(|params| {
      params
        .children()
        .filter(|c| c.kind() == SyntaxKind::TypeParam)
        .map(|param| {
          param
            .children_with_tokens()
            .filter_map(SyntaxElement::into_token)
            .filter(|t| t.kind() == SyntaxKind::Identifier)
            .nth(1)
            .map(|t| t.text_range())
        })
        .collect()
    })
    .unwrap_or_default()
}

/// The type parameters `<A, B>` of a struct or enum declaration.
pub(crate) fn type_params(decl: &SyntaxNode) -> Vec<String> {
  type_params_with_bounds(decl)
    .into_iter()
    .map(|(name, _)| name)
    .collect()
}

#[derive(Debug, Clone)]
pub struct ArrayType(SyntaxNode);

impl ArrayType {
  pub fn element(&self) -> Option<TypeExpr> {
    self.0.children().find_map(TypeExpr::cast)
  }
}

#[derive(Debug, Clone)]
pub struct ShapeType(SyntaxNode);

impl ShapeType {
  /// Each field's name and type (`None` if the type is missing, after a parse error).
  pub fn fields(&self) -> impl Iterator<Item = (String, Option<TypeExpr>)> + '_ {
    self
      .0
      .children()
      .filter(|c| c.kind() == SyntaxKind::ShapeTypeField)
      .filter_map(|field| Some((first_identifier(&field)?, annotation_of(&field))))
  }
}

#[derive(Debug, Clone)]
pub struct FunctionType(SyntaxNode);

impl FunctionType {
  pub fn params(&self) -> impl Iterator<Item = TypeExpr> + '_ {
    self.0.children().filter_map(TypeExpr::cast)
  }

  pub fn ret(&self) -> Option<TypeExpr> {
    annotation_of(&self.0)
  }
}

/// A `name: Type` or `name: Type = default` field in `struct Name { ... }`.
#[derive(Debug, Clone)]
pub struct StructField(pub(crate) SyntaxNode);

impl StructField {
  pub fn name(&self) -> Option<String> {
    first_identifier(&self.0)
  }

  pub fn ty(&self) -> Option<TypeExpr> {
    annotation_of(&self.0)
  }

  /// The value a struct literal that leaves the field out gives it, if there's one.
  pub fn default(&self) -> Option<crate::Expr> {
    self.0.children().find_map(crate::Expr::cast)
  }

  /// The field read as a function of no parameters that gives its default, declared to
  /// return the field's type.
  pub fn as_function(&self) -> crate::expr::Function {
    crate::expr::Function(self.0.clone())
  }

  pub fn span(&self) -> TextRange {
    self.0.text_range()
  }
}

fn first_identifier(node: &SyntaxNode) -> Option<String> {
  node
    .children_with_tokens()
    .filter_map(SyntaxElement::into_token)
    .find(|t| t.kind() == SyntaxKind::Identifier)
    .map(|t| t.text().to_string())
}

/// The type in `node`'s own `: Type` annotation (a direct child), if it has one.
pub(crate) fn annotation_of(node: &SyntaxNode) -> Option<TypeExpr> {
  node
    .children()
    .find(|c| c.kind() == SyntaxKind::TypeAnnotation)
    .and_then(|a| a.children().find_map(TypeExpr::cast))
}

/// For a function's `ArgumentList`, each parameter's annotated type, in parameter order
/// (`None` for an unannotated parameter). A parameter's annotation is the
/// `TypeAnnotation` right after its `VariableReference`.
pub(crate) fn param_types(arg_list: &SyntaxNode) -> Vec<Option<TypeExpr>> {
  let mut types: Vec<Option<TypeExpr>> = Vec::new();
  for child in arg_list.children() {
    match child.kind() {
      SyntaxKind::VariableReference => types.push(None),
      SyntaxKind::TypeAnnotation => {
        if let Some(last) = types.last_mut() {
          *last = child.children().find_map(TypeExpr::cast);
        }
      }
      _ => {}
    }
  }
  types
}
