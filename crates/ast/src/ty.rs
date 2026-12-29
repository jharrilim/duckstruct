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
  /// `(Type, Type)`, or `(Type,)`.
  Tuple(TupleType),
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
      SyntaxKind::TupleType => Some(Self::Tuple(TupleType(node))),
      _ => None,
    }
  }

  pub fn span(&self) -> TextRange {
    match self {
      Self::Named(t) => crate::span_of(&t.0),
      Self::Array(t) => crate::span_of(&t.0),
      Self::Shape(t) => crate::span_of(&t.0),
      Self::Function(t) => crate::span_of(&t.0),
      Self::Union(t) => crate::span_of(&t.0),
      Self::Paren(t) => crate::span_of(&t.0),
      Self::Tuple(t) => crate::span_of(&t.0),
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
pub struct TupleType(SyntaxNode);

impl TupleType {
  /// The elements' types, in order.
  pub fn elements(&self) -> impl Iterator<Item = TypeExpr> + '_ {
    self.0.children().filter_map(TypeExpr::cast)
  }
}

#[derive(Debug, Clone)]
pub struct ArrayType(SyntaxNode);

impl ArrayType {
  pub fn element(&self) -> Option<TypeExpr> {
    self.0.children().find_map(TypeExpr::cast)
  }

  /// Its fixed length (`[u8; 16]`), and where, if it has one.
  pub fn length(&self) -> Option<(String, TextRange)> {
    self
      .0
      .children_with_tokens()
      .filter_map(|t| t.into_token())
      .find(|t| t.kind() == SyntaxKind::Number)
      .map(|t| (t.text().to_string(), t.text_range()))
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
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
  /// Whether it's `extern f(...)`: a C function pointer.
  pub fn is_extern(&self) -> bool {
    self
      .0
      .first_token()
      .is_some_and(|t| t.kind() == SyntaxKind::Identifier && t.text() == "extern")
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.0)
  }

  pub fn params(&self) -> impl Iterator<Item = TypeExpr> + '_ {
    self.0.children().filter_map(TypeExpr::cast)
  }

  pub fn ret(&self) -> Option<TypeExpr> {
    annotation_of(&self.0)
  }
}

/// A `name: Type` or `name: Type = default` field in `struct Name { ... }`, or the type of
/// one without a name in `struct Name(...)`.
#[derive(Debug, Clone)]
pub struct StructField(pub(crate) SyntaxNode);

impl StructField {
  /// Its name. One without a name goes by its position, `0`, `1`, ..., as a tuple's
  /// elements do.
  pub fn name(&self) -> Option<String> {
    first_identifier(&self.0).or_else(|| {
      let parent = self.0.parent()?;
      let mut all = parent
        .children()
        .filter(|n| n.kind() == SyntaxKind::StructField);
      all.position(|n| n == self.0).map(|i| i.to_string())
    })
  }

  pub fn ty(&self) -> Option<TypeExpr> {
    annotation_of(&self.0).or_else(|| self.0.children().find_map(TypeExpr::cast))
  }

  /// Whether it's one of a `struct Name(...)`, which has no name.
  pub fn is_positional(&self) -> bool {
    first_identifier(&self.0).is_none()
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
    crate::span_of(&self.0)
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

/// A parameter's default value: the `= value` of `f g(a: number = value)`.
#[derive(Debug, Clone)]
pub struct ParameterDefault {
  node: SyntaxNode,
  /// Its parameter's name.
  pub name: String,
}

impl ParameterDefault {
  pub fn value(&self) -> Option<crate::Expr> {
    self.node.children().find_map(crate::Expr::cast)
  }

  /// The default read as a function of no parameters that gives its value.
  pub fn as_function(&self) -> crate::expr::Function {
    crate::expr::Function(self.node.clone())
  }

  pub fn span(&self) -> TextRange {
    crate::span_of(&self.node)
  }

  /// Where the default uses one of `names` (its function's parameters), which it can't
  /// see, with the name. A function inside the default may have parameters of its own.
  pub fn use_of(&self, names: &[String]) -> Option<(TextRange, String)> {
    self
      .node
      .descendants()
      .filter(|n| {
        n.kind() == SyntaxKind::VariableReference
          && n.parent().is_none_or(|p| !is_parameter_list(&p))
      })
      .find_map(|n| {
        let name = first_identifier(&n)?;
        let own = n
          .ancestors()
          .take_while(|a| *a != self.node)
          .filter(|a| a.kind() != SyntaxKind::FunctionCallExpression)
          .flat_map(|a| a.children())
          .filter(is_parameter_list)
          .flat_map(|list| list.children())
          .filter(|p| p.kind() == SyntaxKind::VariableReference)
          .any(|p| first_identifier(&p).as_ref() == Some(&name));
        (!own && names.contains(&name)).then(|| (n.text_range(), name))
      })
  }
}

/// Whether `node`, in a function's parameters, is one of them: its name, or its pattern.
pub(crate) fn is_parameter(node: &SyntaxNode) -> bool {
  matches!(
    node.kind(),
    SyntaxKind::VariableReference
      | SyntaxKind::StructPattern
      | SyntaxKind::ArrayPattern
      | SyntaxKind::TuplePattern
      | SyntaxKind::TypedPattern
  )
}

/// The parameters of `function`.
pub(crate) fn parameters(function: &SyntaxNode) -> impl Iterator<Item = SyntaxNode> {
  let list = function
    .children()
    .find(|c| c.kind() == SyntaxKind::ArgumentList);
  let children = list.into_iter().flat_map(|list| list.children());
  children.filter(is_parameter)
}

/// The names of the parameters of `function`. One that's a pattern has a hidden one, which its
/// parts are read from.
pub(crate) fn param_names(function: &SyntaxNode) -> Vec<String> {
  let named = parameters(function).enumerate();
  named.map(|(i, node)| param_name(&node, i)).collect()
}

fn param_name(node: &SyntaxNode, at: usize) -> String {
  match node.kind() {
    SyntaxKind::VariableReference => node
      .first_token()
      .map(|t| t.text().to_string())
      .unwrap_or_default(),
    _ => format!("{HIDDEN_PARAMETER}{at}"),
  }
}

/// What the hidden name of a parameter that's a pattern starts with, before its position.
pub const HIDDEN_PARAMETER: &str = "__ds_parameter";

/// Whether `node` is a function's parameters, not a call's arguments.
fn is_parameter_list(node: &SyntaxNode) -> bool {
  node.kind() == SyntaxKind::ArgumentList
    && node
      .parent()
      .is_some_and(|p| p.kind() != SyntaxKind::FunctionCallExpression)
}

/// For a function (or a trait's method), each parameter's default, in parameter order
/// (`None` for a parameter without one).
pub(crate) fn param_defaults(function: &SyntaxNode) -> Vec<Option<ParameterDefault>> {
  let mut defaults: Vec<Option<ParameterDefault>> = Vec::new();
  let mut names = param_names(function).into_iter();
  let mut name = String::new();
  let Some(list) = function
    .children()
    .find(|c| c.kind() == SyntaxKind::ArgumentList)
  else {
    return defaults;
  };
  for child in list.children() {
    match child.kind() {
      _ if is_parameter(&child) => {
        name = names.next().unwrap_or_default();
        defaults.push(None);
      }
      SyntaxKind::ParameterDefault => {
        if let Some(last) = defaults.last_mut() {
          *last = Some(ParameterDefault {
            node: child,
            name: name.clone(),
          });
        }
      }
      _ => {}
    }
  }
  defaults
}

/// For a function's `ArgumentList`, each parameter's annotated type, in parameter order
/// (`None` for an unannotated parameter). A parameter's annotation is the
/// `TypeAnnotation` right after its name or pattern.
pub(crate) fn param_types(arg_list: &SyntaxNode) -> Vec<Option<TypeExpr>> {
  let mut types: Vec<Option<TypeExpr>> = Vec::new();
  for child in arg_list.children() {
    match child.kind() {
      _ if is_parameter(&child) => types.push(None),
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
