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
  /// `extern f(Type, ...): Type`: a C function pointer, only for a C function's parameter
  /// (docs/design/ffi.md, phase 3). A parameter named `context` is the pointer C hands
  /// back, which the function never sees.
  CFunction {
    params: Vec<TypeExpr>,
    ret: Option<Box<TypeExpr>>,
    span: TextRange,
  },
  /// `Type | Type | ...`: a value of any of these types.
  Union(Vec<TypeExpr>),
  /// `(Type, Type)`: a tuple's elements' types, in order.
  Tuple(Vec<TypeExpr>),
  /// A type that failed to parse (the parser already reported it).
  Missing,
}

impl TypeExpr {
  /// This without where it's written, to compare with another.
  pub fn unplaced(&self) -> TypeExpr {
    let all = |of: &[TypeExpr]| of.iter().map(TypeExpr::unplaced).collect::<Vec<_>>();
    let boxed = |of: &Option<Box<TypeExpr>>| of.as_ref().map(|t| Box::new(t.unplaced()));
    match self {
      Self::Named { path, args, .. } => Self::Named {
        path: path.clone(),
        args: all(args),
        span: TextRange::default(),
      },
      Self::Array(of) => Self::Array(Box::new(of.unplaced())),
      Self::Shape(of) => Self::Shape(of.iter().map(|(n, t)| (n.clone(), t.unplaced())).collect()),
      Self::Function { params, ret } => Self::Function {
        params: all(params),
        ret: boxed(ret),
      },
      Self::CFunction { params, ret, .. } => Self::CFunction {
        params: all(params),
        ret: boxed(ret),
        span: TextRange::default(),
      },
      Self::Union(of) => Self::Union(all(of)),
      Self::Tuple(of) => Self::Tuple(all(of)),
      Self::Missing => Self::Missing,
    }
  }

  /// Whether it's `context`: in a C function pointer's parameters, or a C function's, the
  /// pointer C hands the callback back.
  pub fn is_context(&self) -> bool {
    matches!(self, TypeExpr::Named { path, args, .. } if args.is_empty() && path.len() == 1 && path[0] == "context")
  }

  /// The Duckstruct function type of a C function pointer's: its parameters but `context`.
  pub fn c_function_as_function(&self) -> Option<TypeExpr> {
    let TypeExpr::CFunction { params, ret, .. } = self else {
      return None;
    };
    Some(TypeExpr::Function {
      params: params.iter().filter(|p| !p.is_context()).cloned().collect(),
      ret: ret.clone(),
    })
  }

  /// Makes it one that's written nowhere: an empty span.
  pub fn forget_place(&mut self) {
    if let TypeExpr::Named { span, .. } | TypeExpr::CFunction { span, .. } = self {
      *span = TextRange::default();
    }
  }

  /// Where it's written, for a named type (others don't keep theirs).
  pub fn span(&self) -> Option<TextRange> {
    match self {
      TypeExpr::Named { span, .. } | TypeExpr::CFunction { span, .. } => Some(*span),
      _ => None,
    }
  }

  pub fn lower(ast: Option<ast::ty::TypeExpr>) -> Self {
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
      Some(A::Function(f)) if f.is_extern() => Self::CFunction {
        params: f.params().map(|t| Self::lower(Some(t))).collect(),
        ret: f.ret().map(|t| Box::new(Self::lower(Some(t)))),
        span: f.span(),
      },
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

/// The one field of the prelude's `Result::Ok`, `Result::Err` and `Option::Some`, by its position.
pub const HELD: &str = "0";

/// Whether `fields` are a tuple struct's, `struct Meters(f64)`, which have no names: they go by
/// their positions, `0`, `1`, ..., which no field with a name can be called.
pub fn are_positional(fields: &[StructField]) -> bool {
  fields.first().is_some_and(|f| f.name == "0")
}
